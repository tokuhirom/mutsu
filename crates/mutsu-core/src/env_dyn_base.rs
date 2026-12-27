//! [`DynBase`]: an env base tier — the immutable map of built-in dynamics and
//! constants every lookup falls through to — plus *lazy entries*, whose value
//! is built on the first lookup (#19224, the rule of ADR-19206).
//!
//! `%*ENV` is the motivating entry: building it reads every environment
//! variable and runs `val()` on each value, ~15% of a `say "hello"`'s
//! instructions, for a hash most programs never name. A lazy entry is a key, a
//! builder injected by the runtime (this layer must not name it), and a
//! `OnceLock` for the value.
//!
//! The tier keeps the shape callers relied on when it was a plain map:
//!
//! - [`DynBase::get`] answers from the map, then from the lazy entries,
//!   building one on its first lookup. A hit in the map costs what it did; a
//!   miss pays one emptiness test, and only a base with lazy entries (the
//!   per-interpreter one) looks further.
//! - [`DynBase::contains_key`] and [`DynBase::keys`] answer without building.
//! - [`DynBase::iter`] yields every entry and so builds the lazy ones; the
//!   walks that need values (`flatten`, the capture merge, the `DYNAMIC::`
//!   listing) are not on the start-up path.
//! - [`DynBase::built_values`] is for the GC: an unbuilt entry holds nothing.
//!
//! A clone shares a built value (a `Value` clone is a handle) and carries an
//! unbuilt entry unbuilt, as the `Arc`'d map shared its values before.
//!
//! Every base tier also answers the core enums' constants (`Order`, `Less`,
//! `Order::Less`, ...) from [`crate::builtin_enum_consts`], below its map:
//! they are the same in every tier of the process, built on first lookup into
//! process-wide slots, and recognized by a symbol flag, so a miss on any other
//! name costs one flag load. Like the lazy entries, they count for
//! `contains_key` and the whole-tier walks; [`DynBase::absorb`] and
//! [`DynBase::stored_keys`] leave them out, since every tier has them anyway.

use std::sync::OnceLock;

use crate::env_tier::SymMap;
use crate::symbol::Symbol;
use crate::value::Value;

/// A base-tier entry built on first lookup.
#[derive(Clone)]
struct LazyEntry {
    key: Symbol,
    build: fn() -> Value,
    value: OnceLock<Value>,
}

impl LazyEntry {
    // Cost: O(1) once built; the first call is the builder's cost.
    fn value(&self) -> &Value {
        self.value.get_or_init(self.build)
    }
}

/// See the module docs.
#[derive(Clone, Default)]
pub struct DynBase {
    map: SymMap,
    lazy: Vec<LazyEntry>,
    /// [`Self::user_name_keys`], built on first use and dropped by every
    /// change of the key set.
    user_names: OnceLock<Vec<Symbol>>,
}

impl From<SymMap> for DynBase {
    fn from(map: SymMap) -> Self {
        Self {
            map,
            lazy: Vec::new(),
            user_names: OnceLock::new(),
        }
    }
}

/// Whether `name` can be a name user code binds: its kind character (the one
/// after a leading sigil) is a lowercase ASCII letter or `_`, or it is an
/// `&` routine name or a `__` internal marker. Every other name (a type or
/// enum constant, a `*`/`?` dynamic or special) is a system name.
// Cost: O(1).
pub fn may_be_user_name(name: &str) -> bool {
    let b = name.as_bytes();
    if matches!(b.first(), Some(b'&')) || name.starts_with("__") {
        return true;
    }
    let decider = match b.first() {
        Some(b'@' | b'%' | b'$' | b'\\') => b.get(1),
        other => other,
    };
    decider.is_some_and(|c| c.is_ascii_lowercase() || *c == b'_')
}

impl DynBase {
    // Cost: O(1) expected; a lazy entry's first lookup also builds it.
    #[inline]
    pub fn get(&self, key: &Symbol) -> Option<&Value> {
        match self.map.get(key) {
            Some(value) => Some(value),
            None => match crate::builtin_enum_values::get(*key) {
                Some(value) => Some(value),
                None if self.lazy.is_empty() => None,
                None => self.lazy_get(*key),
            },
        }
    }

    // Cost: O(l), l = lazy entries (a handful); builds a matching one.
    #[cold]
    fn lazy_get(&self, key: Symbol) -> Option<&Value> {
        self.lazy
            .iter()
            .find(|entry| entry.key == key)
            .map(LazyEntry::value)
    }

    // Cost: O(1) expected, plus O(l); never builds.
    #[inline]
    pub fn contains_key(&self, key: &Symbol) -> bool {
        self.map.contains_key(key)
            || crate::builtin_enum_consts::contains(*key)
            || self.lazy.iter().any(|entry| entry.key == *key)
    }

    /// Whether `key` is a lazy entry that has not been built yet.
    // Cost: O(l), l = lazy entries.
    pub fn is_unbuilt(&self, key: &Symbol) -> bool {
        !self.map.contains_key(key)
            && self
                .lazy
                .iter()
                .any(|entry| entry.key == *key && entry.value.get().is_none())
    }

    /// Every key, lazy ones and the enum constants included, without building
    /// any (the constants' names are interned on the first such walk).
    // Cost: O(1) to create; walking it is O(n + l + C), C = enum constants.
    pub fn keys(&self) -> impl Iterator<Item = &Symbol> {
        let consts = crate::builtin_enum_consts::keys()
            .filter(|key| !self.map.contains_key(*key))
            .map(|key| -> &Symbol { key });
        self.stored_keys().chain(consts)
    }

    /// The keys of [`Self::keys`] that [`may_be_user_name`] accepts: the only
    /// ones a walk for user names has to read. The base tier holds built-in
    /// dynamics and constants, so this is usually empty. An enum constant is a
    /// type or variant name, which the filter never accepts, so those are not
    /// asked (that would intern every one of them).
    // Cost: O(1) after the first call, which is O(n + l).
    pub fn user_name_keys(&self) -> &[Symbol] {
        self.user_names.get_or_init(|| {
            self.stored_keys()
                .filter(|key| key.with_str(may_be_user_name))
                .copied()
                .collect()
        })
    }

    /// The keys this tier holds itself: its map and its lazy entries, not the
    /// enum constants every tier answers.
    // Cost: O(1) to create; walking it is O(n + l).
    pub fn stored_keys(&self) -> impl Iterator<Item = &Symbol> {
        self.map
            .keys()
            .chain(self.lazy.iter().map(|entry| &entry.key))
    }

    /// Every entry, building the lazy ones and the enum constants.
    // Cost: O(1) to create; walking it is O(n + l + C), plus each lazy entry's
    // and constant's first build.
    pub fn iter(&self) -> impl Iterator<Item = (&Symbol, &Value)> {
        let consts = crate::builtin_enum_values::iter()
            .filter(|(key, _)| !self.map.contains_key(*key))
            .map(|(key, value)| -> (&Symbol, &Value) { (key, value) });
        self.map
            .iter()
            .chain(self.lazy.iter().map(|entry| (&entry.key, entry.value())))
            .chain(consts)
    }

    /// Copy `other`'s own entries (its map and its lazy entries, unbuilt ones
    /// staying unbuilt) into this tier, keeping the keys it already has.
    // Cost: O(n + l) of `other`.
    pub fn absorb(&mut self, other: &DynBase) {
        self.user_names = OnceLock::new();
        for (key, value) in other.map.iter() {
            if !self.contains_key(key) {
                self.map.insert(*key, value.clone());
            }
        }
        for entry in &other.lazy {
            if !self.contains_key(&entry.key) {
                self.lazy.push(entry.clone());
            }
        }
    }

    /// The values that exist: every map entry and the lazy entries already
    /// built (the GC's roots; an unbuilt entry holds nothing yet). The enum
    /// constants are plain enum data in process-wide slots, nothing to trace.
    // Cost: O(1) to create; walking it is O(n + l).
    pub fn built_values(&self) -> impl Iterator<Item = &Value> {
        self.map
            .values()
            .chain(self.lazy.iter().filter_map(|entry| entry.value.get()))
    }

    /// Set `key`, replacing a lazy entry of that name.
    // Cost: O(1) expected, plus O(l).
    pub fn insert(&mut self, key: Symbol, value: Value) {
        self.user_names = OnceLock::new();
        self.lazy.retain(|entry| entry.key != key);
        self.map.insert(key, value);
    }

    /// Give `key` a value built by `build` on its first lookup, unless the
    /// tier already has `key`.
    // Cost: O(1) expected, plus O(l).
    pub fn insert_lazy(&mut self, key: Symbol, build: fn() -> Value) {
        if !self.contains_key(&key) {
            self.user_names = OnceLock::new();
            self.lazy.push(LazyEntry {
                key,
                build,
                value: OnceLock::new(),
            });
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// [`DynBase::user_name_keys`] skips the enum constants on this ground.
    #[test]
    fn no_enum_constant_may_be_a_user_name() {
        for key in crate::builtin_enum_consts::keys() {
            assert!(!key.with_str(may_be_user_name), "{key}");
        }
    }
    use std::sync::atomic::{AtomicUsize, Ordering};

    static BUILDS: AtomicUsize = AtomicUsize::new(0);

    fn build() -> Value {
        BUILDS.fetch_add(1, Ordering::Relaxed);
        Value::int(7)
    }

    #[test]
    fn a_lazy_entry_is_built_once_on_first_lookup() {
        let key = crate::sym!("%*__dyn_base_test_lazy");
        let mut base = DynBase::default();
        base.insert_lazy(key, build);
        let before = BUILDS.load(Ordering::Relaxed);
        assert!(base.contains_key(&key));
        assert_eq!(base.keys().filter(|k| **k == key).count(), 1);
        assert_eq!(base.built_values().count(), 0);
        assert_eq!(BUILDS.load(Ordering::Relaxed), before);
        assert_eq!(
            base.get(&key).map(|v| v.to_string_value()),
            Some("7".into())
        );
        let copy = base.clone();
        assert_eq!(
            copy.get(&key).map(|v| v.to_string_value()),
            Some("7".into())
        );
        assert_eq!(BUILDS.load(Ordering::Relaxed), before + 1);
        assert_eq!(base.built_values().count(), 1);
    }

    #[test]
    fn insert_replaces_a_lazy_entry() {
        let key = crate::sym!("%*__dyn_base_test_replace");
        let mut base = DynBase::default();
        base.insert_lazy(key, build);
        base.insert(key, Value::int(1));
        assert_eq!(base.iter().filter(|(k, _)| **k == key).count(), 1);
        assert_eq!(
            base.get(&key).map(|v| v.to_string_value()),
            Some("1".into())
        );
    }
}
