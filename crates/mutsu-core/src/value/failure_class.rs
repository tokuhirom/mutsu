//! Which classes are `Failure` types (#20043).
//!
//! A `Failure` keeps its meaning through every class derived from it: the
//! mixin type a `but`/`does` reblesses one into (`"x".Int but R` is a
//! `Failure+{R}`), or a declared `class F is Failure`. Rakudo answers that by
//! inheritance -- `Failure+{R}` inherits `Failure.defined`, `.Bool`,
//! `.handled`, `.exception` and the sink-throw. mutsu's Failure checks used to
//! compare the instance's class name with `Failure`, so a reblessed Failure
//! read as defined and true, and a `with` kept it (CSS::Properties kept an
//! invalid declaration whose coercer failed).
//!
//! The registry is per-thread copy-on-write and sits above this layer, so the
//! classes derived from `Failure` are recorded here, when the class is
//! registered (`note_failure_derived`), and every Failure identity check asks
//! [`is_failure_class`]. The record only grows; a class name derived from
//! `Failure` never stops being one.

use crate::symbol::Symbol;
use std::collections::HashSet;
use std::sync::RwLock;
use std::sync::atomic::{AtomicBool, Ordering};

/// Whether any class other than `Failure` itself has been recorded: while
/// none has, [`is_failure_class`] answers with one symbol compare.
static ANY_DERIVED: AtomicBool = AtomicBool::new(false);

/// The classes, other than `Failure`, whose MRO holds `Failure`.
static DERIVED: RwLock<Option<HashSet<Symbol>>> = RwLock::new(None);

/// Whether an instance of `class` is a `Failure`: `Failure` itself, or a class
/// recorded as derived from it.
// Cost: O(1) (one symbol compare; once a derived class exists, a hash probe
// under a read lock for any other class).
#[inline]
pub fn is_failure_class(class: Symbol) -> bool {
    class == crate::sym!("Failure") || (ANY_DERIVED.load(Ordering::Acquire) && is_derived(class))
}

// Cost: O(1), a hash probe under a read lock.
#[cold]
fn is_derived(class: Symbol) -> bool {
    DERIVED
        .read()
        .unwrap_or_else(|poisoned| poisoned.into_inner())
        .as_ref()
        .is_some_and(|set| set.contains(&class))
}

/// Record `class` as derived from `Failure` when one of `parents` is a
/// `Failure` class. Called when a class (a declared one, or a mixin type) is
/// registered with its direct parents.
// Cost: O(p), p = parents (each a symbol lookup and an O(1) class check).
pub fn note_class_parents(class: &str, parents: &[String]) {
    if parents
        .iter()
        .any(|p| crate::symbol::Symbol::lookup(p).is_some_and(is_failure_class))
    {
        note_failure_derived(Symbol::intern(class));
    }
}

/// Record `class` as derived from `Failure`.
// Cost: O(1) amortized, a hash insert under the write lock.
pub fn note_failure_derived(class: Symbol) {
    if class == crate::sym!("Failure") {
        return;
    }
    DERIVED
        .write()
        .unwrap_or_else(|poisoned| poisoned.into_inner())
        .get_or_insert_with(HashSet::new)
        .insert(class);
    ANY_DERIVED.store(true, Ordering::Release);
}

/// Whether `value` is a `Failure` instance (of `Failure` or a class derived
/// from it).
// Cost: O(1), see [`is_failure_class`].
pub fn is_failure_value(value: &crate::value::Value) -> bool {
    // Tag-probed: `view()` of a lazy Match would materialize it (#12917).
    // A plain Instance's class is read from its header, without the general
    // view (ADR-22594); a lazy Match is never a Failure.
    value.plain_instance_class().is_some_and(is_failure_class)
}
