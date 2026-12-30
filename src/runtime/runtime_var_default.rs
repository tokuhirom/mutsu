//! `is default(...)` storage.
//!
//! A lexical's default is a property of ONE declaration, so it lives in the
//! env under `__mutsu_var_default::<name>` ([`MetaNs::VarDefault`]) and is
//! scoped exactly like the declaration's type constraint (`MetaNs::Type`):
//! a block's `my $x is default(3)` disappears with the block, and a closure
//! that captured a defaulted `$x` keeps seeing that default after an
//! unrelated same-named `my $x` elsewhere. A process-wide name-keyed table
//! got both of those wrong (#10796).
//!
//! An attribute's default is different: method dispatch registers it under
//! the twigil names a method body reads it by (`!x`, `.x`, `@!x`, ...), which
//! no lexical can carry, so those stay in the `TypeState::attr_var_defaults`
//! table, under the name and the declaring class or role.

use super::*;
use crate::meta_ns::MetaNs;

/// Process-global, monotonic: set the first time any lexical `is default(...)`
/// is registered on ANY interpreter. Gates the env probe in
/// [`Interpreter::var_default`], which sits on Nil-store paths of every scalar.
///
/// Process-global rather than per-interpreter for the reason
/// `ENV_TYPE_CONSTRAINT_SEEN` is: an interpreter that adopts another one's env
/// (nested EVAL, `spawn_clone`) inherits its `__mutsu_var_default::*` keys
/// but starts with fresh fields. An over-set only makes the (correct) probe run.
static VAR_DEFAULT_SEEN: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// Whether any lexical `is default(...)` has been registered in the process
/// (monotonic). `false` means [`Interpreter::var_default`] answers `None` for
/// every non-attribute name, so a hot caller can skip building the name.
// Cost: O(1).
#[inline]
pub(crate) fn var_default_possible() -> bool {
    VAR_DEFAULT_SEEN.load(std::sync::atomic::Ordering::Relaxed)
}

/// Whether `name` is one of the twigil names attribute defaults are
/// registered under (`!x`, `.x`, `@!x`, `%.x`, ...), as against a lexical.
// Cost: O(1).
fn is_attr_twigil_name(name: &str) -> bool {
    matches!(
        name.as_bytes(),
        [b'!' | b'.', ..] | [b'$' | b'@' | b'%' | b'&', b'!' | b'.', ..]
    )
}

impl Interpreter {
    /// Set the default value for a variable declared with `is default(...)`,
    /// in the current scope.
    // Cost: O(1) expected.
    pub(crate) fn set_var_default(&mut self, name: &str, value: Value) {
        if is_attr_twigil_name(name) {
            return;
        }
        VAR_DEFAULT_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
        let key = MetaNs::VarDefault.key(Symbol::intern(name));
        self.journal_body_shadowed_meta(key);
        self.env.insert_sym(key, value);
    }





    /// The `is default(...)` value of the variable `name` resolves to in the
    /// current scope, if it was declared with one.
    // Cost: O(1) expected.
    /// `list` placed in the `@` array variable `name`: an `Array` whose
    /// elements all still come from `list` (its lazy tail, ADR-19760),
    /// carrying the variable's `is default(...)` value and element type, so
    /// `Array.default`/`.of` answer from the value (#14101).
    // Cost: O(1) lookups.
    pub(crate) fn lazy_array_value(&self, list: &crate::value::LazyList, name: &str) -> Value {
        let mut data = crate::value::ArrayData::new(Vec::new());
        data.default = self.var_default(name).cloned().map(Box::new);
        data.value_type = self.var_type_constraint(name);
        data.lazy_tail = Some(Box::new(crate::value::LazyTail {
            source: Value::lazy_list(crate::gc::Gc::new(list.clone())),
            pulled: 0,
            done: false,
            name: Some(crate::symbol::Symbol::intern(name)),
        }));
        Value::array_with_kind(crate::gc::Gc::new(data), crate::value::ArrayKind::Lazy)
    }

    /// [`Self::var_default`] for the scalar `name` of the frame that called
    /// the running one: the binder runs in the callee, but an argument's
    /// source variable is the caller's.
    // Cost: O(1) expected.
    pub(crate) fn caller_var_default(&self, name: &str) -> Option<Value> {
        if !VAR_DEFAULT_SEEN.load(std::sync::atomic::Ordering::Relaxed) {
            return None;
        }
        self.call_frames
            .last()?
            .saved_env
            .get_sym(MetaNs::VarDefault.key(Symbol::intern(name)))
            .cloned()
    }

    pub(crate) fn var_default(&self, name: &str) -> Option<&Value> {
        if is_attr_twigil_name(name) {
            let registered = self.types.attr_var_defaults.get(name)?;
            return self.own_attr_default(name, registered);
        }
        if !VAR_DEFAULT_SEEN.load(std::sync::atomic::Ordering::Relaxed) {
            return None;
        }
        let sym = Symbol::intern(name);
        if self.bound_to_other_container(sym) {
            return None;
        }
        self.env.get_sym(MetaNs::VarDefault.key(sym))
    }

    /// Drop the `is default(...)` a redeclared `name` would otherwise inherit
    /// from an enclosing same-named variable. Called on every `my`
    /// declaration; the declaration's own trait, if any, re-sets it right
    /// after. Scoped like the set: the enclosing variable keeps its default.
    // Cost: O(1) expected.
    pub(crate) fn clear_var_default(&mut self, name: &str) {
        self.clear_var_default_for(name, None);
    }

    /// [`Self::clear_var_default`] for a caller that already holds the name's
    /// `Symbol` (a compiled slot's `locals_sym`): once any `is default(...)`
    /// exists, every `my` would otherwise re-intern its name here. `None`
    /// interns.
    // Cost: O(1) expected.
    pub(crate) fn clear_var_default_for(&mut self, name: &str, name_sym: Option<Symbol>) {
        if is_attr_twigil_name(name) {
            return;
        }
        // `is default(...)` is rare: the common program never registers one,
        // and the key build plus env probe would be pure waste on the hottest
        // declaration path.
        if !VAR_DEFAULT_SEEN.load(std::sync::atomic::Ordering::Relaxed) {
            return;
        }
        let sym = name_sym.unwrap_or_else(|| Symbol::intern(name));
        // Most names never had a default: one load, no key to build.
        if !crate::symbol::maybe_decl_cleared_meta(sym) {
            return;
        }
        let key = MetaNs::VarDefault.key(sym);
        // A default registered for some other name latched the program-wide
        // flag; this name's key, never an env key anywhere, needs no probe.
        if crate::symbol::maybe_env_key(key) && self.env.contains_key_sym(key) {
            // A loop or `if` body shares the enclosing tier: the outer
            // variable's default comes back at the body's exit (#22154).
            self.journal_body_shadowed_meta(key);
            self.env.remove_sym(key);
        }
    }
}

impl crate::runtime::type_state::TypeState {
    /// Register `value` as the `is default(...)` of attribute `attr_name` under
    /// every name a method body reads it by (`$!x`, `$.x`, and the `@`/`%`
    /// forms, so `.VAR.default` works on container attributes too).
    ///
    /// Method dispatch re-registers the receiver class's attribute defaults on
    /// every call, and the value is nearly always the one already registered,
    /// so an unchanged entry is left alone: re-inserting it built and dropped
    /// six key strings per defaulted attribute per call — Text::CSV's
    /// `CSV::Field` (five `is default` attributes) paid ~30 of them on each of
    /// the dozens of method calls a parsed CSV field makes (#9494).
    // Cost: O(c) expected, c = classes with a default for an attribute of that
    // name (six hash probes; an insert only on a changed value).
    pub(crate) fn set_attr_var_defaults(&mut self, class: Symbol, attr_name: &str, value: Value) {
        let names = crate::qualified::attr_twigil_names(Symbol::intern(attr_name));
        for name in names {
            let name = name.as_str();
            // Looked up first: a method of a mixed-in role registers its
            // defaults at every call, and `entry` takes an owned key.
            if !self.attr_var_defaults.contains_key(name) {
                self.attr_var_defaults.insert(name.to_string(), Vec::new());
            }
            let Some(registered) = self.attr_var_defaults.get_mut(name) else {
                continue;
            };
            match registered.iter_mut().find(|(owner, _)| *owner == class) {
                Some((_, old))
                    if crate::vm::vm_method_dispatch::cheaply_unchanged(old, &value) =>
                {
                    continue;
                }
                Some((_, old)) => *old = value.clone(),
                None => registered.push((class, value.clone())),
            }
            self.attr_var_defaults_epoch += 1;
        }
    }

    /// Whether any variable in this program may carry an `is default(...)`
    /// trait. When false, no store has a default to substitute for a `Nil` and
    /// no declaration has an inherited one to clear — the gate the plain-scalar
    /// store fast path asks before committing.
    // Cost: O(1).
    #[inline(always)]
    pub(crate) fn has_var_defaults(&self) -> bool {
        VAR_DEFAULT_SEEN.load(std::sync::atomic::Ordering::Relaxed)
            || !self.attr_var_defaults.is_empty()
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether method dispatch's attribute-default registration for
    /// `(owner_class, receiver_class)` is still in effect: nothing has
    /// changed `attr_var_defaults` or the class tables since it last ran. The
    /// registration re-derives the same values on every call otherwise —
    /// two table probes per attribute plus the six-name check per defaulted
    /// one, on each of the dozens of calls a Text::CSV field makes (#9494).
    // Cost: O(1) expected.
    pub(crate) fn attr_var_defaults_are_current(
        &self,
        owner_class: Symbol,
        receiver_class: Symbol,
    ) -> bool {
        let key = (owner_class, receiver_class);
        self.attr_var_defaults_current.get(&key)
            == Some(&(
                self.attr_var_defaults_epoch,
                self.registry().method_generation,
            ))
    }

    /// Record that `(owner_class, receiver_class)`'s attribute defaults were
    /// just registered (see [`Self::attr_var_defaults_are_current`]).
    // Cost: O(1) expected.
    pub(crate) fn note_attr_var_defaults_current(
        &mut self,
        owner_class: Symbol,
        receiver_class: Symbol,
    ) {
        let key = (owner_class, receiver_class);
        let stamp = (
            self.attr_var_defaults_epoch,
            self.registry().method_generation,
        );
        self.attr_var_defaults_current.insert(key, stamp);
    }
}
