//! User-defined `WHICH` identity, deposited on the instance for the pure layer.
//!
//! Raku object identity is `.WHICH`-based: `===` is `$a.WHICH eq $b.WHICH`, and
//! Set/Bag/Mix elements plus object-hash keys are stored under the element's
//! `.WHICH`. A class may override `WHICH` to give its instances *value*
//! semantics:
//!
//! ```raku
//! class A { has $.a; method WHICH { ValueObjAt.new("A|$!a.WHICH()") } }
//! Set(A.new(a => 5)) eqv Set(A.new(a => 5));   # True
//! ```
//!
//! The consumers of that identity — [`crate::runtime::utils::value_which_key`]
//! and [`crate::runtime::utils::values_identical`] — live in the pure value
//! layer and are plain functions with no interpreter, so they cannot run the
//! user's method. Rather than thread `&mut Interpreter` through the whole
//! Set/Bag/Mix keying layer (`builtins/quanthash_coerce.rs`, `runtime/ops_set.rs`
//! and friends are deliberately interpreter-free), the interpreter computes the
//! answer at the points where it *is* in hand and deposits it on the instance
//! (`InstanceAttrs::which_memo`), where the pure layer reads it.
//!
//! Depositing happens before any store borrow is taken, so running the user's
//! method here can never re-enter a half-built Set or hash.

use crate::runtime::Interpreter;
use crate::value::{Value, ValueView};

thread_local! {
    /// Set while a user `WHICH` body is running. The `.WHICH` method-dispatch
    /// entry point warms its receiver's identity, and warming *is* a `.WHICH`
    /// call — so without this flag the two would recurse forever. Skipping the
    /// warm inside a `WHICH` body loses nothing: a nested `$!other.WHICH()`
    /// goes through ordinary method dispatch, which already returns the user's
    /// answer; only the pure identity layer needs the deposited memo.
    static COMPUTING_WHICH: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Runs `f` with the "inside a user `WHICH`" flag set, restoring it after.
fn with_computing_which<R>(f: impl FnOnce() -> R) -> R {
    let previous = COMPUTING_WHICH.with(|c| c.replace(true));
    let result = f();
    COMPUTING_WHICH.with(|c| c.set(previous));
    result
}

impl Interpreter {
    /// Compute and deposit the user-defined `WHICH` identity of `value` (and,
    /// for list-shaped values, of every element), so that the pure identity
    /// layer sees the user's answer.
    ///
    /// A no-op — and, for the overwhelmingly common case of a class that does
    /// not override `WHICH`, only a type-tag check plus an MRO probe — for
    /// everything else.
    ///
    /// This is the warm for a consumer that keys every *element* (building a
    /// Set/Bag/Mix, an object-hash subscript); `===` uses the shallower
    /// [`Self::warm_which_identity_for_identity`].
    // Cost: O(t), t = elements of a list-shaped `value` counted recursively to
    // depth 16 (the caller is about to key each of them anyway), O(1) amortized
    // for an instance (memoized `has_user_method`).
    pub(crate) fn warm_which_identity(&mut self, value: &Value) {
        self.warm_which_identity_depth(value, 0);
    }

    /// The warm `===` needs: only the parts of `value` that
    /// [`crate::runtime::utils::values_identical`] actually consults. A
    /// list-shaped operand (Array/List/Seq/Slip/Hash) is compared by
    /// container identity there, so its elements' `WHICH` can never change
    /// the answer and are not visited — `@a === @b` stays O(1) whatever the
    /// arrays hold. Still descended: a container's value, a mixin's base, a
    /// Pair's key and value, and a Capture's elements (a Capture's `WHICH` is
    /// built from its elements, so the comparison walks them itself).
    // Cost: O(1) for a list-shaped operand, scalar or instance (the
    // `has_user_method` probe is memoized per class); O(k) for a Capture,
    // k = its elements, which the comparison itself walks too; O(e) for a
    // Junction, e = eigenstates, which the threaded comparison visits anyway.
    pub(crate) fn warm_which_identity_for_identity(&mut self, value: &Value) {
        self.warm_which_identity_shallow(value, 0);
    }

    fn warm_which_identity_shallow(&mut self, value: &Value, depth: u32) {
        if depth > 16 || COMPUTING_WHICH.with(|c| c.get()) {
            return;
        }
        match value.view() {
            ValueView::Instance { .. } => self.warm_which_identity_depth(value, depth),
            ValueView::ContainerRef(_) => {
                let inner = value.deref_container();
                self.warm_which_identity_shallow(&inner, depth + 1);
            }
            ValueView::Mixin(inner, _) => self.warm_which_identity_shallow(inner, depth + 1),
            // `===` threads over a Junction's eigenstates, each compared by its
            // own `WHICH`.
            ValueView::Junction { values, .. } => {
                for item in values.iter() {
                    self.warm_which_identity_shallow(item, depth + 1);
                }
            }
            ValueView::Pair(_, v) => self.warm_which_identity_shallow(v, depth + 1),
            ValueView::ValuePair(k, v) => {
                self.warm_which_identity_shallow(k, depth + 1);
                self.warm_which_identity_shallow(v, depth + 1);
            }
            ValueView::Capture { positional, named } => {
                for item in positional.iter() {
                    self.warm_which_identity_shallow(item, depth + 1);
                }
                for item in named.values() {
                    self.warm_which_identity_shallow(item, depth + 1);
                }
            }
            _ => {}
        }
    }

    /// The identity key of `value`, resolving a user-defined `WHICH` first.
    ///
    /// Use this instead of [`crate::runtime::utils::value_which_key`] wherever
    /// the interpreter is in hand and the key is about to select a store slot
    /// (object-hash subscripts, QuantHash membership): the bare function cannot
    /// run the user's method and would key such an object by its per-object id.
    pub(crate) fn which_key(&mut self, value: &Value) -> String {
        self.warm_which_identity(value);
        crate::runtime::utils::value_which_key(value)
    }

    /// `a === b` for two instances when either class overrides `WHICH`
    /// (value identity, which `Mu.ACCEPTS` and a sequence's `... $end` test
    /// go through); `None` when neither does, so the caller keeps its own
    /// address comparison.
    // Cost: O(1) amortized probes (memoized `has_user_method`), plus the two
    // user `WHICH` calls when one is defined.
    pub(crate) fn user_which_identical(&mut self, a: &Value, b: &Value) -> Option<bool> {
        let (ValueView::Instance { class_name: ac, .. }, ValueView::Instance { class_name: bc, .. }) =
            (a.view(), b.view())
        else {
            return None;
        };
        if !self.has_user_method(&ac.resolve(), "WHICH")
            && !self.has_user_method(&bc.resolve(), "WHICH")
            && !self.is_dateish_subclass_instance(a)
        {
            return None;
        }
        Some(self.which_key(a) == self.which_key(b))
    }

    /// Whether `value` is an instance of a user subclass of `Date` or
    /// `DateTime`. It is identified by the date as they are, but only the class
    /// registry knows that its class descends from them.
    // Cost: O(1) (an attribute lookup) for any other instance; O(d), d = MRO
    // depth, for one with a `year` attribute.
    fn is_dateish_subclass_instance(&self, value: &Value) -> bool {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = value.view()
        else {
            return false;
        };
        attributes.as_map().contains_key("year") && self.class_inherits_dateish(class_name.as_str())
    }

    /// As [`Self::warm_which_identity`], for each of `values`.
    pub(crate) fn warm_which_identity_all(&mut self, values: &[Value]) {
        for v in values {
            self.warm_which_identity_depth(v, 0);
        }
    }

    fn warm_which_identity_depth(&mut self, value: &Value, depth: u32) {
        // Guard against a pathologically deep (or cyclic) nesting: the element
        // list of a Set is flattened at most a few levels in practice.
        if depth > 16 || COMPUTING_WHICH.with(|c| c.get()) {
            return;
        }
        match value.view() {
            ValueView::Instance { class_name, .. } => {
                // A `has $.WHICH` accessor overrides the identity as well as an
                // explicit `method WHICH` does. Both probes are memoized per
                // class for the registry generation.
                let which = crate::symbol::wk::which_method();
                if !self.has_user_method_memo(class_name, which)
                    && !self.has_public_accessor_memo(class_name, which)
                    && !self.is_dateish_subclass_instance(value)
                {
                    return;
                }
                let target = value.clone();
                let computed = with_computing_which(|| {
                    self.call_method_with_values(target, "WHICH", Vec::new())
                });
                let Ok(which) = computed else {
                    // A `WHICH` that dies leaves the object on the fallback
                    // (per-object id) identity rather than aborting the
                    // operation that asked for the key.
                    return;
                };
                // Rakudo compares `.WHICH` with `eq`, so any stringifiable
                // return value works — `ObjAt`, `ValueObjAt` and a plain `Str`
                // all give value semantics (measured against raku 2026.07).
                value.set_user_which_memo(which.to_string_value().into());
            }
            // A Set/Bag/Mix is built from list-shaped arguments, so warm the
            // elements the keying layer is about to ask about.
            ValueView::Array(items, _) => {
                for item in items.iter() {
                    self.warm_which_identity_depth(item, depth + 1);
                }
            }
            ValueView::Slip(items) => {
                for item in items.iter() {
                    self.warm_which_identity_depth(item, depth + 1);
                }
            }
            ValueView::Seq(items) => {
                for item in items.iter() {
                    self.warm_which_identity_depth(item, depth + 1);
                }
            }
            ValueView::Pair(_, v) => self.warm_which_identity_depth(v, depth + 1),
            ValueView::ValuePair(k, v) => {
                self.warm_which_identity_depth(k, depth + 1);
                self.warm_which_identity_depth(v, depth + 1);
            }
            ValueView::ContainerRef(_) => {
                let inner = value.deref_container();
                self.warm_which_identity_depth(&inner, depth + 1);
            }
            _ => {}
        }
    }
}
