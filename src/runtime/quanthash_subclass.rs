//! Backing storage for user classes that inherit a QuantHash base
//! (`Set`/`SetHash`/`Bag`/`BagHash`/`Mix`/`MixHash`).
//!
//! `class AccountableBagHash is BagHash { }` is the same shape as
//! `class C is Hash { }` and `class C is Array { }`, which already keep their
//! real data in a reserved backing attribute (`__mutsu_hash_storage` /
//! `__mutsu_array_storage`) and delegate the protocol methods to it. QuantHash
//! subclasses use `__baggy_data__` for the same purpose — the attribute the
//! `Bag`-like delegation in `builtins/methods_0arg` and `methods_narg` already
//! reads.
//!
//! The base picked out of the MRO decides both the element semantics
//! (`Setty` counts nothing, `Baggy` counts `Int` weights, `Mixy` counts real
//! ones) and the mutability: a `BagHash` subclass must be backed by a MUTABLE
//! bag so `%b<a> = 5` works, while a `Bag` subclass keeps the immutable one so
//! the same assignment still raises, exactly as
//! [`crate::runtime::type_state::TypeState::positional_base_storage`] picks `List` over `Array`.

use super::Interpreter;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};

/// The QuantHash bases whose subclasses get `__baggy_data__` backing storage,
/// most-derived first so an MRO scan picks the mutable flavour when both are
/// present (`BagHash`'s own MRO does not contain `Bag`, but a user class can
/// name either).
const QUANTHASH_BASES: &[&str] = &["SetHash", "BagHash", "MixHash", "Set", "Bag", "Mix"];

impl Interpreter {
    /// The QuantHash base `class_key` inherits, if any — the name the backing
    /// store is built as.
    ///
    /// The DECLARED parent chain is walked, not the MRO, and a parent that is
    /// itself a user-declared class never counts as the base however it is
    /// spelled: a lexical `class Set is Hash { }` shadows the builtin, and so
    /// does anything inheriting it (`class Child is Set { }`), so neither is a
    /// QuantHash at all. An MRO scan cannot tell the two apart — the shadowing
    /// class's own name IS in its MRO.
    pub(crate) fn quanthash_base_kind(&mut self, class_key: &str) -> Option<&'static str> {
        self.quanthash_base_kind_seen(class_key, &mut Vec::new())
    }

    fn quanthash_base_kind_seen(
        &mut self,
        class_key: &str,
        seen: &mut Vec<String>,
    ) -> Option<&'static str> {
        let (key, parents) = self.types.resolved_class_parents_for_quanthash(class_key)?;
        if seen.contains(&key) {
            return None;
        }
        seen.push(key);
        for parent in &parents {
            // A user-declared parent is the shadowing case: recurse into ITS
            // own parents rather than reading its name as a builtin.
            if self.types.resolved_class_parents_for_quanthash(parent).is_some() {
                if let Some(found) = self.quanthash_base_kind_seen(parent, seen) {
                    return Some(found);
                }
                continue;
            }
            if let Some(found) = QUANTHASH_BASES.iter().copied().find(|b| *b == parent) {
                return Some(found);
            }
        }
        None
    }

    /// The backing store a fresh QuantHash-subclass instance gets, folded out
    /// of `items` (the constructor's positional arguments; empty for `C.new`).
    ///
    /// Built through the base type's OWN `.new`, not through the `.Set`/`.Bag`
    /// coercion: the two disagree on flattening. `Set.new([1,2], 3)` is two
    /// elements — each argument is taken whole — while `([1,2], 3).Set` is
    /// three (`roast/S02-types/set.t`'s "Can subclass Set").
    pub(crate) fn quanthash_base_storage(
        &mut self,
        base: &str,
        items: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        self.try_native_quanthash_construct(Symbol::intern(base), base, &None, items)
    }

    /// Seed `attrs` with `__baggy_data__` when `class_key` inherits a QuantHash
    /// base and the constructor did not already supply one. Shared by the two
    /// constructor paths (`dispatch_new` and `bless`), the same way the
    /// `Hash`/`Array` blocks beside each call site are.
    pub(crate) fn seed_quanthash_storage(
        &mut self,
        class_sym: Symbol,
        attrs: &mut crate::runtime::AttrMap,
        positional_args: &[Value],
    ) -> Result<(), RuntimeError> {
        let class_key = class_sym.as_str();
        if attrs.contains_key(crate::symbol::wk::baggy_data()) {
            return Ok(());
        }
        // Pure class shape, memoized on a registered class's plan: the parent
        // walk costs more than the rest of a plain `.new` (#12917).
        let base = if self.types.registry().classes.contains_key(class_key) {
            let plan = self.native_ctor_plan(class_sym);
            match plan.quanthash_base.get() {
                Some(base) => *base,
                None => {
                    // `class C does Baggy` has no such base, and stores what
                    // the role's own class would.
                    let base = match self.quanthash_base_kind(class_key) {
                        None if self.types.class_is_setty(class_key) => Some("Set"),
                        None if self.types.class_does_baggy_or_setty(class_key) => Some("Bag"),
                        base => base,
                    };
                    let _ = plan.quanthash_base.set(base);
                    base
                }
            }
        } else {
            self.quanthash_base_kind(class_key)
        };
        let Some(base) = base else {
            return Ok(());
        };
        let storage = self.quanthash_base_storage(base, positional_args.to_vec())?;
        attrs.insert("__baggy_data__".to_string(), storage);
        Ok(())
    }
}

impl Interpreter {
    /// `C.new-from-pairs(...)` on a user `is Mix`/`is Bag`/`is Set` (or
    /// mutable) subclass: the base type's `new-from-pairs` builds the backing
    /// store, and the instance is created around it without running a
    /// constructor, as rakudo's `nqp::create(self).SET-SELF(...)` does
    /// (Clifford's `self.new-from-pairs: 0 => $r` on `is Mix`, #21554).
    /// `None` when `type_name` inherits no QuantHash base.
    // Cost: O(p), p = the pairs given (the base type's fold).
    pub(crate) fn quanthash_subclass_new_from_pairs(
        &mut self,
        type_name: &str,
        items: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        let base = self.quanthash_base_kind(type_name)?;
        let storage = match self.dispatch_new_from_pairs(&Value::package(Symbol::intern(base)), items) {
            Ok(storage) => storage,
            Err(e) => return Some(Err(e)),
        };
        let mut attrs = crate::runtime::AttrMap::default();
        attrs.insert("__baggy_data__".to_string(), storage);
        Some(Ok(Value::make_instance(Symbol::intern(type_name), attrs)))
    }
}

impl Interpreter {
    /// The QuantHash twin of `native_hash_storage_base`: when a user
    /// `is BagHash`/`is Set`/... subclass (or a role composed into one)
    /// overrides an Associative-protocol method and calls `nextsame`/`nextwith`
    /// (or `callsame`/`callwith`), the NATIVE QuantHash behavior on the
    /// instance's backing `__baggy_data__` is the final base candidate.
    ///
    /// This is what makes `AccountableBagHash`'s `multi method ASSIGN-KEY(...)
    /// { ... nextsame() ... }` land on the real bag: the role's candidate is
    /// the only user one in the MRO, so without a native base the deferral
    /// simply answered `Nil` and the weight was never written.
    pub(crate) fn native_baggy_storage_base(
        &mut self,
        invocant: &Value,
        method_name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance { attributes, .. } = invocant.view() else {
            return None;
        };
        if !super::instance_backing::InstanceBacking::Baggy.is_in(&attributes) {
            return None;
        }
        // Every mutator (`ASSIGN-KEY`/`DELETE-KEY`, `set`/`unset`, `add`/`remove`,
        // `grab`, ...) is a `Handler::Mut` row of the quant-hash owners, reached
        // with the backing storage as a detached place; they write its shared
        // node in place, so the invocant the user method still holds sees the
        // new weight (ADR-11276 §9.37). A name with no such row answers `None`
        // from `invoke_mut` and falls through to the pure entry below.
        if method_name != "STORE" {
            let outcome = attributes.with_attr_mut("__baggy_data__", |storage| {
                let mut place = crate::builtins::method_table::ReceiverPlace::detached(storage);
                crate::builtins::method_table::invoke_mut(
                    self,
                    &mut place,
                    Symbol::intern(method_name),
                    args,
                )
            })?;
            if let Some(result) = outcome {
                return Some(result);
            }
        }
        // `STORE` re-initializes the backing storage through its row; the
        // call answers the invocant, as the tied-variable declaration expects.
        if method_name == "STORE" {
            let outcome = attributes.with_attr_mut("__baggy_data__", |storage| {
                let mut place = crate::builtins::method_table::ReceiverPlace::detached(storage);
                crate::builtins::method_table::invoke_mut(
                    self,
                    &mut place,
                    crate::sym!("STORE"),
                    args,
                )
            })?;
            return outcome.map(|r| r.map(|_| invocant.clone()));
        }
        let method_sym = Symbol::intern(method_name);
        attributes.with_attr_mut("__baggy_data__", |storage| {
            self.try_native_method(storage, method_sym, args)
        })?
    }
}
