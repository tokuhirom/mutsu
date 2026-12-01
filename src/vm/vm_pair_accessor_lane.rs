//! `.key` / `.value` on a plain Pair at a `CallMethodMut` site go straight to
//! the Pair's built-in row (#8673).
//!
//! JSON::Fast's encoder calls `jsonify(.value)` and `.key.Str` on every pair
//! it writes. The topic is a variable, so the call compiles to
//! `CallMethodMut`, and each one walked the mutable dispatch chain's thirty
//! odd receiver probes before the tail asked the native method table: about
//! 10k instructions for a field read.
//!
//! # Why the lane answers what the chain would
//!
//! It answers from the built-in `Pair` row itself (the row the chain's tail,
//! `try_native_method`, would resolve), and takes only a call no probe in
//! front of that tail would have answered differently:
//!
//! * `.key` or `.value`, no arguments, no modifier, unquoted;
//! * the receiver is a plain `Pair` value: not a mixin, a container, a
//!   `Failure`, a junction, an instance or a lazy list, which are what the
//!   probes look for;
//! * not a QuantHash weight carrier (a Pair from a mutable Bag's `.pairs`,
//!   whose `.value` reads the live weight, `quanthash_weight_pair_value`);
//! * nothing replaces the built-in row: no declaration of the program shadows
//!   it (`user_shadows_builtin`), no augment of `Pair`
//!   (`native_lever_a_user_override_sym`), no wrap chain, no user
//!   `^find_method`, no accessor-ref request, and the variable is not a
//!   binding several threads share.
//!
//! A row that declines (`None`) leaves everything as it was and the chain
//! runs.

use super::*;

// Cost: O(1).
pub(super) fn pair_value_ref(target: &Value) -> Option<Value> {
    match target.view() {
        ValueView::Pair(_, value) | ValueView::ValuePair(_, value) => Some(value.clone()),
        _ => None,
    }
}

impl Interpreter {
    /// Preserve a Pair's stored value reference for a `CallMethod` that feeds
    /// a writable argument. Ordinary `.value` reads use the built-in row.
    // Cost: O(1) until a user override exists; then method lookup follows its MRO.
    pub(super) fn try_pair_value_ref_call(
        &mut self,
        target: &Value,
        method: Symbol,
        want_ref: bool,
        arity: usize,
        modifier: Option<&str>,
        quoted: bool,
    ) -> Option<Value> {
        if !want_ref
            || method != crate::sym!("value")
            || arity != 0
            || modifier.is_some()
            || quoted
            || target.quanthash_weight_source().is_some()
            || self.native_lever_a_user_override_sym(target, method)
            || !matches!(
                self.user_shadows_builtin(target, method, &[], false),
                Ok(false)
            )
        {
            return None;
        }
        pair_value_ref(target)
    }

    /// Answer `$p.key` / `$p.value` on a plain Pair from its built-in row,
    /// popping the receiver. `None`: the call keeps the dispatch chain, and
    /// nothing was changed.
    // Cost: O(1).
    pub(super) fn try_pair_accessor_lane(
        &mut self,
        code: &CompiledCode,
        name: Symbol,
        arity: u32,
        target_name_idx: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if arity != 0
            || modifier_idx.is_some()
            || quoted
            || !crate::sym_in!(name, "key" | "value")
            || (self.accessor_ref_pending && name != crate::sym!("value"))
            || self.has_any_wrap_chains()
            || crate::runtime::find_method_intercept::any_user_find_method()
        {
            return None;
        }
        let target = self.stack.last()?;
        if !matches!(
            target.view(),
            ValueView::Pair(..) | ValueView::ValuePair(..)
        ) || target.quanthash_weight_source().is_some()
        {
            return None;
        }
        let target = target.clone();
        let target_name = Self::const_str(code, target_name_idx);
        if self.shared_array_lane_applies(target_name, &target)
            || self.native_lever_a_user_override_sym(&target, name)
            || !matches!(
                self.user_shadows_builtin(&target, name, &[], false),
                Ok(false)
            )
        {
            return None;
        }
        // The checks above leave only the built-in `Pair` row to answer, so
        // call it directly: the generic method-table walk that would find it
        // cost ~3,000 instructions a call.
        let want_ref = self.accessor_ref_pending;
        let value = if want_ref {
            pair_value_ref(&target).map(Ok)
        } else if name == crate::sym!("key") {
            crate::builtins::method_table::pair_key_row(&target, &[])
        } else {
            crate::builtins::method_table::pair_value_row(&target, &[])
        }?;
        self.stack.pop();
        self.accessor_ref_pending = false;
        self.pending_call_arg_source_slots.clear();
        self.set_pending_call_arg_sources(None);
        self.dispatch.method_dispatch_pure = true;
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "pair-accessor-lane");
        Some(value)
    }
}
