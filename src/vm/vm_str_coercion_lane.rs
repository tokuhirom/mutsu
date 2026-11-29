//! `.Str` on a plain `Str` or `Int` goes straight to the built-in row
//! (#8673).
//!
//! JSON::Fast's encoder calls `.key.Str` on every pair it writes and `.Str`
//! on every integer. Each call walked the method dispatch chain's receiver
//! probes before its tail asked the native method table: ~7k instructions
//! per `.Str` at a `CallMethod` site for what is, on a `Str`, the receiver
//! itself.
//!
//! # Why the lane answers what the chain would
//!
//! It runs the chain's own tail (`try_native_method`) and takes only a call
//! no probe in front of that tail would have answered differently, the same
//! gate `vm_pair_accessor_lane` uses:
//!
//! * `.Str`, no arguments, no modifier, unquoted;
//! * the receiver is a plain `Str` or `Int` value: not a mixin or allomorph,
//!   a container, a `Failure`, a junction or an instance, which are what the
//!   probes look for;
//! * nothing replaces the built-in row: no declaration of the program shadows
//!   it (`user_shadows_builtin`), no augment (`native_lever_a_user_override_sym`),
//!   no wrap chain, no user `^find_method`, and (at
//!   a `CallMethodMut` site) the variable is not a binding several threads
//!   share.
//!
//! A pending accessor-ref request (an argument bound to a sigilless
//! parameter, as `str-escape(.key.Str)` is) only matters to an instance's
//! accessor or a wrapped one, which the receiver test and the wrap test rule
//! out; the lane consumes it as the chain does.
//!
//! A row that declines (`None`) leaves everything as it was and the chain
//! runs.

use super::*;

impl Interpreter {
    /// Answer `.Str` on a plain `Str` / `Int` receiver on the stack top from
    /// its built-in row, popping the receiver. `target_name` is the
    /// `CallMethodMut` site's variable, `None` at a `CallMethod` site.
    /// `None`: the call keeps the dispatch chain, and nothing was changed.
    // Cost: O(1) for a Str receiver; O(d) for an Int, d = its decimal digits.
    pub(super) fn try_str_coercion_lane(
        &mut self,
        name: Symbol,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        target_name: Option<&str>,
    ) -> Option<Result<Value, RuntimeError>> {
        if arity != 0
            || modifier_idx.is_some()
            || quoted
            || name != crate::sym!("Str")
            || self.has_any_wrap_chains()
            || crate::runtime::find_method_intercept::any_user_find_method()
        {
            return None;
        }
        let target = self.stack.last()?;
        if !matches!(
            target.view(),
            ValueView::Str(_) | ValueView::Int(_) | ValueView::BigInt(_)
        ) {
            return None;
        }
        let target = target.clone();
        if target_name.is_some_and(|n| self.shared_array_lane_applies(n, &target))
            || self.native_lever_a_user_override_sym(&target, name)
            || !matches!(
                self.user_shadows_builtin(&target, name, &[], false),
                Ok(false)
            )
        {
            return None;
        }
        let value = self.try_native_method(&target, name, &[])?;
        self.stack.pop();
        // A pending accessor-ref request (`f(.key.Str)` into a sigilless
        // parameter) asks an accessor for its container; a Str or Int has
        // none, so the chain only consumes it here, and so does the lane.
        self.accessor_ref_pending = false;
        self.pending_call_arg_source_slots.clear();
        self.set_pending_call_arg_sources(None);
        self.dispatch.method_dispatch_pure = true;
        crate::vm::vm_stats::record_dispatch_entry_outcome(
            if target_name.is_some() {
                "callmethodmut"
            } else {
                "callmethod"
            },
            "str-coercion-lane",
        );
        Some(value)
    }
}
