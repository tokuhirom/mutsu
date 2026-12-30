//! The light frame of a routine whose body creates closures or calls a code
//! value (#17497, ADR-20479 D1).
//!
//! A closure captures up to its frame root, and its `return` targets the
//! routine that created it. A light call of such a body therefore opens an env
//! root of its own instead of reusing the caller's empty frame, and names the
//! routine on it, as the full call path does.
//!
//! A body that calls a code value (`CallOnValue` / `CallOnCodeVar`) gets the
//! same frame: a control exception the called code raises (a `return` from a
//! closure some outer routine created, a `die` its `CATCH` answers with
//! `return`) unwinds through this frame, and finds its target or passes it by
//! the routine named here, exactly as through a full-path frame.
//!
//! So does a body with a `once` block (ADR-23784): the id named on the frame
//! keys the block's result.
//!
//! The positional-light and the light-named paths share this, so the two
//! cannot drift.

use super::*;

impl Interpreter {
    /// Name the routine on the light frame just opened for `cf`, so a closure
    /// the body creates `return`s from it, and a control exception raised by
    /// code it calls unwinds through it as through a full-path frame (#17497).
    /// A no-op for a body that needs no frame of its own and for an anonymous
    /// routine. Answers whether it named the frame: the caller then records
    /// the activation once the routine's frame is pushed
    /// (`bind_top_invocation`).
    // Cost: O(1) (one callable-id lookup; the short name is memoized per symbol).
    pub(super) fn name_light_closure_frame(
        &mut self,
        cf: &CompiledFunction,
        func_name_sym: Symbol,
    ) -> bool {
        if !light_body_needs_own_frame(cf) || func_name_sym.with_str(str::is_empty) {
            return false;
        }
        // A qualified call (`R::a(...)`) arrives under its spelled name; the
        // routine is registered under its own short name in its package.
        let short_name_sym = crate::qualified::last_segment(func_name_sym);
        let callable_key = crate::runtime::runtime_var_meta::callable_id_key_for_syms(
            cf.package_sym(),
            short_name_sym,
        );
        let callable_id = self.registration_callable_id(callable_key).unwrap_or(0);
        if callable_id != 0 {
            self.env_mut().set_callable_id(callable_id);
        }
        callable_id != 0
    }
}

/// Whether `cf`'s light frame needs a root of its own, named after the
/// routine ([`crate::runtime::Interpreter::name_light_closure_frame`]): its body creates closures
/// or calls a code value, or it has a `once`, whose store is keyed by the
/// callable id named there (`once_scope_key`). On the light paths `has_inner_subs` means exactly
/// that, since their eligibility admits it only with
/// `inner_subs_are_closures` (no inner routine declaration).
// Cost: O(1).
#[inline]
pub(super) fn light_body_needs_own_frame(cf: &CompiledFunction) -> bool {
    cf.has_inner_subs || cf.code.has_once
}
