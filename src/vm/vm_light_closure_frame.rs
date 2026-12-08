//! The light frame of a routine whose body creates closures (#17497,
//! ADR-20479 D1).
//!
//! A closure captures up to its frame root, and its `return` targets the
//! routine that created it. A light call of such a body therefore opens an env
//! root of its own instead of reusing the caller's empty frame, and names the
//! routine on it, as the full call path does. The positional-light and the
//! light-named paths share this, so the two cannot drift.

use super::*;

impl Interpreter {
    /// Whether `cf`'s body creates closures, so its light frame needs a root
    /// of its own ([`Self::name_light_closure_frame`]).
    // Cost: O(1).
    #[inline]
    pub(super) fn light_body_creates_closures(cf: &CompiledFunction) -> bool {
        !cf.code.closure_compiled_codes.is_empty()
    }

    /// Name the routine on the light frame just opened for `cf`, so a closure
    /// the body creates `return`s from it (#17497). A no-op for a body without
    /// closures and for an anonymous routine.
    // Cost: O(1) (one callable-id lookup).
    pub(super) fn name_light_closure_frame(
        &mut self,
        cf: &CompiledFunction,
        func_name_sym: Symbol,
    ) {
        if !Self::light_body_creates_closures(cf) || func_name_sym.with_str(str::is_empty) {
            return;
        }
        let callable_key =
            crate::runtime::Interpreter::callable_id_key_for_syms(cf.package_sym(), func_name_sym);
        let callable_id = self.registration_callable_id(callable_key).unwrap_or(0);
        if callable_id != 0 {
            self.env_mut().set_callable_id(callable_id);
        }
    }
}
