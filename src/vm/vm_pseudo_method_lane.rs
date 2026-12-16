//! ADR-15829: the unquoted `.VAR` lane of `CallMethod` / `CallMethodMut`.
//!
//! The other MOP macros (`.WHAT`, `.HOW`, ...) compile to the `MopMacro` op
//! (ADR-22082, which supersedes ADR-15829) and never reach a method call
//! unquoted. `.VAR` still does until its own op lands: this lane answers it for
//! a `Proxy` receiver, the one receiver whose generic path would `FETCH`.
//! Every other call (quoted, a modifier, arguments, an accessor-ref marker, a
//! wrapped method, any other receiver) falls through to the generic path
//! unchanged.

use super::*;

impl Interpreter {
    /// Answer an unquoted, argument-less `.VAR` on a `Proxy`, popping the
    /// receiver off the stack. `None` leaves the stack untouched and the call
    /// to the generic path.
    // Cost: O(1): one name compare and one receiver tag test.
    #[inline]
    pub(super) fn try_pseudo_method_lane(
        &mut self,
        method: &str,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Option<Result<Value, RuntimeError>> {
        if arity != 0
            || modifier_idx.is_some()
            || quoted
            || arg_sources_idx.is_some()
            || method != "VAR"
            || self.accessor_ref().get()
        {
            return None;
        }
        // `.VAR` on a `Proxy` (or a subclass of it): the Proxy itself,
        // decontainerized, so the next method call does not FETCH. Rakudo
        // compiles `.VAR` itself, so a `method VAR` a Proxy subclass declares is
        // never called there either.
        if !matches!(self.stack.last()?.view(), ValueView::Proxy { .. })
            || self.registry().method_name_ever_wrapped(method)
        {
            return None;
        }
        let target = self.stack.pop()?;
        // The bookkeeping the full path's argument decode performs for a call
        // without argument sources.
        self.dispatch.call_arg_source_slots.clear();
        self.set_pending_call_arg_sources(None);
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "pseudo-lane");
        Some(Ok(Value::proxy_var_object(target, String::new())))
    }
}
