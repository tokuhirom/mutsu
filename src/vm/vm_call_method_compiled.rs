use super::*;

impl Interpreter {
    /// Check if a method candidate has a wrap chain from `^lookup().candidates[N].wrap()`.
    /// If so, dispatch through the wrapper and return Some(result).
    ///
    /// ADR-0019 E9b-2: builds a SINGLE `MethodDispatchFrame` (below-outermost
    /// wrappers, the winner as an ordinary resolved `Candidate`, then the MRO
    /// tail) instead of a separate `WrapDispatchFrame` + by-name "original"
    /// re-entry — the P1 fix
    /// (`todo/tickets/wrap-chain-skipped-inside-foreign-wrap-dispatch.md`):
    /// no `is_inside_wrap_dispatch()` guard is needed anymore, since the
    /// "original" is never re-entered by name. Mirrors
    /// `class_dispatch.rs`'s `run_instance_method_celled` wrap branch.
    pub(crate) fn check_method_wrap_chain(
        &mut self,
        cn: &str,
        owner_sym: crate::symbol::Symbol,
        method: &str,
        method_def: crate::runtime::MethodDefRef<'_>,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // Nothing is wrapped anywhere: no invocant clone for the entry, which
        // would take and drop one per method call.
        if !self.types.has_any_wrap_chains() {
            return None;
        }
        let outermost = match self.enter_method_wrap_chain(
            cn,
            method,
            owner_sym,
            method_def,
            args,
            target.clone(),
        ) {
            Ok(outermost) => outermost?,
            Err(e) => return Some(Err(e)),
        };
        let mut call_args = vec![target.clone()];
        call_args.extend(args.to_vec());
        self.dispatch.shift_arg_sources_for_wrap_invocant();
        let result = self.call_method_wrapper(outermost, call_args);
        self.dispatch.pop_method_dispatch();
        self.dispatch.pop_method_samewith_context();
        Some(result)
    }
}
