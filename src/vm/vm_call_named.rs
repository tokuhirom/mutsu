use super::*;

impl Interpreter {
    pub(crate) fn call_compiled_function_named(
        &mut self,
        cf: &Arc<CompiledFunction>,
        args: Vec<Value>,
        compiled_fns: &CompiledFns,
        fn_package: Symbol,
        fn_name: Symbol,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        self.call_compiled_function_named_in(
            cf,
            args,
            compiled_fns,
            (fn_package, fn_name),
            None,
            site,
        )
    }

    /// [`Self::call_compiled_function_named`] for a routine whose code object
    /// captured its declaring activation (`activation`, an env marked by
    /// [`crate::env::Env::mark_activation_capture`]): the frame links to that
    /// capture first, as `call_compiled_closure_with_topic` links a code
    /// object's frame, so the routine's free variables resolve in the
    /// activation that declared it (ADR-12529 phase 2, #13049).
    pub(crate) fn call_compiled_function_named_in(
        &mut self,
        cf: &Arc<CompiledFunction>,
        args: Vec<Value>,
        compiled_fns: &CompiledFns,
        (fn_package, fn_name): (Symbol, Symbol),
        activation: Option<&crate::env::Env>,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        let cache_key: Vec<Value> = if cf.is_cached {
            args.iter()
                .map(|arg| match arg.view() {
                    ValueView::VarRef { value, .. } => (*value).clone(),
                    _ => arg.clone(),
                })
                .collect()
        } else {
            Vec::new()
        };
        if cf.is_cached
            && let Some((_, value)) = cf
                .memo_cache
                .lock()
                .unwrap()
                .iter()
                .find(|(key, _)| *key == cache_key)
        {
            return Ok(value.clone());
        }
        // `rw_return_context` makes every scalar read keep its container, for
        // a bare block evaluating the tail of an `is rw` routine. A routine's
        // own body is not that tail: its compiled return captures the
        // container itself (`CaptureVarCell`), and a read elsewhere in it
        // (`x.elems`) is an ordinary value read (#21250).
        let saved_rw_context = std::mem::replace(&mut self.rw_return_context, false);
        let saved_unit = self.enter_compilation_unit(cf);
        // Lexical pragmas (`use fatal`, `use strict`, `use MONKEY-TYPING`,
        // `use newline`) are scoped to the compilation unit where they appear.
        // Save the caller's pragma state and restore it on every exit path so
        // `use fatal` inside the callee does not bleed into the caller.
        let saved_pragmas = self.save_pragma_state();
        // #9521: initialise from the callee's OWN declaration-site pragma
        // state -- see `call_compiled_function_fast`'s identical comment.
        self.module.lexical_fatal_mode = cf.captured_fatal_mode;
        // A routine declared directly in this body is lexical to the call.
        // Snapshot the routine registry around the (multi-exit) body so the
        // lexical routine is removed on return — UNLESS it escapes by being
        // returned (then its registry entry must survive so it stays callable
        // by name). The snapshot is cheap relative to the rare case it guards.
        // ADR-20766: a unit-level routine sees the unit's routines, not a
        // mainline block's (`runtime/block_routine_shadow.rs`).
        let saved_view = self.enter_routine_view(&cf.code);
        let result = if !cf.declares_inner_routines {
            self.call_compiled_function_named_inner(
                cf,
                args,
                compiled_fns,
                (fn_package, fn_name),
                activation,
                site,
            )
        } else {
            let snapshot = self.snapshot_routine_registry();
            let closures_created_before = self.closures_created;
            let r = self.call_compiled_function_named_inner(
                cf,
                args,
                compiled_fns,
                (fn_package, fn_name),
                activation,
                site,
            );
            // A closure literal created during the call may have escaped via a
            // side channel (e.g. handed to `.tap`) rather than the return
            // value — see `closures_created`.
            let closure_escaped = cf.code.closures_name_inner_routines
                && self.closures_created != closures_created_before;
            let skip_restore = closure_escaped
                || matches!(&r, Ok(v) if crate::vm::vm_closure_build::return_value_escapes_routine(v));
            if !skip_restore {
                self.restore_routine_registry(snapshot);
            }
            r
        };
        self.leave_routine_view(saved_view);
        self.restore_pragma_state(saved_pragmas);
        self.current_unit = saved_unit;
        self.rw_return_context = saved_rw_context;
        if cf.is_cached
            && let Ok(value) = &result
        {
            cf.memo_cache
                .lock()
                .unwrap()
                .push((cache_key, value.clone()));
        }
        result
    }
}
