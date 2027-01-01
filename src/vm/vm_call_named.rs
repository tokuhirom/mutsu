use super::*;

/// What a routine called as a code object brings to its frame.
#[derive(Clone, Copy)]
pub(super) struct HeldRoutine<'a> {
    /// The declaring activation, if the object captured it.
    pub(super) capture: Option<&'a crate::env::Env>,
    /// The id of the registration the object was made in, which names the
    /// scope of the routine's `state` variables; only for one that has any.
    pub(super) callable_id: Option<i64>,
}

impl<'a> HeldRoutine<'a> {
    // Cost: O(1); one env probe for a routine with `state` variables.
    pub(super) fn of(data: &'a crate::value::SubData, cf: &CompiledFunction) -> Self {
        let id = || {
            let key =
                crate::runtime::runtime_var_meta::callable_id_key_for_syms(data.package, data.name);
            data.env.get_sym(key).and_then(Value::as_int)
        };
        HeldRoutine {
            capture: data.env.is_activation_capture().then_some(&data.env),
            callable_id: (!cf.code.state_locals.is_empty() || cf.code.has_once)
                .then(id)
                .flatten(),
        }
    }
}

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
    /// captured its declaring activation (`HeldRoutine::capture`, marked by
    /// [`crate::env::Env::mark_activation_capture`]): the frame links to that
    /// capture first, as `call_compiled_closure_with_topic` links a code
    /// object's frame, so the routine's free variables resolve in the
    /// activation that declared it (ADR-12529 phase 2, #13049).
    pub(super) fn call_compiled_function_named_in(
        &mut self,
        cf: &Arc<CompiledFunction>,
        args: Vec<Value>,
        compiled_fns: &CompiledFns,
        (fn_package, fn_name): (Symbol, Symbol),
        activation: Option<HeldRoutine<'_>>,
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
        // The body's declarations name their routines in its own table: a
        // `multi` two levels down may have the key of another routine's
        // candidate in the caller's (#25475).
        let compiled_fns = cf.compiled_fns.as_deref().unwrap_or(compiled_fns);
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
            if !self.inner_routines_escaped(&cf.code, closures_created_before, &r) {
                self.restore_routine_registry(snapshot);
            }
            r
        };
        self.leave_routine_view(saved_view);
        self.restore_pragma_state(saved_pragmas);
        self.current_unit = saved_unit;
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
