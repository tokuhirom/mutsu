use super::*;

impl Interpreter {
    /// Force a lazy list to produce at least `needed` elements and answer
    /// elements `from..needed` (clamped to what it produces).
    ///
    /// A gather uses coroutine-style suspend/resume: the body pauses at each
    /// `take` once enough elements are available, and can be resumed later.
    /// Side effects (e.g. `$count++`) are correctly scoped because we pause
    /// mid-execution rather than re-running from scratch.
    ///
    /// A consumer that walks the list one element at a time (a `for` loop,
    /// a pipe stage pulling its source) asks for just the new element, so
    /// each pull copies O(1) elements rather than the whole reified prefix
    /// (#10780).
    // Cost: O(needed - from) for the copy, plus whatever producing the
    // missing elements costs.
    pub(crate) fn force_lazy_list_vm_window(
        &mut self,
        list: &LazyList,
        from: usize,
        needed: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        // Nothing asked for: the body must not start (`$seq.head(0)`).
        if needed == 0 {
            return Ok(Vec::new());
        }
        // GC safepoint (§9.2a `lazy_force`): the bounded pull/resume boundary.
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::LazyForce, 0);
        let caller_code = self.current_code;
        // The body runs under its OWN readonly context, not the consumer
        // frame's (see take_readonly_state).
        let saved_readonly = self.lexicals.take_readonly_state();
        self.lexicals.enter_gather_readonly(list);
        // See `force_lazy_list_vm`: the body's `samewith` is lexical.
        let pushed_samewith = self.dispatch.push_captured_samewith_context(&list.env);
        let saved_unit = list
            .origin
            .as_ref()
            .map(|origin| std::mem::replace(&mut self.current_unit, origin.unit));
        // See `force_lazy_list_vm`: restore the package the gather was
        // WRITTEN in for the duration of this (possibly resumed) pull.
        let gather_scope = self.enter_gather_scope(list);
        // A method call, as in `force_lazy_list_vm` (#10746).
        let mut r =
            self.in_method_call(|this| this.force_lazy_list_vm_window_inner(list, from, needed));
        // A `return` or `fail` in the body leaves the routine that wrote it.
        if let Err(e) = &mut r {
            crate::runtime::return_target::stamp_exit_target(e, &list.env);
        }
        self.leave_gather_scope(gather_scope);
        if let Some(unit) = saved_unit {
            self.current_unit = unit;
        }
        self.dispatch.pop_captured_samewith_context(pushed_samewith);
        self.lexicals.restore_readonly_state(saved_readonly);
        self.reconcile_caller_after_lazy_force(caller_code);
        // Fewer elements than asked for: the source ended (#17908).
        if r.as_ref()
            .is_ok_and(|items| items.len() < needed.saturating_sub(from))
        {
            list.mark_exhausted();
        }
        r
    }
}
