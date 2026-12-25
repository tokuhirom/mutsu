//! A call from one compiled body straight into another (ADR-22989 D4): the
//! callee runs on the caller's operands where they lie.
//!
//! `SOp::Call` replays the site's plan (`replay_method_call_plan`), which
//! moves the operands into a vector, records a call as pending and asks the
//! plan's gates before it tries the callee's compiled body. A plan whose
//! callee has one needs only the gates: the body reads its arguments in
//! place. Where it stops, the operands are moved out and the callee's frame
//! continues it, as the replay does.

use super::vm_method_call_plan::MethodCallPlan;
use super::vm_method_call_plan_run::PlanReplay;
use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::*;
use std::sync::atomic::Ordering::Relaxed;

/// Whether `plan`'s callee is a compiled body a call may enter directly: one
/// whose gate asks nothing of the caller or of the arguments' sources beyond
/// what the site already answered. A private method takes a caller of its own
/// class, whose permission needs no asking.
// Cost: O(1).
pub(super) fn direct_callee(run: &SpecRun<'_>, plan: &MethodCallPlan) -> bool {
    plan.lean
        && (!plan.private || (run.target.receiver && plan.owner == run.target.owner))
        && !plan.container_params
        && !plan.named_slurpy
        && plan.array_slurpy.is_none()
        && plan.kernel.is_none()
        && plan
            .spec
            .get()
            .flatten()
            .is_some_and(|spec| !spec.disabled.load(Relaxed))
}

impl Interpreter {
    /// Call `method` on the operands on top of `stack` (the receiver under
    /// `n` arguments) through `plan`, whose callee is a [`direct_callee`].
    /// The caller has pushed its frame and committed its stores. `None`: the
    /// call was not made, and nothing changed.
    // Cost: O(1) beyond the callee.
    pub(super) fn spec_call_direct(
        &mut self,
        run: &SpecRun<'_>,
        (plan, method): (&MethodCallPlan, Symbol),
        (at, n): (u16, usize),
        stack: &mut SpecStack,
    ) -> Option<Step> {
        let target = stack.peek(n)?;
        let class = target.plain_instance_class()?;
        let peek = target.as_instance()?;
        if super::vm_method_call_attrs::CallAttrs::Cell(&peek.attributes).has_alias_meta()
            // The call that is due for a stack check grows the stack, which
            // takes the replay (ADR-0100).
            || self.stack_check_countdown == 0
            || self.stack_check_due()
        {
            return None;
        }
        self.sync_source_line(run.body, usize::from(at));
        self.caches.ctor_lane_candidate = None;
        self.caches.plain_method_lane_candidate = None;
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        // The callee's own `use fatal` state, as the replay sets it.
        let fatal = plan
            .def
            .compiled_code
            .as_ref()
            .is_some_and(|cc| cc.method_fatal_pragma);
        let saved = std::mem::replace(&mut self.module.lexical_fatal_mode, fatal);
        self.dispatch.enter_method_call();
        let (mut lean_args, mut resume) = (None, None);
        let args = stack.top(n)?;
        let done =
            self.try_planned_method_spec((plan, method), target, args, &mut lean_args, &mut resume);
        let result = match done {
            Some(result) => {
                stack.truncate(stack.len - n - 1);
                result
            }
            None => {
                let args = stack.pop_n(n)?;
                let target = stack.pop()?;
                let (attrs, id) = target
                    .as_instance()
                    .map(|peek| (peek.attributes.clone(), peek.id))
                    .unzip();
                self.run_replayed_method_frame(
                    None,
                    (target, class, attrs, id),
                    method,
                    plan,
                    args,
                    (lean_args, resume),
                )
            }
        };
        self.dispatch.leave_method_call();
        self.module.lexical_fatal_mode = saved;
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.call_arg_source_slots.clear();
        self.spec_call_answer(PlanReplay::Done(result), stack)
    }

    /// The step after a call that ended as `replay`, its operands popped.
    // Cost: O(1), plus O(a) to put a declined call's operands back.
    pub(super) fn spec_call_answer(
        &mut self,
        replay: PlanReplay,
        stack: &mut SpecStack,
    ) -> Option<Step> {
        match replay {
            PlanReplay::Done(Ok(v)) => {
                stack.push(Self::hllize_value(v))?;
                if !self.coherence.pending_rw_writeback_sources.is_empty()
                    || !self.coherence.pending_local_updates.is_empty()
                {
                    return Some(Step::Drain);
                }
                Some(Step::Next)
            }
            PlanReplay::Done(Err(e)) => Some(Step::Err(e)),
            PlanReplay::Declined(target, args) => {
                stack.push(target)?;
                for a in args {
                    stack.push(a)?;
                }
                None
            }
        }
    }
}
