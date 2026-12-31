//! `OpCode::LoopExitGuard`: run a loop iteration's exit phasers when a loop
//! control signal or an exception unwinds out of the iteration.
//!
//! The phasers are queued on the *dynamic* path, the way rakudo's loop
//! handlers run them: whether a `next` leaves this loop is only known when the
//! signal arrives here, not where it is written. A `next` in a closure the body
//! calls leaves this loop, while the same closure handed to `.map` ends the
//! map's iteration instead (and so never reaches this guard).

use super::*;

impl Interpreter {
    /// Run the guarded body `[ip+1..body_end)`. On a `next` aimed at this loop
    /// run the NEXT queue `[body_end..exit_start)`; on any `next`/`last`/`redo`/
    /// `return`/`fail` or ordinary exception leaving the iteration run the UNDO+LEAVE
    /// queue `[exit_start..end)`; then re-raise the signal for the loop runner
    /// (or the handler that catches the exception). An exception unwinds only
    /// once the CATCH handlers have declined to `.resume` it (#10580).
    ///
    /// The queue order (NEXT, then UNDO, then LEAVE) is the one rakudo uses for
    /// an interrupted iteration, the reverse of the fall-through order
    /// (KEEP/UNDO, LEAVE, NEXT) the compiler lays out after the body. An
    /// interrupted iteration's value is undefined, so UNDO runs, never KEEP.
    ///
    /// With `body_handles`, an iteration the body's own CATCH or CONTROL ended
    /// is over like one that fell through: NEXT runs last. With `leave_first`
    /// that is so for a `next` as well.
    // Cost: O(1) per execution plus the body and, on an early exit, the phaser
    // queues.
    pub(super) fn exec_loop_exit_guard_op(
        &mut self,
        code: &CompiledCode,
        (body_end, exit_start, end): (u32, u32, u32),
        (label, body_handles, leave_first): (&Option<String>, bool, bool),
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let guard_ip = *ip;
        let body_end = body_end as usize;
        let stack_depth = self.stack.len();
        let let_mark = self.control.let_saves_len();
        // A lazy-gather pull that suspended inside the body re-enters here:
        // continue where it stopped instead of replaying the body.
        let mut run_start = self
            .clause_gather_resume(code, guard_ip)
            .unwrap_or(guard_ip + 1);
        let err = loop {
            let run = self
                .as_resumable_construct(|vm| vm.run_range(code, run_start, body_end, compiled_fns));
            let err = match run {
                Ok(()) => {
                    self.end_iteration_temps(code, let_mark);
                    *ip = end as usize;
                    return Ok(());
                }
                Err(e) => e,
            };
            if crate::vm::vm_try_catch_gather::is_suspension(&err) {
                // A coroutine suspension, not an exit: the iteration goes on.
                let body_stack = self.suspended_body_stack(&err, code, stack_depth);
                return Err(
                    self.park_try_catch_gather_suspend(code, guard_ip, body_end, err, body_stack)
                );
            }
            if !Self::is_inline_catchable(&err) || err.catch_inline_verdict().is_some() {
                break err;
            }
            // An ordinary exception no handler has seen yet. `die`/`.throw`
            // already offered it to the resume-capable CATCH handlers at their
            // throw site (ADR-0072); an error raised by any other op reaches
            // them here, before the iteration unwinds, so a handler that
            // `.resume`s continues this iteration instead of finding its LEAVE
            // queue already run -- rakudo likewise runs the handler first and
            // the exit phasers only while unwinding.
            match self.try_catch_inline(err) {
                Ok(_) => {
                    self.stack.truncate(stack_depth);
                    match self.take_resume_ip_for(code) {
                        Some(resume) if resume > guard_ip && resume < body_end => {
                            run_start = resume;
                        }
                        // The resume point is not in this iteration's own
                        // code (the throw site has unwound): the iteration
                        // completes, as a resumed `try` region does.
                        _ => {
                            self.end_iteration_temps(code, let_mark);
                            *ip = end as usize;
                            return Ok(());
                        }
                    }
                }
                Err(e) => break e,
            }
        };
        let ends_iteration = body_handles
            && matches!(
                err.catch_inline_verdict(),
                Some((token, crate::value::CatchInlineVerdict::Handled))
                    if self.control.is_innermost_region(token)
            );
        let next_of_loop =
            err.is_next() && crate::vm::vm_helpers_lazy::label_matches(&err.label, label);
        let next_last = ends_iteration || (leave_first && next_of_loop);
        let queue_start =
            // A `when` that matched ends the iteration, not the loop.
            if err.is_succeed() || (next_of_loop && !leave_first) {
                body_end
            } else if err.is_next()
                || err.is_last()
                || err.is_redo()
                || err.is_return()
                || err.is_fail()
                || err.is_succeed_call()
                || ends_iteration
                || (Self::is_inline_catchable(&err) && !self.control.is_halted())
            {
                exit_start as usize
            } else {
                return Err(err);
            };
        self.stack.truncate(stack_depth);
        self.end_iteration_temps(code, let_mark);
        // A phaser that itself dies replaces the signal, as in rakudo.
        self.run_range(code, queue_start, end as usize, compiled_fns)?;
        if next_last {
            self.run_range(code, body_end, exit_start as usize, compiled_fns)?;
        }
        Err(err)
    }

    /// Take back what the ended iteration's `temp`s saved, above `mark`, ahead
    /// of the exit phasers. With a `let` among them the iteration's value
    /// decides, which the frame around the iteration sees.
    // Cost: O(s), s = the saves.
    fn end_iteration_temps(&mut self, code: &CompiledCode, mark: usize) {
        if self.control.saves_only_temps_above(mark) {
            loan_env!(self, restore_let_saves(mark));
            self.apply_pending_rw_writeback(code);
        }
    }
}
