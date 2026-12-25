//! A lazy `gather` pull that suspends in a routine the body called (#23779).
//!
//! `gather { f() }` where `f` takes in an endless loop can only be pulled
//! lazily if the `take` in `f` suspends the body. The pull driver
//! (`vm_helpers_lazy_pull`) saves its own frame; the frames of `f` and of
//! whatever `f` called go through the machinery a `start` task parks on an
//! `await` with (ADR-19820 §5, `vm_task_park_chain`). For the length of a
//! pull the interpreter's [`TaskPark`] is one of the pull's own, whose root
//! frame is the gather body. A replay-safe callee entered from a call site
//! that can park joins the chain. A `take` it makes, or the end of a loop
//! iteration a deeper `take` waited for, raises the pull's take-limit signal
//! as in the body itself: the loops of that frame record where they stopped,
//! and [`Interpreter::frame_parks`] saves the frame as it leaves and turns
//! the signal into the park its callers understand. The next pull runs the
//! body's call op again, and each callee rebuilds its frame.
//!
//! A callee that cannot join runs to its end as before, and the pull suspends
//! at the next boundary of a frame that did.

use super::*;
use crate::runtime::start_task::{AWAIT_PARK_SIGNAL, ActiveFrame, TaskPark, is_take_call};

impl Interpreter {
    /// Give the pull of `list` (body `cc`) a chain of its own, and answer the
    /// one it replaces. The body becomes its root only when it calls something
    /// that takes: a root's loops stay out of the JIT.
    // Cost: O(1) once `cc` is analysed (see `gather_body_calls_take`).
    pub(super) fn open_gather_chain(
        &mut self,
        list: &LazyList,
        cc: &CompiledCode,
        given_base: usize,
    ) -> TaskPark {
        let mut chain = TaskPark {
            gather: true,
            ..TaskPark::default()
        };
        if self.gather_body_calls_take(cc) {
            chain.active.push(ActiveFrame {
                frames: self.call_frames.len(),
                code: cc.ops.as_ptr() as usize,
                code_addr: std::ptr::from_ref(cc) as usize,
                routine_depth: self.lazy_pull_routine_depth(),
                routine_frames: self.routine_stack().len(),
                stack_base: 0,
                given_base,
                barrier_base: 0,
                caller: None,
            });
            if let Some(coroutine) = &list.coroutine {
                let mut state = coroutine
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                chain.resume_chain = std::mem::take(&mut state.parked_calls);
            }
        }
        std::mem::replace(&mut self.async_state.task_park, chain)
    }

    /// Whether the code running now is the innermost frame of a pull's chain
    /// itself, not a block or routine it entered that did not join.
    /// `routine_depth` is the current `lazy_pull_routine_depth`.
    // Cost: O(1).
    pub(crate) fn gather_chain_frame_here(&self, routine_depth: usize) -> bool {
        let park = &self.async_state.task_park;
        park.gather
            && park.active.last().is_some_and(|frame| {
                frame.code != 0
                    && frame.frames == self.call_frames.len()
                    && frame.routine_depth == routine_depth
                    && frame.code_addr == self.current_code
            })
    }

    /// The parkable frame of `code` is leaving with `e`, raised by the op at
    /// `ip`: whether it parks. A pull's take-limit signal raised in this frame
    /// becomes the park signal here, and `ip` the op to continue at: the loop
    /// that recorded where it stopped, or the op after the `take`.
    // Cost: O(s) for a take, s = the frame's operand stack; else O(1).
    pub(super) fn frame_parks(
        &mut self,
        e: &mut RuntimeError,
        code: &CompiledCode,
        ip: &mut usize,
        stack_base: usize,
    ) -> bool {
        if Self::is_await_park(e) {
            return true;
        }
        if !self.async_state.task_park.gather || e.message != Self::LAZY_GATHER_TAKE_LIMIT_SIGNAL {
            return false;
        }
        let returned = self.async_state.gather_take_return.take();
        if self.async_state.gather_for_loop_resume.is_none() {
            if is_take_call(code, &code.ops[*ip])
                && let Some(value) = returned
            {
                self.stack.push(value);
            }
            *ip += 1;
        }
        // A resume restores this stack, not the owed record (ADR-20111).
        self.pay_owed_args_from(stack_base);
        let park = &mut self.async_state.task_park;
        park.parked_stack = Some(self.stack.split_off(stack_base));
        park.parked_frame_base = stack_base;
        *e = RuntimeError::new(AWAIT_PARK_SIGNAL);
        true
    }
}
