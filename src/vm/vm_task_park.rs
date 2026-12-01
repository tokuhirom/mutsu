//! The task-root frame's half of parking a `start` body on an `await`
//! (ADR-17790 stage 1; the task's half is `runtime::start_task`).
//!
//! A `start` body's frame is the *task root* when [`StartTask::run`] marked
//! its block parkable before calling it. That frame's run loop
//! (`call_compiled_closure_in_unit`) then does four things no other frame
//! does:
//!
//! - on entry it claims the root, and on a resume rebuilds the frame from the
//!   saved [`ParkedFrame`] and continues at the saved instruction;
//! - it never enters the JIT, so every `await` it reaches runs through the
//!   interpreter loop;
//! - right before an `await` call op it arms [`TaskPark::armed`] with a copy
//!   of its operand stack, so the `await` builtin knows it is the root
//!   frame's own call;
//! - when that `await` raises [`AWAIT_PARK_SIGNAL`], it saves the frame.
//!
//! The frame then unwinds through its ordinary error path; `body_can_park`
//! admitted only bodies whose state that path does not touch beyond what is
//! saved.
//!
//! [`StartTask::run`]: crate::runtime::start_task::StartTask::run
//! [`ParkedFrame`]: crate::runtime::start_task::ParkedFrame
//! [`TaskPark::armed`]: crate::runtime::start_task::TaskPark::armed
//! [`AWAIT_PARK_SIGNAL`]: crate::runtime::start_task::AWAIT_PARK_SIGNAL

use super::*;
use crate::runtime::start_task::{AWAIT_PARK_SIGNAL, ArmedAwait, ParkedFrame, is_await_call};

/// What the task-root frame claimed on entry.
pub(crate) enum TaskRootClaim {
    /// This frame is not a task root.
    No,
    /// A task root on its first run.
    Fresh,
    /// A task root resuming the frame it parked.
    Resume(ParkedFrame),
}

impl Interpreter {
    /// Claim the task root if the frame entering is the block of the `start`
    /// running on this interpreter.
    // Cost: O(1).
    pub(super) fn claim_task_root(&mut self, sub_id: u64) -> TaskRootClaim {
        let park = &mut self.async_state.task_park;
        match park.root.take_if(|root| root.sub_id == sub_id) {
            Some(root) => match root.resume {
                Some(frame) => TaskRootClaim::Resume(frame),
                None => TaskRootClaim::Fresh,
            },
            None => TaskRootClaim::No,
        }
    }

    /// Rebuild the task root's frame from `frame` over the one the call just
    /// opened, and answer the instruction to continue at: the `await` op
    /// that parked, which runs again.
    // Cost: O(l + s), l = the frame's locals, s = its saved operand stack.
    pub(super) fn restore_parked_frame(
        &mut self,
        frame: ParkedFrame,
        saved_stack_depth: usize,
    ) -> usize {
        self.locals.refill_from(&frame.locals);
        *self.locals.verdicts_mut() = frame.verdicts;
        self.stack.truncate(saved_stack_depth);
        self.stack.extend(frame.stack);
        *self.env_mut() = frame.env;
        frame.ip
    }

    /// Arm the `await` builtin when the op at `ip` of the task root's code is
    /// an `await` call; disarm it otherwise.
    // Cost: O(1), plus O(s) at an `await` op, s = the frame's operand stack.
    pub(super) fn arm_task_root_await(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        saved_stack_depth: usize,
    ) {
        let armed = is_await_call(code, &code.ops[ip]).then(|| ArmedAwait {
            call_depth: self.call_frames.len(),
            stack: self.stack[saved_stack_depth..].to_vec(),
        });
        self.async_state.task_park.armed = armed;
    }

    /// The task root's `await` at `ip` parked: save the frame.
    // Cost: O(l), l = the frame's locals.
    pub(super) fn park_task_root_frame(&mut self, code: &CompiledCode, ip: usize) {
        // The call op recorded where a resumable control signal would
        // continue; a park is not one.
        if self.resume_ip == Some((Self::resume_code_fp(code), ip + 1)) {
            self.resume_ip = None;
        }
        self.async_state.task_park.armed = None;
        let Some(stack) = self.async_state.task_park.parked_stack.take() else {
            return;
        };
        let frame = ParkedFrame {
            ip,
            locals: self.locals.to_vec(),
            verdicts: *self.locals.verdicts(),
            stack,
            env: self.env().clone(),
        };
        self.async_state.task_park.parked_frame = Some(frame);
    }

    /// Whether `e` is the park signal of an `await` armed by a task root.
    // Cost: O(1).
    pub(super) fn is_await_park(e: &RuntimeError) -> bool {
        e.message == AWAIT_PARK_SIGNAL
    }
}
