//! The VM's half of parking a `start` body on an `await` (ADR-17790,
//! ADR-19820 §2; the task's half is `runtime::start_task`).
//!
//! A `start` body's frame is the *task root* when [`StartTask::run`] marked
//! its block parkable before calling it. That frame's run loop
//! (`call_compiled_closure_in_unit`) claims the root on entry, and on a
//! resume rebuilds the frame from the saved [`ParkedFrame`].
//!
//! An `await` call op executed in the root's own code and call frame arms the
//! `await` builtin ([`Interpreter::arm_task_root_await`]) when every
//! interpreter range between it and the root belongs to a construct that can
//! resume an iteration exactly: a `for` over a list or an integer range, or a
//! `try` region. The builtin then parks: it raises [`AWAIT_PARK_SIGNAL`],
//! stamped with the `await` op's site. Each of those constructs records its
//! resume state on the way out (the records a lazy `gather` suspends with),
//! re-entering at the `await` op itself rather than after it, and splits its
//! own part of the operand stack off the armed snapshot. The root frame saves
//! the rest.
//!
//! On resume, the root frame continues at the op it parked on. Each
//! construct re-entered from its record gets its operand stack back before
//! its body continues ([`Interpreter::resume_body_stack`]). The `await` op
//! then runs again, on a promise that is resolved now.
//!
//! Inside a parkable root's own frame no range enters the JIT, so every
//! `await` there runs through the interpreter loop.
//!
//! [`StartTask::run`]: crate::runtime::start_task::StartTask::run
//! [`ParkedFrame`]: crate::runtime::start_task::ParkedFrame
//! [`AWAIT_PARK_SIGNAL`]: crate::runtime::start_task::AWAIT_PARK_SIGNAL

use super::*;
use crate::runtime::start_task::{
    AWAIT_PARK_SIGNAL, ActiveRoot, ArmedAwait, ParkedFrame, is_await_call, is_take_call,
};

/// What the task-root frame claimed on entry.
pub(crate) enum TaskRootClaim {
    /// This frame is not a task root.
    No,
    /// A task root on its first run.
    Fresh,
    /// A task root resuming the frame it parked.
    Resume(Box<ParkedFrame>),
}

impl Interpreter {
    /// Claim the task root if the frame entering is the block of the `start`
    /// running on this interpreter.
    // Cost: O(1).
    pub(super) fn claim_task_root(&mut self, sub_id: u64, code: &CompiledCode) -> TaskRootClaim {
        let frames = self.call_frames.len();
        let park = &mut self.async_state.task_park;
        match park.root.take_if(|root| root.sub_id == sub_id) {
            Some(root) => {
                park.active = Some(ActiveRoot {
                    frames,
                    code: code.ops.as_ptr() as usize,
                    barrier_base: park.ranges - park.capable,
                });
                match root.resume {
                    Some(frame) => TaskRootClaim::Resume(Box::new(frame)),
                    None => TaskRootClaim::Fresh,
                }
            }
            None => TaskRootClaim::No,
        }
    }

    /// Rebuild the task root's frame from `frame` over the one the call just
    /// opened, and answer the instruction to continue at: the `await` op
    /// that parked, or the outermost loop or `try` op it parked in, which
    /// resumes from the records handed back here.
    // Cost: O(l + s), l = the frame's locals, s = its saved operand stack.
    pub(super) fn restore_parked_frame(
        &mut self,
        frame: Box<ParkedFrame>,
        saved_stack_depth: usize,
    ) -> usize {
        let frame = *frame;
        self.locals.refill_from(&frame.locals);
        *self.locals.verdicts_mut() = frame.verdicts;
        self.stack.truncate(saved_stack_depth);
        self.stack.extend(frame.stack);
        *self.env_mut() = frame.env;
        self.async_state.gather_for_loop_resume = frame.loop_resume;
        frame.ip
    }

    /// Whether `code` running in the current call frame is the task root's
    /// own code: a parkable `start` body. Its ranges stay out of the JIT.
    // Cost: O(1).
    #[inline]
    pub(crate) fn in_task_root_frame(&self, code: &CompiledCode) -> bool {
        self.async_state.task_park.active.is_some_and(|root| {
            root.frames == self.call_frames.len() && root.code == code.ops.as_ptr() as usize
        })
    }

    /// At the `CallFunc` op `ip` of `code`: arm the `await` builtin when the
    /// op is an `await` call the task root can park at (see the module docs).
    // Cost: O(1) when no task root is active; else O(s) at an `await` op, s =
    // the frame's operand stack.
    #[inline]
    pub(super) fn arm_task_root_await(&mut self, code: &CompiledCode, ip: usize) {
        let Some(root) = self.async_state.task_park.active else {
            return;
        };
        let park = &self.async_state.task_park;
        if root.frames != self.call_frames.len()
            || root.code != code.ops.as_ptr() as usize
            || park.ranges - park.capable != root.barrier_base
            || !is_await_call(code, &code.ops[ip])
        {
            return;
        }
        let frame_base = self
            .call_frames
            .last()
            .map_or(0, |frame| frame.saved_stack_depth);
        self.async_state.task_park.armed = Some(ArmedAwait {
            call_depth: self.call_frames.len(),
            stack: self.stack[frame_base..].to_vec(),
            frame_base,
        });
    }

    /// The task root's frame parked while running the op at `ip`: save the
    /// frame, with the resume records of the constructs it parked in.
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
        let loop_resume = self.async_state.gather_for_loop_resume.take();
        let frame = ParkedFrame {
            ip,
            locals: self.locals.to_vec(),
            verdicts: *self.locals.verdicts(),
            stack,
            env: self.env().clone(),
            loop_resume,
        };
        self.async_state.task_park.parked_frame = Some(frame);
    }

    /// Whether `e` is the park signal of an `await` armed by a task root.
    // Cost: O(1).
    pub(crate) fn is_await_park(e: &RuntimeError) -> bool {
        e.message == AWAIT_PARK_SIGNAL
    }

    /// A construct whose body starts at `stack_base` (in `code`) is recording
    /// its resume state for the suspension `e`: the body-relative operand
    /// stack its record carries (#19830, ADR-19820 §2).
    ///
    /// - A parked `await`: its part of the armed snapshot, split off the top
    ///   (the outer constructs and the root frame keep the rest).
    /// - A `take`: what the body left on the live stack (in the middle of an
    ///   expression, `10 + take $i` leaves the `10`), plus, when the take is
    ///   a call in this body, the value it returns. The live stack is cut back
    ///   to `stack_base`, so an enclosing construct saves only its own part.
    // Cost: O(s), s = the values saved.
    pub(super) fn suspended_body_stack(
        &mut self,
        e: &RuntimeError,
        code: &CompiledCode,
        stack_base: usize,
    ) -> Vec<Value> {
        if Self::is_await_park(e) {
            let park = &mut self.async_state.task_park;
            let Some(stack) = park.parked_stack.as_mut() else {
                return Vec::new();
            };
            let at = stack_base
                .saturating_sub(park.parked_frame_base)
                .min(stack.len());
            return stack.split_off(at);
        }
        // A `take` suspension: what this body left on the live stack, plus,
        // when the take sits in this body as a call, the value it returns.
        let take_call = e.take_suspend_site().is_some_and(|(cid, t)| {
            cid == code.ops.as_ptr() as usize && is_take_call(code, &code.ops[t])
        });
        let mut body = if self.stack.len() > stack_base {
            self.stack.split_off(stack_base)
        } else {
            Vec::new()
        };
        if take_call && let Some(value) = self.async_state.gather_take_return.take() {
            body.push(value);
        }
        body
    }

    /// A construct re-entered from a resume record is about to run its body
    /// from the resume point: give it back the operand stack the record
    /// carried (empty for a statement-level suspension).
    // Cost: O(s), s = the values pushed.
    pub(super) fn resume_body_stack(&mut self) {
        let body = std::mem::take(&mut self.async_state.gather_resume_body_stack);
        self.stack.extend(body);
    }

    /// Enter / leave a nested interpreter range (see `TaskPark::ranges`).
    // Cost: O(1).
    #[inline]
    pub(super) fn enter_task_range(&mut self) {
        self.async_state.task_park.ranges += 1;
    }

    // Cost: O(1).
    #[inline]
    pub(super) fn leave_task_range(&mut self) {
        self.async_state.task_park.ranges -= 1;
    }

    /// Run `f`, a construct that runs its body as one nested range at a time
    /// and can resume a parked `await` inside it exactly: a `for` over a
    /// list or an integer range, a `try` region (see `TaskPark::capable`).
    // Cost: O(1) plus `f`.
    #[inline]
    pub(super) fn as_resumable_construct<R>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        self.async_state.task_park.capable += 1;
        let r = f(self);
        self.async_state.task_park.capable -= 1;
        r
    }
}
