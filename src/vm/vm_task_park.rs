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
    AWAIT_PARK_SIGNAL, ActiveFrame, ArmedAwait, CallKind, FrameKey, ParkedFrame, is_await_call,
    is_take_call,
};

pub(crate) use super::vm_task_park_chain::TaskRootClaim;

impl Interpreter {
    /// The innermost parkable frame, when `code` running in the current call
    /// frame is its code. Its ranges stay out of the JIT, and its `await`
    /// and closure call sites arm.
    // Cost: O(1).
    #[inline]
    fn task_root_frame_here(&self, code: &CompiledCode) -> Option<&ActiveFrame> {
        self.async_state.task_park.active.last().filter(|frame| {
            frame.frames == self.call_frames.len() && frame.code == code.ops.as_ptr() as usize
        })
    }

    /// Whether `code` running in the current call frame is a parkable
    /// frame's own code (see [`Self::task_root_frame_here`]).
    // Cost: O(1).
    #[inline]
    pub(crate) fn in_task_root_frame(&self, code: &CompiledCode) -> bool {
        self.task_root_frame_here(code).is_some()
    }

    /// The operand stack of the current frame, for an armed site, when the
    /// site may park: it is in the innermost parkable frame's own code, and
    /// every range it runs in can resume (see the module docs).
    // Cost: O(s), s = the frame's operand stack.
    fn armable_snapshot(&self, code: &CompiledCode, kind: CallKind) -> Option<ArmedAwait> {
        let frame_base = self.armable_frame_base(code)?;
        Some(ArmedAwait {
            call_depth: self.call_frames.len(),
            stack: self.stack[frame_base..].to_vec(),
            frame_base,
            kind,
            routine: None,
        })
    }

    /// The current frame's stack base, when a site in `code` may park: it is
    /// in the innermost parkable frame's own code, and every range it runs in
    /// can resume (see the module docs).
    // Cost: O(1).
    fn armable_frame_base(&self, code: &CompiledCode) -> Option<usize> {
        let frame = self.task_root_frame_here(code)?;
        let park = &self.async_state.task_park;
        (park.ranges - park.capable == frame.barrier_base).then_some(frame.stack_base)
    }

    /// Arm a call op of `code` (see [`TaskPark::armed_call`]), its snapshot
    /// in the reused [`TaskPark::arm_scratch`].
    ///
    /// [`TaskPark::armed_call`]: crate::runtime::start_task::TaskPark::armed_call
    /// [`TaskPark::arm_scratch`]: crate::runtime::start_task::TaskPark::arm_scratch
    // Cost: O(s), s = the frame's operand stack; no allocation once the
    // buffer has grown.
    fn arm_call(&mut self, code: &CompiledCode, kind: CallKind) {
        let Some(frame_base) = self.armable_frame_base(code) else {
            self.async_state.task_park.armed_call = None;
            return;
        };
        // A resume restores this snapshot, not the owed record (ADR-20111).
        self.pay_owed_args_from(frame_base);
        let call_depth = self.call_frames.len();
        let park = &mut self.async_state.task_park;
        park.arm_scratch.clear();
        park.arm_scratch
            .extend_from_slice(&self.stack[frame_base..]);
        park.armed_call = Some(ArmedAwait {
            call_depth,
            stack: Vec::new(),
            frame_base,
            kind,
            routine: None,
        });
    }

    /// At the `CallFunc` / `CallFuncNamed` op `ip` of `code`, in a parkable
    /// frame: arm the `await` builtin when the op is an `await` call the frame
    /// can park at; else arm the call, so the compiled routine it enters may
    /// join the chain (ADR-19820 §5). A name the builtin table knows is not
    /// armed. Disarmed by [`crate::runtime::async_state::AsyncState::disarm_task_root_call`] once the op is done.
    // Cost: O(1) when no task root is active; else O(s) at an armed op, s =
    // the frame's operand stack.
    #[inline]
    pub(super) fn arm_task_root_await(&mut self, code: &CompiledCode, ip: usize) {
        if self.async_state.task_park.active.is_empty() {
            return;
        }
        self.arm_call_func_cold(code, ip);
    }

    #[cold]
    fn arm_call_func_cold(&mut self, code: &CompiledCode, ip: usize) {
        let op = &code.ops[ip];
        if is_await_call(code, op) {
            if self.async_state.task_park.gather {
                return;
            }
            // A resume restores this snapshot, not the owed record (ADR-20111).
            if let Some(frame_base) = self.armable_frame_base(code) {
                self.pay_owed_args_from(frame_base);
            }
            self.async_state.task_park.armed = self.armable_snapshot(code, CallKind::Closure);
            return;
        }
        let (OpCode::CallFunc { name_idx, .. } | OpCode::CallFuncNamed { name_idx, .. }) = op
        else {
            return;
        };
        let builtin = code
            .constants
            .get(*name_idx as usize)
            .and_then(Value::as_str)
            .is_none_or(crate::builtin_functions::is_builtin_function);
        if !builtin {
            self.arm_call(code, CallKind::Routine);
            if let Some(call) = &mut self.async_state.task_park.armed_call {
                call.routine = Some(code.const_sym(*name_idx));
            }
        }
    }

    /// At a closure call op (`CallOnValue` / `CallOnCodeVar`) of `code`: arm
    /// it, so the closure it enters may join the chain (ADR-19820 §5).
    /// Disarmed again by [`crate::runtime::async_state::AsyncState::disarm_task_root_call`] once the op is done.
    // Cost: O(1) when no task root is active; else O(s), s = the frame's
    // operand stack.
    #[inline]
    pub(super) fn arm_task_root_call(&mut self, code: &CompiledCode) {
        if self.async_state.task_park.active.is_empty() {
            return;
        }
        self.arm_call(code, CallKind::Closure);
    }

    /// The closure call op that armed the call runs its callee as a compiled
    /// routine (a block's `sub`, whose `&name` holds a code object of its
    /// activation): that routine's frame may claim the arm.
    // Cost: O(1).
    pub(super) fn rearm_task_root_call_as_routine(&mut self) {
        if let Some(call) = &mut self.async_state.task_park.armed_call {
            call.kind = CallKind::Routine;
        }
    }

    /// At a static-name method call op (`CallMethod` / `CallMethodMut`) of
    /// `code`: arm it, so the compiled method it enters may join the chain
    /// (ADR-19820 §5). Disarmed by [`crate::runtime::async_state::AsyncState::disarm_task_root_call`].
    // Cost: O(1) when no task root is active; else O(s), s = the frame's
    // operand stack.
    #[inline]
    pub(super) fn arm_task_root_method(&mut self, code: &CompiledCode) {
        if self.async_state.task_park.active.is_empty() {
            return;
        }
        self.arm_call(code, CallKind::Method);
    }

    /// A method call op at `ip` of `code` failed with `e`: a park coming out
    /// of the method is stamped with this site, as a closure call's is
    /// ([`Self::closure_call_failed`]).
    // Cost: O(1).
    #[inline]
    pub(super) fn method_call_failed(
        &self,
        code: &CompiledCode,
        ip: usize,
        mut e: RuntimeError,
    ) -> RuntimeError {
        if Self::is_await_park(&e) {
            e.set_take_suspend_site(Some((code.ops.as_ptr() as usize, ip)));
        }
        e
    }

    /// A closure call op at `ip` of `code` failed with `e`. A park coming out
    /// of the callee is stamped with this site, so the loops and `try`
    /// regions around the call re-enter it on resume (ADR-19820 §5); any
    /// other error records the resume point a control signal continues at.
    // Cost: O(1).
    pub(super) fn closure_call_failed(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        mut e: RuntimeError,
    ) -> RuntimeError {
        if Self::is_await_park(&e) {
            e.set_take_suspend_site(Some((code.ops.as_ptr() as usize, ip)));
        } else if !e.is_resume() && self.resume_ip.is_none() {
            self.resume_ip = Some((crate::vm::vm_run_loop::resume_code_fp(code), ip + 1));
        }
        e
    }

    /// A parkable closure frame of `data` parked while running the op at
    /// `ip`: save the frame, with the resume records of the constructs it
    /// parked in.
    // Cost: O(l), l = the frame's locals.
    pub(super) fn park_task_root_frame(
        &mut self,
        data: &crate::value::SubData,
        code: &CompiledCode,
        ip: usize,
    ) {
        self.park_frame(FrameKey::Closure(data.id), code, ip);
    }

    /// [`Self::park_task_root_frame`] for a compiled routine's frame
    /// claimed by [`Self::claim_routine_frame`].
    // Cost: O(l), l = the frame's locals.
    #[cold]
    pub(super) fn park_routine_frame(&mut self, cf: &CompiledFunction, ip: usize) {
        self.park_frame(
            crate::vm::vm_task_park_chain::code_key(&cf.code),
            &cf.code,
            ip,
        );
    }

    /// [`Self::park_task_root_frame`] for a compiled method's frame claimed
    /// by [`Self::claim_method_frame`]: keyed by the method's own code, it
    /// ran `run_code`.
    // Cost: O(l), l = the frame's locals.
    #[cold]
    pub(super) fn park_method_frame(
        &mut self,
        method_code: &CompiledCode,
        run_code: &CompiledCode,
        ip: usize,
    ) {
        self.park_frame(
            crate::vm::vm_task_park_chain::code_key(method_code),
            run_code,
            ip,
        );
    }

    // Cost: O(l), l = the frame's locals.
    fn park_frame(&mut self, key: FrameKey, code: &CompiledCode, ip: usize) {
        // The call op recorded where a resumable control signal would
        // continue; a park is not one.
        if self.resume_ip == Some((crate::vm::vm_run_loop::resume_code_fp(code), ip + 1)) {
            self.resume_ip = None;
        }
        self.async_state.task_park.armed = None;
        self.async_state.task_park.armed_call = None;
        let Some(stack) = self.async_state.task_park.parked_stack.take() else {
            return;
        };
        let loop_resume = self.async_state.gather_for_loop_resume.take();
        self.keep_frame_routines(code);
        let registries = std::mem::take(&mut self.async_state.suspended_registries);
        let loop_scopes = std::mem::take(&mut self.async_state.suspended_loop_scopes);
        let (given_base, routine_frames) = self
            .async_state
            .task_park
            .active
            .last()
            .map_or((0, 0), |frame| (frame.given_base, frame.routine_frames));
        let invocation_id = routine_frames
            .checked_sub(1)
            .and_then(|own| self.routine_stack().get(own))
            .map_or(0, |frame| frame.invocation_id);
        let frame = ParkedFrame {
            key,
            code: std::ptr::from_ref(code) as usize,
            ip,
            locals: self.locals.to_vec(),
            invocation_id,
            verdicts: *self.locals.verdicts(),
            stack,
            inline_given_scopes: self.topic_state.inline_given_scopes[given_base..].to_vec(),
            env: self.env().clone(),
            loop_resume,
            registries,
            loop_scopes,
        };
        self.async_state.task_park.parked_frames.push(frame);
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

impl crate::runtime::async_state::AsyncState {
    /// Whether a parkable frame's routine call site is armed: the routine it
    /// enters must run where it can join the chain (not in TRIR).
    // Cost: O(1).
    #[inline]
    pub(crate) fn task_routine_call_armed(&self) -> bool {
        self.task_park
            .armed_call
            .as_ref()
            .is_some_and(|call| call.kind == CallKind::Routine)
    }

    // Cost: O(1).
    #[inline]
    pub(super) fn disarm_task_root_call(&mut self) {
        if !self.task_park.active.is_empty() {
            let park = &mut self.task_park;
            park.armed_call = None;
            park.arm_scratch.clear();
        }
    }

    /// Enter / leave a nested interpreter range (see `TaskPark::ranges`).
    // Cost: O(1).
    #[inline]
    pub(super) fn enter_task_range(&mut self) {
        self.task_park.ranges += 1;
    }

    // Cost: O(1).
    #[inline]
    pub(super) fn leave_task_range(&mut self) {
        self.task_park.ranges -= 1;
    }
}

impl crate::runtime::async_state::AsyncState {
    /// A frame [`crate::runtime::Interpreter::claim_task_root`] or [`crate::runtime::Interpreter::claim_routine_frame`]
    /// put on the chain (parkable or a barrier) is leaving with `result`.
    // Cost: O(1).
    #[inline]
    pub(super) fn leave_task_frame<T>(&mut self, result: &Result<T, RuntimeError>) {
        self.leave_task_root(
            result
                .as_ref()
                .is_err_and(crate::runtime::Interpreter::is_await_park),
        );
    }
}
