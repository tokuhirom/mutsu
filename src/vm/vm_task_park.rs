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
    AWAIT_PARK_SIGNAL, ActiveFrame, ArmedAwait, FrameKey, ParkedFrame, is_await_call, is_take_call,
};

/// The most frames a task's chain of parkable frames holds. A frame called
/// deeper is a barrier: an `await` under it blocks. Parkable frames run
/// interpreted, and a resume replays the chain, so a deep recursion inside a
/// `start` body keeps the JIT's stack depth (ADR-17392) and a bounded resume
/// cost by not joining past this.
const MAX_TASK_CHAIN: usize = 256;

/// What a closure or routine frame claimed on entry.
pub(crate) enum TaskRootClaim {
    /// This frame is not parkable, and no chain is active.
    No,
    /// This frame is not parkable, but a chain is active: it is on the chain
    /// as a barrier ([`ActiveFrame::code`] 0), left as a parkable frame is.
    Barrier,
    /// A parkable frame (the task root, or a replay-safe closure a parkable
    /// frame called) on its first run.
    Fresh,
    /// A parkable frame rebuilding the frame it parked.
    Resume(Box<ParkedFrame>),
}

impl Interpreter {
    /// Claim a place in the task's chain of parkable frames, when the
    /// closure frame entering is the `start` block itself (the root), or a
    /// replay-safe closure called from a parkable frame's armed call site
    /// (ADR-19820 §5). On a resume, the frame takes the next saved frame of
    /// the chain, which must be its own.
    // Cost: O(1), plus `frame_can_replay`'s O(p) for a called closure.
    pub(super) fn claim_task_root(
        &mut self,
        data: &crate::value::SubData,
        code: &CompiledCode,
        stack_base: usize,
    ) -> TaskRootClaim {
        let park = &mut self.async_state.task_park;
        let caller = if park.active.is_empty() {
            match park.root.take_if(|root| root.sub_id == data.id) {
                Some(root) => {
                    park.resume_chain = root.resume;
                    None
                }
                None => return TaskRootClaim::No,
            }
        } else {
            // A closure always runs in a call frame of its own, so a
            // closure that did not join cannot be mistaken for one that did:
            // it needs no barrier.
            match self.take_armed_call(false, 1, || {
                crate::runtime::start_task::frame_can_replay(&data.param_defs, code)
            }) {
                Some(call) => Some(call),
                None => return TaskRootClaim::No,
            }
        };
        self.join_task_chain(FrameKey::Closure(data.id), code, stack_base, caller)
    }

    /// [`Self::claim_task_root`] for a compiled routine's frame (a named
    /// sub): it joins the chain when a parkable frame's routine call site
    /// called it and it is replay-safe; any other routine entered while a
    /// chain is active is a barrier. `stack_base` is where its operand stack
    /// starts, and `own_call_frame` whether its call path pushed a call frame
    /// (the light paths do not). On a resume the frame is rebuilt here.
    // Cost: O(1) when no task root is active; else O(p) + O(l + s) on a
    // resume (see `restore_parked_frame`), p = parameters.
    #[inline]
    pub(super) fn claim_routine_frame(
        &mut self,
        cf: &CompiledFunction,
        stack_base: usize,
        own_call_frame: bool,
    ) -> TaskRootClaim {
        if self.async_state.task_park.active.is_empty() {
            return TaskRootClaim::No;
        }
        self.claim_routine_frame_cold(cf, stack_base, own_call_frame)
    }

    #[cold]
    fn claim_routine_frame_cold(
        &mut self,
        cf: &CompiledFunction,
        stack_base: usize,
        own_call_frame: bool,
    ) -> TaskRootClaim {
        let caller = self.take_armed_call(true, usize::from(own_call_frame), || {
            crate::runtime::start_task::frame_can_replay(&cf.param_defs, &cf.code)
        });
        if caller.is_none() {
            let frames = self.call_frames.len();
            self.async_state.task_park.active.push(ActiveFrame {
                frames,
                code: 0,
                stack_base,
                barrier_base: 0,
                caller: None,
            });
            return TaskRootClaim::Barrier;
        }
        self.join_task_chain(Self::routine_key(cf), &cf.code, stack_base, caller)
    }

    /// The op a closure or routine frame's body starts at, after
    /// [`Self::claim_task_root`] or [`Self::claim_routine_frame`] answered
    /// `claim`: a resumed frame is
    /// rebuilt here. Also answers whether the frame is parkable.
    // Cost: O(1), or O(l + s) on a resume (see `restore_parked_frame`).
    #[inline]
    pub(super) fn task_frame_start(
        &mut self,
        claim: TaskRootClaim,
        saved_stack_depth: usize,
    ) -> (usize, bool) {
        match claim {
            TaskRootClaim::No | TaskRootClaim::Barrier => (0, false),
            TaskRootClaim::Fresh => (0, true),
            TaskRootClaim::Resume(frame) => {
                (self.restore_parked_frame(frame, saved_stack_depth), true)
            }
        }
    }

    /// A routine frame's key in the chain.
    // Cost: O(1).
    fn routine_key(cf: &CompiledFunction) -> FrameKey {
        FrameKey::Routine(Arc::as_ptr(&cf.code) as usize)
    }

    /// The call site armed for a callee entered right below it, if this
    /// frame is that callee (`routine`: armed by a routine call op, not a
    /// closure call op) and `can_replay`. Any callee entered takes the arm,
    /// so only the first frame a call op enters may join the chain: a
    /// builtin that calls a block again and again re-runs from its start on a
    /// resume, which is exact only while it is in its first call.
    // Cost: O(1) plus `can_replay`.
    fn take_armed_call(
        &mut self,
        routine: bool,
        frames_pushed: usize,
        can_replay: impl FnOnce() -> bool,
    ) -> Option<ArmedAwait> {
        let frames = self.call_frames.len();
        let park = &mut self.async_state.task_park;
        let chain_full = park.active.len() >= MAX_TASK_CHAIN;
        let mut call = park.armed_call.take().filter(|call| {
            call.call_depth + frames_pushed == frames
                && call.routine == routine
                && !chain_full
                && can_replay()
        })?;
        call.stack = std::mem::take(&mut self.async_state.task_park.arm_scratch);
        Some(call)
    }

    /// Push the frame entering onto the chain of parkable frames, and pop
    /// its saved frame on a resume.
    // Cost: O(1).
    fn join_task_chain(
        &mut self,
        key: FrameKey,
        code: &CompiledCode,
        stack_base: usize,
        caller: Option<ArmedAwait>,
    ) -> TaskRootClaim {
        let frames = self.call_frames.len();
        let park = &mut self.async_state.task_park;
        park.active.push(ActiveFrame {
            frames,
            code: code.ops.as_ptr() as usize,
            stack_base,
            barrier_base: park.ranges - park.capable,
            caller,
        });
        match park.resume_chain.pop() {
            Some(frame) if frame.key == key => TaskRootClaim::Resume(Box::new(frame)),
            // The chain cannot be followed (it was not this frame that parked
            // below here): drop the rest, and run this frame fresh. Its
            // caller re-ran the call it parked at, so this is the call it made.
            Some(_) => {
                park.resume_chain.clear();
                TaskRootClaim::Fresh
            }
            None => TaskRootClaim::Fresh,
        }
    }

    /// The parkable frame claimed by [`Self::claim_task_root`] is leaving.
    /// When it parked, its caller (if any) saves itself next, from the
    /// operand stack its call site armed.
    // Cost: O(1).
    #[cold]
    #[inline(never)]
    pub(super) fn leave_task_root(&mut self, parked: bool) {
        let park = &mut self.async_state.task_park;
        let Some(frame) = park.active.pop() else {
            return;
        };
        if parked && let Some(caller) = frame.caller {
            park.parked_stack = Some(caller.stack);
            park.parked_frame_base = caller.frame_base;
        }
    }

    /// Rebuild a parkable frame from `frame` over the one the call just
    /// opened, and answer the instruction to continue at: the `await` or call
    /// op that parked, or the outermost loop or `try` op it parked in, which
    /// resumes from the records handed back here.
    // Cost: O(l + s), l = the frame's locals, s = its saved operand stack.
    #[cold]
    #[inline(never)]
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
    fn armable_snapshot(&self, code: &CompiledCode, routine: bool) -> Option<ArmedAwait> {
        let frame_base = self.armable_frame_base(code)?;
        Some(ArmedAwait {
            call_depth: self.call_frames.len(),
            stack: self.stack[frame_base..].to_vec(),
            frame_base,
            routine,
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
    // Cost: O(s), s = the frame's operand stack; no allocation once the
    // buffer has grown.
    fn arm_call(&mut self, code: &CompiledCode, routine: bool) {
        let Some(frame_base) = self.armable_frame_base(code) else {
            self.async_state.task_park.armed_call = None;
            return;
        };
        let call_depth = self.call_frames.len();
        let park = &mut self.async_state.task_park;
        park.arm_scratch.clear();
        park.arm_scratch
            .extend_from_slice(&self.stack[frame_base..]);
        park.armed_call = Some(ArmedAwait {
            call_depth,
            stack: Vec::new(),
            frame_base,
            routine,
        });
    }

    /// At the `CallFunc` / `CallFuncNamed` op `ip` of `code`, in a parkable
    /// frame: arm the `await` builtin when the op is an `await` call the frame
    /// can park at; else arm the call, so the compiled routine it enters may
    /// join the chain (ADR-19820 §5). A name the builtin table knows is not
    /// armed. Disarmed by [`Self::disarm_task_root_call`] once the op is done.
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
            self.async_state.task_park.armed = self.armable_snapshot(code, false);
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
            self.arm_call(code, true);
        }
    }

    /// At a closure call op (`CallOnValue` / `CallOnCodeVar`) of `code`: arm
    /// it, so the closure it enters may join the chain (ADR-19820 §5).
    /// Disarmed again by [`Self::disarm_task_root_call`] once the op is done.
    // Cost: O(1) when no task root is active; else O(s), s = the frame's
    // operand stack.
    #[inline]
    pub(super) fn arm_task_root_call(&mut self, code: &CompiledCode) {
        if self.async_state.task_park.active.is_empty() {
            return;
        }
        self.arm_call(code, false);
    }

    /// Whether a parkable frame's routine call site is armed: the routine it
    /// enters must run where it can join the chain (not in TRIR).
    // Cost: O(1).
    #[inline]
    pub(crate) fn task_routine_call_armed(&self) -> bool {
        self.async_state
            .task_park
            .armed_call
            .as_ref()
            .is_some_and(|call| call.routine)
    }

    // Cost: O(1).
    #[inline]
    pub(super) fn disarm_task_root_call(&mut self) {
        if !self.async_state.task_park.active.is_empty() {
            let park = &mut self.async_state.task_park;
            park.armed_call = None;
            park.arm_scratch.clear();
        }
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
            self.resume_ip = Some((Self::resume_code_fp(code), ip + 1));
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
        self.park_frame(Self::routine_key(cf), &cf.code, ip);
    }

    /// A frame [`Self::claim_task_root`] or [`Self::claim_routine_frame`]
    /// put on the chain (parkable or a barrier) is leaving with `result`.
    // Cost: O(1).
    #[inline]
    pub(super) fn leave_task_frame<T>(&mut self, result: &Result<T, RuntimeError>) {
        self.leave_task_root(result.as_ref().is_err_and(Self::is_await_park));
    }

    // Cost: O(l), l = the frame's locals.
    fn park_frame(&mut self, key: FrameKey, code: &CompiledCode, ip: usize) {
        // The call op recorded where a resumable control signal would
        // continue; a park is not one.
        if self.resume_ip == Some((Self::resume_code_fp(code), ip + 1)) {
            self.resume_ip = None;
        }
        self.async_state.task_park.armed = None;
        self.async_state.task_park.armed_call = None;
        let Some(stack) = self.async_state.task_park.parked_stack.take() else {
            return;
        };
        let loop_resume = self.async_state.gather_for_loop_resume.take();
        let frame = ParkedFrame {
            key,
            ip,
            locals: self.locals.to_vec(),
            verdicts: *self.locals.verdicts(),
            stack,
            env: self.env().clone(),
            loop_resume,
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
