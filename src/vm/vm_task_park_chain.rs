//! The chain of parkable frames of a `start` task (ADR-19820 §5): how a
//! closure or routine frame claims its place in the chain on entry, and how
//! a resumed one is rebuilt. The arming, parking and resume records are in
//! `vm_task_park`.

use super::*;
use crate::runtime::start_task::{ActiveFrame, ArmedAwait, CallKind, FrameKey, ParkedFrame};

/// The most frames a task's chain of parkable frames holds. A frame called
/// deeper is a barrier: an `await` under it blocks. Parkable frames run
/// interpreted, and a resume replays the chain, so a deep recursion inside a
/// `start` body keeps the JIT's stack depth (ADR-17392) and a bounded resume
/// cost by not joining past this.
const MAX_TASK_CHAIN: usize = 256;

/// The same for a lazy `gather` pull (#23779). It is higher because a `take`
/// under a frame past it does not block, it runs on, in an endless recursion
/// for ever.
const MAX_GATHER_CHAIN: usize = 4096;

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
            let can_replay = self.may_join_chain(&data.param_defs, code, code);
            // A sub called by its name may run as its `&name` value.
            let kind = match &self.async_state.task_park.armed_call {
                Some(call) if code.is_routine && call.routine == Some(data.name) => {
                    CallKind::Routine
                }
                _ => CallKind::Closure,
            };
            match self.take_armed_call(kind, 1, || can_replay) {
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
        self.claim_compiled_frame(
            CallKind::Routine,
            &cf.param_defs,
            &cf.code,
            &cf.code,
            stack_base,
            usize::from(own_call_frame),
        )
    }

    /// [`Self::claim_routine_frame`] for a compiled method's frame. The
    /// method's own code (`method_code`) keys the frame in the chain; the
    /// frame runs `run_code`, which for a slot frame is a copy of it.
    /// Every method call path pushes a call frame of its own.
    // Cost: as `claim_routine_frame`.
    #[inline]
    pub(super) fn claim_method_frame(
        &mut self,
        params: &[crate::ast::ParamDef],
        method_code: &CompiledCode,
        run_code: &CompiledCode,
        stack_base: usize,
    ) -> TaskRootClaim {
        if self.async_state.task_park.active.is_empty() {
            return TaskRootClaim::No;
        }
        self.claim_method_frame_cold(params, method_code, run_code, stack_base)
    }

    #[cold]
    fn claim_method_frame_cold(
        &mut self,
        params: &[crate::ast::ParamDef],
        method_code: &CompiledCode,
        run_code: &CompiledCode,
        stack_base: usize,
    ) -> TaskRootClaim {
        self.claim_compiled_frame(
            CallKind::Method,
            params,
            method_code,
            run_code,
            stack_base,
            1,
        )
    }

    /// A compiled routine or method frame entering while a chain is active:
    /// it joins when the call site of its `kind` armed it, it is replay-safe
    /// and an `await` is reachable from it; any other such frame is a barrier.
    // Cost: O(p) plus `code_reaches_await`, p = parameters.
    fn claim_compiled_frame(
        &mut self,
        kind: CallKind,
        params: &[crate::ast::ParamDef],
        key_code: &CompiledCode,
        run_code: &CompiledCode,
        stack_base: usize,
        frames_pushed: usize,
    ) -> TaskRootClaim {
        let caller = self
            .take_armed_call(kind, frames_pushed, || true)
            .filter(|_| self.may_join_chain(params, key_code, run_code));
        if caller.is_none() {
            let frames = self.call_frames.len();
            self.async_state.task_park.active.push(ActiveFrame {
                frames,
                code: 0,
                code_addr: 0,
                routine_depth: 0,
                routine_frames: 0,
                stack_base,
                given_base: self.topic_state.inline_given_scopes.len(),
                barrier_base: 0,
                caller: None,
            });
            return TaskRootClaim::Barrier;
        }
        self.join_task_chain(code_key(key_code), run_code, stack_base, caller)
    }

    /// Whether a callee's frame (`run_code`, analysed as `key_code`) may join
    /// the active chain: it can be parked and replayed, and what the chain
    /// parks on (an `await`, or for a lazy `gather` pull a `take`) is
    /// reachable from it.
    // Cost: O(p) plus the memoized reach walk, p = parameters.
    pub(super) fn may_join_chain(
        &self,
        params: &[crate::ast::ParamDef],
        key_code: &CompiledCode,
        run_code: &CompiledCode,
    ) -> bool {
        use crate::runtime::start_task::{frame_can_replay, taking_frame_can_replay};
        if self.async_state.task_park.gather {
            taking_frame_can_replay(params, run_code) && self.code_reaches_take(key_code)
        } else {
            frame_can_replay(params, run_code) && self.code_reaches_await(key_code)
        }
    }

    /// The op a closure or routine frame's body starts at, after
    /// [`Self::claim_task_root`] or [`Self::claim_routine_frame`] answered
    /// `claim`: a resumed frame is
    /// rebuilt here. Also answers whether the frame is parkable.
    // Cost: O(1), or O(l + s) on a resume (see `restore_parked_frame`).
    #[inline]
    pub(super) fn task_frame_start(
        &mut self,
        code: &CompiledCode,
        claim: TaskRootClaim,
        saved_stack_depth: usize,
    ) -> (usize, bool) {
        match claim {
            TaskRootClaim::No | TaskRootClaim::Barrier => (0, false),
            TaskRootClaim::Fresh => (0, true),
            TaskRootClaim::Resume(frame) => (
                self.restore_parked_frame(code, frame, saved_stack_depth),
                true,
            ),
        }
    }

    /// The call site armed for a callee entered right below it, if this
    /// frame is that callee (`kind`: the kind of call op that armed it) and
    /// `can_replay`. Any callee entered takes the arm,
    /// so only the first frame a call op enters may join the chain: a
    /// builtin that calls a block again and again re-runs from its start on a
    /// resume, which is exact only while it is in its first call.
    // Cost: O(1) plus `can_replay`.
    fn take_armed_call(
        &mut self,
        kind: CallKind,
        frames_pushed: usize,
        can_replay: impl FnOnce() -> bool,
    ) -> Option<ArmedAwait> {
        let frames = self.call_frames.len();
        let park = &mut self.async_state.task_park;
        let limit = if park.gather {
            MAX_GATHER_CHAIN
        } else {
            MAX_TASK_CHAIN
        };
        let chain_full = park.active.len() >= limit;
        let mut call = park.armed_call.take().filter(|call| {
            call.call_depth + frames_pushed == frames
                && call.kind == kind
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
        let routine_depth = self.lazy_pull_routine_depth();
        let routine_frames = self.routine_stack().len();
        let code_addr = std::ptr::from_ref(code) as usize;
        let park = &mut self.async_state.task_park;
        park.active.push(ActiveFrame {
            frames,
            code: code.ops.as_ptr() as usize,
            code_addr,
            routine_depth,
            routine_frames,
            stack_base,
            given_base: self.topic_state.inline_given_scopes.len(),
            barrier_base: park.ranges - park.capable,
            caller,
        });
        match park.resume_chain.pop() {
            // The call was replayed with its own arguments, so the same body is
            // the same frame: a sub called by its name may run as a routine
            // one time and as a new `Sub` value another.
            Some(frame) if frame.key == key || frame.code == code_addr => {
                TaskRootClaim::Resume(Box::new(frame))
            }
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

    /// Rebuild a parkable frame from `frame` over the one the call just
    /// opened, and answer the instruction to continue at: the `await` or call
    /// op that parked, or the outermost loop or `try` op it parked in, which
    /// resumes from the records handed back here.
    // Cost: O(l + s), l = the frame's locals, s = its saved operand stack.
    #[cold]
    #[inline(never)]
    pub(super) fn restore_parked_frame(
        &mut self,
        code: &CompiledCode,
        frame: Box<ParkedFrame>,
        saved_stack_depth: usize,
    ) -> usize {
        let frame = *frame;
        self.locals.refill_from(&frame.locals);
        *self.locals.verdicts_mut() = frame.verdicts;
        self.stack.truncate(saved_stack_depth);
        self.stack.extend(frame.stack);
        self.topic_state
            .inline_given_scopes
            .extend(frame.inline_given_scopes);
        *self.env_mut() = frame.env;
        self.async_state.gather_for_loop_resume = frame.loop_resume;
        self.async_state.suspended_registries = frame.registries;
        self.async_state.suspended_loop_scopes = frame.loop_scopes;
        self.reinstall_frame_routines(code);
        self.resume_invocation(frame.invocation_id);
        frame.ip
    }
}

/// A routine or method frame's key in the chain: its own code.
// Cost: O(1).
pub(super) fn code_key(code: &CompiledCode) -> FrameKey {
    FrameKey::Routine(std::ptr::from_ref(code) as usize)
}

impl crate::runtime::async_state::AsyncState {
    /// The parkable frame claimed by [`Interpreter::claim_task_root`] is leaving.
    /// When it parked, its caller (if any) saves itself next, from the
    /// operand stack its call site armed.
    // Cost: O(1).
    #[cold]
    #[inline(never)]
    pub(super) fn leave_task_root(&mut self, parked: bool) {
        let park = &mut self.task_park;
        let Some(frame) = park.active.pop() else {
            return;
        };
        if parked && let Some(caller) = frame.caller {
            park.parked_stack = Some(caller.stack);
            park.parked_frame_base = caller.frame_base;
        }
    }
}
