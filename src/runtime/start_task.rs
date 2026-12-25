//! A `start` block's pool task, as a value (ADR-17790).
//!
//! `start { ... }` / `Promise.start` submit one [`StartTask`] to the worker
//! pool. The task owns everything its body needs between steps: the block's
//! own `Interpreter`, the block, the promise the outcome resolves, and, while
//! the body is parked, the body's saved frame.
//!
//! **Parking (ADR-17790 stage 1).** When the body's own frame -- not a loop,
//! `try` or block inside it, and not a routine it called -- reaches an
//! `await` on a promise that is still unresolved, the body does not block its
//! thread. It saves its frame ([`ParkedFrame`]: the instruction, the frame's
//! local slots, its operand stack and its env), returns, and the worker takes
//! other work. The awaited promise's resolution submits the task again, on
//! whichever worker is free, and the body's frame is rebuilt from the saved
//! state and re-runs the `await`, which now finds the promise resolved.
//! Everywhere else an `await` blocks as before (ADR-17790 §5: the blocking
//! fallback).

use super::*;
use crate::opcode::{CompiledCode, OpCode};
pub(crate) use mutsu_core::value::{FrameKey, ParkedFrame};

/// The signal the body's frame unwinds with when it parks. It never reaches
/// user code: only an `await` armed by a task-root frame (see
/// [`TaskPark::armed`]) raises it, and [`StartTask::run`] consumes it.
pub(crate) const AWAIT_PARK_SIGNAL: &str = "__mutsu_await_park__";

/// One `start` body's park/resume state on its interpreter
/// (`AsyncState::task_park`).
#[derive(Default)]
pub(crate) struct TaskPark {
    /// The chain belongs to a lazy pull of a `gather` (its body is the root),
    /// not to a `start` task: a `take` parks it, an `await` never does.
    pub(crate) gather: bool,
    /// Set by [`StartTask::run`] for the duration of the body's call: the id
    /// of the block whose frame is the task root, and the chain of frames to
    /// resume. The block's frame claims it on entry.
    pub(crate) root: Option<TaskRoot>,
    /// The parkable frames running now, outermost (the task root) first: the
    /// root, and each frame it called from a parkable call site whose callee
    /// is replay-safe (ADR-19820 §5).
    pub(crate) active: Vec<ActiveFrame>,
    /// The saved frames a resume still has to rebuild, innermost first: each
    /// frame entered along the replayed chain pops the last one.
    pub(crate) resume_chain: Vec<ParkedFrame>,
    /// Nested interpreter ranges entered and not yet left
    /// (`run_range_from`, a `given` body), and how many of them belong to a
    /// construct that can resume one of its iterations exactly (a `for` over
    /// a list or an integer range, a `try` region). An `await` may park only
    /// while every range between it and its parkable frame is such a
    /// construct's (ADR-19820 §2).
    pub(crate) ranges: i64,
    pub(crate) capable: i64,
    /// Armed by a parkable frame's `await` call site, and taken by the first
    /// `await` builtin that runs. That one may park only if it runs at the
    /// depth recorded here, i.e. it is the call the frame made, not one nested
    /// in a routine `await` resolved to.
    pub(crate) armed: Option<ArmedAwait>,
    /// Armed by a parkable frame's closure or routine call site: the frame's
    /// operand stack before the call, arguments included. A replay-safe
    /// closure or routine entered right below it joins the chain and keeps it, to hand back to
    /// its caller if it parks (ADR-19820 §5).
    pub(crate) armed_call: Option<ArmedAwait>,
    /// The operand-stack snapshot of [`Self::armed_call`], kept here rather
    /// than in it: the buffer is reused from one armed call to the next, and
    /// moved into the arm only when a callee joins the chain, so a parkable
    /// frame's call that joins nothing allocates nothing.
    pub(crate) arm_scratch: Vec<Value>,
    /// The unresolved promise the parking `await` waits for.
    pub(crate) parked_on: Option<crate::value::SharedPromise>,
    /// The armed operand stack of the frame now saving itself (from the
    /// frame's base, [`Self::parked_frame_base`]): the `await`'s, then each
    /// caller's call-site snapshot. Each construct the park unwinds through
    /// splits its own part off the top into its resume record; what is left
    /// is the frame's.
    pub(crate) parked_stack: Option<Vec<Value>>,
    pub(crate) parked_frame_base: usize,
    /// The frames a park saved, innermost first.
    pub(crate) parked_frames: Vec<ParkedFrame>,
}

/// See [`TaskPark::root`].
pub(crate) struct TaskRoot {
    pub(crate) sub_id: u64,
    /// Innermost first (see [`TaskPark::resume_chain`]).
    pub(crate) resume: Vec<ParkedFrame>,
}

/// See [`TaskPark::active`]: a parkable frame's call depth, code and stack
/// base, `ranges - capable` when it was entered, and, for a frame its caller
/// entered from a parkable call site, that call site's operand stack.
pub(crate) struct ActiveFrame {
    pub(crate) frames: usize,
    /// The frame's code; 0 for a barrier: a frame entered while the chain
    /// is active that did not join it. A routine's light call paths push no
    /// call frame, so without it a recursive call of the routine that did
    /// not join would look like the frame that did.
    pub(crate) code: usize,
    /// The address of the frame's `CompiledCode` (`Interpreter::current_code`
    /// while the frame itself runs), and the depth of user routine frames
    /// inside it: what a `take` compares to tell whether this frame made it.
    pub(crate) code_addr: usize,
    pub(crate) routine_depth: usize,
    /// How many routine frames there were when the frame joined, its own last.
    pub(crate) routine_frames: usize,
    /// Where the frame's operand stack starts.
    pub(crate) stack_base: usize,
    /// Depth of the caller's inline given scopes on frame entry.
    pub(crate) given_base: usize,
    pub(crate) barrier_base: i64,
    pub(crate) caller: Option<ArmedAwait>,
}

/// See [`TaskPark::armed`] and [`TaskPark::armed_call`].
pub(crate) struct ArmedAwait {
    pub(crate) call_depth: usize,
    /// The frame's operand stack before the op ran, arguments included, from
    /// the frame's base: resuming re-runs the op on it.
    pub(crate) stack: Vec<Value>,
    pub(crate) frame_base: usize,
    /// Which kind of call op armed it, so only that kind of callee may claim
    /// it. A closure a builtin calls on a routine or method call's behalf
    /// (`map`'s block) is entered at the same depth, and must not.
    pub(crate) kind: CallKind,
    /// The routine a [`CallKind::Routine`] op names. The name may run as a
    /// `Sub` value, a closure frame then: a sub a parked frame declared is
    /// reached through its `&name` once the frame is resumed.
    pub(crate) routine: Option<crate::symbol::Symbol>,
}

/// The kind of call op an [`ArmedAwait`] came from, and the kind of frame
/// that may claim it.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum CallKind {
    /// `CallOnValue` / `CallOnCodeVar`: a closure.
    Closure,
    /// `CallFunc` / `CallFuncNamed`: a compiled routine.
    Routine,
    /// `CallMethod` / `CallMethodMut`: a compiled method.
    Method,
}

/// Whether `op` is a call of the `await` routine.
// Cost: O(1).
pub(crate) fn is_await_call(cc: &CompiledCode, op: &OpCode) -> bool {
    matches!(op, OpCode::CallFunc { name_idx, .. }
        if cc.constants.get(*name_idx as usize).and_then(Value::as_str) == Some("await"))
}

/// Whether `op` is a call of `take` / `take-rw` (the expression form; the
/// statement form is `OpCode::Take`).
// Cost: O(1).
pub(crate) fn is_take_call(cc: &CompiledCode, op: &OpCode) -> bool {
    matches!(op, OpCode::CallFunc { name_idx, .. }
        if matches!(cc.constants.get(*name_idx as usize).and_then(Value::as_str),
            Some("take" | "take-rw")))
}

/// Whether `op` itself takes: the `take` statement, a `take` call or the
/// `.take` method.
// Cost: O(1).
pub(crate) fn takes(cc: &CompiledCode, op: &OpCode) -> bool {
    match op {
        OpCode::Take | OpCode::TakeLoopValue => true,
        OpCode::CallMethod { name_idx, .. } | OpCode::CallMethodMut { name_idx, .. } => {
            cc.constants.get(*name_idx as usize).and_then(Value::as_str) == Some("take")
        }
        op => is_take_call(cc, op),
    }
}

/// Whether a block `cc` makes takes, itself or in a block of its own.
// Cost: O(n) over the ops of the nested blocks, once per code object.
fn blocks_take(cc: &CompiledCode) -> bool {
    cc.closure_compiled_codes
        .iter()
        .any(|block| park_shape(block) & ParkShape::TAKES != 0)
}

/// `CompiledCode::task_park_shape` bits.
pub(crate) struct ParkShape;

impl ParkShape {
    pub(crate) const PARKABLE: u8 = 1;
    pub(crate) const AWAITS: u8 = 2;
    pub(crate) const CALLS_CLOSURES: u8 = 4;
    pub(crate) const CALLS_ROUTINES: u8 = 8;
    pub(crate) const CALLS_METHODS: u8 = 16;
    pub(crate) const TAKES: u8 = 32;
}

/// A block's park shape, settled once per code object. The frame can be
/// parked and rebuilt when its whole state is the instruction, the local
/// slots, the operand stack and the env: no `let`/`temp` saves, readonly
/// marks, phasers or call temporaries. A frame that keeps state elsewhere
/// runs to completion on its thread, with every `await` under it blocking.
// Cost: O(n), n = the body's ops, once per code object; O(1) after.
pub(crate) fn park_shape(cc: &CompiledCode) -> u8 {
    *cc.task_park_shape.get_or_init(|| {
        let mut shape = ParkShape::PARKABLE;
        for op in cc.ops.iter() {
            match op {
                OpCode::LetSave { .. }
                | OpCode::LetSaveElem { .. }
                | OpCode::LetSaveElemVivified { .. }
                | OpCode::LetBlock { .. }
                | OpCode::MarkVarReadonly(..)
                | OpCode::CheckPhaser { .. }
                | OpCode::CheckPhaserStart { .. }
                | OpCode::CheckPhaserEnd
                | OpCode::LeaveGuard { .. }
                | OpCode::FirstPhaser { .. }
                | OpCode::PhaserEnd { .. }
                | OpCode::SetCallTemp(..)
                | OpCode::GetCallTempRaw(..) => return 0,
                OpCode::CallOnValue { .. } | OpCode::CallOnCodeVar { .. } => {
                    shape |= ParkShape::CALLS_CLOSURES;
                }
                op if is_await_call(cc, op) => shape |= ParkShape::AWAITS,
                op if takes(cc, op) => shape |= ParkShape::TAKES,
                OpCode::CallMethod { .. } | OpCode::CallMethodMut { .. } => {
                    shape |= ParkShape::CALLS_METHODS;
                }
                OpCode::CallFunc { name_idx, .. } | OpCode::CallFuncNamed { name_idx, .. }
                    if cc
                        .constants
                        .get(*name_idx as usize)
                        .and_then(Value::as_str)
                        .is_some_and(|name| {
                            !crate::builtin_functions::is_builtin_function(name)
                        }) =>
                {
                    shape |= ParkShape::CALLS_ROUTINES;
                }
                _ => {}
            }
        }
        // A `take` in a block this body makes (`.map({ take $_ })`): the block
        // takes for the `gather` this body runs under.
        if blocks_take(cc) {
            shape |= ParkShape::TAKES;
        }
        shape
    })
}

/// Whether a `start` body may be a task root: its frame can park, and it
/// awaits, or calls a closure, a routine or a method that might. (A call of a name the
/// builtin table knows is not counted: a parkable root's ranges stay out of
/// the JIT, which a body that only calls builtins would pay for nothing.)
// Cost: O(1) after the first call per code object.
pub(crate) fn body_can_park(cc: &CompiledCode) -> bool {
    let shape = park_shape(cc);
    shape & ParkShape::PARKABLE != 0
        && shape
            & (ParkShape::AWAITS
                | ParkShape::CALLS_CLOSURES
                | ParkShape::CALLS_ROUTINES
                | ParkShape::CALLS_METHODS)
            != 0
}

/// Whether a closure or routine a parkable frame calls may join the replayed
/// chain (ADR-19820 §5.3): its frame can park and has something to park on
/// (an `await`, or a call that may reach one: a frame that cannot keeps the
/// JIT), and re-running its prologue (binding `params`) on a resume is
/// unobservable. That holds when no parameter has a default other
/// than a literal, a `where` clause, a sub-signature, a shape or a trait with
/// an argument -- each of which could run code at binding time. (Phasers,
/// `ENTER` and `FIRST` included, already fail the park shape.)
// Cost: O(1) after the first call per code object, plus O(p), p = parameters.
pub(crate) fn frame_can_replay(params: &[crate::ast::ParamDef], cc: &CompiledCode) -> bool {
    body_can_park(cc) && params_can_replay(params)
}

/// Whether binding `params` again on a resume is unobservable (see
/// [`frame_can_replay`]).
// Cost: O(p), p = parameters.
fn params_can_replay(params: &[crate::ast::ParamDef]) -> bool {
    params.iter().all(|pd| {
        matches!(
            pd.default,
            None | Some(crate::ast::Expr::Literal(_) | crate::ast::Expr::LiteralSrc(..))
        ) && pd.where_constraint.is_none()
            && pd.code_signature.is_none()
            && binds_without_side_effect(pd)
    })
}

/// Whether a routine a `gather` body calls may join the pull's chain
/// (#23779), as [`frame_can_replay`] says for an `await`. More parameters
/// qualify: without the chain a `take` in an endless loop never returns, so a
/// default that only computes is evaluated again, and so is a `where` clause,
/// which a multi dispatch already runs any number of times.
// Cost: O(1) after the first call per code object, plus O(p + d), p =
// parameters, d = nodes of their defaults.
pub(crate) fn taking_frame_can_replay(
    params: &[crate::ast::ParamDef],
    cc: &CompiledCode,
) -> bool {
    park_shape(cc) & ParkShape::PARKABLE != 0
        && params.iter().all(|pd| {
            pd.default
                .as_ref()
                .is_none_or(crate::ast::default_is_replayable)
                && binds_without_side_effect(pd)
        })
}

/// The part both replay rules share: no sub-signature (it may use up a Seq),
/// shape or trait with an argument.
// Cost: O(1).
fn binds_without_side_effect(pd: &crate::ast::ParamDef) -> bool {
    pd.sub_signature.is_none()
        && pd.outer_sub_signature.is_none()
        && pd.shape_constraints.is_none()
        && pd.trait_args.is_empty()
}

impl crate::value::promise_wake::TracedWaiter for StartTask {
    /// The handles the parked frames own outright: their local slots, saved
    /// operand stacks and loop resume records (iteration items and
    /// body-relative stacks), and the task's own handle on its block. The
    /// task's interpreter, each frame's env and a lazy gather's list are not
    /// reported: they may share structure with other threads, and a handle
    /// left out only keeps its node alive (see the trait).
    // Cost: O(n), n = local slots, stack values and resume-record values of
    // the parked frames.
    fn trace(&self, visit: &mut dyn FnMut(&crate::gc::ErasedGc)) {
        self.block.gc_trace(visit);
        for frame in &self.parked {
            for value in frame.locals.iter().chain(&frame.stack) {
                value.gc_trace(visit);
            }
            let mut resume = frame.loop_resume.as_ref();
            while let Some(state) = resume {
                match state {
                    crate::value::ForLoopResumeState::List {
                        items,
                        live,
                        body_stack,
                        collected,
                        ..
                    } => {
                        for value in items.iter().chain(live).chain(body_stack).chain(collected) {
                            value.gc_trace(visit);
                        }
                    }
                    crate::value::ForLoopResumeState::IntRange { body_stack, .. } => {
                        for value in body_stack {
                            value.gc_trace(visit);
                        }
                    }
                    crate::value::ForLoopResumeState::TryCatch {
                        body_stack, kept, ..
                    } => {
                        for value in body_stack.iter().chain(kept.values()) {
                            value.gc_trace(visit);
                        }
                    }
                    _ => {}
                }
                resume = state.inner_state();
            }
        }
    }

    // Cost: O(1).
    fn into_waiter(self: Box<Self>) -> crate::value::PromiseWaiter {
        Box::new(move |_, _, _, _| {
            let promise = self.promise.clone();
            crate::runtime::worker_pool::submit_or_reject(
                move || self.run(),
                move |err| {
                    let error_val = err
                        .to_runtime_error()
                        .exception
                        .map(|ex| *ex)
                        .unwrap_or_else(|| Value::str(err.message()));
                    promise.break_with(error_val, String::new(), String::new());
                },
            );
        })
    }
}

/// One `start` block's work: run `block` on `interp` and resolve `promise`
/// with the outcome.
pub(crate) struct StartTask {
    interp: Interpreter,
    block: Value,
    promise: crate::value::SharedPromise,
    /// The body's chain of frames while it is parked on an `await`,
    /// innermost first.
    parked: Vec<ParkedFrame>,
}

impl StartTask {
    pub(crate) fn new(
        interp: Interpreter,
        block: Value,
        promise: crate::value::SharedPromise,
    ) -> Self {
        Self {
            interp,
            block,
            promise,
            parked: Vec::new(),
        }
    }

    /// The block's code id when its frame may park (see [`body_can_park`]).
    // Cost: O(1) after the first call per code object.
    fn parkable_sub_id(&self) -> Option<u64> {
        if !crate::runtime::worker_pool::can_park_tasks() {
            return None;
        }
        let ValueView::Sub(data) = self.block.view() else {
            return None;
        };
        let cc = data.compiled_code.as_ref()?;
        (body_can_park(cc) && self.interp.code_reaches_await(cc)).then_some(data.id)
    }

    /// Run the body on this worker until it finishes, and resolve the
    /// promise with its outcome; or until it parks, and hand the task to the
    /// awaited promise.
    // Cost: O(1) plus the body's run up to its next park.
    pub(crate) fn run(mut self) {
        let root = self.parkable_sub_id().map(|sub_id| TaskRoot {
            sub_id,
            resume: std::mem::take(&mut self.parked),
        });
        let Self {
            interp: mut thread_interp,
            block,
            promise,
            ..
        } = self;
        thread_interp.async_state.task_park.root = root;
        // CP-3 collapse: the thread's cloned Interpreter *is* the VM -- run the
        // block on it directly instead of wrapping it in a sub-VM.
        let forked_with = thread_interp.adopt_worker_warm_caches();
        promise.set_thread_id(crate::runtime::current_mutsu_thread_id());
        // Worker bodies run via `call_value` without the main thread's
        // `run_top` panic boundary, so guard them here: a Rust panic in user
        // code becomes a catchable broken-Promise error (X::AdHoc) instead of
        // silently killing the thread (hanging `await`) or aborting the
        // process.
        let result =
            crate::vm::guard_worker_panic(|| thread_interp.call_value(block.clone(), vec![]));
        thread_interp.leave_worker_warm_caches(forked_with);
        let park = &mut thread_interp.async_state.task_park;
        park.root = None;
        park.active.clear();
        park.resume_chain.clear();
        park.armed = None;
        park.armed_call = None;
        park.arm_scratch.clear();
        park.parked_stack = None;
        let parked_on = park.parked_on.take();
        let parked_frames = std::mem::take(&mut park.parked_frames);
        match result {
            Err(e) if e.message == AWAIT_PARK_SIGNAL => match parked_on {
                Some(on) if !parked_frames.is_empty() => Self {
                    interp: thread_interp,
                    block,
                    promise,
                    parked: parked_frames,
                }
                .wait_for(on),
                // A park the root frame did not record cannot be resumed.
                _ => Self::break_with(
                    thread_interp,
                    &promise,
                    RuntimeError::new("internal error: an await parked without its frame"),
                ),
            },
            Ok(result) => Self::keep(thread_interp, &promise, result),
            Err(e) => Self::break_with(thread_interp, &promise, e),
        }
    }

    /// Hand the parked task to `on`: its resolution submits the task again,
    /// through the promise's own subscriber queue (ADR-0105 D2), so it
    /// resumes in the order every other subscriber is woken. A resolution
    /// that already happened submits it at once.
    // Cost: O(1).
    ///
    /// The task is queued as a traced subscriber: a promise reachable only
    /// from the parked frame is a cycle the collector can then reclaim,
    /// task and all (#19819).
    fn wait_for(self, on: crate::value::SharedPromise) {
        on.on_resolve_traced(Box::new(self));
    }

    /// The body returned `result`.
    // Cost: O(1).
    fn keep(thread_interp: Interpreter, promise: &crate::value::SharedPromise, result: Value) {
        let output = std::mem::take(&mut thread_interp.io.output_sink_mut().output);
        let stderr = std::mem::take(&mut thread_interp.io.output_sink_mut().stderr_output);
        // Release the worker's own references (frames, registers, lexicals)
        // before the awaiter can see the result: dropped after `keep`, they
        // could be the last references to it, and its DESTROYs would then be
        // queued on this worker instead of the awaiter (#19546).
        drop(thread_interp);
        promise.keep(result, output, stderr);
    }

    /// The body died of `e`.
    // Cost: O(1), plus the uncaught handler's submission.
    fn break_with(
        mut thread_interp: Interpreter,
        promise: &crate::value::SharedPromise,
        e: RuntimeError,
    ) {
        let output = std::mem::take(&mut thread_interp.io.output_sink_mut().output);
        let stderr = std::mem::take(&mut thread_interp.io.output_sink_mut().stderr_output);
        let error_val = if let Some(ex) = e.exception {
            *ex
        } else {
            Value::str(e.message.into_owned())
        };
        promise.break_with(error_val.clone(), output, stderr);
        // Already sunk and unobserved: the program dies of it now, from this
        // worker (#9767). A user `uncaught_handler` replaces that default
        // below.
        if crate::runtime::native_methods::state_scheduler::get_uncaught_handler().is_none()
            && let Some(unhandled) = promise.take_unhandled_break()
        {
            let _ = thread_interp.die_of_unhandled_break(unhandled);
        }
        // Call uncaught_handler if set, running in a helper thread so we don't
        // block the promise thread.
        if let Some(handler) = crate::runtime::native_methods::state_scheduler::get_uncaught_handler()
        {
            let ex_val = error_val;
            // Pooled (ADR-0020 slice 3): short one-shot callback.
            thread_interp.cue_on_worker(move |mut handler_interp| {
                let _ = handler_interp.call_value(handler, vec![ex_val]);
            });
        }
    }
}
