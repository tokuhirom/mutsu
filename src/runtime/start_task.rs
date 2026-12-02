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

/// The signal the body's frame unwinds with when it parks. It never reaches
/// user code: only an `await` armed by a task-root frame (see
/// [`TaskPark::armed`]) raises it, and [`StartTask::run`] consumes it.
pub(crate) const AWAIT_PARK_SIGNAL: &str = "__mutsu_await_park__";

/// One `start` body's park/resume state on its interpreter
/// (`AsyncState::task_park`).
#[derive(Default)]
pub(crate) struct TaskPark {
    /// Set by [`StartTask::run`] for the duration of the body's call: the id
    /// of the block whose frame is the task root, and the frame to resume.
    /// The block's frame claims it on entry.
    pub(crate) root: Option<TaskRoot>,
    /// The claimed task root while its frame runs.
    pub(crate) active: Option<ActiveRoot>,
    /// Nested interpreter ranges entered and not yet left
    /// (`run_range_from`, a `given` body), and how many of them belong to a
    /// construct that can resume one of its iterations exactly (a `for` over
    /// a list or an integer range, a `try` region). An `await` may park only
    /// while every range between it and the task root is such a construct's
    /// (ADR-19820 §2).
    pub(crate) ranges: i64,
    pub(crate) capable: i64,
    /// Armed by the task-root frame's `await` call site, and taken by the
    /// first `await` builtin that runs. That one may park only if it runs at
    /// the depth recorded here, i.e. it is the call the root frame made, not
    /// one nested in a routine `await` resolved to.
    pub(crate) armed: Option<ArmedAwait>,
    /// The unresolved promise the parking `await` waits for.
    pub(crate) parked_on: Option<crate::value::SharedPromise>,
    /// The armed operand stack of the parking `await` (from the frame's base,
    /// [`Self::parked_frame_base`]). Each construct the park unwinds through
    /// splits its own part off the top into its resume record; what is left
    /// is the root frame's.
    pub(crate) parked_stack: Option<Vec<Value>>,
    pub(crate) parked_frame_base: usize,
    /// The saved frame of a body that parked.
    pub(crate) parked_frame: Option<ParkedFrame>,
}

/// See [`TaskPark::root`].
pub(crate) struct TaskRoot {
    pub(crate) sub_id: u64,
    pub(crate) resume: Option<ParkedFrame>,
}

/// See [`TaskPark::active`]: the root frame's call depth and code, and
/// `ranges - capable` when it was claimed.
#[derive(Clone, Copy)]
pub(crate) struct ActiveRoot {
    pub(crate) frames: usize,
    pub(crate) code: usize,
    pub(crate) barrier_base: i64,
}

/// See [`TaskPark::armed`].
pub(crate) struct ArmedAwait {
    pub(crate) call_depth: usize,
    /// The root frame's operand stack before the `await` op ran, arguments
    /// included, from the frame's base: resuming re-runs the op on it.
    pub(crate) stack: Vec<Value>,
    pub(crate) frame_base: usize,
}

/// A parked body's frame.
pub(crate) struct ParkedFrame {
    /// The op to continue at: the `await` call op, re-run on resume, or the
    /// outermost loop/`try` op the park unwound through, re-entered with
    /// [`Self::loop_resume`].
    pub(crate) ip: usize,
    pub(crate) locals: Vec<Value>,
    pub(crate) verdicts: crate::runtime::locals::SlotVerdicts,
    pub(crate) stack: Vec<Value>,
    pub(crate) env: crate::env::Env,
    /// The resume records of the loops and `try` regions the park unwound
    /// through (the records a lazy `gather` suspends with, ADR-19820 §2).
    pub(crate) loop_resume: Option<crate::value::ForLoopResumeState>,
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

/// Whether a block's frame can be parked and rebuilt: it calls `await`, and
/// its whole state is the instruction, the local slots, the operand stack
/// and the env. A body that keeps frame state elsewhere -- `let`/`temp`
/// saves, readonly marks, phasers, call temporaries -- runs to completion on
/// its thread, with every `await` blocking.
// Cost: O(n), n = the body's ops; settled once per code object.
pub(crate) fn body_can_park(cc: &CompiledCode) -> bool {
    *cc.task_park_shape.get_or_init(|| {
        let mut awaits = false;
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
                | OpCode::GetCallTempRaw(..) => return false,
                op if is_await_call(cc, op) => awaits = true,
                _ => {}
            }
        }
        awaits
    })
}

/// One `start` block's work: run `block` on `interp` and resolve `promise`
/// with the outcome.
pub(crate) struct StartTask {
    interp: Interpreter,
    block: Value,
    promise: crate::value::SharedPromise,
    /// The body's frame while it is parked on an `await`.
    parked: Option<ParkedFrame>,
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
            parked: None,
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
        body_can_park(cc).then_some(data.id)
    }

    /// Run the body on this worker until it finishes, and resolve the
    /// promise with its outcome; or until it parks, and hand the task to the
    /// awaited promise.
    // Cost: O(1) plus the body's run up to its next park.
    pub(crate) fn run(mut self) {
        let root = self.parkable_sub_id().map(|sub_id| TaskRoot {
            sub_id,
            resume: self.parked.take(),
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
        park.active = None;
        park.armed = None;
        park.parked_stack = None;
        let parked_on = park.parked_on.take();
        let parked_frame = park.parked_frame.take();
        match result {
            Err(e) if e.message == AWAIT_PARK_SIGNAL => match (parked_on, parked_frame) {
                (Some(on), Some(frame)) => Self {
                    interp: thread_interp,
                    block,
                    promise,
                    parked: Some(frame),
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
    fn wait_for(self, on: crate::value::SharedPromise) {
        on.on_resolve(Box::new(move |_, _, _, _| {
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
        }));
    }

    /// The body returned `result`.
    // Cost: O(1).
    fn keep(thread_interp: Interpreter, promise: &crate::value::SharedPromise, result: Value) {
        let output = std::mem::take(&mut thread_interp.output_sink_mut().output);
        let stderr = std::mem::take(&mut thread_interp.output_sink_mut().stderr_output);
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
        let output = std::mem::take(&mut thread_interp.output_sink_mut().output);
        let stderr = std::mem::take(&mut thread_interp.output_sink_mut().stderr_output);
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
            let handler_interp = thread_interp.clone_for_thread();
            let ex_val = error_val;
            // Pooled (ADR-0020 slice 3): short one-shot callback.
            crate::runtime::worker_pool::submit(move || {
                let mut handler_interp = handler_interp;
                let _ = handler_interp.call_value(handler, vec![ex_val]);
            });
        }
    }
}
