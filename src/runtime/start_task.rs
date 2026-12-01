//! A `start` block's pool task, as a value (ADR-17790).
//!
//! `start { ... }` / `Promise.start` submit one [`StartTask`] to the worker
//! pool. The task owns everything its body needs between steps -- the
//! block's own `Interpreter`, the block and the promise the outcome
//! resolves -- so a step is a plain method call on a value rather than a
//! closure capturing locals. That is the shape a task needs once a step can
//! end with the body parked on an unresolved `await` and continue later on
//! another worker: the parked state is the task value itself.
//!
//! This module currently runs the body to completion in one step.

use super::*;

/// One `start` block's work: run `block` on `interp` and resolve `promise`
/// with the outcome.
pub(crate) struct StartTask {
    interp: Interpreter,
    block: Value,
    promise: crate::value::SharedPromise,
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
        }
    }

    /// Run the body on this worker and resolve the promise with its outcome.
    // Cost: O(1) plus the body.
    pub(crate) fn run(self) {
        let Self {
            interp: mut thread_interp,
            block,
            promise,
        } = self;
        // CP-3 collapse: the thread's cloned Interpreter *is* the VM -- run the
        // block on it directly instead of wrapping it in a sub-VM.
        let forked_with = thread_interp.adopt_worker_warm_caches();
        promise.set_thread_id(crate::runtime::current_mutsu_thread_id());
        // Worker bodies run via `call_value` without the main thread's
        // `run_top` panic boundary, so guard them here: a Rust panic in user
        // code becomes a catchable broken-Promise error (X::AdHoc) instead of
        // silently killing the thread (hanging `await`) or aborting the
        // process.
        let result = crate::vm::guard_worker_panic(|| thread_interp.call_value(block, vec![]));
        thread_interp.leave_worker_warm_caches(forked_with);
        match result {
            Ok(result) => Self::keep(thread_interp, &promise, result),
            Err(e) => Self::break_with(thread_interp, &promise, e),
        }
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
