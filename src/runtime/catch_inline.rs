//! ADR-0072: running a resume-capable `CATCH` handler INLINE at the throw site.
//!
//! mutsu's VM recurses on the Rust stack for every call, so by the time a `die`
//! raised inside a nested sub reaches the region that owns the `CATCH`, every
//! frame between the throw and the handler has already been popped by `?`. There
//! is nothing left to resume into, which is why `resume_ip` is deliberately
//! frame-local (`take_resume_ip_for`) and why `.resume` only ever worked when the
//! throw and the handler shared one `CompiledCode`.
//!
//! Rakudo does not save a continuation either: it runs the handler in the dynamic
//! scope of the throw, *before* unwinding, so `.resume` is nothing more than the
//! handler returning and the `die` evaluating to `Any`. This module implements
//! that for `CATCH`, mirroring what `try_control_inline` has done for
//! `CONTROL`/`warn` since the cross-frame resumable-warn work.
//!
//! A handler that runs inline and does *not* resume still has to transfer control
//! to the end of its own block, which does require unwinding — so the throw site
//! returns the exception tagged with the region's token and the handler's
//! verdict, and `dispatch_to_catch_handler` recognises its own token and applies
//! the verdict rather than running the handler a second time.

use super::*;
use super::control_state::catch_token_beside;
use crate::value::{CatchInlinePayload, CatchInlineVerdict};

/// Verdict token stamped on an exception a cue's `:catch` already handled at
/// the throw site, so the cue does not call it a second time on unwind.
pub(crate) const CUE_CATCH_TOKEN: u64 = u64::MAX;

impl Interpreter {
    /// Whether `err` is an ordinary (catchable) exception rather than a control
    /// signal. Control signals — `return`, `last`, `next`, `warn`, `take`, `fail`,
    /// `succeed` — have their own routing and must never be diverted into a CATCH
    /// handler here.
    pub(crate) fn is_inline_catchable(err: &RuntimeError) -> bool {
        err.control.is_none()
            && err.return_value.is_none()
            && !err.is_leave
            // A `start` body parking at an `await` (ADR-17790) and a lazy
            // `gather` stopping at a `take` are suspensions, not exceptions:
            // no CATCH may see them.
            && !Self::is_await_park(err)
            && err.message != Self::LAZY_GATHER_TAKE_LIMIT_SIGNAL
    }

    /// Whether the method named by `name_idx` is a *resumable throw site* — a
    /// `.throw`, which raises a brand-new exception and so resumes at its own
    /// call site. Deliberately NOT `.rethrow`: that re-raises an exception whose
    /// original throw point is already gone, so resuming it at the `.rethrow`
    /// would resume somewhere rakudo does not (ADR-0072 Slice 2).
    pub(crate) fn method_name_is_resumable_throw(
        &self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> bool {
        code.constants
            .get(name_idx as usize)
            .and_then(Value::as_str)
            .is_some_and(|s| s == "throw")
    }

    /// ADR-0072 throw-site hook. Runs the active regions' `CATCH` handlers
    /// inline, innermost first, in the dynamic scope of the throw (Slices 2-3),
    /// and reports what to do next:
    ///
    /// - `Ok(value)` — a handler called `.resume`; the throw expression yields
    ///   `value` (`Any`) and the throwing frame continues, all Rust frames intact.
    /// - `Err(e)` — the exception has to unwind. When a handler already ran, `e`
    ///   carries a verdict stamp: the stamping region applies it without running
    ///   its handler again, and every region nested inside it (a larger token)
    ///   declines on the way out, because its handler ran too.
    ///
    /// Each handler runs with only the regions outside it registered, so a
    /// `die` inside it goes outward rather than back into itself. A handler
    /// that matches nothing, or re-throws an ordinary exception (`.rethrow`),
    /// passes it on to the next outer handler, still at the throw site — which
    /// is what lets an outer `.resume` reach the original `die` (row 13). The
    /// chain stops at a region that cannot run inline (a `try` with no `CATCH`,
    /// or one installed by the throwing code object itself); that region and
    /// everything outside it then see the exception by unwinding, as before.
    pub(crate) fn try_catch_inline(&mut self, err: RuntimeError) -> Result<Value, RuntimeError> {
        if !Self::is_inline_catchable(&err) || err.catch_inline_verdict().is_some() {
            return Err(err);
        }
        let mut err = err;
        // The outermost region whose handler ran without ending the chain, and
        // how it disposed of the exception. Stamped onto the error if the chain
        // falls back to unwinding, so those handlers do not run a second time.
        let mut passed: Option<(u64, CatchInlineVerdict)> = None;
        let mut idx = self.control.catch_handlers.len();
        let mut exhausted = true;
        while idx > 0 {
            if self.async_state.gather_suspend_pending && idx <= self.gather_catch_floor() {
                exhausted = false;
                break;
            }
            idx -= 1;
            let entry = &self.control.catch_handlers[idx];
            // What a `CONTROL` block threw is not for the `CATCH` beside it.
            if entry.handler.is_some()
                && err
                    .raised_by_control()
                    .is_some_and(|control| catch_token_beside(control) == entry.token)
            {
                continue;
            }
            let Some(handler) = entry.handler.as_ref() else {
                exhausted = false;
                break;
            };
            // A throw in the activation that installed the region runs the
            // handler against the live `self.locals`: its bytecode addresses
            // exactly those slots. Any other frame gets an env reconstruction
            // of the installing frame (`enter_installing_frame`).
            // A region a suspended run installed (ADR-19969) is never the
            // executing frame: the nested run pushed a frame of its own.
            let level = entry.nesting_level;
            let same_frame = level == self.control.nested_run_frames.len()
                && entry.installing_code == self.current_code
                && entry.installing_base == self.locals.base();
            let token = entry.token;
            let return_target = entry.return_target;
            let installing_base = entry.installing_base;
            let installing_call_depth = entry.installing_call_depth;
            let installing_scope = entry.installing_scope.clone();
            let routine_depth = entry.installing_routine_depth;
            let method_depth = entry.installing_method_depth;
            let installing_package = entry.installing_package;
            let installing_readonly_journal = entry.installing_readonly_journal;
            let code = handler.code.clone();
            let catch_begin = handler.catch_begin;
            let control_begin = handler.control_begin;
            let fns = handler.compiled_fns.clone();
            let inner = self.control.catch_handlers.split_off(idx);
            // The handler's own block's `CONTROL` does not see its signals.
            let own_control = self.control.take_control_of_catch(token);
            let throw_package = self.current_package_sym();
            let routine_len = self.routine_stack.len();
            // Whether the throw is in the installing routine itself. A TRIR
            // callee runs on its caller's slots and leaves `current_code`
            // alone, so it passes for the installing frame above; only its
            // routine-stack entry tells it apart. A `return` or `fail` the
            // handler raises has to pass that callee's boundary too (#23050).
            let same_routine = same_frame && routine_len <= routine_depth;
            let method_tail = if same_frame {
                None
            } else {
                if routine_depth > 0 && routine_len > routine_depth {
                    let mut frame = self.routine_stack[routine_depth - 1];
                    // The frame at the installing depth is often the `try`
                    // block's own, which carries no `def_file`. Left bare, the
                    // executing-unit walk skips it and lands on the dying
                    // routine's frames, so the handler resolved its imports
                    // against the throw site's compunit (`Unknown function`).
                    // Stamp the installing unit's file from the nearest
                    // enclosing frame that has one.
                    if frame.def_file.is_none() {
                        frame.def_file = self.routine_stack[..routine_depth]
                            .iter()
                            .rev()
                            .find_map(|f| f.def_file);
                    }
                    self.routine_stack.push_copy_with_visible_record(frame);
                }
                (self.types.method_class_stack.len() > method_depth)
                    .then(|| self.types.method_class_stack.split_off(method_depth))
            };
            if installing_package != throw_package {
                self.set_current_package_sym(installing_package);
            }
            let readonly = self.lexicals.enter_handler_readonly_state(installing_readonly_journal);
            let parked = self.enter_nesting_level(level);
            let outcome = self.run_catch_handler_inline(
                &code,
                (catch_begin, control_begin),
                (same_frame, installing_base, installing_call_depth),
                installing_scope.as_ref(),
                &fns,
                err,
            );
            if let Some(parked) = parked {
                self.leave_nesting_level(parked);
            }
            if let Some(saved) = readonly {
                self.lexicals.leave_handler_readonly_state(saved);
            }
            self.control.catch_handlers.extend(inner);
            self.control.put_control_handler(own_control);
            self.routine_stack.truncate(routine_len);
            if let Some(tail) = method_tail {
                self.types.method_class_stack.truncate(method_depth);
                self.types.method_class_stack.extend(tail);
            }
            if installing_package != throw_package {
                self.set_current_package_sym(throw_package);
            }
            match outcome {
                CatchRunOutcome::Resumed(caught) => {
                    self.publish_caught(caught, (level, installing_base, installing_call_depth), (token, same_routine));
                    self.async_state.gather_resumed_in_place = self.async_state.gather_suspend_pending;
                    return Ok(Value::package(crate::symbol::wk::any()));
                }
                CatchRunOutcome::Handled(mut e, value, caught) => {
                    self.publish_caught(caught, (level, installing_base, installing_call_depth), (token, same_routine));
                    e.set_catch_inline_verdict(Some((token, CatchInlineVerdict::Handled)));
                    e.set_catch_inline_payload(value.map(CatchInlinePayload::Value));
                    return Err(e);
                }
                CatchRunOutcome::Declined(e) => {
                    passed = Some((token, CatchInlineVerdict::Unhandled));
                    err = e;
                }
                // A `die` inside the handler already offered its exception to
                // the outer handlers at its own throw site, and one of them
                // stamped it: it belongs to that region now.
                CatchRunOutcome::Raised(e, _) if e.catch_inline_verdict().is_some() => {
                    return Err(e);
                }
                CatchRunOutcome::Raised(e, _) if Self::is_inline_catchable(&e) => {
                    passed = Some((token, CatchInlineVerdict::Rethrown));
                    err = e;
                }
                // A control signal (`return`, `next`, ...) is raised from here,
                // on top of the stack, exactly as rakudo raises it: a `next` in
                // a handler reaches the loop innermost at the *throw*.
                // A `return` still targets the routine that installed the
                // handler, not the first routine it meets on the way out.
                CatchRunOutcome::Raised(mut signal, caught) => {
                    // A `fail` in the handler leaves the routine that installed
                    // it too, not the first routine between it and the throw
                    // (`thrower` in `map({ thrower() })`), which would answer
                    // the Failure as its own value and resume the dying code.
                    if signal.is_fail()
                        && signal.fail_target().is_none()
                        && !same_routine
                        && return_target.is_some()
                    {
                        signal.set_fail_target(return_target);
                    }
                    if signal.is_return()
                        && signal.return_target().is_none()
                        && !same_routine
                    {
                        signal.set_return_target(return_target);
                    }
                    // A `fail` likewise leaves the routine that installed
                    // the handler: unstamped, the first routine on the way
                    // out (the dying method) turned it into its own Failure.
                    if signal.is_fail()
                        && signal.fail_target().is_none()
                        && !same_routine
                    {
                        signal.set_fail_target(return_target);
                    }
                    signal.set_raised_by_catch(Some(token));
                    self.control.leave_caught(token, caught);
                    if signal.is_return() && !same_routine && signal.catch_return_depth().is_none() {
                        signal.set_catch_return_depth(Some(routine_depth));
                    }
                    return Err(signal);
                }
            }
        }
        // No region took it: a `$*SCHEDULER.cue(:catch)` task is the outermost
        // handler, run here in the dynamic scope of the throw so its `.resume`
        // continues the dying code (rakudo parity).
        if exhausted && let Some(catch) = self.control.cue_catch.last().cloned() {
            let exception = err.exception_value_with_backtrace(|| {
                err.backtrace()
                    .map(|bt| Self::backtrace_value_from_string_with_runtime(bt, true))
            });
            let outer = std::mem::take(&mut self.control.cue_catch);
            self.control.handled_exceptions.push(exception.clone());
            let result = self.call_sub_value(catch, vec![exception]);
            self.control.handled_exceptions.pop();
            self.control.cue_catch = outer;
            match result {
                Err(ce) if ce.is_resume() => return Ok(Value::package(crate::symbol::wk::any())),
                _ => {
                    err.set_catch_inline_verdict(Some((CUE_CATCH_TOKEN, CatchInlineVerdict::Handled)));
                    return Err(err);
                }
            }
        }
        if passed.is_some() {
            err.set_catch_inline_verdict(passed);
        }
        Err(err)
    }

    /// How many of the active `CATCH` handlers are those of the code that pulls
    /// the running gather. Once a handler took what the pull asked for, rakudo
    /// stops at that `take` and the body dies in the next pull, so they do not
    /// see its exception now (`GatherCoroutineState::dies_with`).
    // Cost: O(1).
    fn gather_catch_floor(&self) -> usize {
        self.async_state
            .gathers
            .last()
            .map_or(0, |gather| gather.puller.catch_handlers)
    }

    /// Leave a handled or resumed exception in the `$!` of the scope that
    /// installed the handler of region `token`, as rakudo's `try` does
    /// (#12904), and of the throwing block when it is a block of the same
    /// routine. A routine in between keeps its own `$!`. An activation whose
    /// environment no call frame holds gets it from the block it runs, and when
    /// the region ends.
    // Cost: O(d + h + l), d = as `Env::assign_error_var`, h = hooks running at
    // once, l = nested runs above the region's level.
    fn publish_caught(
        &mut self,
        caught: Value,
        (level, base, depth): (usize, usize, usize),
        (token, same_routine): (u64, bool),
    ) {
        let installing = self.installing_env_at_level_mut(level, base, depth);
        let found = installing.is_some();
        if let Some(env) = installing {
            env.assign_error_var(caught.clone());
        }
        // The block of an `EVAL`, a `.map` or a regex hands its environment on
        // to the scope that runs it.
        if same_routine {
            self.env_mut().assign_error_var(caught);
            return;
        }
        if !found {
            self.env_run_by_level_mut(level).assign_error_var(caught.clone());
        }
        // The environment written may be a copy that is dropped with the call
        // (the `FETCH` of a Proxy).
        self.control.leave_caught(token, caught);
    }

    /// Give the scope that is running the exception its region's handler resumed
    /// below code whose environment does not come back (the `FETCH` of a Proxy,
    /// a block of `gather`), before the scope reads or replaces its `$!`.
    // Cost: O(1) unless an exception waits, else O(r * w + d), r = open regions, w = exceptions
    // waiting, d = as `Env::assign_error_var`.
    #[inline]
    pub(crate) fn settle_resumed_error(&mut self) {
        if !self.control.left_catches.is_empty() {
            self.settle_waiting_error();
        }
    }

    // Cost: O(r * w + d), as `settle_resumed_error`.
    #[cold]
    fn settle_waiting_error(&mut self) {
        let level = self.control.nested_run_frames.len();
        let waits = |token: u64| self.control.left_catches.iter().any(|(left, _)| *left == token);
        let here = self
            .control
            .catch_handlers
            .iter()
            .rev()
            .find(|entry| {
                entry.nesting_level == level
                    && entry.installing_base == self.locals.base()
                    && entry.installing_call_depth == self.call_frames.len()
                    && entry.installing_code == self.current_code
                    && waits(entry.token)
            })
            .map(|entry| entry.token);
        if let Some(caught) = self.control.take_caught_by(here) {
            self.env_mut().assign_error_var(caught);
        }
    }

    /// Run `code[catch_begin..control_begin]` as a CATCH handler for `err`, with
    /// the exception as the topic.
    fn run_catch_handler_inline(
        &mut self,
        code: &CompiledCode,
        (catch_begin, control_begin): (usize, usize),
        (same_frame, installing_base, installing_call_depth): (bool, usize, usize),
        installing_scope: Option<&crate::vm::HandlerInstallScope>,
        fns: &CompiledFns,
        err: RuntimeError,
    ) -> CatchRunOutcome {
        let err_val = err.exception_value_with_backtrace(|| {
            err.backtrace()
                .map(|bt| Self::backtrace_value_from_string_with_runtime(bt, true))
        });

        // `$x := die`: the marks are for the store the throw keeps from
        // running, not for the ones in the handler.
        let store_marks = self.mark_ctx.flags.replace(0);
        let saved_topic = self.env().get("_").cloned();
        // Per Raku semantics the handler sees its own `$!`, starting out `Nil`:
        // inside the handler the exception is the topic, and the enclosing scope's
        // `$!` has not been written yet.
        let handler_env = if let Some(scope) = installing_scope {
            self.enter_reflective_handler_env(code, scope)
        } else if !same_frame {
            self.enter_handler_env(code, (installing_base, installing_call_depth))
        } else {
            None
        };
        let scope_view = installing_scope.map(|scope| scope.visible_locals.as_ref());
        self.env_mut().assign_error_var(Value::NIL);
        self.env_mut().insert("_".to_string(), err_val.clone());
        // The handler's `$_` is its own: the declared type of a `$_` parameter
        // of a routine the throw is leaving is not a constraint on it.
        let topic_type = self.take_topic_constraint();
        let saved_when = self.topic_state.when_matched();
        self.topic_state.set_when_matched(false);

        let needs_slot_writeback = !same_frame
            || installing_scope.is_some()
            || code.dup_named_locals.iter().any(|&duplicate| duplicate);
        let frame = needs_slot_writeback.then(|| {
            self.enter_installing_frame(
                code,
                Some((installing_base, installing_call_depth)),
                scope_view,
            )
        });
        // The handler runs on the throw site's operand stack; isolate its effects
        // so the suspended computation's stack is left exactly as it was.
        let saved_stack = self.stack.len();
        let carrier = self.coherence.suspend_carrier_for_handler(handler_env.is_some());
        let result = self.run_handler_range(code, catch_begin, control_begin, fns, Some(err_val.clone()));
        self.coherence.resume_carrier_after_handler(carrier);
        self.stack.truncate(saved_stack);
        let handled = self.topic_state.when_matched();
        if let Some(frame) = frame {
            let on_installing = handler_env.as_ref().is_some_and(|h| h.on_installing);
            self.leave_installing_frame(code, frame, on_installing, scope_view);
        }
        if let Some(record) = topic_type {
            self.put_topic_constraint(record);
        }
        if let Some(st) = handler_env {
            self.leave_installing_env(code, installing_call_depth, st, scope_view);
        }

        self.mark_ctx.flags.set(store_marks);
        self.topic_state.set_when_matched(saved_when);
        if let Some(v) = saved_topic {
            self.env_mut().insert("_".to_string(), v);
        } else {
            self.env_mut().remove("_");
        }

        match result {
            // `.resume` — the throw resumes at its own call site.
            Err(ce) if ce.is_resume() => CatchRunOutcome::Resumed(err_val),
            // A `when`/`default` matched and exited via succeed: handled, but not
            // resumed — the region must still be abandoned, which needs unwinding.
            Err(ce) if ce.is_succeed() => CatchRunOutcome::Handled(err, ce.return_value, err_val),
            Ok(()) if handled => CatchRunOutcome::Handled(err, None, err_val),
            Ok(()) => CatchRunOutcome::Declined(err),
            // The handler itself threw (an explicit `die`, a `.rethrow`, or a
            // control signal such as `return`).
            Err(ce) => CatchRunOutcome::Raised(ce, err_val),
        }
    }
}

/// What one inline `CATCH` handler run decided.
enum CatchRunOutcome {
    /// `.resume`: the throw site continues.
    Resumed(Value),
    /// A `when`/`default` matched without resuming: the region ends, with the
    /// value the arm succeeded with, if any. The last field, as that of
    /// `Resumed`, is the exception object.
    Handled(RuntimeError, Option<Value>, Value),
    /// No arm matched: the exception is still live.
    Declined(RuntimeError),
    /// The handler raised something (a new or re-thrown exception, or a
    /// control signal); it replaces the original, whose exception object is
    /// the second field.
    Raised(RuntimeError, Value),
}
