//! The body loop of the two light sub calls (`vm_call_light`: positional,
//! `vm_call_light_typed`: typed and named), so the two cannot disagree on how a
//! `return`, `warn`, `fail`, task park or JIT entry ends the body. The method
//! frames share theirs in `vm_method_body_run`.

use super::vm_method_body_run::MethodBodyOutcome;
use super::*;

/// The frame facts a light body run needs.
pub(super) struct LightBodyFrame<'a> {
    pub(super) func_name: &'a str,
    /// The op the body starts at: past the end when the prologue failed.
    pub(super) start_ip: usize,
    /// The prologue's outcome, which is the run's when no op runs.
    pub(super) entry_result: Result<(), RuntimeError>,
    /// This frame is a `start` task's own parkable frame (ADR-19820 §5).
    pub(super) is_task_root: bool,
    /// This frame joined a task's chain of parkable frames.
    pub(super) task_frame: bool,
    /// A compiled body of the specializing tier left off at `start_ip`
    /// (ADR-22739 D4).
    pub(super) spec_resumed: bool,
    /// The value-stack depth at frame entry.
    pub(super) saved_stack_depth: usize,
    /// The `let`/`temp` journal length at body entry.
    pub(super) let_mark: usize,
    pub(super) entry_given_depth: usize,
    /// The index of this frame on the routine stack.
    pub(super) routine_frame_index: usize,
}

impl Interpreter {
    /// Run `cf`'s ops as the body of a light call. Restores `current_code` to
    /// the caller's on exit.
    // Cost: O(1) per op beyond the ops themselves.
    #[inline]
    pub(super) fn run_light_body(
        &mut self,
        cf: &CompiledFunction,
        compiled_fns: &CompiledFns,
        frame: LightBodyFrame<'_>,
    ) -> MethodBodyOutcome {
        let LightBodyFrame {
            func_name,
            start_ip: mut ip,
            entry_result: mut result,
            is_task_root,
            task_frame,
            spec_resumed,
            saved_stack_depth,
            let_mark,
            entry_given_depth,
            routine_frame_index,
        } = frame;
        // A body that declares routines names them by the keys of its own table;
        // the caller's can hold a same-named routine's, renamed.
        let compiled_fns = cf.compiled_fns.as_deref().unwrap_or(compiled_fns);
        let mut explicit_return: Option<Value> = None;
        let mut explicit_origin = crate::value::ReturnOrigin::Routine;
        let mut fail_bypass = false;
        let polls = crate::vm::vm_poll::DispatchPolls::enter(&cf.code);
        let frame_caller_code = self.current_code;
        while ip < cf.code.ops.len() {
            // JIT entry (ADR-0004 J1): at body start, run the whole body
            // natively when the chunk is hot and Tier A-compilable. The
            // native outcome has the same shape as one `exec_one` step
            // (explicit return / fail / error travel as `Err`), so it
            // threads through the same match arms below.
            let step = if ip == 0
                && !is_task_root
                && !spec_resumed
                && let Some(r) = crate::vm::vm_jit::try_enter(self, &cf.code, compiled_fns, polls)
            {
                ip = cf.code.ops.len();
                r
            } else {
                self.exec_one_ladder_polled(
                    &cf.code,
                    &mut ip,
                    compiled_fns,
                    polls,
                    entry_given_depth,
                )
            };
            match step {
                Ok(()) => {}
                // CX::Warn carries its resume value in `return_value`; it is a
                // control signal for the caller's loop / CONTROL handler, NOT
                // an explicit return — don't let the next arm swallow it.
                Err(e) if e.is_warn() => {
                    loan_env!(self, restore_let_saves(let_mark));
                    result = Err(e);
                    break;
                }
                Err(e)
                    if e.return_value.is_some()
                        && !e.is_yield_signal()
                        && !cf.code.lets_succeed_through(&e) =>
                {
                    // Non-local return: if the signal targets a specific
                    // callable, only catch it if this routine is the target
                    // (mirrors `call_compiled_function_named`'s decline
                    // check). This path skips the callable_id env-marker
                    // insert other dispatch paths do (a documented perf
                    // trade-off — see the light calls' doc comments), so resolve it
                    // lazily here, only when a signal actually carries a
                    // target: the overwhelmingly common case (an ordinary
                    // untargeted `return`) never pays this lookup. Without
                    // this check, a targeted return (ADR-0037 Slice 4's
                    // `EVAL ..., context => $ctx`, or a bare block's `return`
                    // escaping toward an enclosing routine past this one) was
                    // swallowed here unconditionally instead of propagating
                    // to its actual target.
                    let catch_verdict = e.catch_return_passes_frame(routine_frame_index);
                    if catch_verdict == Some(true) {
                        loan_env!(self, restore_let_saves(let_mark));
                        result = Err(e);
                        break;
                    }
                    if catch_verdict.is_none()
                        && let Some(target) = e.return_target()
                    {
                        let my_id = self.registration_clone_id(&cf.package, func_name);
                        if !target.names(my_id, self.invocation_at(routine_frame_index)) {
                            loan_env!(self, restore_let_saves(let_mark));
                            result = Err(e);
                            break;
                        }
                    }
                    explicit_origin = e.return_origin();
                    let ret_val = e.return_value.unwrap_or(Value::NIL);
                    explicit_return = Some(ret_val.clone());
                    self.stack.truncate(saved_stack_depth);
                    self.stack.push(ret_val.clone());
                    self.resolve_frame_let_saves(let_mark, &ret_val);
                    result = Ok(());
                    break;
                }
                Err(e) if e.is_fail() => {
                    if e.fail_passes_frame(
                        self.registration_clone_id(&cf.package, func_name),
                        self.invocation_at(routine_frame_index),
                    ) {
                        loan_env!(self, restore_let_saves(let_mark));
                        result = Err(e);
                        break;
                    }
                    fail_bypass = true;
                    let failure = self.fail_error_to_failure_value(&e);
                    loan_env!(self, restore_let_saves(let_mark));
                    self.stack.truncate(saved_stack_depth);
                    self.stack.push(failure);
                    result = Ok(());
                    break;
                }
                Err(mut e) => {
                    if is_task_root
                        && self.frame_parks(&mut e, &cf.code, &mut ip, saved_stack_depth)
                    {
                        self.park_routine_frame(cf, ip);
                    }
                    loan_env!(self, restore_let_saves(let_mark));
                    result = Err(e);
                    break;
                }
            }
            if self.control.is_halted() {
                break;
            }
        }
        self.current_code = frame_caller_code;
        if task_frame {
            self.async_state.leave_task_frame(&result);
        }
        MethodBodyOutcome {
            result,
            explicit_return,
            explicit_origin,
            fail_bypass,
        }
    }
}
