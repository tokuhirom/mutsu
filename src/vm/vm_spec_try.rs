//! A plain `try { ... }` and the `$!` it sets, in a compiled body
//! (ADR-22739 S3): the region's ops run in their own small executor loop
//! (`spec_try`), between the entry and exit steps of the frame's `TryCatch`
//! op (`vm_try_region`).
//!
//! `$!` is a value of the run, not of an env: a run pushes no env of its own,
//! so storing it by name would change the caller's. It has an entry among the
//! run's `my` values under the pseudo slot [`ERROR_SLOT`], and a frame that
//! continues the body gets it in its env (`apply_spec_resume`).
//!
//! # Stopping inside the region
//!
//! The frame continues at the `TryCatch` op with the state that a lazy pull
//! suspended in the region would have parked (`ForLoopResumeState::TryCatch`):
//! the region opens again and goes on at the op that stopped.

use super::vm_spec_body::{MAX_SPEC_LOCALS, SOp};
use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_loop_run::LoopRun;
use super::vm_spec_run::SpecStores;
use super::*;
use crate::opcode::FailureValue;

/// The slot `$!` has among a body's `my` slots: no real one.
pub(super) const ERROR_SLOT: u32 = u32::MAX;

/// A `try` region of a body, in body ops: `at` its `TryCatch`, `at + 1 ..
/// catch` the protected ops, `end` the op after it.
#[derive(Debug, Clone, Copy)]
pub(super) struct SpecTry {
    pub(super) at: usize,
    catch: usize,
    pub(super) end: usize,
    /// The values below the region's own.
    pub(super) depth: usize,
    /// The run's `my` that holds `$!`.
    error: u8,
    /// `my $x = try ...`: a Failure the region ends with becomes `Nil`.
    decay: bool,
    /// A `do` block, which catches nothing (`vm_spec_do`).
    is_do: bool,
    /// The compiled op at `end`.
    pub(super) end_pc: u16,
}

/// The run's `my` that holds `$!`, declared among `declared` by the first
/// `try`; `None` when there is no room for it.
// Cost: O(k), k = declared slots.
pub(super) fn error_local(declared: &mut Vec<u32>) -> Option<u8> {
    let k = match declared.iter().position(|s| *s == ERROR_SLOT) {
        Some(k) => k,
        None if declared.len() < MAX_SPEC_LOCALS => {
            declared.push(ERROR_SLOT);
            declared.len() - 1
        }
        None => return None,
    };
    u8::try_from(k).ok()
}

/// An op a region may hold: no other compound op, and no `return`.
// Cost: O(1).
pub(super) fn simple_region_op(op: &OpCode) -> bool {
    !matches!(
        op,
        OpCode::TryCatch { .. }
            | OpCode::DoBlockExpr { .. }
            | OpCode::Return
            | OpCode::ForLoop(_)
            | OpCode::WhileLoop { .. }
            | OpCode::CStyleLoop { .. }
            | OpCode::DoGivenExpr { .. }
            | OpCode::Given { .. }
            // Its own region, which a frame starts again (`topic_resume`).
            | OpCode::GivenEnter { .. }
    )
}

/// Report a stop at op `pc` of a region under `MUTSU_SPEC_TIER=why`.
// Cost: O(1).
pub(super) fn report_stop(run: &SpecRun<'_>, pc: usize) {
    if super::vm_spec_tier::spec_tier_why() {
        eprintln!(
            "[mutsu spec-tier] stopped in a region at op {pc} of {}: {:?}",
            run.target.owner,
            run.spec.ops.get(pc)
        );
    }
}

/// How a region's ops ended, when not by an error.
pub(super) enum TryEnd {
    /// Its value is on top of the stack.
    Done,
    /// Op `pc` cannot run here; `drain`: it ran, and a frame goes on after it.
    Stop { pc: usize, drain: bool },
    /// Its `return` ran: the run ends with this value.
    Ret(Value),
}

impl SpecTry {
    /// The region of the `TryCatch` op at body op `at`, with `depth` values on
    /// the stack: a `try` with no `CATCH` or `CONTROL`, holding no compound op.
    // Cost: O(n), n = ops of the region.
    pub(super) fn shape(body: &CompiledCode, at: usize, depth: usize, error: u8) -> Option<Self> {
        let OpCode::TryCatch {
            catch_start,
            control_start,
            body_end,
            reflective_control: false,
            reflective_catch: false,
            explicit_catch: false,
            catch_value: false,
            is_bare_block: true,
            traps: true,
            failure_value: failure_value @ (FailureValue::Caught | FailureValue::Decays),
            ..
        } = body.ops.get(at)?
        else {
            return None;
        };
        let (catch, end) = (*catch_start as usize, *body_end as usize);
        (*control_start == *body_end
            && matches!(body.ops.get(catch..end)?, [OpCode::LoadNil])
            && (body.ops.get(at + 1..catch)?.iter())
                .all(|op| matches!(op, OpCode::Return) || simple_region_op(op)))
        .then_some(Self {
            at,
            catch,
            end,
            depth,
            error,
            decay: *failure_value == FailureValue::Decays,
            is_do: false,
            end_pc: 0,
        })
    }

    /// The region of a `do` block: `at` its `DoBlockExpr`, `end` the op after
    /// it (`vm_spec_do::do_shape`).
    // Cost: O(1).
    pub(super) fn block(at: usize, end: usize, depth: usize) -> Self {
        Self {
            at,
            catch: end,
            end,
            depth,
            error: 0,
            decay: false,
            is_do: true,
            end_pc: 0,
        }
    }

    /// Sets `$!`.
    // Cost: O(1).
    pub(super) fn catches(&self) -> bool {
        !self.is_do
    }

    /// Body op `ip` is one of the region's own.
    // Cost: O(1).
    fn holds(&self, ip: usize) -> bool {
        (self.at + 1..self.catch).contains(&ip)
    }
}

/// Where a frame continues a run that stopped at body op `ip` with the values
/// `items`, when `ip` is inside one of `tries`: the region's `TryCatch` op and
/// the state it resumes from, which takes the region's own values.
// Cost: O(t + s), t = tries, s = the region's values.
pub(super) fn try_resume(
    body: &CompiledCode,
    tries: &[SpecTry],
    ip: usize,
    items: &mut Vec<Value>,
) -> Option<(usize, crate::value::ForLoopResumeState)> {
    let region = tries.iter().find(|t| t.holds(ip))?;
    let body_stack = items.split_off(region.depth.min(items.len()));
    let state = crate::value::ForLoopResumeState::TryCatch {
        code_id: body.ops.as_ptr() as usize,
        loop_ip: region.at,
        resume_ip: ip,
        body_stack,
        declared: Vec::new(),
        kept: crate::value::KeptBindings::default(),
        inner: None,
    };
    Some((region.at, state))
}

/// An op that looks at whether `use fatal` is on when it takes a Failure, or
/// (`return`) hands it out of the `try`.
// Cost: O(1).
fn takes_failure(op: SOp) -> bool {
    matches!(
        op,
        SOp::LocalSet(_)
            | SOp::Ret
            | SOp::AttrStore(_)
            | SOp::SeedSet { .. }
            | SOp::Sink
            | SOp::ArrayDecl { .. }
            | SOp::ArrayRefill { .. }
            | SOp::HashDecl(_)
            | SOp::SlipRefill(_)
    )
}

impl Interpreter {
    /// Run the `try` region `t` of `run`, whose `Try` op is `pc`, and go on
    /// after it with its value, or `Nil`, on the stack and `$!` set.
    // Cost: O(n) plus the calls made, n = ops of the region.
    // Out of line: `spec_one_op` is on the stack of every nested call, and this
    // frame would be part of it.
    #[inline(never)]
    pub(super) fn spec_try(
        &mut self,
        run: &SpecRun<'_>,
        (t, pc): (u8, usize),
        (stack, locals): (&mut SpecStack, &mut [Value; MAX_SPEC_LOCALS]),
        stores: &mut SpecStores,
        effected: &mut bool,
        lr: &mut LoopRun,
    ) -> Option<Step> {
        let region = *run.spec.tries.get(usize::from(t))?;
        // A frame of a parkable task must be able to park in the region.
        if !self.async_state.task_park.active.is_empty() {
            return None;
        }
        if region.is_do {
            return self.spec_do(run, (region, pc), (stack, locals), stores, effected, lr);
        }
        let state = self.open_try_region(true, true);
        self.control.catch_handler_seq += 1;
        let token = self.control.catch_handler_seq;
        self.push_catch_handler_entry(token, None, None);
        let saved_when = self.topic_state.when_matched();
        let ended = self.run_guarded_against_panic(|vm| {
            vm.spec_region_ops(
                run,
                ((pc + 1, usize::from(region.end_pc)), true),
                (&mut *stack, &mut *locals),
                stores,
                effected,
                lr,
            )
        });
        self.control.catch_handlers.pop();
        let (value, error) = match ended {
            Ok(TryEnd::Stop { pc, drain }) => {
                self.close_try_region(state, true);
                report_stop(run, pc);
                return (*effected).then_some(Step::StopIn { pc, drain });
            }
            // (What the frame's `return`, a signal that passes the `try`, does.)
            Ok(TryEnd::Ret(v)) => {
                self.close_try_region(state, false);
                return Some(Step::Ret(v));
            }
            Ok(TryEnd::Done) => {
                let error = Self::catch_live_failure(stack.peek(0)?);
                match error {
                    Some(error) if region.decay => (Some(Value::NIL), Some(error)),
                    error => (None, Some(error.unwrap_or(Value::NIL))),
                }
            }
            Err(e) => match self.spec_try_error(run, e, token) {
                Ok(caught) => {
                    if caught.1.is_none() {
                        loan_env!(self, topic_state.set_when_matched(saved_when));
                    }
                    caught
                }
                Err(e) => {
                    self.close_try_region(state, false);
                    return Some(Step::Err(e));
                }
            },
        };
        self.close_try_region(state, true);
        if let Some(value) = value {
            stack.truncate(region.depth);
            stack.push(value)?;
        }
        if let Some(error) = error {
            *locals.get_mut(usize::from(region.error))? = error;
        }
        Some(Step::Jump(region.end_pc))
    }

    /// The error that `v` raises at body op `at` when it is a Failure: an
    /// unhandled one, or with `any` every one, through a container too.
    // Cost: O(1) for any other value.
    pub(super) fn spec_fatalize(
        &mut self,
        body: &CompiledCode,
        (at, any): (u16, bool),
        v: &Value,
    ) -> Option<RuntimeError> {
        let mut e = if any {
            self.element_failure_error(v)
        } else {
            self.trailing_failure_error(v)
        }?;
        self.sync_source_line(body, usize::from(at));
        if any {
            self.attach_backtrace_to_error(&mut e);
        }
        Some(e)
    }

    /// The region's ops `from..to`; `in_try` for a `try`, where a Failure that
    /// is assigned or sunk throws.
    // Cost: O(n) plus the calls made, n = ops.
    pub(super) fn spec_region_ops(
        &mut self,
        run: &SpecRun<'_>,
        ((from, to), in_try): ((usize, usize), bool),
        (stack, locals): (&mut SpecStack, &mut [Value; MAX_SPEC_LOCALS]),
        stores: &mut SpecStores,
        effected: &mut bool,
        lr: &mut LoopRun,
    ) -> Result<TryEnd, RuntimeError> {
        let mut pc = from;
        while pc < to {
            let stop = move |drain| Ok(TryEnd::Stop { pc, drain });
            let Some(op) = run.spec.ops.get(pc).copied() else {
                return stop(false);
            };
            // D7's stress mode, as in `run_spec_body`.
            if (*effected
                && super::vm_spec_tier::spec_stress()
                && !matches!(op, SOp::Nip | SOp::Jump(_)))
                || (in_try
                    && takes_failure(op)
                    && stack
                        .peek(0)
                        .is_some_and(crate::value::failure_class::is_failure_value))
            {
                return stop(false);
            }
            // The run has to take the value: it cannot go back into the region.
            if matches!(op, SOp::Ret) {
                let value = stack.peek(0).cloned();
                return match value
                    .and_then(|v| self.spec_return_value(run.spec, run.target, run.cc, v))
                {
                    Some(_) => stack
                        .pop()
                        .map_or_else(|| stop(false), |v| Ok(TryEnd::Ret(v))),
                    None => stop(false),
                };
            }
            match self.spec_one_op(
                run,
                op,
                pc,
                (&mut *stack, &mut *locals),
                stores,
                effected,
                lr,
            ) {
                Some(Step::Next) => pc += 1,
                Some(Step::Jump(at)) => pc = usize::from(at),
                Some(Step::Err(e)) => return Err(e),
                Some(Step::Drain) => return stop(true),
                // (No nested region; a `return` ended the loop above.)
                Some(Step::Ret(_) | Step::StopIn { .. }) | None => return stop(false),
            }
        }
        // A `try` evaluates its value: a Proxy's FETCH may die in it.
        if in_try && let Some(top) = stack.peek(0).filter(|v| v.is_proxy_value()) {
            let top = top.clone();
            self.auto_fetch_proxy(&top)?;
        }
        Ok(TryEnd::Done)
    }

    /// What `e`, raised in a region whose handler entry was `token`, leaves:
    /// the region's value and the new `$!` (`None`: unchanged), or the error
    /// when a `try` passes it on. The arms are `exec_try_catch_op_inner`'s for
    /// a region with neither `CATCH` nor `CONTROL`.
    // Cost: O(b), b = the length of the error's backtrace.
    fn spec_try_error(
        &mut self,
        run: &SpecRun<'_>,
        mut e: RuntimeError,
        token: u64,
    ) -> Result<(Option<Value>, Option<Value>), RuntimeError> {
        if super::vm_try_catch_gather::is_suspension(&e) {
            return Err(e);
        }
        if e.is_return() {
            let live = match e.return_target_callable_id() {
                Some(target) => self.return_target_is_live(target),
                None => !self.routine_stack().is_empty(),
            };
            if live {
                return Err(e);
            }
            e = self.dead_return_error();
        } else if e.is_succeed() {
            let value = self.take_succeed_value(&mut e, run.body);
            // The container of a variable the clause named is not the run's.
            self.topic_state.container_ref_var = None;
            return Ok((Some(value.unwrap_or(Value::NIL)), None));
        } else if (e.return_value.is_some() && !e.is_any_succeed())
            || (super::vm_try_region::signal_passes_try(&e) && !e.is_illegal_control())
        {
            return Err(e);
        }
        // An outer region's handler already ran at the throw site and passed
        // on every region inside it (ADR-0072).
        if e.catch_inline_verdict().is_some_and(|(tag, _)| tag < token) {
            return Err(e);
        }
        let error = self.caught_exception_value(&e);
        Ok((Some(Value::NIL), Some(error)))
    }
}
