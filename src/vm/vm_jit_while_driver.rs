//! The native condition-loop driver (ADR-8819 D1).
//!
//! A `while` / `until` loop used to run its condition range and its body
//! range through `run_range` once each per iteration, and every call paid
//! the range-entry path again (`try_enter_range`, `enter_settled_range`,
//! `run_range_polled`, `finish_native_range`): ~400 Ir per iteration before
//! the loop did any work. A loop whose iterations need nothing else from the
//! interpreter loop instead runs a *driver body*
//! (`vm_jit_compile::compile_while_driver`): the condition and the body
//! compiled together, with the loop around them.
//!
//! - After the condition, [`while_test`] pops and tests its value, as the
//!   interpreter loop does (`pop_loop_condition`).
//! - At the back-edge, [`while_advance`] ends the iteration (the stack base,
//!   pending DESTROYs) and decides whether the next one may run natively.
//! - Anything else that leaves the native code -- a control signal, an
//!   exception, a halt -- returns to `exec_while_loop_op_inner` with
//!   [`WhileState::in_body`] saying whether it came from the condition or the
//!   body, so the interpreter loop handles it exactly as it handles an
//!   interpreted iteration's outcome.

use super::vm_jit::{JIT_ENTRY_BAILOUT, JIT_STATUS_ERR, JIT_STATUS_PANIC};
use super::vm_jit_helpers::{panic_boundary, park_err};
use super::vm_jit_loop_driver::LOOP_DONE;
use super::*;
use std::sync::atomic::Ordering;

/// [`while_advance`]'s status when the next iteration must start in the
/// interpreter loop (a gather suspension, a halt, the iteration budget).
pub(super) const LOOP_YIELD: u32 = 7;

/// A condition-loop driver body: the plain entry's parameters plus the loop
/// state.
pub(crate) type JitWhileFn = unsafe extern "C" fn(
    *mut Interpreter,
    *const CompiledCode,
    *const CompiledFns,
    *mut WhileState,
) -> u32;

/// What one iteration of an eligible loop asks of its driver body.
enum WhileEntry {
    /// Run it.
    Ready(JitWhileFn),
    /// Not hot yet: run this iteration on the plain path.
    Cold,
    /// Never: it failed to compile (or the JIT is off).
    Never,
}

/// The loop's state, shared by the interpreter loop and its native body.
#[repr(C)]
pub(crate) struct WhileState {
    /// The stack height each iteration returns to.
    pub(crate) stack_base: usize,
    /// Iterations that completed natively in this run.
    pub(crate) done: u32,
    /// Iterations this run may complete before it yields (a pending loop
    /// kernel retry must still happen at its iteration).
    pub(crate) budget: u32,
    /// 1 while the body runs, 0 while the condition does, 2 while a C-style
    /// loop's step does.
    pub(crate) in_body: u32,
    /// `lazy_take_boundary_defer` for the body (the condition always runs
    /// with it set).
    pub(crate) body_defer: u32,
}

/// Test the condition's value: `LOOP_DONE` ends the loop, 0 runs the body.
// Cost: O(1) plus a user `Bool` method's call.
pub(super) unsafe extern "C" fn while_test(
    interp: *mut Interpreter,
    state: *mut WhileState,
) -> u32 {
    // SAFETY: the driver body passes the live interpreter its entry received
    // and the `WhileState` the interpreter loop lent it for the call.
    let (vm, st) = unsafe { (&mut *interp, &mut *state) };
    panic_boundary(|| {
        vm.topic_state.loop_cond_active = false;
        if vm.stack.is_empty() {
            return park_err(
                vm,
                RuntimeError::new("internal: while condition left no value"),
            );
        }
        if !vm.pop_loop_condition() {
            return LOOP_DONE;
        }
        st.in_body = 1;
        vm.async_state.lazy_take_boundary_defer = st.body_defer != 0;
        0
    })
}

/// End the iteration the body completed and decide whether the next one
/// runs natively (0) or starts in the interpreter loop (`LOOP_YIELD`).
// Cost: O(1) plus the values the iteration left on the stack and the
// pending DESTROYs it runs.
pub(super) unsafe extern "C" fn while_advance(
    interp: *mut Interpreter,
    state: *mut WhileState,
) -> u32 {
    // SAFETY: as `while_test`.
    let (vm, st) = unsafe { (&mut *interp, &mut *state) };
    panic_boundary(|| {
        vm.async_state.lazy_take_boundary_defer = true;
        vm.stack.truncate(st.stack_base);
        if let Err(e) = loan_env!(vm, run_pending_instance_destroys()) {
            return park_err(vm, e);
        }
        st.in_body = 0;
        st.done += 1;
        if st.done >= st.budget || vm.control.is_halted() || vm.gather_suspend_boundary_reached() {
            return LOOP_YIELD;
        }
        vm.topic_state.loop_cond_active = true;
        0
    })
}

/// Enter a C-style loop's step: the iteration's body is done, and the step
/// runs with the condition's lazy-take defer, as the interpreter loop runs
/// it. An error from here on is the step's (`WhileState::in_body` 2).
// Cost: O(1).
pub(super) unsafe extern "C" fn cstyle_step(
    interp: *mut Interpreter,
    state: *mut WhileState,
) -> u32 {
    // SAFETY: as `while_test`.
    let (vm, st) = unsafe { (&mut *interp, &mut *state) };
    vm.async_state.lazy_take_boundary_defer = true;
    st.in_body = 2;
    0
}

/// How a driver run ended.
pub(super) enum WhileRun {
    /// The condition was false.
    Done,
    /// The next iteration starts in the interpreter loop.
    Yield,
    /// The condition raised (or signalled).
    CondErr(RuntimeError),
    /// The body raised (or signalled).
    BodyErr(RuntimeError),
    /// A C-style loop's step raised (or signalled).
    StepErr(RuntimeError),
}

/// The native driver body of one condition loop.
pub(super) struct WhileDriver {
    /// `None` once this loop never uses a driver body (it failed to compile,
    /// or the JIT is off).
    state: Option<std::sync::Arc<crate::opcode::JitRangeState>>,
    live: bool,
    /// Where a C-style loop's step starts; the body runs up to it.
    step_start: Option<usize>,
}

impl WhileDriver {
    // Cost: O(1).
    pub(super) fn new(eligible: bool) -> Self {
        WhileDriver {
            state: None,
            live: eligible,
            step_start: None,
        }
    }

    /// The driver of a C-style loop whose step is `[step_start, end)`: the
    /// native body runs the body and then the step.
    // Cost: O(1).
    pub(super) fn cstyle(eligible: bool, step_start: usize) -> Self {
        WhileDriver {
            step_start: Some(step_start),
            ..Self::new(eligible)
        }
    }

    /// The driver body for the loop with condition `[cond_start, cond_end)`
    /// and body `[cond_end, end)`, when it is hot.
    // Cost: O(1); O(b) once to compile, b = the loop's opcodes.
    pub(super) fn entry(
        &mut self,
        interp: &Interpreter,
        code: &CompiledCode,
        (cond_start, cond_end, end): (usize, usize, usize),
    ) -> Option<JitWhileFn> {
        if !self.live {
            return None;
        }
        // Keyed apart from a plain body and an int-range driver body that
        // start at the same op (`driver_state` sets bit 31; this sets 30).
        let st = self.state.get_or_insert_with(|| {
            super::vm_jit_loop_driver::driver_state(code, cond_start | (1 << 30), end)
        });
        match while_driver_entry(
            interp,
            code,
            st,
            (cond_start, cond_end, end),
            self.step_start,
        ) {
            WhileEntry::Ready(f) => Some(f),
            WhileEntry::Cold => None,
            WhileEntry::Never => {
                self.live = false;
                None
            }
        }
    }
}

/// As `vm_jit_loop_driver::driver_entry`, for a condition loop.
// Cost: O(1); O(b) once to compile.
fn while_driver_entry(
    interp: &Interpreter,
    code: &CompiledCode,
    st: &crate::opcode::JitRangeState,
    (cond_start, cond_end, end): (usize, usize, usize),
    step_start: Option<usize>,
) -> WhileEntry {
    match st.entry.load(Ordering::Acquire) {
        JIT_ENTRY_BAILOUT => WhileEntry::Never,
        0 => {
            if !crate::jit_flag::jit_enabled() {
                return WhileEntry::Never;
            }
            let calls = st.calls.fetch_add(1, Ordering::Relaxed) + 1;
            if super::vm_jit_heat::still_cold(code, cond_start, end, calls) {
                return WhileEntry::Cold;
            }
            let arms = interp.jit_site_arms(code, cond_start, end);
            match compile_while_driver(code, (cond_start, cond_end, end), step_start, &arms) {
                Some(f) => {
                    st.entry.store(f as usize as u64, Ordering::Release);
                    crate::vm::vm_stats::record_jit_compile();
                    WhileEntry::Ready(f)
                }
                None => {
                    st.entry.store(JIT_ENTRY_BAILOUT, Ordering::Release);
                    WhileEntry::Never
                }
            }
        }
        // SAFETY: the entry word only ever goes 0 -> fn pointer (or the
        // bailout mark), and the pointee is finalized code in the leaked JIT
        // module with `JitWhileFn`'s signature.
        entry => {
            WhileEntry::Ready(unsafe { std::mem::transmute::<usize, JitWhileFn>(entry as usize) })
        }
    }
}

impl Interpreter {
    /// Run the driver body `f` from the top of an iteration (the condition)
    /// for at most `budget` iterations. `*done` grows by the iterations that
    /// completed natively. The entry poll is taken once, as for the first
    /// iteration of a plain body; later iterations poll at the native
    /// back-edge.
    // Cost: O(1) plus the iterations run.
    fn run_while_driver(
        &mut self,
        code: &CompiledCode,
        f: JitWhileFn,
        (cond_start, stack_base, budget, body_defer): (usize, usize, u32, bool),
        done: &mut u32,
        compiled_fns: &CompiledFns,
    ) -> WhileRun {
        crate::vm::vm_stats::record_jit_entry();
        let polls = crate::vm::vm_poll::DispatchPolls::enter(code);
        if polls.due(true) {
            crate::vm::vm_poll::poll_code(
                crate::gc::SafepointKind::Backedge,
                cond_start as u32,
                code,
                self,
                // Not an arrival: the interpreted loop reaches its
                // condition unpolled, so only a line change counts here. A
                // trip that comes back around after a yield ended its line
                // visit when it yielded (below).
                false,
            );
        }
        let mut st = WhileState {
            stack_base,
            done: 0,
            budget: budget.max(1),
            in_body: 0,
            body_defer: body_defer as u32,
        };
        let caller_code = self.current_code;
        self.current_code = code as *const CompiledCode as usize;
        self.topic_state.loop_cond_active = true;
        // SAFETY: `f` is a finalized driver body compiled for `code` by
        // `compile_while_driver`; its ABI takes the interpreter, the chunk,
        // its functions and the `WhileState`, all valid and unaliased for the
        // duration of the call.
        let status = unsafe { f(self, code, compiled_fns, &mut st) };
        self.current_code = caller_code;
        self.topic_state.loop_cond_active = false;
        self.async_state.lazy_take_boundary_defer = true;
        *done += st.done;
        match status {
            LOOP_DONE => WhileRun::Done,
            JIT_STATUS_ERR => {
                let e = self
                    .jit_error
                    .take()
                    .expect("JIT returned error status without a parked error");
                match st.in_body {
                    0 => WhileRun::CondErr(e),
                    1 => WhileRun::BodyErr(e),
                    _ => WhileRun::StepErr(e),
                }
            }
            JIT_STATUS_PANIC => super::vm_jit::resume_parked_panic(),
            // LOOP_YIELD, or a halt the interpreter loop checks.
            _ => {
                // The native latch yields before its back-edge safepoint,
                // which would have ended the line visit; end it here so the
                // next trip's arrival at the condition counts even on the
                // same line, as it does when the loop stays native.
                if crate::vm::vm_poll::profiler_armed() {
                    crate::profile::end_line_visit(self.routine_stack().len());
                }
                WhileRun::Yield
            }
        }
    }
}

/// What [`Interpreter::drive_while`] did with the iteration at the top of
/// the loop.
pub(super) enum Driven {
    /// Nothing: the loop is not (yet) hot, or never runs natively. The
    /// interpreter loop runs this iteration.
    Interpreted,
    /// The condition was false: the loop is over.
    Done,
    /// The next iteration starts at the top of the interpreter loop.
    Yield,
    /// The driver left in the condition; this is its outcome once
    /// `finish_native_range` resumed what it could.
    Cond(Result<(), RuntimeError>),
    /// The driver left in the body; as `Cond`.
    Body(Result<(), RuntimeError>),
    /// The driver left in a C-style loop's step; as `Cond`.
    Step(Result<(), RuntimeError>),
}

impl Interpreter {
    /// Run the loop with condition `[cond_start, body_start)` and body
    /// `[body_start, loop_end)` natively from the top of an iteration, when
    /// its driver body is hot. `iterations` counts the iterations started
    /// (the current one included) and grows by those the driver completed;
    /// the run stops at iteration `kernel_at`, where the loop kernel is tried
    /// next.
    // Cost: O(1) plus the iterations run.
    pub(super) fn drive_while(
        &mut self,
        driver: &mut WhileDriver,
        code: &CompiledCode,
        (cond_start, body_start, loop_end): (usize, usize, usize),
        (stack_base, body_defer): (usize, bool),
        (iterations, kernel_at): (&mut u32, Option<u32>),
        compiled_fns: &CompiledFns,
    ) -> Driven {
        let Some(f) = driver.entry(self, code, (cond_start, body_start, loop_end)) else {
            return Driven::Interpreted;
        };
        let budget = kernel_at
            .and_then(|at| at.saturating_add(1).checked_sub(*iterations))
            .filter(|&b| b > 0)
            .unwrap_or(u32::MAX);
        let mut done = 0u32;
        let run = self.run_while_driver(
            code,
            f,
            (cond_start, stack_base, budget, body_defer),
            &mut done,
            compiled_fns,
        );
        match run {
            WhileRun::Done => Driven::Done,
            WhileRun::Yield => {
                *iterations = iterations.saturating_add(done.saturating_sub(1));
                Driven::Yield
            }
            WhileRun::CondErr(e) => {
                *iterations = iterations.saturating_add(done);
                Driven::Cond(self.finish_native_range(
                    code,
                    cond_start,
                    body_start,
                    compiled_fns,
                    Err(e),
                ))
            }
            WhileRun::BodyErr(e) => {
                *iterations = iterations.saturating_add(done);
                Driven::Body(self.finish_native_range(
                    code,
                    body_start,
                    driver.step_start.unwrap_or(loop_end),
                    compiled_fns,
                    Err(e),
                ))
            }
            WhileRun::StepErr(e) => {
                *iterations = iterations.saturating_add(done);
                let step_start = driver.step_start.unwrap_or(loop_end);
                Driven::Step(self.finish_native_range(
                    code,
                    step_start,
                    loop_end,
                    compiled_fns,
                    Err(e),
                ))
            }
        }
    }
}

/// Compile a condition loop (ADR-8819 D1): its condition `[start, cond_end)`
/// and its body `[cond_end, end)` (for a C-style loop, the body and then the
/// step from `step_start`) as one native function that tests the
/// condition (`vm_jit_while_driver::while_test`), runs the body, ends the
/// iteration at its back-edge (`while_advance`) and loops. Same acceptance
/// rules as `vm_jit_compile::compile_range`; an empty body declines.
// Cost: O(b), b = the loop's opcodes.
pub(super) fn compile_while_driver(
    code: &CompiledCode,
    (start, cond_end, end): (usize, usize, usize),
    step_start: Option<usize>,
    arms: &super::vm_jit_compile::SiteArms,
) -> Option<JitWhileFn> {
    if !(start < cond_end && cond_end < end) {
        return None;
    }
    // A C-style loop with no step needs no step mark.
    let step_start = step_start.filter(|&s| s < end);
    if step_start.is_some_and(|s| s <= cond_end) {
        return None;
    }
    let mut targets = super::vm_jit_range_scan::scan_range(code, start, end)?;
    // Every iteration starts at the condition, and the test sits in front
    // of the body's first op; every path into a C-style loop's step passes
    // its mark.
    targets.insert(start);
    targets.insert(cond_end);
    if let Some(s) = step_start {
        targets.insert(s);
    }
    let driver = Some(super::vm_jit_compile::Driver::While {
        cond_end,
        step_start,
    });
    let addr = super::vm_jit_compile::build(code, start, end, &targets, arms, driver)?;
    // SAFETY: `addr` is finalized code for the four-parameter signature
    // `build_in` declares with a driver, which matches `JitWhileFn`; the
    // module (and thus the code memory) lives for the process lifetime.
    Some(unsafe { std::mem::transmute::<*const u8, JitWhileFn>(addr) })
}
