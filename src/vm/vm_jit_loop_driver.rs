//! The native int-range `for` loop driver (#19537).
//!
//! An int-range loop whose body runs natively used to cross from the
//! driver (`exec_for_loop_int_range`) into JIT code and back once per
//! iteration: the entry lookup, the entry poll, the call and the status
//! mapping cost ~140 Ir per iteration, on top of the driver's own
//! per-iteration work. A loop whose parameter is bound only in its slot and
//! whose iterations need nothing else from the driver instead runs a
//! *driver body* (`vm_jit_compile::compile_range_driver`): the body's native
//! code with the loop around it. At the back-edge, [`advance`] ends the
//! iteration (the stack base the driver keeps, ADR-0052) and binds the next
//! item; then the back-edge poll every native loop takes, and the body
//! again. Whatever leaves the body other than falling off its end — a
//! control signal, an exception, a halt — returns to the driver with the
//! current item in [`LoopState::next`], so the driver handles it exactly as
//! it handles an interpreted iteration's outcome.

use super::vm_jit::{JIT_ENTRY_BAILOUT, JIT_STATUS_ERR, JIT_STATUS_PANIC, JitEntryFn};
use super::*;
use std::sync::atomic::Ordering;

/// A driver body: [`JitEntryFn`] plus the loop state.
pub(crate) type JitLoopFn = unsafe extern "C" fn(
    *mut Interpreter,
    *const CompiledCode,
    *const CompiledFns,
    *mut LoopState,
) -> u32;

/// [`advance`]'s status when the range is exhausted; the driver body
/// returns it as OK.
pub(super) const LOOP_DONE: u32 = 6;

/// The loop's state, shared by the driver and its native body.
#[repr(C)]
pub(crate) struct LoopState {
    /// The item the current iteration is bound to.
    pub(crate) next: i64,
    /// The last item of the range (inclusive).
    pub(crate) last: i64,
    /// The stack height each iteration returns to.
    pub(crate) stack_base: usize,
    /// The loop parameter's slot.
    pub(crate) slot: usize,
}

impl LoopState {
    /// The state of a run from `next` (bound already) to `last`, stopping
    /// early before a pending loop-kernel retry at `kernel_try_at`, so that
    /// the retry still happens.
    // Cost: O(1).
    pub(super) fn new(
        (next, last, kernel_try_at): (i64, i64, Option<i64>),
        stack_base: usize,
        slot: usize,
    ) -> Self {
        let last = match kernel_try_at {
            Some(k) if k > next => last.min(k - 1),
            _ => last,
        };
        LoopState {
            next,
            last,
            stack_base,
            slot,
        }
    }
}

/// End the current iteration and bind the next item, or report the range
/// exhausted (`LOOP_DONE`). The driver's `Ok` arm, per iteration.
// Cost: O(1) plus the values the iteration left on the stack.
pub(super) unsafe extern "C" fn advance(interp: *mut Interpreter, state: *mut LoopState) -> u32 {
    // SAFETY: the driver body passes the live interpreter its entry received
    // and the `LoopState` the driver lent it for the duration of the call.
    let (vm, st) = unsafe { (&mut *interp, &mut *state) };
    super::vm_jit_helpers::panic_boundary(|| {
        if vm.stack.len() > st.stack_base {
            vm.stack.truncate(st.stack_base);
        }
        if st.next >= st.last {
            return LOOP_DONE;
        }
        st.next += 1;
        vm.topic_state.topic_source_var = None;
        vm.locals[st.slot] = Value::int(st.next);
        0
    })
}

/// The JIT state of the driver body of `[start, end)`. A driver body shares
/// the chunk's range table with the plain bodies, under the start index
/// with its top bit set.
// Cost: O(r), r = ranges of the chunk with a JIT state.
pub(super) fn driver_state(
    code: &CompiledCode,
    start: usize,
    end: usize,
) -> std::sync::Arc<crate::opcode::JitRangeState> {
    let mut ranges = code.jit.ranges.lock().unwrap_or_else(|e| e.into_inner());
    let key = ((start as u32) | (1 << 31), end as u32);
    match ranges.iter().find(|(k, _)| *k == key) {
        Some((_, s)) => s.clone(),
        None => {
            let s = std::sync::Arc::new(crate::opcode::JitRangeState::default());
            ranges.push((key, s.clone()));
            s
        }
    }
}

/// What one iteration of an eligible loop asks of its driver body.
pub(super) enum DriverEntry {
    /// Run it.
    Ready(JitLoopFn),
    /// Not hot yet: run this iteration on the plain path.
    Cold,
    /// Never: it failed to compile (or the JIT is off), so the plain path
    /// takes over for good, compiling the plain body as usual.
    Never,
}

/// The driver body of `[start, end)` behind `st`, counting this iteration
/// towards the same compile threshold a plain body has. The driver body is
/// compiled *instead of* the plain body: an eligible loop enters it from its
/// first hot iteration on, so the plain body is never entered, or compiled.
// Cost: O(1); O(b) once to compile, b = the body's opcodes.
pub(super) fn driver_entry(
    interp: &Interpreter,
    code: &CompiledCode,
    st: &crate::opcode::JitRangeState,
    start: usize,
    end: usize,
) -> DriverEntry {
    match st.entry.load(Ordering::Acquire) {
        JIT_ENTRY_BAILOUT => DriverEntry::Never,
        0 => {
            if !crate::jit_flag::jit_enabled() {
                return DriverEntry::Never;
            }
            let calls = st.calls.fetch_add(1, Ordering::Relaxed) + 1;
            if super::vm_jit_heat::still_cold(code, start, end, calls) {
                return DriverEntry::Cold;
            }
            let arms = interp.jit_site_arms(code, start, end);
            match super::vm_jit_compile::compile_range_driver(code, start, end, &arms) {
                Some(f) => {
                    st.entry.store(f as usize as u64, Ordering::Release);
                    crate::vm::vm_stats::record_jit_compile();
                    DriverEntry::Ready(f)
                }
                None => {
                    st.entry.store(JIT_ENTRY_BAILOUT, Ordering::Release);
                    DriverEntry::Never
                }
            }
        }
        // SAFETY: the entry word only ever goes 0 -> fn pointer (or the
        // bailout mark), and the pointee is finalized code in the leaked JIT
        // module with `JitLoopFn`'s signature.
        entry => {
            DriverEntry::Ready(unsafe { std::mem::transmute::<usize, JitLoopFn>(entry as usize) })
        }
    }
}

/// Run the driver body `f` from the item in `state.next` (already bound in
/// its slot) until the range is exhausted (`Ok`, `state.next` = the last
/// item), a halt (`Ok`, the driver checks `is_halted`), or an iteration ends
/// otherwise (`Err`, `state.next` = that iteration's item). The entry poll
/// is taken once, as for the first iteration of a plain body; later
/// iterations poll at the native back-edge.
// Cost: O(1) plus the iterations run.
pub(super) fn run_driver(
    interp: &mut Interpreter,
    code: &CompiledCode,
    f: JitLoopFn,
    state: &mut LoopState,
    start: usize,
    compiled_fns: &CompiledFns,
) -> Result<(), RuntimeError> {
    crate::vm::vm_stats::record_jit_entry();
    let polls = crate::vm::vm_poll::DispatchPolls::enter(code);
    if polls.due(true) {
        crate::vm::vm_poll::poll_code(
            crate::gc::SafepointKind::Backedge,
            start as u32,
            code,
            interp,
            true,
        );
    }
    let caller_code = interp.current_code;
    interp.current_code = code as *const CompiledCode as usize;
    // SAFETY: `f` is a finalized driver body compiled for `code`; its ABI
    // takes the interpreter, the chunk, its functions and the loop state,
    // all valid and unaliased for the duration of the call.
    let status = unsafe { f(interp, code, compiled_fns, state) };
    interp.current_code = caller_code;
    match status {
        JIT_STATUS_ERR => Err(take_parked_error(interp)),
        JIT_STATUS_PANIC => super::vm_jit::resume_parked_panic(),
        _ => Ok(()),
    }
}

/// The settled entry of the range `[start, end)`, read from the lock-free
/// `range_cache` only: `Some(Ok(f))` once it compiled, `Some(Err(()))` once
/// it settled as a bailout, `None` while it is still cold (or settled but
/// not published). A loop driver resolves its body once with this and then
/// runs each iteration through [`enter_settled_range`], skipping
/// [`super::vm_jit::try_enter_range`]'s per-call lookup.
// Cost: O(1), a scan of the 4-slot cache.
pub(crate) fn settled_range_entry(
    code: &CompiledCode,
    start: usize,
    end: usize,
) -> Option<Result<JitEntryFn, ()>> {
    use std::sync::atomic::Ordering;
    if !crate::jit_flag::jit_enabled() {
        return Some(Err(()));
    }
    let cache_key = (((start as u64) << 32) | end as u64).wrapping_add(1);
    for (k, e) in &code.jit.range_cache {
        if k.load(Ordering::Acquire) == cache_key {
            return match e.load(Ordering::Relaxed) {
                0 => None,
                JIT_ENTRY_BAILOUT => Some(Err(())),
                // Same soundness argument as `try_enter`: 0 -> fn-pointer only.
                entry => Some(Ok(unsafe {
                    std::mem::transmute::<usize, JitEntryFn>(entry as usize)
                })),
            };
        }
    }
    None
}

/// Run the compiled range entry `f` of `code` (whose range starts at
/// `start`) once: the entry poll, the call, and the status mapped to
/// `run_range`'s outcome shape (see [`super::vm_jit::try_enter_range`]).
// Cost: O(1) plus the native body.
pub(crate) fn enter_settled_range(
    interp: &mut Interpreter,
    code: &CompiledCode,
    f: JitEntryFn,
    start: usize,
    compiled_fns: &CompiledFns,
    entry_poll: bool,
) -> Result<(), RuntimeError> {
    crate::vm::vm_stats::record_jit_entry();
    // A native body polls only its own backedges, so the enclosing compound
    // loop's per-iteration poll lands here, before each native body run —
    // the same entry poll `run_range_from` takes for an interpreted body
    // (`vm_poll::DispatchPolls`; skipped for a loop's condition/step range).
    let polls = crate::vm::vm_poll::DispatchPolls::enter(code);
    if polls.due(entry_poll) {
        crate::vm::vm_poll::poll_code(
            crate::gc::SafepointKind::Backedge,
            start as u32,
            code,
            interp,
            entry_poll,
        );
    }
    // The native body (and the frames it enters) leaves `current_code` at its
    // own chunk, which may be dropped once this returns; hand the caller's
    // address back so Rust code after the call never reads a dangling frame.
    let caller_code = interp.current_code;
    interp.current_code = code as *const CompiledCode as usize;
    // SAFETY: `f` is a finalized range entry compiled for `code` (see
    // `try_enter`); its ABI takes the interpreter, the chunk and its
    // functions, all valid and unaliased for the duration of the call.
    let status = unsafe { f(interp, code, compiled_fns) };
    let _ = polls;
    interp.current_code = caller_code;
    match status {
        JIT_STATUS_ERR => Err(take_parked_error(interp)),
        JIT_STATUS_PANIC => super::vm_jit::resume_parked_panic(),
        _ => Ok(()),
    }
}

/// The native driver body of one int-range loop (see `vm_jit_loop_driver`).
pub(super) struct DriverSlot {
    /// The parameter's slot; `None` when this loop never uses a driver body
    /// (not eligible, or it failed to compile).
    slot: Option<usize>,
    state: Option<std::sync::Arc<crate::opcode::JitRangeState>>,
}

impl DriverSlot {
    // Cost: O(1).
    pub(super) fn new(eligible: bool, param_local: Option<u32>) -> Self {
        DriverSlot {
            slot: param_local.filter(|_| eligible).map(|s| s as usize),
            state: None,
        }
    }

    /// The driver body and the parameter's slot for an iteration entering
    /// the body at `run_start`, when it is hot.
    // Cost: O(1); once per loop, `driver_state`.
    pub(super) fn entry(
        &mut self,
        interp: &Interpreter,
        code: &CompiledCode,
        run_start: usize,
        body_start: usize,
        loop_end: usize,
    ) -> Option<(JitLoopFn, usize)> {
        let slot = self.slot?;
        if run_start != body_start {
            return None;
        }
        let st = self
            .state
            .get_or_insert_with(|| driver_state(code, body_start, loop_end));
        match driver_entry(interp, code, st, body_start, loop_end) {
            DriverEntry::Ready(f) => Some((f, slot)),
            DriverEntry::Cold => None,
            DriverEntry::Never => {
                self.slot = None;
                None
            }
        }
    }
}

impl Interpreter {
    /// One driver run of the body `[start, end)` from `*next` (bound
    /// already) towards `last`: the driver body, then `run_range`'s
    /// goto/warn resumption of the iteration it left on
    /// (`finish_native_range`). `*next` becomes the item of the iteration
    /// the outcome belongs to.
    // Cost: O(1) plus the iterations run.
    pub(super) fn run_driver_body(
        &mut self,
        code: &CompiledCode,
        (f, slot): (JitLoopFn, usize),
        (next, last, kernel_try_at): (&mut i64, i64, Option<i64>),
        stack_base: usize,
        (start, end): (usize, usize),
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let mut st = LoopState::new((*next, last, kernel_try_at), stack_base, slot);
        let r = run_driver(self, code, f, &mut st, start, compiled_fns);
        *next = st.next;
        self.finish_native_range(code, start, end, compiled_fns, r)
    }
}

/// The error a native body parked before returning `JIT_STATUS_ERR`.
// Cost: O(1).
fn take_parked_error(interp: &mut Interpreter) -> RuntimeError {
    interp
        .jit_error
        .take()
        .expect("JIT returned error status without a parked error")
}
