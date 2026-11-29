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

use super::vm_jit::{JIT_ENTRY_BAILOUT, JIT_STATUS_ERR, JIT_STATUS_PANIC};
use super::*;
use std::sync::atomic::Ordering;

/// A driver body: [`super::vm_jit::JitEntryFn`] plus the loop state.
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
    let mut ranges = code.jit.ranges.lock().unwrap();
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
            if !super::vm_jit::jit_enabled() {
                return DriverEntry::Never;
            }
            if st.calls.fetch_add(1, Ordering::Relaxed) + 1 < super::vm_jit::jit_threshold() {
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
        entry => DriverEntry::Ready(unsafe { std::mem::transmute::<usize, JitLoopFn>(entry as usize) }),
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
        JIT_STATUS_ERR => Err(interp
            .jit_error
            .take()
            .expect("JIT returned error status without a parked error")),
        JIT_STATUS_PANIC => super::vm_jit::resume_parked_panic(),
        _ => Ok(()),
    }
}
