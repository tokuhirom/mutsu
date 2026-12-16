//! The JIT shim for a `++`/`--` on a proven `my int` local (ADR-18357 D5,
//! stage 1).
//!
//! A `PostIncrement`/`PreIncrement`/`PostDecrement`/`PreDecrement` whose slot
//! [`CompiledCode::native_int_step_slot`] proves is called here, instead of
//! through the generic `step` shim and a full interpreter dispatch. The shim
//! runs the same narrow arm the interpreter's op runs first
//! (`Interpreter::exec_native_int_step`), and hands any step that arm declines
//! to `step`, which runs the generic op. Same safety contract as every shim in
//! `vm_jit_helpers`.

use super::vm_jit::JIT_STATUS_OK;
use super::vm_scalar_incdec::IncDec;
use super::*;

/// The `IncDec` and slot of a slotted scalar `++`/`--` op, or `None` for any
/// other op.
// Cost: O(1).
pub(super) fn native_int_step_operands(op: &OpCode) -> Option<(u32, IncDec)> {
    let (slot, increment, prefix) = match op {
        OpCode::PostIncrement(_, Some(slot)) => (*slot, true, false),
        OpCode::PreIncrement(_, Some(slot)) => (*slot, true, true),
        OpCode::PostDecrement(_, Some(slot)) => (*slot, false, false),
        OpCode::PreDecrement(_, Some(slot)) => (*slot, false, true),
        _ => return None,
    };
    Some((slot, IncDec { increment, prefix }))
}

/// `extern "C"` shim: step the proven slot of the `++`/`--` at `op_idx`, or
/// run the op generically.
///
/// # Safety
/// As every `vm_jit_helpers` shim: the pointers are the live interpreter,
/// chunk and function table the JIT entry received.
// Cost: O(1) on the narrow arm; the generic op's cost otherwise.
pub(super) unsafe extern "C" fn native_int_step(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    {
        // SAFETY: see the function's safety contract; the borrows end before
        // `step` re-derives its own.
        let (vm, chunk) = unsafe { (&mut *interp, &*code) };
        if let Some((slot, k)) = chunk
            .ops
            .get(op_idx as usize)
            .and_then(native_int_step_operands)
            && vm.exec_native_int_step(chunk, slot as usize, k)
        {
            return JIT_STATUS_OK;
        }
    }
    // SAFETY: the same pointers, passed on unchanged.
    unsafe { super::vm_jit_helpers::step(interp, code, op_idx, fns) }
}

/// Whether the op after the `++`/`--` at `i` is a `SinkPop` the JIT may fuse
/// into [`native_int_step_sunk`]: a statement `$i++;` whose value nobody
/// reads. A `SinkPop` of either flavour pops a plain `Int` and does nothing
/// else (`exec_sink_pop_at`'s payload-free arm), which is all a stepped slot
/// can have pushed.
// Cost: O(1).
pub(super) fn sunk_step_at(code: &CompiledCode, i: usize, end: usize) -> bool {
    i + 1 < end && matches!(code.ops.get(i + 1), Some(OpCode::SinkPop(_, _)))
}

/// `extern "C"` shim: the `++`/`--` at `op_idx` and the `SinkPop` after it.
/// On the narrow arm the slot is stepped and nothing is pushed, then the
/// `SinkPop`'s line is synced as its arm would; otherwise both ops run
/// generically, one `step` each.
///
/// # Safety
/// As [`native_int_step`].
// Cost: O(1) on the narrow arm; the two generic ops' cost otherwise.
pub(super) unsafe extern "C" fn native_int_step_sunk(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    {
        // SAFETY: see the function's safety contract; the borrows end before
        // `step` re-derives its own.
        let (vm, chunk) = unsafe { (&mut *interp, &*code) };
        if let Some((slot, k)) = chunk
            .ops
            .get(op_idx as usize)
            .and_then(native_int_step_operands)
            && vm
                .native_int_step_in_place(chunk, slot as usize, k)
                .is_some()
        {
            vm.sync_source_line(chunk, op_idx as usize + 1);
            return JIT_STATUS_OK;
        }
    }
    // SAFETY: the same pointers, passed on unchanged.
    let status = unsafe { super::vm_jit_helpers::step(interp, code, op_idx, fns) };
    if status != JIT_STATUS_OK {
        return status;
    }
    // SAFETY: as above.
    unsafe { super::vm_jit_helpers::step(interp, code, op_idx + 1, fns) }
}

/// The ops of a whole `$i = $i + k;` / `$i = $i - k;` statement on a proven
/// `my int` local: `GetLocal(s)`, `LoadConst(k)`, `NativeIntArithmetic`,
/// `CheckReadOnly`, `SetLocal(s)`.
pub(super) const NATIVE_INT_UPDATE_LEN: usize = 5;

/// The slot, signed delta and operator name of the native-int update
/// statement starting at `i` (see [`NATIVE_INT_UPDATE_LEN`]), read off its
/// ops alone; `None` for any other shape. The run-time half: what only the
/// shape decides. [`native_int_update_at`] adds the static proof at JIT
/// compile time.
// Cost: O(1).
#[inline]
fn native_int_update_operands(code: &CompiledCode, i: usize) -> Option<(usize, i64, &'static str)> {
    let Some(
        &[
            OpCode::GetLocal(src),
            OpCode::LoadConst(k),
            OpCode::NativeIntArithmetic {
                op,
                unsigned: false,
            },
            OpCode::CheckReadOnly(_),
            OpCode::SetLocal(dst),
        ],
    ) = code.ops.get(i..i + NATIVE_INT_UPDATE_LEN)
    else {
        return None;
    };
    if src != dst {
        return None;
    }
    let ValueView::Int(k) = code.constants.get(k as usize)?.view() else {
        return None;
    };
    match op {
        crate::opcode::CompoundBaseOp::Add => Some((src as usize, k, "infix:<+>")),
        crate::opcode::CompoundBaseOp::Sub => Some((src as usize, k.checked_neg()?, "infix:<->")),
        _ => None,
    }
}

/// Whether the JIT may fuse the native-int update statement starting at `i`
/// into one [`native_int_update`] call.
// Cost: O(1).
///
/// The statement is the usual step of a `while` loop whose body the loop
/// kernel declines (it holds a call): run as five generic ops it cost ~800
/// instructions per iteration. Only what the compiler proved qualifies: the
/// slot is a [`CompiledCode::native_int_step_slot`] (so never readonly, never
/// read by name, never `state`), `CheckReadOnly` names that very local, the
/// constant is an `Int`, and no jump lands inside the run.
// Cost: O(1) after the chunk's first `native_int_step_slot` call.
pub(super) fn native_int_update_at(
    code: &CompiledCode,
    i: usize,
    end: usize,
    is_target: impl Fn(usize) -> bool,
) -> bool {
    if i + NATIVE_INT_UPDATE_LEN > end || (i + 1..i + NATIVE_INT_UPDATE_LEN).any(is_target) {
        return false;
    }
    let Some((slot, _, _)) = native_int_update_operands(code, i) else {
        return false;
    };
    let Some(OpCode::CheckReadOnly(name_idx)) = code.ops.get(i + 3) else {
        return false;
    };
    code.native_int_step_slot(slot)
        && code
            .constants
            .get(*name_idx as usize)
            .and_then(|c| c.as_str())
            == code.locals.get(slot).map(String::as_str)
}

/// `extern "C"` shim: the native-int update statement at `op_idx`. On the
/// narrow arm the slot is stepped in place and nothing is pushed (the
/// statement's net stack effect); otherwise its five ops run generically,
/// one `step` each, exactly as the unfused body would.
///
/// # Safety
/// As [`native_int_step`].
// Cost: O(1) on the narrow arm; the five generic ops' cost otherwise.
pub(super) unsafe extern "C" fn native_int_update(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    {
        // SAFETY: see the function's safety contract; the borrows end before
        // `step` re-derives its own.
        let (vm, chunk) = unsafe { (&mut *interp, &*code) };
        if let Some((slot, delta, infix)) = native_int_update_operands(chunk, op_idx as usize)
            && !vm.user_infix_override(infix)
            && vm.native_int_add_in_place(chunk, slot, delta).is_some()
        {
            vm.sync_source_line(chunk, op_idx as usize + NATIVE_INT_UPDATE_LEN - 1);
            return JIT_STATUS_OK;
        }
    }
    for k in 0..NATIVE_INT_UPDATE_LEN as u32 {
        // SAFETY: the same pointers, passed on unchanged.
        let status = unsafe { super::vm_jit_helpers::step(interp, code, op_idx + k, fns) };
        if status != JIT_STATUS_OK {
            return status;
        }
    }
    JIT_STATUS_OK
}
