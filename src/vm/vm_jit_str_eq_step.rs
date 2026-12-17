//! The JIT shim for a fused `$local eq 'literal'` (`StrEqLocalConst`,
//! ADR-18357 D1).
//!
//! A JIT body ran the op through the generic `step` shim: an `exec_one`
//! call, its dispatch prologue and the opcode-group match before a compare
//! that is a length test and a `memcmp`. This shim takes the op's narrow arm
//! directly and pushes its Bool; when the arm declines (a non-`Str` slot, a
//! user `infix:<eq>` in scope, a spoiled local read) it hands the op to
//! `step`, which runs the generic three ops (ADR-18357 D3). Same safety
//! contract as every shim in `vm_jit_helpers`.

use super::vm_jit::JIT_STATUS_OK;
use super::*;

/// `extern "C"` shim: the `StrEqLocalConst` op at `op_idx`.
///
/// # Safety
/// As every `vm_jit_helpers` shim: the pointers are the live interpreter,
/// chunk and function table the JIT entry received.
// Cost: O(p), p = common prefix of the two strings; the generic op's cost
// when the narrow arm declines.
pub(super) unsafe extern "C" fn str_eq_local_const_step(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    {
        // SAFETY: see the function's safety contract; the borrows end before
        // `step` re-derives its own.
        let (vm, chunk) = unsafe { (&mut *interp, &*code) };
        if let Some(&OpCode::StrEqLocalConst {
            slot,
            const_idx,
            negate,
        }) = chunk.ops.get(op_idx as usize)
            && vm.str_eq_local_const_narrow_push(chunk, slot, const_idx, negate)
        {
            return JIT_STATUS_OK;
        }
    }
    // SAFETY: the same pointers, passed on unchanged.
    unsafe { super::vm_jit_helpers::step(interp, code, op_idx, fns) }
}

/// `extern "C"` shim: the `StrCmpLocals` op at `op_idx` (`$a lt $b` on two
/// plain lexicals), its narrow arm else the generic op through `step`.
///
/// # Safety
/// As every `vm_jit_helpers` shim: the pointers are the live interpreter,
/// chunk and function table the JIT entry received.
// Cost: O(p), p = common prefix of the two strings; the generic op's cost
// when the narrow arm declines.
pub(super) unsafe extern "C" fn str_cmp_locals_step(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    {
        // SAFETY: see the function's safety contract; the borrows end before
        // `step` re-derives its own.
        let (vm, chunk) = unsafe { (&mut *interp, &*code) };
        if let Some(&OpCode::StrCmpLocals { left, right, kind }) = chunk.ops.get(op_idx as usize)
            && vm.str_cmp_locals_narrow_push(chunk, left, right, kind)
        {
            return JIT_STATUS_OK;
        }
    }
    // SAFETY: the same pointers, passed on unchanged.
    unsafe { super::vm_jit_helpers::step(interp, code, op_idx, fns) }
}
