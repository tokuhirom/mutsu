//! The JIT shim for a `my` declaration's `SetVarDynamic` op.
//!
//! A loop body that declares lexicals (`my $dog = Dog.new(...)`) runs one
//! `SetVarDynamic` per declaration per iteration. A JIT body ran it through
//! the generic `step` shim: an `exec_one` call, its dispatch prologue and the
//! opcode-group match. The op cannot fail, so this shim calls its body
//! (`Interpreter::exec_set_var_dynamic_op`, which the interpreter arm runs
//! too) directly, as the loop kernel already does. Releasing the binding's
//! previous value may run a `DESTROY` that exits, which is reported as `step`
//! reports it. Same safety contract as every shim in `vm_jit_helpers`.

use super::vm_jit::{JIT_STATUS_HALT, JIT_STATUS_OK};
use super::*;

/// `extern "C"` shim: the `SetVarDynamic` op at `op_idx`.
///
/// # Safety
/// As every `vm_jit_helpers` shim: the pointers are the live interpreter,
/// chunk and function table the JIT entry received.
// Cost: as `Interpreter::exec_set_var_dynamic_op`.
pub(super) unsafe extern "C" fn set_var_dynamic_step(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    {
        // SAFETY: see the function's safety contract; the borrows end before
        // `step` re-derives its own.
        let (vm, chunk) = unsafe { (&mut *interp, &*code) };
        if let Some(op @ OpCode::SetVarDynamic { .. }) = chunk.ops.get(op_idx as usize) {
            return super::vm_jit_helpers::panic_boundary(|| {
                vm.exec_set_var_dynamic_op(chunk, op);
                vm.current_code = chunk as *const CompiledCode as usize;
                if vm.control.is_halted() {
                    JIT_STATUS_HALT
                } else {
                    JIT_STATUS_OK
                }
            });
        }
    }
    // SAFETY: the same pointers, passed on unchanged.
    unsafe { super::vm_jit_helpers::step(interp, code, op_idx, fns) }
}
