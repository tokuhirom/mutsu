//! The JIT shim for a `state` declaration's `StateVarInit` op.
//!
//! A JIT body ran `StateVarInit` through the generic `step` shim: an
//! `exec_one` call, its dispatch prologue and the opcode-group match, once per
//! execution of every `state` declaration (#7573: `sub foo () {$ = 42}; for
//! ^N { $ = foo }` pays it twice per iteration). This shim calls the op's body
//! (`Interpreter::exec_state_var_init_op`, which the interpreter arm runs too)
//! directly. A Proxy initializer's FETCH is left to `step`; the body's own
//! error (a refused `Nil` element) is parked as `step` parks it. Same safety contract as every shim in `vm_jit_helpers`.

use super::vm_jit::{JIT_STATUS_HALT, JIT_STATUS_OK};
use super::*;

/// `extern "C"` shim: the `StateVarInit` op at `op_idx`.
///
/// # Safety
/// As every `vm_jit_helpers` shim: the pointers are the live interpreter,
/// chunk and function table the JIT entry received.
// Cost: as `Interpreter::exec_state_var_init_op`.
pub(super) unsafe extern "C" fn state_var_init_step(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    {
        // SAFETY: see the function's safety contract; the borrows end before
        // `step` re-derives its own.
        let (vm, chunk) = unsafe { (&mut *interp, &*code) };
        if let Some(OpCode::StateVarInit(slot, key)) = chunk.ops.get(op_idx as usize)
            && !vm.stack.last().is_some_and(Value::is_proxy_value)
        {
            let (slot, key) = (*slot, *key);
            return super::vm_jit_helpers::panic_boundary(|| {
                let r = vm.exec_state_var_init_op(chunk, slot, key);
                vm.current_code = chunk as *const CompiledCode as usize;
                if let Err(e) = r {
                    // A native array's `Nil` initializer element (#21189).
                    super::vm_jit_helpers::park_op_err(vm, chunk, op_idx, e)
                } else if vm.control.is_halted() {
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
