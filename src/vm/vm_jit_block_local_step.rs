//! The JIT shim for a branch body that declares a block-local `my`
//! (`BlockLocalScope`).
//!
//! The op is not straight-line: its interpreter arm runs the body
//! `ip+1 .. body_end` itself (`Interpreter::exec_block_local_scope_op`) and
//! leaves `ip` at `body_end`. Unlisted in the JIT's support scan, it rejected
//! the whole loop body around it, so a loop whose `if` branch declares
//! `my int $base` ran interpreted on every iteration (LLM::Chat's JSON string
//! escaper). The shim runs the op the way the arm does and reports
//! [`JIT_STATUS_SKIP`]: the generated code then continues at `body_end`,
//! which the support scan registers as a branch target. The body's own ops
//! stay unreachable in the generated code. A control signal (`last`, `next`)
//! or an error raised inside the body is parked as any shim's error is, and
//! the loop around the JIT body handles it as it handles one from an
//! interpreted iteration.

use super::vm_jit::{JIT_STATUS_HALT, JIT_STATUS_SKIP};
use super::*;

/// `extern "C"` shim: the `BlockLocalScope` op at `op_idx`.
/// [`JIT_STATUS_SKIP`] when the body ran to its end (continue at
/// `body_end`); an error, halt or parked-error status otherwise.
///
/// # Safety
/// As every `vm_jit_helpers` shim: the pointers are the live interpreter,
/// chunk and function table the JIT entry received.
// Cost: as `Interpreter::exec_block_local_scope_op`: O(w + d) plus the body.
pub(super) unsafe extern "C" fn block_local_scope_step(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    op_idx: u32,
    fns: *const CompiledFns,
) -> u32 {
    // SAFETY: see the function's safety contract.
    let (vm, chunk, fns) = unsafe { (&mut *interp, &*code, &*fns) };
    let ip0 = op_idx as usize;
    let Some(&OpCode::BlockLocalScope {
        body_end,
        succeed_boundary,
    }) = chunk.ops.get(ip0)
    else {
        return super::vm_jit_helpers::park_err(
            vm,
            RuntimeError::new("internal: BlockLocalScope shim called on another opcode"),
        );
    };
    super::vm_jit_helpers::panic_boundary(|| {
        let mut ip = ip0;
        vm.sync_source_line(chunk, ip);
        let r = vm.exec_block_local_scope_op(chunk, body_end, succeed_boundary, &mut ip, fns);
        vm.current_code = chunk as *const CompiledCode as usize;
        match r {
            Ok(()) if vm.control.is_halted() => JIT_STATUS_HALT,
            Ok(()) if ip == body_end as usize => JIT_STATUS_SKIP,
            // The arm always ends at `body_end`; anything else would make
            // the generated code continue at the wrong op.
            Ok(()) => super::vm_jit_helpers::park_err(
                vm,
                RuntimeError::new("internal: BlockLocalScope body did not end at body_end"),
            ),
            Err(e) => super::vm_jit_helpers::park_err(vm, e),
        }
    })
}
