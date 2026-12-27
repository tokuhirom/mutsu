//! One shim call for a run of straight-line ops, in the fast compile tier
//! (`vm_jit_engine::Tier::Fast`, #19631).
//!
//! A large chunk is mostly helper-shim calls, and each call costs its own
//! IR -- callee and argument constants, the call, a status branch and an
//! error-return block -- which Cranelift then lowers and register-allocates
//! op by op. In the fast tier, a run of consecutive straight-line ops with no
//! jump target inside it is emitted as one call of [`step_run`] instead,
//! which dispatches the ops in a loop exactly as a sequence of `step` calls
//! would.

use super::vm_jit::{JIT_STATUS_HALT, JIT_STATUS_OK};
use super::vm_jit_support::{is_division, noarg_shim, step_supported};
use super::*;

/// Whether `op` may be part of a batched run: its `exec_one` arm only ever
/// advances `ip` by one on `Ok`, which is what the `step` list and the
/// payload-free shims already guarantee, plus the three slot/constant ops
/// with dedicated emission.
// Cost: O(1).
fn batchable(op: &OpCode) -> bool {
    step_supported(op)
        || noarg_shim(op).is_some()
        || is_division(op)
        || matches!(
            op,
            OpCode::LoadConst(_) | OpCode::GetLocal(_) | OpCode::SetLocal(_)
        )
}

/// The end of the batched run starting at `i`: the first index at or after
/// `i` that is not batchable, is a jump target (other than `i` itself), starts
/// a borrowable call shape, or is `end`. A result below `i + 2` means "no run
/// worth batching".
///
/// A borrowable call's receiver `GetLocal` (ADR-19599 D1) is never batched:
/// its interpreter arm may run the whole call shape and continue after the
/// `CallMethodMut`, which a run -- whose ops after it are emitted as code that
/// runs regardless -- cannot follow. It keeps its own emission, which branches
/// past the call on `JIT_STATUS_SKIP`.
// Cost: O(r), r = length of the run.
pub(super) fn run_end(
    code: &CompiledCode,
    i: usize,
    end: usize,
    is_target: impl Fn(usize) -> bool,
) -> usize {
    let mut j = i;
    while j < end
        && (j == i || !is_target(j))
        && batchable(&code.ops[j])
        && !starts_borrow_call(code, j)
        && !super::vm_push_s_lexfree::push_s_lexfree_shape(code, j)
        // A fused bind-declaration statement keeps its own shim (#17874).
        && super::vm_jit_bind_decl_step::fused_bind_decl_at(code, j, end, &is_target).is_none()
        // So does a computed one, at its declaration and its subscript.
        && super::vm_jit_bind_decl_step::computed_element_bind_decl_at(code, j, end, &is_target)
            .is_none()
        && !super::vm_jit_bind_decl_step::computed_element_tail_at(code, j, end, &is_target)
    {
        j += 1;
    }
    j
}

/// Whether the op at `j` is the receiver `GetLocal` of a borrowable call
/// shape, which the interpreter arm may execute together with the call.
// Cost: O(1) after the chunk's borrow-site table is built.
fn starts_borrow_call(code: &CompiledCode, j: usize) -> bool {
    matches!(code.ops[j], OpCode::GetLocal(_)) && code.borrow_call_sites().starts_at(j)
}

/// `extern "C"` shim: the ops `from .. to`, one interpreter dispatch each.
///
/// # Safety
/// As every `vm_jit_helpers` shim: the pointers are the live interpreter,
/// chunk and function table the JIT entry received.
// Cost: O(r) dispatches, r = to - from, plus each op's own cost.
pub(super) unsafe extern "C" fn step_run(
    interp: *mut Interpreter,
    code: *const CompiledCode,
    from: u32,
    to: u32,
    fns: *const CompiledFns,
) -> u32 {
    // SAFETY: see the function's safety contract.
    let (interp, code, fns) = unsafe { (&mut *interp, &*code, &*fns) };
    super::vm_jit_helpers::panic_boundary(|| {
        for op_idx in from as usize..to as usize {
            let mut ip = op_idx;
            let r = interp.exec_one_single(
                code,
                &mut ip,
                fns,
                crate::vm::vm_poll::DispatchPolls::enter(code),
            );
            interp.current_code = code as *const CompiledCode as usize;
            match r {
                Ok(()) => {
                    debug_assert_eq!(ip, op_idx + 1, "non-straight-line opcode in a batched run");
                    if interp.control.is_halted() {
                        return JIT_STATUS_HALT;
                    }
                }
                Err(e) => return super::vm_jit_helpers::park_err(interp, e),
            }
        }
        JIT_STATUS_OK
    })
}
