//! The static support scan of a JIT range compile (`vm_jit_compile`): which
//! opcode ranges the bytecode JIT accepts, and their branch targets.

use super::vm_jit_support::{noarg_shim, step_supported};
use super::*;

/// The support scan of [`super::vm_jit_compile::compile_range`]: the range's branch targets, or
/// `None` when an op outside the supported set rejects it.
// Cost: O(b), b = the range's opcodes.
pub(super) fn scan_range(
    code: &CompiledCode,
    start: usize,
    end: usize,
) -> Option<std::collections::HashSet<usize>> {
    // Static support scan + jump-target collection. Any opcode outside the
    // Tier A set rejects the whole range (no partial compilation).
    let mut targets: std::collections::HashSet<usize> = std::collections::HashSet::new();
    for (i, op) in code.ops[start..end]
        .iter()
        .enumerate()
        .map(|(k, op)| (start + k, op))
    {
        // A `push_s` run's shim may continue after the run's `NqpOp`
        // (`vm_jit_compile::push_s_lexfree_skip`), so that op is a target.
        if matches!(op, OpCode::GetLexFree { .. })
            && let Some(skip) = super::vm_jit_compile::push_s_lexfree_skip(code, i, end)
        {
            targets.insert(skip);
        }
        if noarg_shim(op).is_some() || step_supported(op) {
            continue;
        }
        match op {
            // A lexically imported routine's call (#14371): the op consumes
            // the op after it when it runs the call itself, so `i + 2` is a
            // branch target. Admitted only for the four ops its sites consume
            // (not `GetExportTermOrJump`, whose term site jumps elsewhere).
            // A built-in operator inside a unit with a `use` (ADR-8751 stage 2):
            // the prefix either runs the operator op after it with the bound
            // user candidates in scope (status SKIP, continue at `i + 2`) or
            // leaves it to run as itself. Admitted for a straight-line
            // operator op only.
            OpCode::LexImportBuiltinOp { .. }
                if i + 2 <= end
                    && code.ops.get(i + 1).is_some_and(|next| {
                        !matches!(
                            next,
                            OpCode::Jump(_)
                                | OpCode::JumpIfFalse(_)
                                | OpCode::JumpIfTrue(_)
                                | OpCode::JumpIfNotNil(_)
                                | OpCode::StateVarInitGuard(..)
                                | OpCode::Return
                                | OpCode::LexImportCall { .. }
                                | OpCode::LexImportBuiltinOp { .. }
                        ) && (noarg_shim(next).is_some() || step_supported(next))
                    }) =>
            {
                targets.insert(i + 2);
            }
            OpCode::LexImportCall { .. }
                if matches!(
                    code.ops.get(i + 1),
                    Some(
                        OpCode::CallFunc { .. }
                            | OpCode::CallOnCodeVar { .. }
                            | OpCode::GetCodeVar(_)
                            | OpCode::GetBareWord(..)
                    )
                ) && i + 2 <= end =>
            {
                targets.insert(i + 2);
            }
            // The receiver read of a borrowable call shape (ADR-19599 D1):
            // when the shim runs the call there, execution continues after
            // the `CallMethodMut`, so that op is a branch target.
            OpCode::GetLocal(_)
                if let Some(skip) = super::vm_jit_compile::borrow_call_skip(code, i, end) =>
            {
                targets.insert(skip);
            }
            OpCode::LoadConst(_)
            | OpCode::GetLocal(_)
            | OpCode::SetLocal(_)
            | OpCode::SetLocalRaw(_)
            | OpCode::ConcatAssignLocal(..)
            | OpCode::MarkArrayShareSource(_)
            | OpCode::CheckReadOnly(_)
            | OpCode::CheckReadOnlyModify(_)
            | OpCode::SetLocalDecl { .. }
            | OpCode::ContainerizePair
            | OpCode::CallFunc { .. }
            | OpCode::CallFuncNamed { .. }
            | OpCode::CallMethod { .. }
            | OpCode::CallMethodMut { .. }
            | OpCode::Return => {}
            OpCode::Jump(t)
            | OpCode::JumpIfFalse(t)
            | OpCode::JumpIfTrue(t)
            | OpCode::JumpIfNotNil(t) => {
                let t = *t as usize;
                if t < start || t > end {
                    // A jump escaping the range (can only come from a
                    // mis-shaped range request, not a loop body).
                    crate::vm::vm_stats::record_jit_bailout(op);
                    return None;
                }
                targets.insert(t);
            }
            // A branch body declaring a block-local `my`: its shim runs the
            // body and the generated code continues at `body_end`
            // (`vm_jit_block_local_step`). The body's own ops are scanned
            // like the rest of the range.
            OpCode::BlockLocalScope { body_end, .. } => {
                let t = *body_end as usize;
                if t <= i || t > end {
                    crate::vm::vm_stats::record_jit_bailout(op);
                    return None;
                }
                targets.insert(t);
            }
            // The shim runs the in-place body and the generated code goes on
            // at `end`, or at `body_end` for the ordinary call
            // (`vm_protect_region`).
            OpCode::ProtectRegion {
                body_end, end: to, ..
            } => {
                let (call, to) = (*body_end as usize, *to as usize);
                if call <= i || to < call || to > end {
                    crate::vm::vm_stats::record_jit_bailout(op);
                    return None;
                }
                targets.insert(call);
                targets.insert(to);
            }
            OpCode::StateVarInitGuard(_, jump_to) => {
                let t = *jump_to as usize;
                if t < start || t > end {
                    crate::vm::vm_stats::record_jit_bailout(op);
                    return None;
                }
                targets.insert(t);
                // The op after its `StateVarInit`, where a steady-state guard
                // jumps past it (`state_var_init_guard_cond3`).
                if t < end {
                    targets.insert(t + 1);
                }
            }
            other => {
                crate::vm::vm_stats::record_jit_bailout(other);
                return None;
            }
        }
    }
    Some(targets)
}
