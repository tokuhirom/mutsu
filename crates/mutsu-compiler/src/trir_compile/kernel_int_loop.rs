//! The chunks whose loops count their iterations, so that a routine that
//! spends its time in them moves to a loop kernel
//! (`trir_ir::loop_heat::LoopHeat`).

use crate::trir_ir::{TrOp, TrParam};

/// Whether a loop kernel has machine code for `op`: native-int arithmetic
/// that wraps, a compare-and-branch, or the `Nil` a sunk `nqp::if` without an
/// `else` leaves.
// Cost: O(1).
fn kernel_takes(op: &TrOp) -> bool {
    match op {
        // A wider literal is an `Int` operand to the kernel.
        TrOp::ConstI(n) => i32::try_from(*n).is_ok(),
        TrOp::LoadI(_)
        | TrOp::StoreI(_)
        | TrOp::IncI(_)
        | TrOp::DecI(_)
        | TrOp::IncIVoid(_)
        | TrOp::DecIVoid(_)
        | TrOp::AddI
        | TrOp::SubI
        | TrOp::MulI
        | TrOp::BitAndI
        | TrOp::BitOrI
        | TrOp::BitXorI
        | TrOp::AddLocalIC { .. }
        | TrOp::AddLocalICVoid { .. }
        | TrOp::Jump(_)
        | TrOp::JumpIfFalseI(_)
        | TrOp::JumpIfTrueI(_)
        | TrOp::JumpCmp { .. }
        | TrOp::JumpCmpC { .. }
        | TrOp::JumpCmpLC { .. }
        | TrOp::ConstObj(_)
        | TrOp::PopI
        | TrOp::PopObj => true,
        _ => false,
    }
}

/// Make every loop of `ops` count its iterations when all of them are loops a
/// kernel may take. A routine with any other loop is better off here, and so
/// is one with an `is rw` parameter, which a call by name binds as a
/// container. Whether it did so.
// Cost: O(n * d), n = ops, d = loop nesting depth.
pub(super) fn count_int_loops(ops: &mut [TrOp], params: &[TrParam]) -> bool {
    if !crate::compile_hooks::loop_kernels() || params.iter().any(|p| p.is_rw) {
        return false;
    }
    let mut back_edges = Vec::new();
    for (at, op) in ops.iter().enumerate() {
        let Some(head) = op.target().filter(|&t| t as usize <= at) else {
            continue;
        };
        if !matches!(op, TrOp::Jump(_)) || !ops[head as usize..=at].iter().all(kernel_takes) {
            return false;
        }
        back_edges.push((at, head));
    }
    for &(at, head) in &back_edges {
        ops[at] = TrOp::JumpBackCounted(head);
    }
    !back_edges.is_empty()
}
