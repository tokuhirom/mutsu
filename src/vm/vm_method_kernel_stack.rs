//! The stack bookkeeping a method kernel's compilation does over its op list
//! (`vm_method_kernel`): the depth each op leaves, the joins at forward jump
//! targets, the `~` chain fusion, and the zero-argument call shape that makes
//! a read an accessor read.

use super::vm_method_kernel::KOp;
use super::*;

/// The longest chain one `ConcatN` joins.
const MAX_CONCAT_FUSE: u8 = 8;

/// `ops` with each left-associated `~` chain fused into one `ConcatN`:
/// `a b ~ c ~` (`ConcatN(2)` twice) becomes `a b c ConcatN(3)`.
///
/// Every kernel op is pure and a kernel that bails discards everything it
/// computed, so joining the pieces after the last one is evaluated rather
/// than after each one gives the same answer: a piece is a plain `Str`,
/// `Int` or `Num` by the time it is on the stack (anything else bails the
/// whole kernel before any join), so no `.Str` call can be moved past
/// another piece's evaluation. NFC is renormalized once over the join, which
/// equals renormalizing at each seam (canonical equivalence is preserved by
/// concatenation).
// Cost: O(n), n = ops, once per plan.
pub(super) fn fuse_concats(ops: &[KOp]) -> Vec<KOp> {
    let mut out: Vec<KOp> = Vec::with_capacity(ops.len());
    // For each value on the expression stack, the index in `out` of the op
    // that produced it.
    let mut producers: Vec<usize> = Vec::new();
    for &op in ops {
        match op {
            KOp::Int(_)
            | KOp::Num(_)
            | KOp::Str(_)
            | KOp::Param(_)
            | KOp::Attr(_)
            | KOp::ParamAccessor(..)
            | KOp::SelfMethod(..)
            | KOp::AttrAccessor(..)
            | KOp::AttrElems(_)
            | KOp::Nil
            | KOp::SelfValue => {
                producers.push(out.len());
                out.push(op);
            }
            KOp::PowConst(_) | KOp::Sqrt | KOp::Negate | KOp::Not | KOp::Defined => {
                if let Some(top) = producers.last_mut() {
                    *top = out.len();
                }
                out.push(op);
            }
            // Only a kernel without jumps is fused, and `Dup`/`Pop` come only
            // with the jumps of `&&`/`||`; a comparison ends no chain.
            KOp::NumCmp(_) | KOp::StrEq(_) | KOp::MaxMin(_) => {
                producers.pop();
                if let Some(top) = producers.last_mut() {
                    *top = out.len();
                }
                out.push(op);
            }
            KOp::Dup
            | KOp::Pop
            | KOp::JumpIfFalse(_)
            | KOp::JumpIfTrue(_)
            | KOp::Jump(_)
            | KOp::Ret
            | KOp::Bail
            | KOp::AttrStore(_) => {
                return ops.to_vec();
            }
            // A construction ends every chain among its arguments.
            KOp::New(_, n) => {
                let keep = producers.len().saturating_sub(usize::from(n));
                producers.truncate(keep);
                producers.push(out.len());
                out.push(op);
            }
            KOp::Add | KOp::Sub | KOp::Mul | KOp::ConcatN(_) => {
                let _right = producers.pop();
                let left = producers.pop();
                let n = match (op, left.map(|l| (l, out[l]))) {
                    // The left operand is itself a chain: its pieces stay on
                    // the stack and this `~` joins one more. Every op after
                    // `l` produced the right operand, so no producer index
                    // below `l` moves.
                    (KOp::ConcatN(2), Some((l, KOp::ConcatN(m)))) if m < MAX_CONCAT_FUSE => {
                        out.remove(l);
                        Some(m + 1)
                    }
                    _ => None,
                };
                producers.push(out.len());
                out.push(n.map_or(op, KOp::ConcatN));
            }
        }
    }
    out
}

/// The deepest value stack `ops` reach, or `None` if they underflow.
// Cost: O(n), n = ops.
pub(super) fn stack_need(ops: &[KOp]) -> Option<usize> {
    let (mut depth, mut max) = (0usize, 0usize);
    for op in ops {
        let (takes, gives) = stack_effect(*op);
        depth = depth.checked_sub(takes)? + gives;
        max = max.max(depth);
    }
    Some(max)
}

/// How many values `op` takes off the stack and how many it leaves (on the
/// fall-through path; `JumpIfTrue` keeps its value on both).
// Cost: O(1).
pub(super) fn stack_effect(op: KOp) -> (usize, usize) {
    match op {
        KOp::Int(_)
        | KOp::Num(_)
        | KOp::Str(_)
        | KOp::Param(_)
        | KOp::Attr(_)
        | KOp::ParamAccessor(..)
        | KOp::SelfMethod(..)
        | KOp::AttrAccessor(..)
        | KOp::AttrElems(_)
        | KOp::Nil
        | KOp::SelfValue => (0, 1),
        KOp::Add | KOp::Sub | KOp::Mul | KOp::NumCmp(_) | KOp::StrEq(_) | KOp::MaxMin(_) => (2, 1),
        KOp::ConcatN(n) => (usize::from(n), 1),
        KOp::New(_, n) => (usize::from(n), 1),
        KOp::PowConst(_) | KOp::Sqrt | KOp::Negate | KOp::Not | KOp::Defined => (1, 1),
        KOp::Dup => (1, 2),
        KOp::Pop | KOp::JumpIfFalse(_) | KOp::AttrStore(_) | KOp::Ret => (1, 0),
        KOp::JumpIfTrue(_) => (1, 1),
        KOp::Jump(_) | KOp::Bail => (0, 0),
    }
}

/// At body op `at`, join the stack depths the forward jumps landing there
/// carry with the fall-through one (`live`): all must agree. Joined entries
/// leave `at_target`. `false`: they disagree, or nothing reaches `at`.
// Cost: O(j), j = pending jumps.
pub(super) fn join_depths(
    at_target: &mut Vec<(usize, usize)>,
    at: usize,
    depth: &mut usize,
    live: &mut bool,
) -> bool {
    let mut k = 0;
    while k < at_target.len() {
        if at_target[k].0 != at {
            k += 1;
            continue;
        }
        let (_, d) = at_target.swap_remove(k);
        if !*live {
            *depth = d;
            *live = true;
        } else if *depth != d {
            return false;
        }
    }
    *live
}

/// Whether the call on the local read at `body.ops[i]` is asked for its
/// container by a marker a kernel may pass over. A kernel stores nothing an
/// accessor reads back, so no later operand writes what an earlier one read,
/// and the value serves as well as the container would. Not for a call that
/// ends the body, whose container may be the answer.
// Cost: O(1).
pub(super) fn marked_read(body: &CompiledCode, i: usize, phase_step: bool) -> bool {
    match body.ops.get(i + 1) {
        Some(OpCode::MarkAccessorRefContext) => {
            phase_step
                || !matches!(
                    body.ops.get(i + 3),
                    None | Some(OpCode::Return | OpCode::Jump(_))
                )
        }
        // `max`/`min`, the only call a kernel makes that takes the request,
        // reads its value.
        Some(OpCode::MarkRwArgRefContext { .. }) => phase_step,
        _ => false,
    }
}

/// The method name of a zero-argument, unmodified call on the value local
/// `slot` pushes at `body.ops[i]`, with whether it is a `CallMethodMut` (a
/// call on the variable, which only `self` may take here). `.sqrt` is the
/// numeric op, not a call.
// Cost: O(1).
pub(super) fn zero_arg_call_after(
    body: &CompiledCode,
    i: usize,
    slot: u32,
) -> Option<(Symbol, bool)> {
    match body.ops.get(i + 1)? {
        OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        } if !crate::sym_in!(body.const_sym(*name_idx), "sqrt" | "defined") => {
            Some((body.const_sym(*name_idx), false))
        }
        OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            target_slot: Some(target),
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
            named_spec_idx: None,
            ..
        } if *target == slot
            && !crate::sym_in!(body.const_sym(*name_idx), "sqrt" | "VAR" | "defined") =>
        {
            Some((body.const_sym(*name_idx), true))
        }
        _ => None,
    }
}

/// Whether `body.ops[at]`, a `GetLocal(idx)` of an `@`/`%` attribute of the
/// receiver in `cc`, is followed by the zero-argument `.elems` call on it
/// (`@!a.elems`): the pair a kernel reads as `KOp::AttrElems`.
// Cost: O(1).
pub(super) fn attr_elems_call_after(
    cc: &CompiledCode,
    body: &CompiledCode,
    at: usize,
    idx: u32,
) -> bool {
    matches!(cc.local_attr_key(idx as usize), Some((_, _, '@' | '%')))
        && matches!(
            body.ops.get(at + 1),
            Some(OpCode::CallMethodMut {
                name_idx,
                arity: 0,
                modifier_idx: None,
                quoted: false,
                arg_sources_idx: None,
                named_spec_idx: None,
                target_slot: Some(slot),
                ..
            }) if *slot == idx && body.const_sym(*name_idx) == crate::sym!("elems")
        )
}

/// Whether kernels may run at all (`vm_kernel::kernels_enabled`).
// Cost: O(1).
#[inline]
pub(super) fn kernels_on() -> bool {
    #[cfg(feature = "jit")]
    {
        super::vm_kernel::kernels_enabled()
    }
    #[cfg(not(feature = "jit"))]
    {
        false
    }
}
