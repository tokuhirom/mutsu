//! Loop kernels: typing and lowering of `eq` / `ne` / `.chars` over `Str`
//! value lanes (ADR-22513 D2). Each is one call of a leaf helper
//! (`vm_kernel_strv_cmp`); `eq` / `ne` give a `Bool` a branch may test,
//! `.chars` an `Int` lane.

use super::vm_kernel_strv::StrOperand;
use super::vm_kernel_strv_cmp::{chars_call, eq_desc, kernel_strv_chars, kernel_strv_eq};
use super::vm_loop_kernel_emit::Em;
use super::vm_loop_kernel_strv::StrvTyped;
use super::vm_loop_kernel_types::K;
use super::vm_loop_kernel_types::LoopShape;
use super::vm_loop_kernel_typing::Walk;
use super::*;
use cranelift_frontend::Variable;
use std::collections::BTreeMap;

use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{InstBuilder, Value as ClValue, types};

/// An `eq` / `ne` operand's kind: a lane or a `Str` constant.
fn cmp_operand(k: K) -> Option<StrOperand> {
    match k {
        K::StrVal(_) => Some(StrOperand::Lane),
        K::StrConst(_) => Some(StrOperand::Const),
        _ => None,
    }
}

impl Walk<'_> {
    /// The typing of the op at `i` when it compares `Str` values or counts a
    /// lane's characters: `Some(Some(next))` handled, `Some(None)` not such an
    /// op, `None` declines.
    // Cost: O(log s), s = slots the region touches.
    pub(super) fn strv_cmp_step(&mut self, i: usize, stack: &mut Vec<K>) -> Option<Option<usize>> {
        let lanes = &self.t.strv.slot_lanes;
        // The slots the comparison reads; `None` when an operand is a `~`
        // result, which is never loop-invariant.
        let slots: Option<Vec<u32>> = match &self.code.ops[i] {
            OpCode::StrEq | OpCode::StrNe => {
                let (y, x) = (stack.pop()?, stack.pop()?);
                cmp_operand(x)?;
                cmp_operand(y)?;
                let slot_of = |k: K| match k {
                    K::StrVal(lane) => lanes
                        .iter()
                        .find(|(_, l)| **l == lane)
                        .map(|(s, _)| vec![*s]),
                    _ => Some(Vec::new()),
                };
                slot_of(x).zip(slot_of(y)).map(|(mut a, b)| {
                    a.extend(b);
                    a
                })
            }
            OpCode::StrEqLocalConst {
                slot, const_idx, ..
            } => {
                lanes.get(slot)?;
                self.code.constants.get(*const_idx as usize)?.as_str()?;
                Some(vec![*slot])
            }
            OpCode::StrCmpLocals {
                left,
                right,
                kind: 0..=5,
            } => {
                lanes.get(left)?;
                lanes.get(right)?;
                Some(vec![*left, *right])
            }
            op if chars_call(self.code, op).is_some() => {
                let K::StrVal(_) = stack.pop()? else {
                    return None;
                };
                self.t.strv.chars_sites.push(i as u32);
                stack.push(K::Int);
                return Some(Some(i + 1));
            }
            _ => return Some(None),
        };
        if let Some(slots) = slots {
            self.t.strv.cmp_sites.push((i as u32, slots));
        }
        self.t.strv.cmp = true;
        stack.push(K::Bool);
        Some(Some(i + 1))
    }
}

impl Em<'_, '_> {
    /// `x eq y` (or the `StrCmp` comparison `kind` names) of two lanes or
    /// constants, as a `Bool`.
    // Cost: O(1) instructions.
    fn strv_eq(
        &mut self,
        (x, kx): (u32, StrOperand),
        (y, ky): (u32, StrOperand),
        kind: u8,
    ) -> ClValue {
        let a = self.b.ins().iconst(types::I64, i64::from(x));
        let b = self.b.ins().iconst(types::I64, i64::from(y));
        let r = self.strv_call(
            kernel_strv_eq as *const () as usize,
            eq_desc(kx, ky, kind),
            a,
            b,
        );
        self.b.ins().icmp_imm_s(IntCC::NotEqual, r, 0)
    }

    /// The lowering of the op at `i` as [`Walk::strv_cmp_step`] typed it:
    /// `Some(Some(next))` emitted, `Some(None)` not such an op, `None`
    /// declines.
    pub(super) fn strv_cmp_emit(
        &mut self,
        i: usize,
        stack: &mut Vec<(ClValue, K)>,
    ) -> Option<Option<usize>> {
        if chars_call(self.code, &self.code.ops[i]).is_some() {
            let (_, K::StrVal(lane)) = stack.pop()? else {
                return None;
            };
            let a = self.b.ins().iconst(types::I64, i64::from(lane));
            let n = self.strv_call(kernel_strv_chars as *const () as usize, 0, a, a);
            stack.push((n, K::Int));
            return Some(Some(i + 1));
        }
        let operands = match &self.code.ops[i] {
            op @ (OpCode::StrEq | OpCode::StrNe) => {
                let word = |k: K| -> Option<(u32, StrOperand)> {
                    match k {
                        K::StrVal(lane) => Some((u32::from(lane), StrOperand::Lane)),
                        K::StrConst(c) => Some((c, StrOperand::Const)),
                        _ => None,
                    }
                };
                let kind = u8::from(matches!(op, OpCode::StrNe));
                let (_, ky) = stack.pop()?;
                let (_, kx) = stack.pop()?;
                (word(kx)?, word(ky)?, kind)
            }
            OpCode::StrEqLocalConst {
                slot,
                const_idx,
                negate,
            } => (
                (
                    u32::from(*self.strv.slot_lanes.get(slot)?),
                    StrOperand::Lane,
                ),
                (*const_idx, StrOperand::Const),
                u8::from(*negate),
            ),
            OpCode::StrCmpLocals { left, right, kind } => (
                (
                    u32::from(*self.strv.slot_lanes.get(left)?),
                    StrOperand::Lane,
                ),
                (
                    u32::from(*self.strv.slot_lanes.get(right)?),
                    StrOperand::Lane,
                ),
                *kind,
            ),
            _ => return Some(None),
        };
        let r = match self.cmp_memo.get(&(i as u32)).copied() {
            Some(memo) => self.strv_eq_memo(memo, operands),
            None => self.strv_eq(operands.0, operands.1, operands.2),
        };
        stack.push((r, K::Bool));
        Some(Some(i + 1))
    }

    /// A loop-invariant comparison: its first iteration in this run computes
    /// it into `memo`, later ones read it back.
    // Cost: O(1) instructions; one helper call per run.
    fn strv_eq_memo(
        &mut self,
        memo: Variable,
        (x, y, kind): ((u32, StrOperand), (u32, StrOperand), u8),
    ) -> ClValue {
        let known = self.b.use_var(memo);
        let unset = self.b.ins().icmp_imm_s(IntCC::Equal, known, MEMO_UNSET);
        let compute = self.b.create_block();
        let join = self.b.create_block();
        self.b.append_block_param(join, types::I64);
        self.b
            .ins()
            .brif(unset, compute, &[], join, &[known.into()]);
        self.b.switch_to_block(compute);
        let fresh = self.strv_eq(x, y, kind);
        let word = self.b.ins().uextend(types::I64, fresh);
        self.b.def_var(memo, word);
        self.b.ins().jump(join, &[word.into()]);
        self.b.switch_to_block(join);
        let held = self.b.block_params(join)[0];
        self.b.ins().icmp_imm_s(IntCC::NotEqual, held, 0)
    }
}

/// The memo word of a comparison no iteration of this run has made yet.
const MEMO_UNSET: i64 = -1;

/// One memo variable, unset, for each comparison in `strv` whose operands
/// are slot lanes no op in the region writes, and constants: their values
/// cannot change during a run, so neither can the comparison's result. A
/// bailed iteration leaves the kernel, and the next run starts unset.
// Cost: O(n·c), n = ops in the region, c = comparison sites.
pub(super) fn cmp_memo(
    b: &mut cranelift_frontend::FunctionBuilder<'_>,
    code: &CompiledCode,
    shape: &LoopShape,
    strv: &StrvTyped,
) -> BTreeMap<u32, Variable> {
    let mut written: Vec<u32> = Vec::new();
    for (start, end, _) in shape.segments() {
        for op in code.ops.get(start..end).unwrap_or_default() {
            match op {
                OpCode::SetLocal(s)
                | OpCode::ConcatAssignLocal(s, _)
                | OpCode::GetLocalMetaAssign { slot: s, .. }
                | OpCode::SetVarDynamic {
                    local_slot: Some(s),
                    ..
                }
                | OpCode::PreIncrement(_, Some(s))
                | OpCode::PreDecrement(_, Some(s))
                | OpCode::PostIncrement(_, Some(s))
                | OpCode::PostDecrement(_, Some(s)) => written.push(*s),
                _ => {}
            }
        }
    }
    let mut memo = BTreeMap::new();
    for (ip, slots) in &strv.cmp_sites {
        if slots.iter().all(|s| !written.contains(s)) {
            let v = b.declare_var(types::I64);
            let unset = b.ins().iconst(types::I64, MEMO_UNSET);
            b.def_var(v, unset);
            memo.insert(*ip, v);
        }
    }
    memo
}
