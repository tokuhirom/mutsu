//! Loop kernels: typing and lowering of `eq` / `ne` / `.chars` over `Str`
//! value lanes (ADR-22513 D2). Each is one call of a leaf helper
//! (`vm_kernel_strv_cmp`); `eq` / `ne` give a `Bool` a branch may test,
//! `.chars` an `Int` lane.

use super::vm_kernel_strv::StrOperand;
use super::vm_kernel_strv_cmp::{chars_call, eq_desc, kernel_strv_chars, kernel_strv_eq};
use super::vm_loop_kernel_emit::Em;
use super::vm_loop_kernel_types::K;
use super::vm_loop_kernel_typing::Walk;
use super::*;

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
        match &self.code.ops[i] {
            OpCode::StrEq | OpCode::StrNe => {
                let (y, x) = (stack.pop()?, stack.pop()?);
                cmp_operand(x)?;
                cmp_operand(y)?;
            }
            OpCode::StrEqLocalConst {
                slot, const_idx, ..
            } => {
                lanes.get(slot)?;
                self.code.constants.get(*const_idx as usize)?.as_str()?;
            }
            OpCode::StrCmpLocals {
                left,
                right,
                kind: 0 | 1,
            } => {
                lanes.get(left)?;
                lanes.get(right)?;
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
        }
        self.t.strv.cmp = true;
        stack.push(K::Bool);
        Some(Some(i + 1))
    }
}

impl Em<'_, '_> {
    /// `x eq y` (`ne` when `negate`) of two lanes or constants, as a `Bool`.
    // Cost: O(1) instructions.
    fn strv_eq(
        &mut self,
        (x, kx): (u32, StrOperand),
        (y, ky): (u32, StrOperand),
        negate: bool,
    ) -> ClValue {
        let a = self.b.ins().iconst(types::I64, i64::from(x));
        let b = self.b.ins().iconst(types::I64, i64::from(y));
        let r = self.strv_call(
            kernel_strv_eq as *const () as usize,
            eq_desc(kx, ky, negate),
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
        let word = |k: K| -> Option<(u32, StrOperand)> {
            match k {
                K::StrVal(lane) => Some((u32::from(lane), StrOperand::Lane)),
                K::StrConst(c) => Some((c, StrOperand::Const)),
                _ => None,
            }
        };
        let r = match &self.code.ops[i] {
            op @ (OpCode::StrEq | OpCode::StrNe) => {
                let negate = matches!(op, OpCode::StrNe);
                let (_, ky) = stack.pop()?;
                let (_, kx) = stack.pop()?;
                self.strv_eq(word(kx)?, word(ky)?, negate)
            }
            OpCode::StrEqLocalConst {
                slot,
                const_idx,
                negate,
            } => {
                let lane = u32::from(*self.strv.slot_lanes.get(slot)?);
                let negate = *negate;
                self.strv_eq(
                    (lane, StrOperand::Lane),
                    (*const_idx, StrOperand::Const),
                    negate,
                )
            }
            OpCode::StrCmpLocals { left, right, kind } => {
                let l = u32::from(*self.strv.slot_lanes.get(left)?);
                let r = u32::from(*self.strv.slot_lanes.get(right)?);
                let negate = *kind == 1;
                self.strv_eq((l, StrOperand::Lane), (r, StrOperand::Lane), negate)
            }
            op if chars_call(self.code, op).is_some() => {
                let (_, K::StrVal(lane)) = stack.pop()? else {
                    return None;
                };
                let a = self.b.ins().iconst(types::I64, i64::from(lane));
                let n = self.strv_call(kernel_strv_chars as *const () as usize, 0, a, a);
                stack.push((n, K::Int));
                return Some(Some(i + 1));
            }
            _ => return Some(None),
        };
        stack.push((r, K::Bool));
        Some(Some(i + 1))
    }
}
