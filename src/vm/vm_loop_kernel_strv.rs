//! Loop kernels: typing and lowering of `Str` values (ADR-22513 D1, D2).
//!
//! A carried slot that holds a plain `Str` and is not an append target
//! (ADR-19681) is a `Str` value slot (`SlotKind::Str`). Its reads and every
//! `~` of the region name a lane of the run's `StrLanes`
//! (`vm_kernel_strv`); `$t = EXPR` stores a lane into the slot's lane. The
//! kernel computes no `Str` itself: each step is a call of a leaf helper.

use super::vm_kernel_strv::{
    MAX_STRV, StrOperand, concat_desc, kernel_strv_concat, kernel_strv_set, set_desc,
};
use super::vm_loop_kernel_emit::Em;
use super::vm_loop_kernel_types::{K, LoopShape};
use super::vm_loop_kernel_typing::Walk;
use super::*;
use crate::opcode::kernel_slot::SlotKind;
use std::collections::BTreeMap;

use cranelift_codegen::ir::{InstBuilder, MemFlagsData, Value as ClValue, types};

/// The `Str` lanes a typed region uses.
#[derive(Clone, Default, Debug)]
pub(super) struct StrvTyped {
    /// Each `Str` value slot's lane, in carried order (`StrLanes::push_slot`).
    pub(super) slot_lanes: BTreeMap<u32, u8>,
    /// Each `~`'s result lane, by the op's ip.
    pub(super) temps: BTreeMap<u32, u8>,
    /// The region assigns a `Str` value slot: each iteration's header
    /// commits the slot lanes (D4).
    pub(super) written: bool,
    /// The region has a `~`: the entry checks it is the built-in one.
    pub(super) concat: bool,
}

impl StrvTyped {
    /// The lanes of the carried `Str` value slots.
    pub(super) fn new(carried: &[(u32, SlotKind)]) -> Self {
        let slot_lanes = carried
            .iter()
            .filter(|c| c.1 == SlotKind::Str)
            .enumerate()
            .map(|(lane, c)| (c.0, lane as u8))
            .collect();
        StrvTyped {
            slot_lanes,
            ..Default::default()
        }
    }

    /// Whether lane `lane` is a `~` result rather than a slot's.
    fn is_temp(&self, lane: u8) -> bool {
        usize::from(lane) >= self.slot_lanes.len()
    }
}

/// The locals of the region that the `Str` value slots must not include:
/// each append target (`$s ~= ...`) and append source (`$s ~= $sep`), which
/// stay `SlotKind::StrLen` (ADR-19681); and the locals the region assigns
/// with `=`, which the entry checks the lean store serves.
// Cost: O(n), n = ops in the region; once per site.
pub(super) fn str_roles(code: &CompiledCode, shape: &LoopShape) -> (Vec<u32>, Vec<u32>) {
    let (mut appended, mut assigned) = (Vec::new(), Vec::new());
    for (start, end, _) in shape.segments() {
        for i in start..end {
            match code.ops.get(i) {
                Some(OpCode::ConcatAssignLocal(s, _)) => {
                    appended.push(*s);
                    if let Some(OpCode::GetLocal(src)) =
                        i.checked_sub(1).and_then(|j| code.ops.get(j))
                    {
                        appended.push(*src);
                    }
                }
                Some(OpCode::SetLocal(s)) => assigned.push(*s),
                _ => {}
            }
        }
    }
    (appended, assigned)
}

/// A `~` operand's kind, or `None` when `k` is not one D2 admits.
fn operand(k: K) -> Option<StrOperand> {
    match k {
        K::StrVal(_) => Some(StrOperand::Lane),
        K::StrConst(_) => Some(StrOperand::Const),
        K::Int => Some(StrOperand::Int),
        _ => None,
    }
}

impl Walk<'_> {
    /// The typing of the op at `i` when it reads, joins or stores a `Str`
    /// value: `Some(Some(next))` handled, `Some(None)` not a `Str` value op,
    /// `None` declines.
    // Cost: O(log s), s = slots the region touches.
    pub(super) fn strv_step(&mut self, i: usize, stack: &mut Vec<K>) -> Option<Option<usize>> {
        match &self.code.ops[i] {
            OpCode::GetLocal(s) if self.t.slot_kind.get(s) == Some(&SlotKind::Str) => {
                stack.push(K::StrVal(*self.t.strv.slot_lanes.get(s)?));
            }
            OpCode::Concat => {
                let (y, x) = (stack.pop()?, stack.pop()?);
                operand(x)?;
                operand(y)?;
                // `$t = A ~ B`: the join goes straight into `$t`'s lane, and
                // the store is then a no-op, unless a read of that lane is
                // still on the stack.
                let store = self.code.ops[i + 1..]
                    .iter()
                    .find(|op| !matches!(op, OpCode::CheckReadOnly(_)));
                let lane = match store {
                    Some(OpCode::SetLocal(s))
                        if self
                            .t
                            .strv
                            .slot_lanes
                            .get(s)
                            .is_some_and(|l| !stack.contains(&K::StrVal(*l))) =>
                    {
                        usize::from(self.t.strv.slot_lanes[s])
                    }
                    _ => {
                        let slots = self.t.strv.slot_lanes.len();
                        let temps = self.t.strv.temps.values();
                        slots + temps.filter(|&&l| usize::from(l) >= slots).count()
                    }
                };
                if lane >= MAX_STRV {
                    return None;
                }
                self.t.strv.temps.insert(i as u32, lane as u8);
                self.t.strv.concat = true;
                stack.push(K::StrVal(lane as u8));
            }
            OpCode::SetLocal(s) if matches!(stack.last(), Some(K::StrVal(_))) => {
                stack.pop();
                self.t.strv.slot_lanes.get(s)?;
                self.t.strv.written = true;
            }
            _ => return Some(None),
        }
        Some(Some(i + 1))
    }
}

impl Em<'_, '_> {
    /// One call of a `Str` lane helper `f` with `desc` and two words.
    // Cost: O(1) instructions.
    fn strv_call(&mut self, f: usize, desc: i64, a: ClValue, b: ClValue) {
        let mf = MemFlagsData::trusted();
        let interp = self
            .b
            .ins()
            .load(self.ptr, mf, self.ctxp, self.elem.interp_offset);
        let desc = self.b.ins().iconst(types::I32, desc);
        let f = self.b.ins().iconst(self.ptr, f as i64);
        self.b
            .ins()
            .call_indirect(self.elem.str_push, f, &[interp, self.ctxp, desc, a, b]);
    }

    /// The iteration header: a new iteration of the slot lanes (D4).
    pub(super) fn strv_commit(&mut self) {
        let off = (std::mem::offset_of!(super::vm_loop_kernel_compile::LoopCtx, strv)
            + std::mem::offset_of!(super::vm_kernel_strv::StrLanes, iter)) as i32;
        let mf = MemFlagsData::trusted();
        let iter = self.b.ins().load(types::I64, mf, self.ctxp, off);
        let iter = self.b.ins().iadd_imm_s(iter, 1);
        self.b.ins().store(mf, iter, self.ctxp, off);
    }

    /// The lowering of the op at `i` when it reads, joins or stores a `Str`
    /// value, as [`Walk::strv_step`] typed it: `Some(Some(next))` emitted,
    /// `Some(None)` not a `Str` value op, `None` declines.
    pub(super) fn strv_emit(
        &mut self,
        i: usize,
        stack: &mut Vec<(ClValue, K)>,
    ) -> Option<Option<usize>> {
        match &self.code.ops[i] {
            OpCode::GetLocal(s) if self.strv.slot_lanes.contains_key(s) => {
                let lane = self.strv.slot_lanes[s];
                let v = self.b.ins().iconst(types::I64, i64::from(lane));
                stack.push((v, K::StrVal(lane)));
            }
            OpCode::Concat => {
                let dst = *self.strv.temps.get(&(i as u32))?;
                let (b, kb) = stack.pop()?;
                let (a, ka) = stack.pop()?;
                let word = |em: &mut Self, v: ClValue, k: K| match k {
                    K::StrVal(lane) => em.b.ins().iconst(types::I64, i64::from(lane)),
                    K::StrConst(c) => em.b.ins().iconst(types::I64, i64::from(c)),
                    _ => v,
                };
                let desc = concat_desc(dst, operand(ka)?, operand(kb)?);
                let (a, b) = (word(self, a, ka), word(self, b, kb));
                self.strv_call(kernel_strv_concat as *const () as usize, desc, a, b);
                let v = self.b.ins().iconst(types::I64, i64::from(dst));
                stack.push((v, K::StrVal(dst)));
            }
            OpCode::SetLocal(s) if matches!(stack.last(), Some((_, K::StrVal(_)))) => {
                let Some((v, K::StrVal(src))) = stack.pop() else {
                    return None;
                };
                let dst = *self.strv.slot_lanes.get(s)?;
                if dst != src {
                    let desc = set_desc(dst, src, self.strv.is_temp(src));
                    self.strv_call(kernel_strv_set as *const () as usize, desc, v, v);
                }
            }
            _ => return Some(None),
        }
        Some(Some(i + 1))
    }
}
