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
    /// The lanes of each inlined `Str` call's lane-producing ops
    /// (`ReadStr`, `Concat`), in program order, by the call's ip.
    pub(super) inline_lanes: BTreeMap<u32, Vec<u8>>,
    /// The region has an `eq` / `ne` of `Str` values: the entry checks they
    /// are the built-in operators.
    pub(super) cmp: bool,
    /// The `.chars` calls on lanes (the call's ip), vouched for at entry.
    pub(super) chars_sites: Vec<u32>,
    /// Each `Str` comparison over slot lanes and constants only: its ip and
    /// the slots it reads (`vm_loop_kernel_strv_cmp::cmp_memo`).
    pub(super) cmp_sites: Vec<(u32, Vec<u32>)>,
}

impl StrvTyped {
    /// The lanes of the carried `Str` value slots.
    pub(super) fn new(carried: &[(u32, SlotKind)]) -> Self {
        let slot_lanes = carried
            .iter()
            .filter(|c| matches!(c.1, SlotKind::Str | SlotKind::Val))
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

    /// The next free temporary lane; `None` past `MAX_STRV`.
    fn next_temp(&self) -> Option<u8> {
        let slots = self.slot_lanes.len();
        let temps = self
            .temps
            .values()
            .chain(self.inline_lanes.values().flatten());
        let lane = slots + temps.filter(|&&l| usize::from(l) >= slots).count();
        (lane < MAX_STRV).then_some(lane as u8)
    }

    /// The lane `$t = <value>` at op `i` (the store after any readonly check)
    /// writes straight into: `$t`'s own, unless a read of it is still on
    /// `stack`.
    fn fused_store(&self, code: &CompiledCode, i: usize, stack: &[K]) -> Option<u8> {
        let store = code.ops[i + 1..]
            .iter()
            .find(|op| !matches!(op, OpCode::CheckReadOnly(_)));
        match store {
            Some(OpCode::SetLocal(s)) => self
                .slot_lanes
                .get(s)
                .copied()
                .filter(|l| !stack.contains(&K::StrVal(*l))),
            _ => None,
        }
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
                    // The appended operand's read, past the read-only check
                    // `~=` puts between it and the append: a slot it reads is
                    // an append source (`kernel_str_append_slot`), not a lane.
                    let mut j = i;
                    while let Some(k) = j.checked_sub(1) {
                        j = k;
                        if !matches!(code.ops.get(j), Some(OpCode::CheckReadOnlyModify(_))) {
                            break;
                        }
                    }
                    if j < i
                        && let Some(OpCode::GetLocal(src)) = code.ops.get(j)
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
        K::InlineStr(_) => Some(StrOperand::Inline),
        K::StrAttr(_) => Some(StrOperand::Attr),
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
                // the store is then a no-op.
                let lane = match self.t.strv.fused_store(self.code, i, stack) {
                    Some(lane) => lane,
                    None => self.t.strv.next_temp()?,
                };
                self.t.strv.temps.insert(i as u32, lane);
                self.t.strv.concat = true;
                stack.push(K::StrVal(lane));
            }
            OpCode::SetLocal(s) if matches!(stack.last(), Some(K::StrVal(_))) => {
                stack.pop();
                self.t.strv.slot_lanes.get(s)?;
                self.t.strv.written = true;
            }
            _ => return self.strv_cmp_step(i, stack),
        }
        Some(Some(i + 1))
    }
}

impl Walk<'_> {
    /// The lanes of the inlined call at `i` whose result is a `Str`
    /// (ADR-22513 D3): one per `ReadStr` and `Concat`, the last one `$t`'s
    /// own when the call's value is stored into `$t` next. Returns the
    /// result's lane; `None` declines.
    // Cost: O(k), k = program ops.
    pub(super) fn strv_inline(
        &mut self,
        i: usize,
        inline: &crate::opcode::kernel_slot::ObjInline,
        stack: &[K],
    ) -> Option<u8> {
        use crate::opcode::kernel_slot::InlineOp;
        // The program's values: a lane (by its event), an attribute not read
        // yet, a constant, or a number.
        #[derive(Clone, Copy, PartialEq)]
        enum V {
            Lane(usize),
            Attr,
            Const,
            Int,
            Num,
        }
        // Each event that fills a lane, in program order: a `~`, or an
        // attribute read into a lane (both operands of one `~` attributes,
        // or the program's value).
        let mut events = 0usize;
        let mut vals: Vec<V> = Vec::new();
        for op in inline.ops.iter() {
            match *op {
                // Read in place by the `~` that consumes it (or into a lane
                // below); a scalar-replaced object's attributes are numeric
                // lanes.
                InlineOp::ReadStr { slot, layout, attr } => {
                    if self.objs.virt_of(slot).is_some() {
                        return None;
                    }
                    super::vm_kernel_strv::attr_word(slot, layout, attr)?;
                    vals.push(V::Attr);
                }
                InlineOp::Str(_) => vals.push(V::Const),
                InlineOp::Concat => {
                    let (y, x) = (vals.pop()?, vals.pop()?);
                    if x == V::Num || y == V::Num {
                        return None;
                    }
                    if (x, y) == (V::Attr, V::Attr) {
                        events += 1;
                    }
                    self.t.strv.concat = true;
                    vals.push(V::Lane(events));
                    events += 1;
                }
                InlineOp::Int(_) | InlineOp::Checked(_) => vals.push(V::Int),
                InlineOp::Num(_) => vals.push(V::Num),
                InlineOp::Read { num, .. } => vals.push(if num { V::Num } else { V::Int }),
                InlineOp::Add | InlineOp::Sub | InlineOp::Mul => {
                    let (y, x) = (vals.pop()?, vals.pop()?);
                    vals.push(match (x, y) {
                        (V::Int, V::Int) => V::Int,
                        (V::Int | V::Num, V::Int | V::Num) => V::Num,
                        _ => return None,
                    });
                }
                InlineOp::Pow(_) | InlineOp::Negate => {
                    if !matches!(vals.last()?, V::Int | V::Num) {
                        return None;
                    }
                }
                InlineOp::Sqrt => {
                    if !matches!(vals.pop()?, V::Int | V::Num) {
                        return None;
                    }
                    vals.push(V::Num);
                }
            }
        }
        // The program's value: the last event's lane, or the attribute read
        // into a lane as one more event.
        match (vals.pop()?, vals.is_empty()) {
            (V::Lane(e), true) if e + 1 == events => {}
            (V::Attr, true) => events += 1,
            _ => return None,
        }
        // Every event a temporary lane but the last, which is `$t`'s own
        // when the call's value is stored into `$t` next.
        let fused = self
            .t
            .strv
            .fused_store(self.code, inline.call_ip as usize, stack);
        let mut lanes: Vec<u8> = Vec::with_capacity(events);
        for e in 0..events {
            let lane = match fused {
                Some(l) if e + 1 == events => l,
                _ => self.t.strv.next_temp()?,
            };
            lanes.push(lane);
            self.t.strv.inline_lanes.insert(i as u32, lanes.clone());
        }
        lanes.last().copied()
    }
}

impl Em<'_, '_> {
    /// One call of a `Str` lane helper `f` with `desc` and two words.
    // Cost: O(1) instructions.
    pub(super) fn strv_call(&mut self, f: usize, desc: i64, a: ClValue, b: ClValue) -> ClValue {
        let mf = MemFlagsData::trusted();
        let interp = self
            .b
            .ins()
            .load(self.ptr, mf, self.ctxp, self.elem.interp_offset);
        let desc = self.b.ins().iconst(types::I32, desc);
        let f = self.b.ins().iconst(self.ptr, f as i64);
        let call =
            self.b
                .ins()
                .call_indirect(self.elem.str_push, f, &[interp, self.ctxp, desc, a, b]);
        self.b.inst_results(call)[0]
    }

    /// The `ReadStr` a `K::StrAttr(packed)` names.
    fn strv_attr_op(&self, packed: u32) -> Option<(u32, u32, u32)> {
        let inline = self.objs.inlines.get((packed >> 16) as usize)?;
        match *inline.ops.get((packed & 0xffff) as usize)? {
            crate::opcode::kernel_slot::InlineOp::ReadStr { slot, layout, attr } => {
                Some((slot, layout, attr))
            }
            _ => None,
        }
    }

    /// The attribute `K::StrAttr(packed)` names read into lane `dst`; a
    /// decline bails.
    // Cost: O(1) instructions.
    fn strv_read_attr(&mut self, packed: u32, dst: u8) -> Option<(ClValue, K)> {
        let (slot, layout, attr) = self.strv_attr_op(packed)?;
        let a = (u64::from(layout) << 32 | u64::from(attr)) as i64;
        let (interp, _) = self.elem_ptrs();
        let slot_v = self.b.ins().iconst(types::I32, i64::from(slot));
        let a = self.b.ins().iconst(types::I64, a);
        let b = self.b.ins().iconst(types::I64, i64::from(dst));
        let null = self.b.ins().iconst(self.ptr, 0);
        let f = self.b.ins().iconst(
            self.ptr,
            super::vm_kernel_strv::loop_obj_read_str as *const () as usize as i64,
        );
        let call = self.b.ins().call_indirect(
            self.elem.read2,
            f,
            &[interp, self.ctxp, slot_v, a, b, null],
        );
        let status = self.b.inst_results(call)[0];
        let ok = self.b.ins().icmp_imm_s(
            cranelift_codegen::ir::condcodes::IntCC::Equal,
            status,
            i64::from(super::vm_loop_kernel_obj::OBJ_READ_OK),
        );
        self.guard(ok);
        let v = self.b.ins().iconst(types::I64, i64::from(dst));
        Some((v, K::StrVal(dst)))
    }

    /// The value of a `Str` program left on top: an attribute not read yet
    /// goes into its lane (the program's last).
    pub(super) fn strv_inline_end(
        &mut self,
        top: (ClValue, K),
        lanes: &mut impl Iterator<Item = u8>,
    ) -> Option<(ClValue, K)> {
        match top {
            (_, K::StrAttr(packed)) => self.strv_read_attr(packed, lanes.next()?),
            top => Some(top),
        }
    }

    /// `x ~ y` into lane `dst`.
    // Cost: O(1) instructions.
    fn strv_join(
        &mut self,
        dst: u8,
        (a, ka): (ClValue, K),
        (b, kb): (ClValue, K),
    ) -> Option<(ClValue, K)> {
        let word = |em: &mut Self, v: ClValue, k: K| -> Option<ClValue> {
            Some(match k {
                K::StrVal(lane) => em.b.ins().iconst(types::I64, i64::from(lane)),
                K::StrConst(c) | K::InlineStr(c) => em.b.ins().iconst(types::I64, i64::from(c)),
                K::StrAttr(packed) => {
                    let (slot, layout, attr) = em.strv_attr_op(packed)?;
                    let w = super::vm_kernel_strv::attr_word(slot, layout, attr)?;
                    em.b.ins().iconst(types::I64, w)
                }
                _ => v,
            })
        };
        let desc = concat_desc(dst, operand(ka)?, operand(kb)?);
        let (a, b) = (word(self, a, ka)?, word(self, b, kb)?);
        let status = self.strv_call(kernel_strv_concat as *const () as usize, desc, a, b);
        // A join that reads an attribute in place may decline.
        if matches!(ka, K::StrAttr(_)) || matches!(kb, K::StrAttr(_)) {
            let ok =
                self.b
                    .ins()
                    .icmp_imm_s(cranelift_codegen::ir::condcodes::IntCC::Equal, status, 0);
            self.guard(ok);
        }
        let v = self.b.ins().iconst(types::I64, i64::from(dst));
        Some((v, K::StrVal(dst)))
    }

    /// One `Str` op of the inlined call at index `k` of `ObjPrograms::inlines`
    /// (ADR-22513 D3), taking its lanes from `lanes` in program order as
    /// [`Walk::strv_inline`] assigned them.
    // Cost: O(1) instructions.
    pub(super) fn strv_inline_op(
        &mut self,
        k: usize,
        idx: usize,
        op: crate::opcode::kernel_slot::InlineOp,
        stack: &mut Vec<(ClValue, K)>,
        lanes: &mut impl Iterator<Item = u8>,
    ) -> Option<()> {
        use crate::opcode::kernel_slot::InlineOp;
        match op {
            InlineOp::ReadStr { .. } => {
                let packed = u32::try_from(k).ok()? << 16 | u32::try_from(idx).ok()?;
                let v = self.b.ins().iconst(types::I64, 0);
                stack.push((v, K::StrAttr(packed)));
            }
            InlineOp::Str(c) => {
                let packed = u32::try_from(k).ok()? << 16 | c;
                let v = self.b.ins().iconst(types::I64, i64::from(packed));
                stack.push((v, K::InlineStr(packed)));
            }
            InlineOp::Concat => {
                let y = stack.pop()?;
                let mut x = stack.pop()?;
                // One attribute per `~` is read in place; the other first
                // goes into a lane.
                if let ((_, K::StrAttr(px)), (_, K::StrAttr(_))) = (x, y) {
                    x = self.strv_read_attr(px, lanes.next()?)?;
                }
                let dst = lanes.next()?;
                stack.push(self.strv_join(dst, x, y)?);
            }
            _ => return None,
        }
        Some(())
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
                let y = stack.pop()?;
                let x = stack.pop()?;
                stack.push(self.strv_join(dst, x, y)?);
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
            _ => return self.strv_cmp_emit(i, stack),
        }
        Some(Some(i + 1))
    }
}
