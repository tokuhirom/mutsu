//! Loop kernels: typing and lowering of the calls on virtual receivers the
//! entry resolved (ADR-22539 D2, D3, `vm_loop_kernel_call`).
//!
//! The receiver's read (`K::VirtRef`) or the temporary a constructing call
//! built (`K::VTemp`) is a typing-pass value no other op takes (every other
//! consumer declines on its kind, and neither may cross a join,
//! `k_is_pending`). The call pops it with its arguments and runs its
//! program over the receiver's lanes: SSA values, so a temporary costs no
//! store at all.

use super::vm_loop_kernel_emit::Em;
use super::vm_loop_kernel_k::K;
use super::vm_loop_kernel_typing::Walk;

use crate::opcode::kernel_slot::{CallOp, CallRecv, InlineOp, ObjCall, SlotKind};
use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{InstBuilder, Value as ClValue, types};
use std::collections::BTreeMap;

/// The layout slot each lane of `call`'s receiver holds.
// Cost: O(1).
fn recv_attrs<'a>(
    objs: &'a crate::opcode::kernel_slot::ObjPrograms,
    call: &ObjCall,
) -> Option<&'a [u32]> {
    match call.recv {
        CallRecv::Slot(s) => Some(&objs.virt_of(s)?.attrs),
        CallRecv::Temp(t) => Some(&objs.calls.get(t as usize)?.temp.as_ref()?.attrs),
    }
}

/// The machine kind of `k`.
// Cost: O(1).
fn kind_k(k: SlotKind) -> Option<K> {
    match k {
        SlotKind::Int => Some(K::Int),
        SlotKind::Num => Some(K::Num),
        _ => None,
    }
}

impl Walk<'_> {
    /// The typing of the op at `i` when it is a call on a virtual receiver
    /// or that receiver's read: `Some(Some(next))` handled, `Some(None)` not
    /// such an op, `None` declines.
    // Cost: O(c + k), c = such calls, k = the program's ops.
    pub(super) fn call_step(
        &mut self,
        i: usize,
        stack: &mut Vec<K>,
        incoming: &BTreeMap<usize, Vec<K>>,
    ) -> Option<Option<usize>> {
        let objs = self.objs;
        if let Some(call) = objs.calls.iter().find(|c| c.recv_ip as usize == i)
            && let CallRecv::Slot(s) = call.recv
        {
            // The slot holds this iteration's object, and nothing jumps in
            // between the read and the call.
            if !self.live.contains(&s)
                || incoming
                    .range(i + 1..=call.call_ip as usize)
                    .next()
                    .is_some()
            {
                return None;
            }
            stack.push(K::VirtRef(s));
            return Some(Some(i + 1));
        }
        let Some(idx) = objs.calls.iter().position(|c| c.call_ip as usize == i) else {
            return Some(None);
        };
        let call = &objs.calls[idx];
        let args = stack.split_off(stack.len().checked_sub(call.args.len())?);
        for (k, &num) in args.iter().zip(call.args.iter()) {
            if *k != if num { K::Num } else { K::Int } {
                return None;
            }
        }
        let lanes = match (call.recv, stack.pop()?) {
            (CallRecv::Slot(s), K::VirtRef(r)) if s == r => self.t.virt_lanes.get(&s)?.clone(),
            (CallRecv::Temp(t), K::VTemp(r)) if t == r => {
                if incoming
                    .range(call.recv_ip as usize + 1..=i)
                    .next()
                    .is_some()
                {
                    return None;
                }
                self.t.temp_lanes.get(&t)?.clone()
            }
            _ => return None,
        };
        let attrs = recv_attrs(objs, call)?;
        let mut st: Vec<K> = Vec::new();
        for op in call.ops.iter() {
            match *op {
                CallOp::Int(_) => st.push(K::Int),
                CallOp::Num(_) => st.push(K::Num),
                CallOp::SelfAttr(a) => {
                    let lane = attrs.iter().position(|&x| x == a)?;
                    st.push(kind_k(*lanes.get(lane)?)?);
                }
                CallOp::Arg(a) => st.push(*args.get(usize::from(a))?),
                CallOp::Add | CallOp::Sub | CallOp::Mul => {
                    let (y, x) = (st.pop()?, st.pop()?);
                    st.push(if (x, y) == (K::Int, K::Int) {
                        K::Int
                    } else {
                        K::Num
                    });
                }
                // `num_pow_const`: an `Int` base only.
                CallOp::Pow(_) => {
                    if *st.last()? != K::Int {
                        return None;
                    }
                }
                CallOp::Sqrt => {
                    st.pop()?;
                    st.push(K::Num);
                }
                CallOp::Negate => {}
                CallOp::New => {
                    let n = call.temp.as_ref()?.attrs.len();
                    let kinds = st
                        .split_off(st.len().checked_sub(n)?)
                        .into_iter()
                        .map(K::slot_kind)
                        .collect::<Option<Vec<_>>>()?;
                    self.t.temp_lanes.insert(idx as u32, kinds);
                    st.push(K::VTemp(idx as u32));
                }
            }
        }
        let top = st.pop()?;
        if !st.is_empty() || !(top.numeric() || top == K::VTemp(idx as u32)) {
            return None;
        }
        stack.push(top);
        Some(Some(i + 1))
    }
}

impl Em<'_, '_> {
    /// The lowering of the op at `i` as [`Walk::call_step`] typed it.
    // Cost: O(k) instructions, k = the program's ops.
    pub(super) fn call_emit(
        &mut self,
        i: usize,
        stack: &mut Vec<(ClValue, K)>,
    ) -> Option<Option<usize>> {
        if let Some(call) = self.objs.calls.iter().find(|c| c.recv_ip as usize == i)
            && let CallRecv::Slot(s) = call.recv
        {
            let placeholder = self.b.ins().iconst(types::I64, 0);
            stack.push((placeholder, K::VirtRef(s)));
            return Some(Some(i + 1));
        }
        let Some(idx) = self.objs.calls.iter().position(|c| c.call_ip as usize == i) else {
            return Some(None);
        };
        let call = self.objs.calls[idx].clone();
        let args = stack.split_off(stack.len().checked_sub(call.args.len())?);
        stack.pop()?;
        let lanes: Vec<(ClValue, K)> = match call.recv {
            CallRecv::Slot(s) => {
                let vars = self.virt_vars.get(&s)?.clone();
                vars.iter()
                    .map(|&(var, k)| (self.b.use_var(var), k))
                    .collect()
            }
            CallRecv::Temp(t) => self.temps.get(&t)?.clone(),
        };
        let attrs: Vec<u32> = recv_attrs(&self.objs, &call)?.to_vec();
        let mut st: Vec<(ClValue, K)> = Vec::new();
        for op in call.ops.iter() {
            match *op {
                CallOp::Int(v) => {
                    let c = self.b.ins().iconst(types::I64, v);
                    st.push((c, K::Int));
                }
                CallOp::Num(f) => {
                    let c = self.b.ins().f64const(f);
                    st.push((c, K::Num));
                }
                CallOp::SelfAttr(a) => {
                    let lane = attrs.iter().position(|&x| x == a)?;
                    st.push(*lanes.get(lane)?);
                }
                CallOp::Arg(a) => st.push(*args.get(usize::from(a))?),
                CallOp::Add | CallOp::Sub | CallOp::Mul => {
                    let (y, x) = (st.pop()?, st.pop()?);
                    let op = match op {
                        CallOp::Add => InlineOp::Add,
                        CallOp::Sub => InlineOp::Sub,
                        _ => InlineOp::Mul,
                    };
                    st.push(self.arith(op, x, y));
                }
                CallOp::Pow(k) => {
                    let (x, _) = st.pop()?;
                    let r = self.int_pow_const(x, k);
                    st.push((r, K::Int));
                }
                CallOp::Sqrt => {
                    let (x, k) = st.pop()?;
                    let x = self.as_f64(x, k);
                    let r = self.b.ins().sqrt(x);
                    st.push((r, K::Num));
                }
                CallOp::Negate => {
                    let (x, k) = st.pop()?;
                    let r = if k == K::Int {
                        let zero = self.b.ins().iconst(types::I64, 0);
                        let (r, of) = self.b.ins().ssub_overflow(zero, x);
                        let ok = self.b.ins().icmp_imm_s(IntCC::Equal, of, 0);
                        self.guard(ok);
                        r
                    } else {
                        self.b.ins().fneg(x)
                    };
                    st.push((r, k));
                }
                CallOp::New => {
                    let n = call.temp.as_ref()?.attrs.len();
                    let lanes = st.split_off(st.len().checked_sub(n)?);
                    self.temps.insert(idx as u32, lanes);
                    let placeholder = self.b.ins().iconst(types::I64, 0);
                    st.push((placeholder, K::VTemp(idx as u32)));
                }
            }
        }
        let top = st.pop()?;
        st.is_empty().then_some(())?;
        stack.push(top);
        Some(Some(i + 1))
    }
}
