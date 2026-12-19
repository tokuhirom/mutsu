//! Loop kernels: the typing and emission of constant-key nqp hash ops
//! (ADR-9291 K4, Amendment 2). The shapes, the helpers and why a bail after
//! a write is safe are in `vm_loop_kernel_nqp_hash`.

use super::vm_loop_kernel_k::K;
use super::vm_loop_kernel_nqp_hash::{
    HashOp, canon_key, key_select, nqp_hash_at, nqp_hash_exists, nqp_hash_op, nqp_int_op,
};
use super::vm_loop_kernel_typing::Walk;
use super::*;
use crate::opcode::kernel_slot::SlotKind;

/// What the typing pass settled about the region's hash ops.
#[derive(Debug, Default, Clone)]
pub(super) struct HashTyped {
    /// The `bindkey` sites in walk order `(ip, slot, value kind)`; the index
    /// is the buffer's.
    pub(super) writes: Vec<(u32, u32, SlotKind)>,
    /// The read sites typed after their hash's `bindkey` site: they check
    /// the buffer first.
    pub(super) buffered_reads: Vec<u32>,
    /// The hash locals an `atkey` read (typed `Int`) before any `bindkey`
    /// of theirs: a later `bindkey` of a `Num` into one declines.
    pub(super) int_reads: Vec<u32>,
}

impl Walk<'_> {
    /// Type a hash op's receiver read, its select key or the op at `i`: the
    /// ip after it, or `Some(None)` when `i` is none of them. `None`
    /// declines.
    // Cost: O(w + c), w = hash writes, c = constants (a key's id).
    pub(super) fn nqp_hash_step(&mut self, i: usize, stack: &mut Vec<K>) -> Option<Option<usize>> {
        if self.objs.hash_slots.is_empty() {
            return Some(None);
        }
        match self.code.ops.get(i)? {
            OpCode::GetLocal(s) if self.objs.hash_slots.contains(s) => {
                stack.push(K::HashRef(*s));
                Some(Some(i + 1))
            }
            OpCode::JumpIfFalse(_)
                if stack.len() >= 2 && matches!(stack[stack.len() - 2], K::HashRef(_)) =>
            {
                let Some((_, _, next)) = key_select(self.code, i) else {
                    return Some(None);
                };
                if !matches!(stack.pop()?, K::Int | K::Bool) {
                    return None;
                }
                stack.push(K::HashKey);
                Some(Some(next))
            }
            OpCode::NqpOp { .. } if nqp_int_op(self.code, i).is_some() => {
                if stack.pop()? != K::Int || stack.pop()? != K::Int {
                    return None;
                }
                stack.push(K::Int);
                Some(Some(i + 1))
            }
            OpCode::NqpOp { .. } => {
                let Some(op) = nqp_hash_op(self.code, i) else {
                    return Some(None);
                };
                let value = if op == HashOp::Bind {
                    Some(stack.pop()?)
                } else {
                    None
                };
                let key = stack.pop()?;
                let K::HashRef(slot) = stack.pop()? else {
                    return None;
                };
                let written = self.t.hash.writes.iter().find(|w| w.1 == slot).copied();
                match op {
                    HashOp::Bind => {
                        let value = value?;
                        let kind = value.slot_kind()?;
                        if self.depth != 0
                            || written.is_some()
                            || !matches!(kind, SlotKind::Int | SlotKind::Num)
                            || (kind == SlotKind::Num && self.t.hash.int_reads.contains(&slot))
                        {
                            return None;
                        }
                        match key {
                            K::HashKey => {}
                            K::StrConst(c) => {
                                canon_key(self.code, c)?;
                            }
                            _ => return None,
                        }
                        self.t.hash.writes.push((i as u32, slot, kind));
                        stack.push(value);
                    }
                    HashOp::Exists | HashOp::At => {
                        let K::StrConst(c) = key else {
                            return None;
                        };
                        canon_key(self.code, c)?;
                        if written.is_some() {
                            self.t.hash.buffered_reads.push(i as u32);
                        }
                        stack.push(match (op, written) {
                            (HashOp::Exists, _) => K::Int,
                            // After the hash's `bindkey`: the kind it
                            // stores. Before it: an `Int` (the helper
                            // declines another value).
                            (_, Some(w)) => K::of(w.2),
                            (_, None) => {
                                self.t.hash.int_reads.push(slot);
                                K::Int
                            }
                        });
                    }
                }
                Some(Some(i + 1))
            }
            _ => Some(None),
        }
    }
}

impl super::vm_loop_kernel_emit::Em<'_, '_> {
    /// Emit a hash op's receiver read (a placeholder), its select key or the
    /// op at `i` (see the module docs): the ip after it, or `Some(None)`.
    // Cost: O(w) instructions, w = hash writes; one helper call per read.
    pub(super) fn nqp_hash_emit(
        &mut self,
        i: usize,
        stack: &mut Vec<(ClValue, K)>,
    ) -> Option<Option<usize>> {
        if self.objs.hash_slots.is_empty() {
            return Some(None);
        }
        match self.code.ops.get(i)? {
            OpCode::GetLocal(s) if self.objs.hash_slots.contains(s) => {
                let placeholder = self.b.ins().iconst(types::I64, 0);
                stack.push((placeholder, K::HashRef(*s)));
                Some(Some(i + 1))
            }
            OpCode::JumpIfFalse(_)
                if stack.len() >= 2 && matches!(stack[stack.len() - 2].1, K::HashRef(_)) =>
            {
                let Some((a, b, next)) = key_select(self.code, i) else {
                    return Some(None);
                };
                let (c, k) = stack.pop()?;
                let c = self.truthy(c, k);
                let a = self.b.ins().iconst(types::I64, i64::from(a));
                let b = self.b.ins().iconst(types::I64, i64::from(b));
                let key = self.b.ins().select(c, a, b);
                stack.push((key, K::HashKey));
                Some(Some(next))
            }
            OpCode::NqpOp { .. } if nqp_int_op(self.code, i).is_some() => {
                let (b, _) = stack.pop()?;
                let (a, _) = stack.pop()?;
                // Wrapping, as the nqp `_i` ops are by contract.
                let v = match nqp_int_op(self.code, i)? {
                    "add_i" => self.b.ins().iadd(a, b),
                    "sub_i" => self.b.ins().isub(a, b),
                    _ => self.b.ins().imul(a, b),
                };
                stack.push((v, K::Int));
                Some(Some(i + 1))
            }
            OpCode::NqpOp { .. } => {
                let Some(op) = nqp_hash_op(self.code, i) else {
                    return Some(None);
                };
                let value = if op == HashOp::Bind {
                    Some(stack.pop()?)
                } else {
                    None
                };
                let (key, kk) = stack.pop()?;
                let (_, K::HashRef(slot)) = stack.pop()? else {
                    return None;
                };
                let key = match kk {
                    K::HashKey => key,
                    K::StrConst(c) => {
                        let id = canon_key(self.code, c)?;
                        self.b.ins().iconst(types::I64, i64::from(id))
                    }
                    _ => return None,
                };
                let w = self.t_hash.writes.iter().position(|w| w.1 == slot);
                match op {
                    HashOp::Bind => {
                        let (value, k) = value?;
                        let (kvar, vvar, flag) = *self.nqp_hash_bufs.get(w?)?;
                        let bits = if k == K::Num {
                            self.b.ins().bitcast(
                                types::I64,
                                cranelift_codegen::ir::MemFlagsData::new(),
                                value,
                            )
                        } else {
                            value
                        };
                        self.b.def_var(kvar, key);
                        self.b.def_var(vvar, bits);
                        let one = self.b.ins().iconst(types::I64, 1);
                        self.b.def_var(flag, one);
                        stack.push((value, k));
                    }
                    HashOp::Exists | HashOp::At => {
                        let buffered = self.t_hash.buffered_reads.contains(&(i as u32));
                        let kind = match (op, w) {
                            (HashOp::At, Some(w)) if buffered => self.t_hash.writes.get(w)?.2,
                            _ => SlotKind::Int,
                        };
                        let buffer = if buffered { Some(w?) } else { None };
                        let v = self.nqp_hash_read(op, slot, key, kind, buffer)?;
                        stack.push((v, K::of(kind)));
                    }
                }
                Some(Some(i + 1))
            }
            _ => Some(None),
        }
    }

    /// A read (`existskey`, or `atkey` of `kind`): when `buffer` is given,
    /// answered from that buffer on a key match, else through the helper.
    // Cost: one helper call, plus a compare and two branches when buffered.
    fn nqp_hash_read(
        &mut self,
        op: HashOp,
        slot: u32,
        key: ClValue,
        kind: SlotKind,
        buffer: Option<usize>,
    ) -> Option<ClValue> {
        let ty = if kind == SlotKind::Num {
            types::F64
        } else {
            types::I64
        };
        let join = self.b.create_block();
        self.b.append_block_param(join, ty);
        if let Some(w) = buffer {
            let (kvar, vvar, flag) = *self.nqp_hash_bufs.get(w)?;
            let f = self.b.use_var(flag);
            let set = self.b.ins().icmp_imm_s(IntCC::NotEqual, f, 0);
            let bk = self.b.use_var(kvar);
            let same = self.b.ins().icmp(IntCC::Equal, bk, key);
            let hit = self.b.ins().band(set, same);
            let hit_blk = self.b.create_block();
            let miss_blk = self.b.create_block();
            self.b.ins().brif(hit, hit_blk, &[], miss_blk, &[]);
            self.b.switch_to_block(hit_blk);
            let answer = if op == HashOp::Exists {
                self.b.ins().iconst(types::I64, 1)
            } else {
                let bits = self.b.use_var(vvar);
                if kind == SlotKind::Num {
                    self.b.ins().bitcast(
                        types::F64,
                        cranelift_codegen::ir::MemFlagsData::new(),
                        bits,
                    )
                } else {
                    bits
                }
            };
            self.b.ins().jump(join, &[answer.into()]);
            self.b.switch_to_block(miss_blk);
        }
        let out = self.b.create_sized_stack_slot(StackSlotData::new(
            StackSlotKind::ExplicitSlot,
            8,
            3,
        ));
        let out_addr = self.b.ins().stack_addr(self.ptr, out, 0);
        let (interp, _) = self.elem_ptrs();
        let slot_v = self.b.ins().iconst(types::I32, i64::from(slot));
        let b = self
            .b
            .ins()
            .iconst(types::I64, i64::from(kind == SlotKind::Num));
        let helper = if op == HashOp::Exists {
            nqp_hash_exists as *const () as usize
        } else {
            nqp_hash_at as *const () as usize
        };
        let fp = self.b.ins().iconst(self.ptr, helper as i64);
        let call = self.b.ins().call_indirect(
            self.elem.read2,
            fp,
            &[interp, self.ctxp, slot_v, key, b, out_addr],
        );
        let status = self.b.inst_results(call)[0];
        self.guard_status(status);
        let v = self.b.ins().stack_load(self.ptr, ty, out, 0);
        self.b.ins().jump(join, &[v.into()]);
        self.b.switch_to_block(join);
        Some(self.b.block_params(join)[0])
    }

    /// Clear every hash buffer's flag: the start of an iteration.
    // Cost: O(w) instructions.
    pub(super) fn nqp_hash_reset(&mut self) {
        for k in 0..self.nqp_hash_bufs.len() {
            let zero = self.b.ins().iconst(types::I64, 0);
            self.b.def_var(self.nqp_hash_bufs[k].2, zero);
        }
    }
}

/// The buffer variables of `writes`: each `bindkey`'s key id, value word
/// and flag.
// Cost: O(w).
pub(super) fn declare_hash_vars(
    b: &mut cranelift_frontend::FunctionBuilder<'_>,
    writes: usize,
) -> Vec<(Variable, Variable, Variable)> {
    (0..writes)
        .map(|_| {
            let k = b.declare_var(types::I64);
            let v = b.declare_var(types::I64);
            let f = b.declare_var(types::I64);
            let zero = b.ins().iconst(types::I64, 0);
            b.def_var(k, zero);
            b.def_var(v, zero);
            b.def_var(f, zero);
            (k, v, f)
        })
        .collect()
}

use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{InstBuilder, StackSlotData, StackSlotKind, Value as ClValue, types};
use cranelift_frontend::Variable;
