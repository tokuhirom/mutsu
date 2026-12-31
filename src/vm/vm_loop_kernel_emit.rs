//! Loop kernels: emitting one segment's ops (ADR-19288 D5).
//!
//! `Em::segment` lowers the ops of `[start, end)` against the kinds the typing
//! pass settled (`vm_loop_kernel_typing`): `Int` values are `i64`, `Num` values
//! `f64`, comparison results `i8`. A counted `for` or a `while` nested in the
//! segment becomes a native loop in place. Any condition the kernel cannot
//! express branches to the bail block, which hands back the state of the
//! outermost iteration's start.

use super::vm_loop_kernel_types::{
    K, LoopVar, NumMethod, nested_range, nested_while, num_const, num_method_call,
};
use super::*;
use crate::opcode::kernel_slot::{FreeRead, SlotKind};

use cranelift_codegen::ir::condcodes::{FloatCC, IntCC};
use cranelift_codegen::ir::{Block, InstBuilder, MemFlagsData, SigRef, Value as ClValue, types};
use cranelift_frontend::{FunctionBuilder, Variable};
use std::collections::BTreeMap;

/// The Cranelift type of a stack entry of kind `k`.
pub(super) fn clty(k: K) -> types::Type {
    match k {
        K::Num => types::F64,
        K::Int => types::I64,
        K::Rat => types::I128,
        K::Bool => types::I8,
        // A placeholder word: only an `Index` consumes it, by its slot.
        K::Arr(_) => types::I64,
        // The row index a grid's first subscript applied.
        K::Row(_) => types::I64,
        // A placeholder word, and a `"prefix$i"` key's Int.
        K::StrConst(_)
        | K::IntKey(_)
        | K::IntWrap(..)
        | K::StrSlot(_)
        | K::StrItem
        | K::Sunk
        | K::Ctor(_)
        | K::Virt(_)
        | K::StrVal(_)
        | K::InlineStr(_)
        | K::StrAttr(_)
        | K::VirtRef(_)
        | K::ObjRef(_)
        | K::HashRef(_)
        | K::HashKey
        | K::VTemp(_) => types::I64,
    }
}

pub(super) struct Em<'f, 'c> {
    pub(super) b: FunctionBuilder<'f>,
    pub(super) code: &'c CompiledCode,
    pub(super) vars: BTreeMap<u32, (Variable, SlotKind)>,
    pub(super) bail: Block,
    /// The branches the kernel cannot run (ADR-18034 D4).
    pub(super) bails: super::vm_loop_kernel_branch::BailPoints,
    pub(super) call_conv: cranelift_codegen::isa::CallConv,
    /// Where `last` goes, innermost loop last.
    pub(super) exits: Vec<Block>,
    pub(super) var: Option<LoopVar>,
    /// A `Str` list loop's variable slot, whose reads are the counter as the
    /// item's index (`K::StrItem`).
    pub(super) str_var: Option<u32>,
    /// The outermost loop's counter (the topic of an implicit-topic `for`).
    pub(super) counter: Variable,
    pub(super) ctxp: ClValue,
    pub(super) poll_sig: SigRef,
    pub(super) poll_fn: usize,
    /// The back-edges left before the next poll, held in a register for
    /// the run (the context's word is only this run's own countdown).
    pub(super) poll_left: Variable,
    pub(super) ptr: types::Type,
    /// The callee table and sub-kernel context offsets in the loop context.
    pub(super) callees_offset: i32,
    pub(super) kctx_offset: i32,
    /// Sub-kernel signatures by arity (index = arity).
    pub(super) call_sigs: Vec<SigRef>,
    /// Calls emitted so far: the next call's slot in the callee table.
    pub(super) next_call: usize,
    /// The element kind of each array the region reads.
    pub(super) elem_reads: Vec<super::vm_loop_kernel_types::ElemRead>,
    /// Element helper signatures and context offsets.
    pub(super) elem: super::vm_loop_kernel_emit_elem::ElemSigs,
    /// The inlined calls and scalar-replaced constructions (ADR-22416).
    pub(super) objs: crate::opcode::kernel_slot::ObjPrograms,
    /// The lanes of each scalar-replaced slot, in argument order.
    pub(super) virt_vars: BTreeMap<u32, Vec<(Variable, K)>>,
    /// Each virtual temporary's lanes, by the index of the call that built
    /// it (ADR-22539 D1).
    pub(super) temps: BTreeMap<u32, Vec<(ClValue, K)>>,
    /// `kernel_rat_op`'s signature (ADR-22521 D3).
    pub(super) rat_sig: SigRef,
    /// The `Str` lanes of the region (ADR-22513).
    pub(super) strv: super::vm_loop_kernel_strv::StrvTyped,
    /// The memo of each loop-invariant `Str` comparison, by its ip.
    pub(super) cmp_memo: BTreeMap<u32, Variable>,
    /// Each `ObjPrograms::writes` entry's buffered value word and flag
    /// (ADR-9291 K2).
    pub(super) nqp_writes: Vec<(Variable, Variable)>,
    /// Each write's run-long value and flag when the kernel defers its
    /// writes to the end of the run (`defer_writes`); empty otherwise.
    pub(super) nqp_defer: Vec<(Variable, Variable)>,
    /// Each loop-invariant `getattr` value store's "computed this run"
    /// flag, by producer ip (`val_memo_ok`).
    pub(super) val_memo: BTreeMap<usize, Variable>,
    /// The attribute reads of carried objects kept between polls
    /// (`vm_loop_kernel_obj_memo`).
    pub(super) read_memos: super::vm_loop_kernel_obj_memo::ReadMemos,
    /// The region's constant-key hash ops as typed (ADR-9291 K4).
    pub(super) t_hash: super::vm_loop_kernel_nqp_hash_emit::HashTyped,
    /// Each hash `bindkey`'s buffered key id, value word and flag.
    pub(super) nqp_hash_bufs: Vec<(Variable, Variable, Variable)>,
    /// The free scalars with a word in the run's table.
    pub(super) free_reads: Vec<crate::opcode::kernel_slot::FreeRead>,
}

impl Em<'_, '_> {
    pub(super) fn guard(&mut self, ok: ClValue) {
        let cont = self.b.create_block();
        self.b.ins().brif(ok, cont, &[], self.bail, &[]);
        self.b.switch_to_block(cont);
    }

    /// `v` of kind `k` as an `f64`.
    pub(super) fn as_f64(&mut self, v: ClValue, k: K) -> ClValue {
        if k == K::Int {
            self.b.ins().fcvt_from_sint(types::F64, v)
        } else {
            v
        }
    }

    /// `x ** k` of `int`s: [`Self::int_pow_const`] with multiplications that
    /// wrap, as `nqp_native::pow_i` computes it.
    // Cost: O(log k) instructions.
    pub(super) fn int_pow_wrapping(&mut self, x: ClValue, k: u32) -> ClValue {
        let mut acc = None;
        let mut base = x;
        let mut e = k;
        while e > 0 {
            if e & 1 == 1 {
                acc = Some(match acc {
                    None => base,
                    Some(a) => self.b.ins().imul(a, base),
                });
            }
            e >>= 1;
            if e > 0 {
                base = self.b.ins().imul(base, base);
            }
        }
        acc.unwrap_or_else(|| self.b.ins().iconst(types::I64, 1))
    }

    /// `x ** k` for a constant `k` (at most `MAX_INT_POW`): the
    /// square-and-multiply chain `i64::checked_pow` computes, each
    /// multiplication guarded, so an overflow bails.
    // Cost: O(log k) instructions.
    pub(super) fn int_pow_const(&mut self, x: ClValue, k: u32) -> ClValue {
        let mut acc: Option<ClValue> = None;
        let mut base = x;
        let mut e = k;
        while e > 0 {
            if e & 1 == 1 {
                acc = Some(match acc {
                    None => base,
                    Some(a) => self.checked_mul(a, base),
                });
            }
            e >>= 1;
            if e > 0 {
                base = self.checked_mul(base, base);
            }
        }
        acc.unwrap_or_else(|| self.b.ins().iconst(types::I64, 1))
    }

    /// `x * y` on two i64s, bailing on overflow.
    // Cost: O(1).
    fn checked_mul(&mut self, x: ClValue, y: ClValue) -> ClValue {
        let (r, of) = self.b.ins().smul_overflow(x, y);
        let ok = self.b.ins().icmp_imm_s(IntCC::Equal, of, 0);
        self.guard(ok);
        r
    }

    /// The truthiness of `v` of kind `k` as a branch condition. The typing
    /// pass has refused a kind that has none ([`K::condition`]).
    pub(super) fn truthy(&mut self, v: ClValue, k: K) -> ClValue {
        debug_assert!(k.condition(), "{k:?} has no truth value");
        match k {
            K::Num => {
                let zero = self.b.ins().f64const(0.0);
                // `NotEqual` is unordered-or-not-equal: NaN is true, as in Raku.
                self.b.ins().fcmp(FloatCC::NotEqual, v, zero)
            }
            _ => v,
        }
    }

    /// The back-edge safepoint countdown.
    pub(super) fn poll(&mut self) {
        let left = self.b.use_var(self.poll_left);
        let left = self.b.ins().iadd_imm_s(left, -1);
        self.b.def_var(self.poll_left, left);
        let poll_blk = self.b.create_block();
        let go = self.b.create_block();
        self.b.ins().brif(left, go, &[], poll_blk, &[]);
        self.b.switch_to_block(poll_blk);
        let f = self.b.ins().iconst(self.ptr, self.poll_fn as i64);
        self.b.ins().call_indirect(self.poll_sig, f, &[self.ctxp]);
        // The poll set the next countdown (`LoopCtx::poll_every`).
        let every = self.b.ins().load(
            types::I32,
            MemFlagsData::trusted(),
            self.ctxp,
            super::vm_loop_kernel_compile::CTX_POLL,
        );
        self.b.def_var(self.poll_left, every);
        self.forget_reads();
        // Zero: the program is exiting, which the general path unwinds.
        self.b.ins().brif(every, go, &[], self.bail, &[]);
        self.b.switch_to_block(go);
    }

    /// A counted loop nested in a segment, over `[lo, hi)` or `[lo, hi]`.
    fn nested_range(
        &mut self,
        lo: ClValue,
        hi: ClValue,
        inclusive: bool,
        var: u32,
        body: (usize, usize),
        joins: &BTreeMap<(usize, usize), Vec<K>>,
    ) -> Option<()> {
        let cv = self.b.declare_var(types::I64);
        self.b.def_var(cv, lo);
        let header = self.b.create_block();
        let body_blk = self.b.create_block();
        let exit = self.b.create_block();
        self.b.ins().jump(header, &[]);
        self.b.switch_to_block(header);
        self.poll();
        let c = self.b.use_var(cv);
        let cc = if inclusive {
            IntCC::SignedLessThanOrEqual
        } else {
            IntCC::SignedLessThan
        };
        let more = self.b.ins().icmp(cc, c, hi);
        self.b.ins().brif(more, body_blk, &[], exit, &[]);
        self.b.switch_to_block(body_blk);
        let (v, _) = *self.vars.get(&var)?;
        self.b.def_var(v, c);
        self.exits.push(exit);
        self.segment(body.0, body.1, joins)?;
        self.exits.pop();
        let c = self.b.use_var(cv);
        let one = self.b.ins().iconst(types::I64, 1);
        let (next, of) = self.b.ins().sadd_overflow(c, one);
        let ok = self.b.ins().icmp_imm_s(IntCC::Equal, of, 0);
        self.guard(ok);
        self.b.def_var(cv, next);
        self.b.ins().jump(header, &[]);
        self.b.switch_to_block(exit);
        Some(())
    }

    /// A `while` nested in a segment.
    fn nested_while(
        &mut self,
        cond: (usize, usize),
        body_end: usize,
        joins: &BTreeMap<(usize, usize), Vec<K>>,
    ) -> Option<()> {
        let header = self.b.create_block();
        let body_blk = self.b.create_block();
        let exit = self.b.create_block();
        self.b.ins().jump(header, &[]);
        self.b.switch_to_block(header);
        self.poll();
        let mut left = self.segment(cond.0, cond.1, joins)?;
        let (v, k) = left.pop()?;
        let t = self.truthy(v, k);
        self.b.ins().brif(t, body_blk, &[], exit, &[]);
        self.b.switch_to_block(body_blk);
        self.exits.push(exit);
        self.segment(cond.1, body_end, joins)?;
        self.exits.pop();
        self.b.ins().jump(header, &[]);
        self.b.switch_to_block(exit);
        Some(())
    }

    /// Emit the ops of `[start, end)`. Returns the stack left at its end.
    pub(super) fn segment(
        &mut self,
        start: usize,
        end: usize,
        joins: &BTreeMap<(usize, usize), Vec<K>>,
    ) -> Option<Vec<(ClValue, K)>> {
        // Join blocks, with one block parameter per stack entry.
        let mut blocks: BTreeMap<usize, (Block, Vec<K>)> = BTreeMap::new();
        // An empty segment (`while $i++ < $m { }`) has no join inside it.
        let inner = (start < end)
            .then(|| joins.range((start, start + 1)..(start, end)))
            .into_iter()
            .flatten();
        for (&(_, t), kinds) in inner {
            let blk = self.b.create_block();
            for k in kinds {
                self.b.append_block_param(blk, clty(*k));
            }
            blocks.insert(t, (blk, kinds.clone()));
        }
        // The segment's own end, reached by fall-through or by a jump.
        let end_kinds: Vec<K> = joins.get(&(start, end)).cloned()?;
        let end_blk = self.b.create_block();
        for k in &end_kinds {
            self.b.append_block_param(end_blk, clty(*k));
        }
        let target = |t: usize, blocks: &BTreeMap<usize, (Block, Vec<K>)>| {
            if t == end {
                Some(end_blk)
            } else {
                blocks.get(&t).map(|b| b.0)
            }
        };
        let args = |stack: &[(ClValue, K)]| -> Vec<cranelift_codegen::ir::BlockArg> {
            stack.iter().map(|(v, _)| (*v).into()).collect()
        };
        let mut stack: Vec<(ClValue, K)> = Vec::new();
        let mut open = true;
        let mut i = start;
        while i < end {
            if let Some((blk, kinds)) = blocks.get(&i).cloned() {
                if open {
                    let a = args(&stack);
                    self.b.ins().jump(blk, &a);
                }
                self.b.switch_to_block(blk);
                let params = self.b.block_params(blk).to_vec();
                stack = params.into_iter().zip(kinds).collect();
                open = true;
            }
            if !open {
                i += 1;
                continue;
            }
            if self.bails.contains(i) {
                let to = self.bail;
                self.b.ins().jump(to, &[]);
                open = false;
                i += 1;
                continue;
            }
            // Nothing reads it before a store (typing).
            if super::vm_loop_kernel_decl::unassigned_decl(self.code, i).is_some() {
                i += super::vm_loop_kernel_decl::UNASSIGNED_DECL_LEN;
                continue;
            }
            if let Some(len) = super::vm_loop_kernel_bind::decl_bind_len(self.code, i) {
                self.bind_once_emit(i)?;
                i += len;
                continue;
            }
            if let Some(next) = self.val_emit(i, &mut stack)? {
                i = next;
                continue;
            }
            if let Some(next) = self.call_emit(i, &mut stack)? {
                i = next;
                continue;
            }
            if let Some(next) = self.nqp_hash_emit(i, &mut stack)? {
                i = next;
                continue;
            }
            if let Some(next) = self.nqp_write_emit(i, &mut stack)? {
                i = next;
                continue;
            }
            if let Some(next) = self.obj_emit(i, &mut stack)? {
                i = next;
                continue;
            }
            if let Some(next) = self.strv_emit(i, &mut stack)? {
                i = next;
                continue;
            }
            let op = &self.code.ops[i];
            if let Some((_, _, method)) = num_method_call(self.code, op) {
                let (v, k) = stack.pop()?;
                if method.rat_part() {
                    let p = self.rat_part(v, method == NumMethod::Denominator);
                    stack.push((p, K::Int));
                    i += 1;
                    continue;
                }
                let v = self.as_f64(v, k);
                let v = match method {
                    NumMethod::Num => v,
                    NumMethod::Sqrt => self.b.ins().sqrt(v),
                    NumMethod::Numerator | NumMethod::Denominator => return None,
                };
                stack.push((v, K::Num));
                i += 1;
                continue;
            }
            if let Some(s) = super::vm_loop_kernel_elems::elems_call(self.code, i) {
                let len = self.elems_len(s)?;
                stack.push((len, K::Int));
                i += 2;
                continue;
            }
            if let Some((inclusive, var, body_start, body_end, resume)) = nested_range(self.code, i)
            {
                let (hi, _) = stack.pop()?;
                let (lo, _) = stack.pop()?;
                self.nested_range(lo, hi, inclusive, var, (body_start, body_end), joins)?;
                i = resume;
                continue;
            }
            if let Some((cond_start, cond_end, body_end)) = nested_while(self.code, i) {
                self.nested_while((cond_start, cond_end), body_end, joins)?;
                i = body_end;
                continue;
            }
            match op {
                // A `Str` list's variable: the item's index (`K::StrItem`).
                OpCode::GetLocal(s) if self.str_var == Some(*s) => {
                    stack.push((self.b.use_var(self.counter), K::StrItem));
                }
                OpCode::GetLocal(s) if self.elem_reads.iter().any(|e| e.0 == *s) => {
                    let v = self.b.ins().iconst(types::I64, i64::from(*s));
                    stack.push((v, K::Arr(*s)));
                }
                OpCode::GetLocal(s) if self.is_str_slot(*s) => stack.push(self.str_slot_read(*s)),
                OpCode::GetLocal(s) | OpCode::GetLocalMetaAssign { slot: s, .. } => {
                    let (v, k) = *self.vars.get(s)?;
                    stack.push((self.b.use_var(v), K::of(k)));
                }
                OpCode::GetUpvalue { index, .. } => {
                    let v = self.free_int(FreeRead::Upvalue(*index), |em| em.upvalue_read(*index));
                    stack.push((v, K::Int));
                }
                OpCode::GetLexFree {
                    slot,
                    name_idx,
                    kind: crate::opcode::LexFreeKind::Scalar,
                } => {
                    let v = self.free_int(FreeRead::LexFree(*slot), |em| {
                        em.lex_free_read(*slot, *name_idx)
                    });
                    stack.push((v, K::Int));
                }
                OpCode::IndexUpvalue { index, .. } => {
                    let (key, _) = stack.pop()?;
                    let v = self.upvalue_index_read(*index, key);
                    stack.push((v, K::Int));
                }
                OpCode::IndexAssignExprNamed {
                    name_idx,
                    is_positional: true,
                    index_first: true,
                    concat_append: false,
                    element_share: false,
                    held_key: None,
                } => {
                    let (v, _) = stack.pop()?;
                    let (index, _) = stack.pop()?;
                    self.named_store(*name_idx, index, v);
                    stack.push((v, K::Int));
                }
                OpCode::Index { .. } => {
                    let (index, key_kind) = stack.pop()?;
                    let (row, k) = stack.pop()?;
                    let (slot, second) = match k {
                        K::Arr(s) => (s, false),
                        K::Row(s) => (s, true),
                        _ => return None,
                    };
                    let &(_, shape, kind) = self.elem_reads.iter().find(|e| e.0 == slot)?;
                    use super::vm_loop_kernel_types::ElemShape;
                    let v = match (shape, second) {
                        (ElemShape::Array, _) => self.elem_read(slot, index, kind),
                        (ElemShape::Live, _) => self.elem_read_live(slot, index, kind),
                        (ElemShape::Hash, _) => match key_kind {
                            K::IntKey(prefix) => self.hash_read_prefixed(slot, prefix, index, kind),
                            _ => self.hash_read(slot, index, kind),
                        },
                        (ElemShape::Grid, false) => {
                            stack.push((index, K::Row(slot)));
                            i += 1;
                            continue;
                        }
                        (ElemShape::Grid, true) => self.elem2_read(slot, row, index, kind),
                    };
                    stack.push((v, K::of(kind)));
                }
                OpCode::IndexAssignLocal {
                    slot,
                    is_positional,
                    ..
                } => {
                    let (v, k) = stack.pop()?;
                    let (index, key_kind) = stack.pop()?;
                    if *is_positional {
                        self.elem_store(*slot, index, v, k);
                    } else if key_kind == K::StrItem {
                        self.hash_store_item(*slot, index, v, k);
                    } else if let K::IntKey(prefix) = key_kind {
                        self.hash_store_prefixed(*slot, prefix, index, v, k);
                    } else {
                        self.hash_store(*slot, index, v, k);
                    }
                    stack.push((v, k));
                }
                OpCode::ArrayPush {
                    target_slot: Some(slot),
                    ..
                } => {
                    let (v, k) = stack.pop()?;
                    self.elem_push(*slot, v, k);
                    let none = self.b.ins().iconst(types::I64, 0);
                    stack.push((none, K::Sunk));
                }
                OpCode::DeleteIndexNamed(_, Some(slot), _) => {
                    let (key, key_kind) = stack.pop()?;
                    let prefix = match key_kind {
                        K::IntKey(prefix) => Some(prefix),
                        _ => None,
                    };
                    self.hash_delete(*slot, prefix, key);
                    let none = self.b.ins().iconst(types::I64, 0);
                    stack.push((none, K::Sunk));
                }
                OpCode::SinkPopAssign => {
                    stack.pop()?;
                }
                OpCode::SinkPop(..) | OpCode::SinkPopKeepProxy(..) | OpCode::SinkPopCall(_) => {
                    stack.pop()?;
                }
                OpCode::PreIncrementIndex(_, Some(slot), false)
                | OpCode::PreDecrementIndex(_, Some(slot), false)
                | OpCode::PostIncrementIndex(_, Some(slot), false)
                | OpCode::PostDecrementIndex(_, Some(slot), false) => {
                    let (key, key_kind) = stack.pop()?;
                    self.hash_incdec(op, *slot, key, key_kind);
                    let none = self.b.ins().iconst(types::I64, 0);
                    stack.push((none, K::Sunk));
                }
                OpCode::PreIncrementIndex(_, Some(slot), true)
                | OpCode::PreDecrementIndex(_, Some(slot), true)
                | OpCode::PostIncrementIndex(_, Some(slot), true)
                | OpCode::PostDecrementIndex(_, Some(slot), true) => {
                    let (index, _) = stack.pop()?;
                    self.elem_incdec(op, *slot, index);
                    let none = self.b.ins().iconst(types::I64, 0);
                    stack.push((none, K::Sunk));
                }
                OpCode::PreIncrement(_, Some(s))
                | OpCode::PreDecrement(_, Some(s))
                | OpCode::PostIncrement(_, Some(s))
                | OpCode::PostDecrement(_, Some(s)) => {
                    let v = self.incdec(op, *s)?;
                    stack.push((v, K::Int));
                }
                OpCode::BitAnd | OpCode::BitOr | OpCode::BitXor | OpCode::BitShiftRight => {
                    let (y, _) = stack.pop()?;
                    let (x, _) = stack.pop()?;
                    let r = self.bitop(op, x, y);
                    stack.push((r, K::Int));
                }
                OpCode::GetGlobal(..) => {
                    debug_assert_eq!(self.var, Some(LoopVar::Topic));
                    stack.push((self.b.use_var(self.counter), K::Int));
                }
                // A `"prefix$i"` key's pieces: the constant has no machine
                // value (its index travels in the kind), the key carries the Int.
                OpCode::LoadConst(c) if super::vm_loop_kernel_types::str_const(self.code, *c) => {
                    let none = self.b.ins().iconst(types::I64, 0);
                    stack.push((none, K::StrConst(*c)));
                }
                OpCode::StringConcat(n @ (2 | 3)) => {
                    let v = super::vm_loop_kernel_emit_str::interpolation(&mut stack, *n)?;
                    stack.push(v);
                }
                OpCode::LoadConst(c)
                    if let Some((n, d)) = super::vm_loop_kernel_types::rat_const(self.code, *c) =>
                {
                    let v = self.rat_const(n, d);
                    stack.push((v, K::Rat));
                }
                OpCode::LoadConst(c) => {
                    let (k, iv, fv) = num_const(self.code, *c)?;
                    let v = if k == K::Int {
                        self.b.ins().iconst(types::I64, iv)
                    } else {
                        self.b.ins().f64const(fv)
                    };
                    stack.push((v, k));
                }
                OpCode::Add | OpCode::Sub | OpCode::Mul => {
                    let (y, ky) = stack.pop()?;
                    let (x, kx) = stack.pop()?;
                    if kx == K::Rat || ky == K::Rat {
                        let r = self.rat_arith(op, x, kx, y, ky);
                        stack.push((r, K::Rat));
                    } else if kx == K::Int && ky == K::Int {
                        let (r, of) = match op {
                            OpCode::Add => self.b.ins().sadd_overflow(x, y),
                            OpCode::Sub => self.b.ins().ssub_overflow(x, y),
                            _ => self.b.ins().smul_overflow(x, y),
                        };
                        let ok = self.b.ins().icmp_imm_s(IntCC::Equal, of, 0);
                        self.guard(ok);
                        stack.push((r, K::Int));
                    } else {
                        let x = self.as_f64(x, kx);
                        let y = self.as_f64(y, ky);
                        let r = match op {
                            OpCode::Add => self.b.ins().fadd(x, y),
                            OpCode::Sub => self.b.ins().fsub(x, y),
                            _ => self.b.ins().fmul(x, y),
                        };
                        stack.push((r, K::Num));
                    }
                }
                // `$x ** k`, k a constant (typing): square and multiply,
                // each step overflow-guarded, as `i64::checked_pow`.
                OpCode::Pow => {
                    let k = super::vm_loop_kernel_types::pow_const_exponent(self.code, i)?;
                    stack.pop()?;
                    let (x, _) = stack.pop()?;
                    let r = self.int_pow_const(x, k);
                    stack.push((r, K::Int));
                }
                // `int` arithmetic: wrapping, so no overflow guard (#8819).
                OpCode::NativeIntArithmetic { op: nop, .. } => {
                    let (y, _) = stack.pop()?;
                    let (x, _) = stack.pop()?;
                    let r = match nop {
                        crate::opcode::CompoundBaseOp::Add => self.b.ins().iadd(x, y),
                        crate::opcode::CompoundBaseOp::Sub => self.b.ins().isub(x, y),
                        crate::opcode::CompoundBaseOp::Mul => self.b.ins().imul(x, y),
                        crate::opcode::CompoundBaseOp::Pow => {
                            let k = super::vm_loop_kernel_types::pow_const_exponent(self.code, i)?;
                            self.int_pow_wrapping(x, k)
                        }
                        _ => return None,
                    };
                    stack.push((r, K::Int));
                }
                OpCode::IntDiv | OpCode::IntMod | OpCode::Mod => {
                    // Floored, as `Integer::div_floor`/`mod_floor` and Tier B's
                    // `emit_int_divmod`; a zero divisor and `MIN div -1` bail.
                    let (y, _) = stack.pop()?;
                    let (x, _) = stack.pop()?;
                    let nonzero = self.b.ins().icmp_imm_s(IntCC::NotEqual, y, 0);
                    self.guard(nonzero);
                    let is_min = self.b.ins().icmp_imm_s(IntCC::Equal, x, i64::MIN);
                    let is_m1 = self.b.ins().icmp_imm_s(IntCC::Equal, y, -1);
                    let both = self.b.ins().band(is_min, is_m1);
                    let fine = self.b.ins().icmp_imm_s(IntCC::Equal, both, 0);
                    self.guard(fine);
                    let rem = self.b.ins().srem(x, y);
                    let rem_nz = self.b.ins().icmp_imm_s(IntCC::NotEqual, rem, 0);
                    let sx = self.b.ins().bxor(x, y);
                    let differ = self.b.ins().icmp_imm_s(IntCC::SignedLessThan, sx, 0);
                    let correct = self.b.ins().band(rem_nz, differ);
                    let zero = self.b.ins().iconst(types::I64, 0);
                    let r = if matches!(op, OpCode::IntDiv) {
                        let q = self.b.ins().sdiv(x, y);
                        let one = self.b.ins().iconst(types::I64, 1);
                        let adj = self.b.ins().select(correct, one, zero);
                        self.b.ins().isub(q, adj)
                    } else {
                        let adj = self.b.ins().select(correct, y, zero);
                        self.b.ins().iadd(rem, adj)
                    };
                    stack.push((r, K::Int));
                }
                OpCode::NumLt
                | OpCode::NumLe
                | OpCode::NumGt
                | OpCode::NumGe
                | OpCode::NumEq
                | OpCode::NumNe => {
                    let (y, k) = stack.pop()?;
                    let (x, kx) = stack.pop()?;
                    let r = if k == K::Rat || kx == K::Rat {
                        let cc = match op {
                            OpCode::NumLt => IntCC::SignedLessThan,
                            OpCode::NumLe => IntCC::SignedLessThanOrEqual,
                            OpCode::NumGt => IntCC::SignedGreaterThan,
                            OpCode::NumGe => IntCC::SignedGreaterThanOrEqual,
                            OpCode::NumEq => IntCC::Equal,
                            _ => IntCC::NotEqual,
                        };
                        self.rat_compare(cc, x, kx, y, k)
                    } else if k == K::Int {
                        let cc = match op {
                            OpCode::NumLt => IntCC::SignedLessThan,
                            OpCode::NumLe => IntCC::SignedLessThanOrEqual,
                            OpCode::NumGt => IntCC::SignedGreaterThan,
                            OpCode::NumGe => IntCC::SignedGreaterThanOrEqual,
                            OpCode::NumEq => IntCC::Equal,
                            _ => IntCC::NotEqual,
                        };
                        self.b.ins().icmp(cc, x, y)
                    } else {
                        let cc = match op {
                            OpCode::NumLt => FloatCC::LessThan,
                            OpCode::NumLe => FloatCC::LessThanOrEqual,
                            OpCode::NumGt => FloatCC::GreaterThan,
                            OpCode::NumGe => FloatCC::GreaterThanOrEqual,
                            OpCode::NumEq => FloatCC::Equal,
                            _ => FloatCC::NotEqual,
                        };
                        self.b.ins().fcmp(cc, x, y)
                    };
                    stack.push((r, K::Bool));
                }
                OpCode::Dup => stack.push(*stack.last()?),
                OpCode::Pop => {
                    stack.pop()?;
                }
                OpCode::ContainerizePair | OpCode::WrapVarRef { .. } => {}
                OpCode::BindLocalAggregate { .. } | OpCode::BindLocalScalar { .. } => {
                    self.bind_once_emit(i)?
                }
                OpCode::BindLocalValue { .. }
                    if super::vm_loop_kernel_bind::bind_site(self.code, i).is_some() =>
                {
                    stack.pop()?;
                    self.bind_once_emit(i)?
                }
                OpCode::CallFunc { arity, .. } | OpCode::CallOnCodeVar { arity, .. } => {
                    // A direct call of the sub kernel the entry resolved into
                    // this call's slot; a bail in it bails this iteration.
                    let mf = MemFlagsData::trusted();
                    let k = self.next_call;
                    self.next_call += 1;
                    let at = stack.len().checked_sub(*arity as usize)?;
                    let kctx = self.b.ins().iadd_imm_s(self.ctxp, self.kctx_offset as i64);
                    let mut cargs = vec![kctx];
                    cargs.extend(stack.drain(at..).map(|(v, _)| v));
                    let off = self.callees_offset + 8 * k as i32;
                    let f = self.b.ins().load(self.ptr, mf, self.ctxp, off);
                    let sig = *self.call_sigs.get(*arity as usize)?;
                    let call = self.b.ins().call_indirect(sig, f, &cargs);
                    let r = self.b.inst_results(call)[0];
                    let flag = self.b.ins().load(types::I32, mf, kctx, 0);
                    let ok = self.b.ins().icmp_imm_s(IntCC::Equal, flag, 0);
                    self.guard(ok);
                    stack.push((r, K::Int));
                }
                OpCode::LoadTrue => {
                    let v = self.b.ins().iconst(types::I8, 1);
                    stack.push((v, K::Bool));
                }
                OpCode::Not => {
                    let (v, _) = stack.pop()?;
                    let r = self.b.ins().icmp_imm_s(IntCC::Equal, v, 0);
                    stack.push((r, K::Bool));
                }
                OpCode::Next(None) => {
                    let to = super::vm_loop_kernel_decl::next_target(self.code, start, end);
                    let to = target(to, &blocks)?;
                    self.b.ins().jump(to, &[]);
                    open = false;
                }
                OpCode::Last(None) => {
                    let to = *self.exits.last()?;
                    self.b.ins().jump(to, &[]);
                    open = false;
                }
                OpCode::SetVarTypeScoped { .. } | OpCode::SetVarTypeHoisted { .. } => {}
                OpCode::TypeCheck(..) => {
                    if let Some((v, K::Bool)) = stack.last().copied() {
                        stack.pop();
                        let r = self.b.ins().uextend(types::I64, v);
                        stack.push((r, K::Int));
                    }
                }
                OpCode::JumpIfFalse(t) | OpCode::JumpIfTrue(t) => {
                    let (c, k) = stack.pop()?;
                    let c = self.truthy(c, k);
                    let to = target(*t as usize, &blocks)?;
                    let next = self.b.create_block();
                    let a = args(&stack);
                    if matches!(op, OpCode::JumpIfFalse(_)) {
                        self.b.ins().brif(c, next, &[], to, &a);
                    } else {
                        self.b.ins().brif(c, to, &a, next, &[]);
                    }
                    self.b.switch_to_block(next);
                }
                OpCode::Jump(t) => {
                    let to = target(*t as usize, &blocks)?;
                    let a = args(&stack);
                    self.b.ins().jump(to, &a);
                    open = false;
                }
                OpCode::CheckReadOnly(_)
                | OpCode::CheckReadOnlyModify(_)
                | OpCode::MarkArrayShareSource(_)
                | OpCode::MarkConstantContext
                | OpCode::SetTermMark { .. }
                | OpCode::SetVarDynamic { .. } => {}
                OpCode::ConcatAssignLocal(s, _) => {
                    let (v, k) = stack.pop()?;
                    self.str_concat_assign(*s, v, k)?;
                }
                // ADR-22515 D3: a flattened ladder's topic is a slot store,
                // each clause an Int compare, and the leave keeps the value.
                OpCode::WhenTest { slot, .. } => {
                    let (c, _) = stack.pop()?;
                    let (var, _) = *self.vars.get(slot)?;
                    let t = self.b.use_var(var);
                    let r = self.b.ins().icmp(IntCC::Equal, t, c);
                    stack.push((r, K::Bool));
                }
                OpCode::GivenLeave => {}
                OpCode::SetLocal(s)
                | OpCode::SetLocalDecl { slot: s, .. }
                | OpCode::GivenEnter { slot: s, .. } => {
                    let (v, k) = stack.pop()?;
                    let v = if k == K::Bool {
                        self.b.ins().uextend(types::I64, v)
                    } else {
                        v
                    };
                    let (var, _) = *self.vars.get(s)?;
                    self.b.def_var(var, v);
                }
                OpCode::NqpOp { id, arity: 2 } => {
                    let property = super::vm_loop_kernel_uniprop::uniprop_op(*id)?;
                    let (prop, _) = stack.pop()?;
                    let (cp, _) = stack.pop()?;
                    let r = self.uniprop(property, cp, prop);
                    stack.push((r, K::Int));
                }
                _ => return None,
            }
            i += 1;
        }
        if open {
            let a = args(&stack);
            self.b.ins().jump(end_blk, &a);
        }
        self.b.switch_to_block(end_blk);
        let params = self.b.block_params(end_blk).to_vec();
        Some(params.into_iter().zip(end_kinds).collect())
    }
}
