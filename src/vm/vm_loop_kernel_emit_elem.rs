//! Loop kernels: lowering of array element accesses, `++`/`--` and the bit
//! operators (ADR-19288 D5).
//!
//! An element read or store is a call of campaign B's helper
//! (`vm_kernel_elem`) with the interpreter and code pointers the entry put in
//! the loop context. A helper that declines bails the iteration, which the
//! driver then reruns generically. A store either writes or declines with no
//! mutation, and the region never reads an array it stores into
//! (`carried_slots`), so an iteration replayed after a later bail recomputes
//! and rewrites the same elements.

use super::vm_kernel_elem::{
    kernel_elem_push_int, kernel_elem_push_num, kernel_elem_read_int_view,
    kernel_elem_read_num_view,
};
use super::vm_kernel_elem_store::{kernel_elem_store_int, kernel_elem_store_num};
use super::vm_kernel_hash::{
    kernel_elem2_read_int, kernel_elem2_read_num, kernel_hash_delete_int,
    kernel_hash_delete_prefixed, kernel_hash_read_int, kernel_hash_read_num,
    kernel_hash_read_prefixed_int, kernel_hash_read_prefixed_num, kernel_hash_store_int,
    kernel_hash_store_num, kernel_hash_store_prefixed_int, kernel_hash_store_prefixed_num,
};
use super::vm_loop_kernel_emit::Em;
use super::vm_loop_kernel_types::K;
use crate::opcode::OpCode;
use crate::opcode::kernel_slot::SlotKind;

use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{
    InstBuilder, MemFlagsData, SigRef, StackSlotData, StackSlotKind, Value as ClValue, types,
};

/// The helper signatures a kernel imports, and where the loop context holds
/// the pointers they take.
pub(super) struct ElemSigs {
    /// `(interp, code, slot, index, out) -> status`, for both read helpers.
    pub(super) read: SigRef,
    /// `(interp, code, slot, index, value: i64) -> status`.
    pub(super) store_int: SigRef,
    /// `(interp, code, slot, index, value: f64) -> status`.
    pub(super) store_num: SigRef,
    /// `(interp, code, slot, i, j, out) -> status`, for both grid reads.
    pub(super) read2: SigRef,
    /// `(interp, code, slot, prefix, key, out) -> status`, for both
    /// prefixed hash reads.
    pub(super) read_prefixed: SigRef,
    /// `(interp, code, slot, prefix, key, value: i64) -> status`.
    pub(super) store_prefixed_int: SigRef,
    /// `(interp, code, slot, prefix, key, value: f64) -> status`.
    pub(super) store_prefixed_num: SigRef,
    /// `(interp, code, slot, items, index, flags) -> status`.
    pub(super) incdec_item: SigRef,
    /// `(interp, code, slot, key, flags) -> status`.
    pub(super) incdec_int: SigRef,
    /// `(interp, code, slot, items, index, value, flags) -> status`.
    pub(super) store_item: SigRef,
    /// `(interp, ctx, slot, operand, len) -> new len, or -1`: the `Str` slot
    /// appends whose byte count the helper decides (`vm_kernel_str`).
    pub(super) str_push: SigRef,
    /// Offset of the `Str` list's items pointer in the loop context.
    pub(super) items_offset: i32,
    /// Offsets of the interpreter and code pointers in the loop context.
    pub(super) interp_offset: i32,
    pub(super) code_offset: i32,
    /// Offset of the element views (`LoopCtx::elem_views`).
    pub(super) views_offset: i32,
    /// Offset of the stored arrays' nodes (`LoopCtx::elem_store_nodes`).
    pub(super) store_nodes_offset: i32,
}

impl Em<'_, '_> {
    /// The interpreter and code pointers the entry stored in the context.
    pub(super) fn elem_ptrs(&mut self) -> (ClValue, ClValue) {
        let mf = MemFlagsData::trusted();
        let interp = self
            .b
            .ins()
            .load(self.ptr, mf, self.ctxp, self.elem.interp_offset);
        let code = self
            .b
            .ins()
            .load(self.ptr, mf, self.ctxp, self.elem.code_offset);
        (interp, code)
    }

    /// Bail unless the helper's `status` is OK.
    pub(super) fn guard_status(&mut self, status: ClValue) {
        let ok = self.b.ins().icmp_imm_s(
            IntCC::Equal,
            status,
            super::vm_kernel_elem::KERNEL_ELEM_OK as i64,
        );
        self.guard(ok);
    }

    /// A read helper `f` called with `keys` after the pointers and slot, the
    /// element written to an 8-byte stack slot of kind `kind`; a decline bails.
    fn read_via(
        &mut self,
        sig: SigRef,
        f: usize,
        slot: u32,
        keys: &[ClValue],
        kind: SlotKind,
    ) -> ClValue {
        let out =
            self.b
                .create_sized_stack_slot(StackSlotData::new(StackSlotKind::ExplicitSlot, 8, 3));
        let out_addr = self.b.ins().stack_addr(self.ptr, out, 0);
        let (interp, code) = self.elem_ptrs();
        let slot_v = self.b.ins().iconst(types::I32, slot as i64);
        let f = self.b.ins().iconst(self.ptr, f as i64);
        let mut args = vec![interp, code, slot_v];
        args.extend_from_slice(keys);
        args.push(out_addr);
        let call = self.b.ins().call_indirect(sig, f, &args);
        let status = self.b.inst_results(call)[0];
        self.guard_status(status);
        let ty = match kind {
            SlotKind::Int
            | SlotKind::StrLen
            | SlotKind::Obj
            | SlotKind::Str
            | SlotKind::Val
            | SlotKind::Rat => {
                types::I64
            }
            SlotKind::Num => types::F64,
        };
        self.b.ins().stack_load(self.ptr, ty, out, 0)
    }

    /// `@a[index]` for the read array in `slot`, whose elements are `kind`,
    /// read inline through the element view the entry resolved for it
    /// (`LoopCtx::elem_views`): a bounds check, one load and a page test, with
    /// no call. An index out of range, or an element that is not an inline
    /// `Int` (a `Num` for a `Num` read), bails, as the view helper declines.
    pub(super) fn elem_read(&mut self, slot: u32, index: ClValue, kind: SlotKind) -> ClValue {
        // The entry fills the views in `elem_reads` order, and declines
        // unless that order is the one this kernel was compiled for
        // (`LoopKernelInfo::elem_read_slots`), so view `k` is this slot's.
        let Some(k) = self.elem_reads.iter().position(|e| e.0 == slot) else {
            return self.elem_read_call(slot, index, kind);
        };
        use super::vm_kernel_elem::ElemView;
        use crate::value::jit_words as w;
        let base = self.elem.views_offset + (k * std::mem::size_of::<ElemView>()) as i32;
        let mf = MemFlagsData::trusted();
        let len = self.b.ins().load(
            self.ptr,
            mf,
            self.ctxp,
            base + std::mem::offset_of!(ElemView, len) as i32,
        );
        // Unsigned: a negative index is out of range too.
        let in_range = self.b.ins().icmp(IntCC::UnsignedLessThan, index, len);
        self.guard(in_range);
        let elems = self.b.ins().load(
            self.ptr,
            mf,
            self.ctxp,
            base + std::mem::offset_of!(ElemView, ptr) as i32,
        );
        // A `Value` is its 8-byte NaN-boxed word, as Tier B reads it.
        const _: () = assert!(std::mem::size_of::<crate::value::Value>() == 8);
        let offset = self.b.ins().ishl_imm_u(index, 3);
        let addr = self.b.ins().iadd(elems, offset);
        let word = self.b.ins().load(types::I64, mf, addr, 0);
        let page = self.b.ins().ushr_imm_u(word, w::PAGE_SHIFT as i64);
        match kind {
            SlotKind::Int
            | SlotKind::StrLen
            | SlotKind::Obj
            | SlotKind::Str
            | SlotKind::Val
            | SlotKind::Rat => {
                let ok = self
                    .b
                    .ins()
                    .icmp_imm_s(IntCC::Equal, page, w::INT_PAGE as i64);
                self.guard(ok);
                let hi = self.b.ins().ishl_imm_u(word, 16);
                self.b.ins().sshr_imm_u(hi, 16)
            }
            SlotKind::Num => {
                let rel = self.b.ins().iadd_imm_s(page, -(w::NUM_PAGE_MIN as i64));
                let ok = self.b.ins().icmp_imm_s(
                    IntCC::UnsignedLessThanOrEqual,
                    rel,
                    (w::NUM_PAGE_MAX - w::NUM_PAGE_MIN) as i64,
                );
                self.guard(ok);
                let bits = self
                    .b
                    .ins()
                    .iadd_imm_s(word, (w::DOUBLE_OFFSET as i64).wrapping_neg());
                self.b.ins().bitcast(types::F64, MemFlagsData::new(), bits)
            }
        }
    }

    /// `@a.elems` for the read array in `slot`: the length of the element
    /// view the entry resolved for it, one load. The entry checked that the
    /// built-in row answers that length (`elems_site_is_builtin`), and the
    /// region never resizes an array it reads. `None`: no view for `slot`.
    pub(super) fn elems_len(&mut self, slot: u32) -> Option<ClValue> {
        let k = self.elem_reads.iter().position(|e| e.0 == slot)?;
        use super::vm_kernel_elem::ElemView;
        let base = self.elem.views_offset + (k * std::mem::size_of::<ElemView>()) as i32;
        Some(self.b.ins().load(
            self.ptr,
            MemFlagsData::trusted(),
            self.ctxp,
            base + std::mem::offset_of!(ElemView, len) as i32,
        ))
    }

    /// [`Self::elem_read`] through the view helper, for a slot with no view
    /// position (never the case for an array read the entry resolved).
    fn elem_read_call(&mut self, slot: u32, index: ClValue, kind: SlotKind) -> ClValue {
        let f = match kind {
            SlotKind::Int
            | SlotKind::StrLen
            | SlotKind::Obj
            | SlotKind::Str
            | SlotKind::Val
            | SlotKind::Rat => {
                kernel_elem_read_int_view as *const () as usize
            }
            SlotKind::Num => kernel_elem_read_num_view as *const () as usize,
        };
        let out =
            self.b
                .create_sized_stack_slot(StackSlotData::new(StackSlotKind::ExplicitSlot, 8, 3));
        let out_addr = self.b.ins().stack_addr(self.ptr, out, 0);
        let views = self
            .b
            .ins()
            .iadd_imm_s(self.ctxp, self.elem.views_offset as i64);
        let slot_v = self.b.ins().iconst(types::I32, slot as i64);
        let f = self.b.ins().iconst(self.ptr, f as i64);
        let call =
            self.b
                .ins()
                .call_indirect(self.elem.read, f, &[views, views, slot_v, index, out_addr]);
        let status = self.b.inst_results(call)[0];
        self.guard_status(status);
        let ty = match kind {
            SlotKind::Int
            | SlotKind::StrLen
            | SlotKind::Obj
            | SlotKind::Str
            | SlotKind::Val
            | SlotKind::Rat => {
                types::I64
            }
            SlotKind::Num => types::F64,
        };
        self.b.ins().stack_load(self.ptr, ty, out, 0)
    }

    /// `GetUpvalue { index }`: the captured `Int`, read through its cell on
    /// every iteration (`vm_kernel_upvalue`).
    pub(super) fn upvalue_read(&mut self, index: u32) -> ClValue {
        let f = super::vm_kernel_upvalue::kernel_upvalue_read_int as *const () as usize;
        let unused = self.b.ins().iconst(types::I64, 0);
        self.read_via(self.elem.read, f, index, &[unused], SlotKind::Int)
    }

    /// `GetLexFree { slot, name_idx }` of a scalar: the `Int` its slot's
    /// binding holds, read on every iteration (`vm_kernel_upvalue`).
    pub(super) fn lex_free_read(&mut self, slot: u32, name_idx: u32) -> ClValue {
        let f = super::vm_kernel_upvalue::kernel_lex_free_read_int as *const () as usize;
        let name = self.b.ins().iconst(types::I64, i64::from(name_idx));
        self.read_via(self.elem.read, f, slot, &[name], SlotKind::Int)
    }

    /// `IndexUpvalue { index }` with the `Int` subscript `key`: the captured
    /// array's `Int` element, read on every iteration (`vm_kernel_upvalue`).
    pub(super) fn upvalue_index_read(&mut self, index: u32, key: ClValue) -> ClValue {
        let f = super::vm_kernel_upvalue::kernel_upvalue_index_read_int as *const () as usize;
        self.read_via(self.elem.read, f, index, &[key], SlotKind::Int)
    }

    /// `@name[index] = value` (`IndexAssignExprNamed`, the name constant
    /// `name_idx`) of an `Int`, through the shared in-range store's helper
    /// (`vm_kernel_upvalue`).
    pub(super) fn named_shared_store(&mut self, name_idx: u32, index: ClValue, value: ClValue) {
        let (interp, code) = self.elem_ptrs();
        let slot_v = self.b.ins().iconst(types::I32, name_idx as i64);
        let f = self.b.ins().iconst(
            self.ptr,
            super::vm_kernel_upvalue::kernel_named_shared_store_int as *const () as usize as i64,
        );
        let call = self.b.ins().call_indirect(
            self.elem.store_int,
            f,
            &[interp, code, slot_v, index, value],
        );
        let status = self.b.inst_results(call)[0];
        self.guard_status(status);
    }

    /// `%h{key}` for the read hash in `slot`, whose values are `kind`.
    pub(super) fn hash_read(&mut self, slot: u32, key: ClValue, kind: SlotKind) -> ClValue {
        let f = match kind {
            SlotKind::Int
            | SlotKind::StrLen
            | SlotKind::Obj
            | SlotKind::Str
            | SlotKind::Val
            | SlotKind::Rat => {
                kernel_hash_read_int as *const () as usize
            }
            SlotKind::Num => kernel_hash_read_num as *const () as usize,
        };
        self.read_via(self.elem.read, f, slot, &[key], kind)
    }

    /// `%h{"prefix$key"}` for the read hash in `slot`, the prefix being the
    /// `Str` constant at index `prefix`, whose values are `kind`.
    pub(super) fn hash_read_prefixed(
        &mut self,
        slot: u32,
        prefix: u32,
        key: ClValue,
        kind: SlotKind,
    ) -> ClValue {
        let f = match kind {
            SlotKind::Int
            | SlotKind::StrLen
            | SlotKind::Obj
            | SlotKind::Str
            | SlotKind::Val
            | SlotKind::Rat => {
                kernel_hash_read_prefixed_int as *const () as usize
            }
            SlotKind::Num => kernel_hash_read_prefixed_num as *const () as usize,
        };
        let prefix_v = self.b.ins().iconst(types::I32, prefix as i64);
        self.read_via(self.elem.read_prefixed, f, slot, &[prefix_v, key], kind)
    }

    /// `%h{key}:delete` (or `%h{"prefix$key"}:delete` when `prefix` is
    /// given) for the stored hash in `slot`, its value sunk.
    pub(super) fn hash_delete(&mut self, slot: u32, prefix: Option<u32>, key: ClValue) {
        let unused = self.b.ins().iconst(types::I64, 0);
        match prefix {
            None => {
                let f = kernel_hash_delete_int as *const () as usize;
                self.store_via(f, slot, key, unused, K::Int);
            }
            Some(prefix) => {
                let (interp, code) = self.elem_ptrs();
                let slot_v = self.b.ins().iconst(types::I32, slot as i64);
                let prefix_v = self.b.ins().iconst(types::I32, prefix as i64);
                let f = self.b.ins().iconst(
                    self.ptr,
                    kernel_hash_delete_prefixed as *const () as usize as i64,
                );
                let call = self.b.ins().call_indirect(
                    self.elem.store_prefixed_int,
                    f,
                    &[interp, code, slot_v, prefix_v, key, unused],
                );
                let status = self.b.inst_results(call)[0];
                self.guard_status(status);
            }
        }
    }

    /// `@g[i][j]` for the read grid in `slot`, whose elements are `kind`.
    pub(super) fn elem2_read(
        &mut self,
        slot: u32,
        i: ClValue,
        j: ClValue,
        kind: SlotKind,
    ) -> ClValue {
        let f = match kind {
            SlotKind::Int
            | SlotKind::StrLen
            | SlotKind::Obj
            | SlotKind::Str
            | SlotKind::Val
            | SlotKind::Rat => {
                kernel_elem2_read_int as *const () as usize
            }
            SlotKind::Num => kernel_elem2_read_num as *const () as usize,
        };
        self.read_via(self.elem.read2, f, slot, &[i, j], kind)
    }

    /// `@a[index] = value` for the stored array in `slot`, through the node
    /// the entry resolved for it (`LoopCtx::elem_store_nodes`).
    pub(super) fn elem_store(&mut self, slot: u32, index: ClValue, value: ClValue, k: K) {
        let (f, sig) = if k == K::Int {
            (
                kernel_elem_store_int as *const () as usize,
                self.elem.store_int,
            )
        } else {
            (
                kernel_elem_store_num as *const () as usize,
                self.elem.store_num,
            )
        };
        let nodes = self
            .b
            .ins()
            .iadd_imm_s(self.ctxp, self.elem.store_nodes_offset as i64);
        let unused = self.b.ins().iconst(self.ptr, 0);
        let slot_v = self.b.ins().iconst(types::I32, slot as i64);
        let f = self.b.ins().iconst(self.ptr, f as i64);
        let call = self
            .b
            .ins()
            .call_indirect(sig, f, &[nodes, unused, slot_v, index, value]);
        let status = self.b.inst_results(call)[0];
        self.guard_status(status);
    }

    /// `@a.push(value)` for the stored array in `slot`: the store helpers'
    /// signature, with an unused index.
    pub(super) fn elem_push(&mut self, slot: u32, value: ClValue, k: K) {
        let f = if k == K::Int {
            kernel_elem_push_int as *const () as usize
        } else {
            kernel_elem_push_num as *const () as usize
        };
        let index = self.b.ins().iconst(types::I64, 0);
        self.store_via(f, slot, index, value, k);
    }

    /// `%h{key} = value` for the stored hash in `slot`.
    pub(super) fn hash_store(&mut self, slot: u32, key: ClValue, value: ClValue, k: K) {
        let f = if k == K::Int {
            kernel_hash_store_int as *const () as usize
        } else {
            kernel_hash_store_num as *const () as usize
        };
        self.store_via(f, slot, key, value, k);
    }

    /// `%h{"prefix$key"} = value` for the stored hash in `slot`, the prefix
    /// being the `Str` constant at index `prefix`.
    pub(super) fn hash_store_prefixed(
        &mut self,
        slot: u32,
        prefix: u32,
        key: ClValue,
        value: ClValue,
        k: K,
    ) {
        let (f, sig) = if k == K::Int {
            (
                kernel_hash_store_prefixed_int as *const () as usize,
                self.elem.store_prefixed_int,
            )
        } else {
            (
                kernel_hash_store_prefixed_num as *const () as usize,
                self.elem.store_prefixed_num,
            )
        };
        let (interp, code) = self.elem_ptrs();
        let slot_v = self.b.ins().iconst(types::I32, slot as i64);
        let prefix_v = self.b.ins().iconst(types::I32, prefix as i64);
        let f = self.b.ins().iconst(self.ptr, f as i64);
        let call =
            self.b
                .ins()
                .call_indirect(sig, f, &[interp, code, slot_v, prefix_v, key, value]);
        let status = self.b.inst_results(call)[0];
        self.guard_status(status);
    }

    /// A store helper `f` on `slot`; a decline bails.
    fn store_via(&mut self, f: usize, slot: u32, index: ClValue, value: ClValue, k: K) {
        let (interp, code) = self.elem_ptrs();
        let slot_v = self.b.ins().iconst(types::I32, slot as i64);
        let sig = if k == K::Int {
            self.elem.store_int
        } else {
            self.elem.store_num
        };
        let f = self.b.ins().iconst(self.ptr, f as i64);
        let call = self
            .b
            .ins()
            .call_indirect(sig, f, &[interp, code, slot_v, index, value]);
        let status = self.b.inst_results(call)[0];
        self.guard_status(status);
    }

    /// `++$x` / `--$x` / `$x++` / `$x--` on the Int local in `slot`: the new
    /// value is stored, and the expression's value returned. Stepping past
    /// the `i64` range bails.
    pub(super) fn incdec(&mut self, op: &OpCode, slot: u32) -> Option<ClValue> {
        let (var, _) = *self.vars.get(&slot)?;
        let old = self.b.use_var(var);
        let one = self.b.ins().iconst(types::I64, 1);
        let up = matches!(op, OpCode::PreIncrement(..) | OpCode::PostIncrement(..));
        let (new, of) = if up {
            self.b.ins().sadd_overflow(old, one)
        } else {
            self.b.ins().ssub_overflow(old, one)
        };
        let ok = self.b.ins().icmp_imm_s(IntCC::Equal, of, 0);
        self.guard(ok);
        self.b.def_var(var, new);
        let pre = matches!(op, OpCode::PreIncrement(..) | OpCode::PreDecrement(..));
        Some(if pre { new } else { old })
    }

    /// `+&`, `+|` and `+^` on two Ints: two's complement, as Raku's
    /// arbitrary-precision forms are for values in the `i64` range. `+>` is
    /// an arithmetic shift (Raku's floor division by a power of two) for a
    /// count in `0..64`; any other count bails.
    pub(super) fn bitop(&mut self, op: &OpCode, x: ClValue, y: ClValue) -> ClValue {
        match op {
            OpCode::BitAnd => self.b.ins().band(x, y),
            OpCode::BitOr => self.b.ins().bor(x, y),
            OpCode::BitShiftRight => {
                let ok = self.b.ins().icmp_imm_u(IntCC::UnsignedLessThan, y, 64);
                self.guard(ok);
                self.b.ins().sshr(x, y)
            }
            _ => self.b.ins().bxor(x, y),
        }
    }
}
