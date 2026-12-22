//! The ops a native specialized body (`vm_spec_native`, ADR-22989 N2) emits
//! itself. Each emitter checks its operands' words first and, when they are
//! not the shape it handles, branches to the op's `slow` block with the
//! stack untouched, so the executor's arm runs the op instead. Every word an
//! emitter writes over or drops owns nothing, so no refcount moves here.

use super::vm_method_kernel_value::NumCmp;
use super::vm_spec_stack::SpecStack;
use crate::value::jit_words as w;
use cranelift_codegen::ir::condcodes::{FloatCC, IntCC};
use cranelift_codegen::ir::{Block, InstBuilder, MemFlagsData, Value as ClValue, types};
use cranelift_frontend::FunctionBuilder;

/// Capacity of the run's stack (`SpecStack`'s fixed array).
pub(super) const STACK_CAP: i64 = super::vm_spec_body::MAX_SPEC_STACK as i64;

/// The pieces every emitter shares: the context pointer and the offsets of
/// the stack and locals pointers in it.
pub(super) struct Emit {
    pub(super) ctxp: ClValue,
    pub(super) mf: MemFlagsData,
    pub(super) ptr: types::Type,
    pub(super) ctx_stack: i32,
    pub(super) ctx_locals: i32,
    /// Offsets of the arguments pointer and count.
    pub(super) ctx_args: (i32, i32),
    /// Offset of the receiver pointer.
    pub(super) ctx_receiver: i32,
    pub(super) reads: super::vm_spec_native_reads::Reads,
}

/// The stack's base, its length, and the address and word of the value
/// `n` below the top (0: the top).
pub(super) struct Peek {
    pub(super) base: ClValue,
    pub(super) len: ClValue,
}

impl Emit {
    fn word(b: &mut FunctionBuilder, bits: u64) -> ClValue {
        b.ins().iconst(types::I64, bits as i64)
    }

    pub(super) fn peek_stack(&self, b: &mut FunctionBuilder) -> Peek {
        let base = b.ins().load(self.ptr, self.mf, self.ctxp, self.ctx_stack);
        let len = b
            .ins()
            .load(types::I64, self.mf, base, SpecStack::LEN_OFFSET);
        Peek { base, len }
    }

    /// Address of stack item `idx` (a value) of the stack at `base`.
    pub(super) fn item_addr(
        &self,
        b: &mut FunctionBuilder,
        base: ClValue,
        idx: ClValue,
    ) -> ClValue {
        let off = b.ins().ishl_imm_u(idx, 3);
        let at = b.ins().iadd(base, off);
        b.ins().iadd_imm_s(at, i64::from(SpecStack::ITEMS_OFFSET))
    }

    /// Branch to `slow` unless the stack holds at least `n` values; on the
    /// way on, the addresses of the top `n` items, deepest first.
    fn need(&self, b: &mut FunctionBuilder, p: &Peek, n: i64, slow: Block) -> Vec<ClValue> {
        let has = b.create_block();
        let short = b.ins().icmp_imm_s(IntCC::UnsignedLessThan, p.len, n);
        b.ins().brif(short, slow, &[], has, &[]);
        b.switch_to_block(has);
        (0..n)
            .map(|k| {
                let idx = b.ins().iadd_imm_s(p.len, k - n);
                self.item_addr(b, p.base, idx)
            })
            .collect()
    }

    pub(super) fn set_len(&self, b: &mut FunctionBuilder, p: &Peek, delta: i64) {
        let len = b.ins().iadd_imm_s(p.len, delta);
        b.ins().store(self.mf, len, p.base, SpecStack::LEN_OFFSET);
    }

    /// Push the word `word`, which owns nothing (`slow` when the stack is
    /// full: the executor's push refuses then). The slot past `len` holds
    /// `Nil`, which owns nothing either.
    pub(super) fn push(&self, b: &mut FunctionBuilder, word: ClValue, next: Block, slow: Block) {
        let p = self.peek_stack(b);
        let room = b.create_block();
        let full = b
            .ins()
            .icmp_imm_s(IntCC::SignedGreaterThanOrEqual, p.len, STACK_CAP);
        b.ins().brif(full, slow, &[], room, &[]);
        b.switch_to_block(room);
        let at = self.item_addr(b, p.base, p.len);
        b.ins().store(self.mf, word, at, 0);
        self.set_len(b, &p, 1);
        b.ins().jump(next, &[]);
    }

    /// Branch to `yes` when `word` owns nothing (an Int or Num, a Bool or a
    /// type object), else to `no` (`TierB::branch_on_refcount_free`).
    pub(super) fn branch_free(
        &self,
        b: &mut FunctionBuilder,
        word: ClValue,
        yes: Block,
        no: Block,
    ) {
        let page = b.ins().ushr_imm_u(word, i64::from(w::PAGE_SHIFT));
        let page_rel = b.ins().iadd_imm_s(page, -(w::INT_PAGE as i64));
        let int_or_num = b.ins().icmp_imm_s(
            IntCC::UnsignedLessThanOrEqual,
            page_rel,
            (w::NUM_PAGE_MAX - w::INT_PAGE) as i64,
        );
        let kind_chk = b.create_block();
        b.ins().brif(int_or_num, yes, &[], kind_chk, &[]);
        b.switch_to_block(kind_chk);
        let masked = b.ins().band_imm_u(word, w::KIND_MASK as i64);
        let kind_rel = b
            .ins()
            .iadd_imm_s(masked, (w::BOOL_PATTERN as i64).wrapping_neg());
        let inline_kind = b.ins().icmp_imm_s(
            IntCC::UnsignedLessThanOrEqual,
            kind_rel,
            w::BOOL_PACKAGE_SPAN as i64,
        );
        b.ins().brif(inline_kind, yes, &[], no, &[]);
    }

    fn page(b: &mut FunctionBuilder, word: ClValue) -> ClValue {
        b.ins().ushr_imm_u(word, i64::from(w::PAGE_SHIFT))
    }

    pub(super) fn is_int(b: &mut FunctionBuilder, word: ClValue) -> ClValue {
        let page = Self::page(b, word);
        b.ins().icmp_imm_s(IntCC::Equal, page, w::INT_PAGE as i64)
    }

    fn is_num(b: &mut FunctionBuilder, word: ClValue) -> ClValue {
        let page = Self::page(b, word);
        let rel = b.ins().iadd_imm_s(page, -(w::NUM_PAGE_MIN as i64));
        b.ins().icmp_imm_s(
            IntCC::UnsignedLessThanOrEqual,
            rel,
            (w::NUM_PAGE_MAX - w::NUM_PAGE_MIN) as i64,
        )
    }

    fn is_bool(b: &mut FunctionBuilder, word: ClValue) -> ClValue {
        let masked = b.ins().band_imm_u(word, w::KIND_MASK as i64);
        b.ins()
            .icmp_imm_s(IntCC::Equal, masked, w::BOOL_PATTERN as i64)
    }

    pub(super) fn sx48(b: &mut FunctionBuilder, word: ClValue) -> ClValue {
        let hi = b.ins().ishl_imm_u(word, 16);
        b.ins().sshr_imm_u(hi, 16)
    }

    fn pack_int(b: &mut FunctionBuilder, v: ClValue) -> ClValue {
        let payload = b.ins().band_imm_u(v, w::PAYLOAD48_MASK as i64);
        b.ins()
            .bor_imm_u(payload, (w::INT_PAGE << w::PAGE_SHIFT) as i64)
    }

    fn decode_num(b: &mut FunctionBuilder, word: ClValue) -> ClValue {
        let bits = b.ins().iadd_imm_s(word, -(w::DOUBLE_OFFSET as i64));
        b.ins().bitcast(types::F64, MemFlagsData::new(), bits)
    }

    /// The Num word of `f`, NaN collapsed to the canonical word as
    /// `Value::num` does.
    fn encode_num(b: &mut FunctionBuilder, f: ClValue) -> ClValue {
        let bits = b.ins().bitcast(types::I64, MemFlagsData::new(), f);
        let word = b.ins().iadd_imm_s(bits, w::DOUBLE_OFFSET as i64);
        let not_nan = b.ins().fcmp(FloatCC::Equal, f, f);
        let nan = Self::word(b, w::NUM_CANONICAL_NAN_WORD);
        b.ins().select(not_nan, word, nan)
    }

    /// Replace the top two values by `result` (both operands and the result
    /// own nothing).
    fn collapse2(&self, b: &mut FunctionBuilder, p: &Peek, at: &[ClValue], result: ClValue) {
        b.ins().store(self.mf, result, at[0], 0);
        let nil = Self::word(b, crate::value::Value::NIL.nanbox_bits());
        b.ins().store(self.mf, nil, at[1], 0);
        self.set_len(b, p, -1);
    }

    /// `a op b` (`+ - *`) on two small Ints (the result in range) or two
    /// Nums: `kv::num_arith`'s answers for those shapes.
    pub(super) fn arith(&self, b: &mut FunctionBuilder, op: u8, next: Block, slow: Block) {
        if !matches!(op, b'+' | b'-' | b'*') {
            b.ins().jump(slow, &[]);
            return;
        }
        let p = self.peek_stack(b);
        let at = self.need(b, &p, 2, slow);
        let wa = b.ins().load(types::I64, self.mf, at[0], 0);
        let wb = b.ins().load(types::I64, self.mf, at[1], 0);
        let a_int = Self::is_int(b, wa);
        let b_int = Self::is_int(b, wb);
        let both_int = b.ins().band(a_int, b_int);
        let int_blk = b.create_block();
        let num_chk = b.create_block();
        b.ins().brif(both_int, int_blk, &[], num_chk, &[]);

        b.switch_to_block(int_blk);
        let x = Self::sx48(b, wa);
        let y = Self::sx48(b, wb);
        // 48-bit operands cannot overflow an i64 sum or difference; only
        // the result's small-Int range needs checking.
        let (r, of) = match op {
            b'+' => (b.ins().iadd(x, y), None),
            b'-' => (b.ins().isub(x, y), None),
            _ => {
                let (r, of) = b.ins().smul_overflow(x, y);
                (r, Some(of))
            }
        };
        let back = Self::sx48(b, r);
        let mut ok = b.ins().icmp(IntCC::Equal, back, r);
        if let Some(of) = of {
            let no_of = b.ins().icmp_imm_s(IntCC::Equal, of, 0);
            ok = b.ins().band(ok, no_of);
        }
        let int_store = b.create_block();
        b.ins().brif(ok, int_store, &[], slow, &[]);
        b.switch_to_block(int_store);
        let word = Self::pack_int(b, r);
        self.collapse2(b, &p, &at, word);
        b.ins().jump(next, &[]);

        b.switch_to_block(num_chk);
        let a_num = Self::is_num(b, wa);
        let b_num = Self::is_num(b, wb);
        let both_num = b.ins().band(a_num, b_num);
        let num_blk = b.create_block();
        b.ins().brif(both_num, num_blk, &[], slow, &[]);
        b.switch_to_block(num_blk);
        let fx = Self::decode_num(b, wa);
        let fy = Self::decode_num(b, wb);
        let f = match op {
            b'+' => b.ins().fadd(fx, fy),
            b'-' => b.ins().fsub(fx, fy),
            _ => b.ins().fmul(fx, fy),
        };
        let word = Self::encode_num(b, f);
        self.collapse2(b, &p, &at, word);
        b.ins().jump(next, &[]);
    }

    /// `a cmp b` on two small Ints or two Nums: `kv::num_cmp`'s answers for
    /// those shapes (a NaN compares false, except under `!=`).
    pub(super) fn num_cmp(&self, b: &mut FunctionBuilder, op: NumCmp, next: Block, slow: Block) {
        let p = self.peek_stack(b);
        let at = self.need(b, &p, 2, slow);
        let wa = b.ins().load(types::I64, self.mf, at[0], 0);
        let wb = b.ins().load(types::I64, self.mf, at[1], 0);
        let a_int = Self::is_int(b, wa);
        let b_int = Self::is_int(b, wb);
        let both_int = b.ins().band(a_int, b_int);
        let int_blk = b.create_block();
        let num_chk = b.create_block();
        let store = b.create_block();
        b.append_block_param(store, types::I8);
        b.ins().brif(both_int, int_blk, &[], num_chk, &[]);

        b.switch_to_block(int_blk);
        let x = Self::sx48(b, wa);
        let y = Self::sx48(b, wb);
        let cc = match op {
            NumCmp::Eq => IntCC::Equal,
            NumCmp::Ne => IntCC::NotEqual,
            NumCmp::Lt => IntCC::SignedLessThan,
            NumCmp::Le => IntCC::SignedLessThanOrEqual,
            NumCmp::Gt => IntCC::SignedGreaterThan,
            NumCmp::Ge => IntCC::SignedGreaterThanOrEqual,
        };
        let holds = b.ins().icmp(cc, x, y);
        b.ins().jump(store, &[holds.into()]);

        b.switch_to_block(num_chk);
        let a_num = Self::is_num(b, wa);
        let b_num = Self::is_num(b, wb);
        let both_num = b.ins().band(a_num, b_num);
        let num_blk = b.create_block();
        b.ins().brif(both_num, num_blk, &[], slow, &[]);
        b.switch_to_block(num_blk);
        let fx = Self::decode_num(b, wa);
        let fy = Self::decode_num(b, wb);
        // `FloatCC::Equal` and the orderings are ordered (false on a NaN);
        // `FloatCC::NotEqual` is unordered (true on a NaN), as Rust's `!=`.
        let cc = match op {
            NumCmp::Eq => FloatCC::Equal,
            NumCmp::Ne => FloatCC::NotEqual,
            NumCmp::Lt => FloatCC::LessThan,
            NumCmp::Le => FloatCC::LessThanOrEqual,
            NumCmp::Gt => FloatCC::GreaterThan,
            NumCmp::Ge => FloatCC::GreaterThanOrEqual,
        };
        let holds = b.ins().fcmp(cc, fx, fy);
        b.ins().jump(store, &[holds.into()]);

        b.switch_to_block(store);
        let holds = b.block_params(store)[0];
        let t = Self::word(b, w::TRUE_BITS);
        let f = Self::word(b, w::FALSE_BITS);
        let word = b.ins().select(holds, t, f);
        self.collapse2(b, &p, &at, word);
        b.ins().jump(next, &[]);
    }

    /// `!` of a Bool on top.
    pub(super) fn not(&self, b: &mut FunctionBuilder, next: Block, slow: Block) {
        let p = self.peek_stack(b);
        let at = self.need(b, &p, 1, slow);
        let word = b.ins().load(types::I64, self.mf, at[0], 0);
        let is_bool = Self::is_bool(b, word);
        let flip = b.create_block();
        b.ins().brif(is_bool, flip, &[], slow, &[]);
        b.switch_to_block(flip);
        let is_true = b.ins().icmp_imm_s(IntCC::Equal, word, w::TRUE_BITS as i64);
        let t = Self::word(b, w::TRUE_BITS);
        let f = Self::word(b, w::FALSE_BITS);
        let word = b.ins().select(is_true, f, t);
        b.ins().store(self.mf, word, at[0], 0);
        b.ins().jump(next, &[]);
    }

    /// `Decont` of a word that owns nothing: it is its own value.
    pub(super) fn decont(&self, b: &mut FunctionBuilder, next: Block, slow: Block) {
        let p = self.peek_stack(b);
        let at = self.need(b, &p, 1, slow);
        let word = b.ins().load(types::I64, self.mf, at[0], 0);
        self.branch_free(b, word, next, slow);
    }

    /// `LocalSet(k)` of an Int, a Num or a Bool over a local that owns
    /// nothing: the executor's arm accepts those values as they are.
    pub(super) fn local_set(&self, b: &mut FunctionBuilder, k: u8, next: Block, slow: Block) {
        let p = self.peek_stack(b);
        let at = self.need(b, &p, 1, slow);
        let word = b.ins().load(types::I64, self.mf, at[0], 0);
        let page = Self::page(b, word);
        let rel = b.ins().iadd_imm_s(page, -(w::INT_PAGE as i64));
        let number = b.ins().icmp_imm_s(
            IntCC::UnsignedLessThanOrEqual,
            rel,
            (w::NUM_PAGE_MAX - w::INT_PAGE) as i64,
        );
        let is_bool = Self::is_bool(b, word);
        let plain = b.ins().bor(number, is_bool);
        let old_chk = b.create_block();
        b.ins().brif(plain, old_chk, &[], slow, &[]);
        b.switch_to_block(old_chk);
        let locals = b.ins().load(self.ptr, self.mf, self.ctxp, self.ctx_locals);
        let old = b.ins().load(types::I64, self.mf, locals, i32::from(k) * 8);
        let store = b.create_block();
        self.branch_free(b, old, store, slow);
        b.switch_to_block(store);
        b.ins().store(self.mf, word, locals, i32::from(k) * 8);
        let nil = Self::word(b, crate::value::Value::NIL.nanbox_bits());
        b.ins().store(self.mf, nil, at[0], 0);
        self.set_len(b, &p, -1);
        b.ins().jump(next, &[]);
    }

    /// `Param(i)` when the arguments up to `i` all own nothing: none is a
    /// named Pair then, and the executor's arm pushes the argument as it is.
    pub(super) fn param(&self, b: &mut FunctionBuilder, i: u16, next: Block, slow: Block) {
        let nargs = b
            .ins()
            .load(types::I64, self.mf, self.ctxp, self.ctx_args.1);
        let have = b.create_block();
        let short = b
            .ins()
            .icmp_imm_s(IntCC::UnsignedLessThanOrEqual, nargs, i64::from(i));
        b.ins().brif(short, slow, &[], have, &[]);
        b.switch_to_block(have);
        let args = b.ins().load(self.ptr, self.mf, self.ctxp, self.ctx_args.0);
        let mut word = None;
        for k in 0..=i32::from(i) {
            let w_k = b.ins().load(types::I64, self.mf, args, k * 8);
            let ok = b.create_block();
            self.branch_free(b, w_k, ok, slow);
            b.switch_to_block(ok);
            word = Some(w_k);
        }
        let Some(word) = word else {
            b.ins().jump(slow, &[]);
            return;
        };
        self.push(b, word, next, slow);
    }

    /// Push local `k` when its word owns nothing.
    pub(super) fn local_get(&self, b: &mut FunctionBuilder, k: u8, next: Block, slow: Block) {
        let locals = b.ins().load(self.ptr, self.mf, self.ctxp, self.ctx_locals);
        let word = b.ins().load(types::I64, self.mf, locals, i32::from(k) * 8);
        let fast = b.create_block();
        let owned = b.create_block();
        self.branch_free(b, word, fast, owned);
        b.switch_to_block(fast);
        self.push(b, word, next, slow);
        b.switch_to_block(owned);
        let at = b.ins().iadd_imm_s(locals, i64::from(k) * 8);
        self.push_copy_of(b, at, next, slow);
    }

    /// `Dup` or `Pop` of a top word that owns nothing.
    pub(super) fn dup_pop(&self, b: &mut FunctionBuilder, dup: bool, next: Block, slow: Block) {
        let p = self.peek_stack(b);
        let at = self.need(b, &p, 1, slow);
        let word = b.ins().load(types::I64, self.mf, at[0], 0);
        let fast = b.create_block();
        self.branch_free(b, word, fast, slow);
        b.switch_to_block(fast);
        if dup {
            self.push(b, word, next, slow);
        } else {
            let nil = Self::word(b, crate::value::Value::NIL.nanbox_bits());
            b.ins().store(self.mf, nil, at[0], 0);
            self.set_len(b, &p, -1);
            b.ins().jump(next, &[]);
        }
    }

    /// A branch on a Bool on top; anything else asks the executor's
    /// truthiness. `JumpIfFalse` pops its operand, `JumpIfTrue` keeps it.
    pub(super) fn branch(
        &self,
        b: &mut FunctionBuilder,
        pops: bool,
        (taken, next): (Block, Block),
        slow: Block,
    ) {
        let p = self.peek_stack(b);
        let at = self.need(b, &p, 1, slow);
        let word = b.ins().load(types::I64, self.mf, at[0], 0);
        let is_bool = Self::is_bool(b, word);
        let on = b.create_block();
        b.ins().brif(is_bool, on, &[], slow, &[]);
        b.switch_to_block(on);
        let truth = b.ins().icmp_imm_s(IntCC::Equal, word, w::TRUE_BITS as i64);
        if pops {
            let nil = Self::word(b, crate::value::Value::NIL.nanbox_bits());
            b.ins().store(self.mf, nil, at[0], 0);
            self.set_len(b, &p, -1);
            b.ins().brif(truth, next, &[], taken, &[]);
        } else {
            b.ins().brif(truth, taken, &[], next, &[]);
        }
    }
}
