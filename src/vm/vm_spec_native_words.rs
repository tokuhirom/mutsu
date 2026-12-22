//! The operands of a native specialized body (`vm_spec_native`, ADR-22989
//! N3) while they are in registers.
//!
//! Between two block leaders the emitter keeps the operand stack at compile
//! time: a list of [`Word`]s, each a machine value of known shape. The run's
//! `SpecStack` holds only what lies below them. A word goes to the stack
//! ([`Emit::flush`]) at the end of the stretch, and on the way to the
//! executor's arm, which then finds the stack as if every op had run there.
//!
//! Ownership: the list owns what its words own. Only a [`Word::Any`] may own
//! anything, and it leaves the list either by a flush, which moves it, or
//! after a check that showed it owns nothing.

use super::vm_spec_native_ops::Emit;
use super::vm_spec_stack::SpecStack;
use crate::value::jit_words as w;
use cranelift_codegen::ir::condcodes::{FloatCC, IntCC};
use cranelift_codegen::ir::{Block, InstBuilder, MemFlagsData, TrapCode, Value as ClValue, types};
use cranelift_frontend::FunctionBuilder;

/// Capacity of the run's stack (`SpecStack`'s fixed array).
const STACK_CAP: i64 = super::vm_spec_body::MAX_SPEC_STACK as i64;

/// One operand held in a register.
#[derive(Clone, Copy)]
pub(super) enum Word {
    /// A value's word of unknown kind; it may own a reference.
    Any(ClValue),
    /// A value's word that owns nothing.
    Free(ClValue),
    /// A small Int (48 bits), sign-extended.
    Int(ClValue),
    /// A Num, as its `f64`.
    Num(ClValue),
    /// A Bool, as 0 or 1 in an `i8`.
    Bool(ClValue),
}

impl Emit {
    pub(super) fn word(b: &mut FunctionBuilder, bits: u64) -> ClValue {
        b.ins().iconst(types::I64, bits as i64)
    }

    fn page(b: &mut FunctionBuilder, word: ClValue) -> ClValue {
        b.ins().ushr_imm_u(word, i64::from(w::PAGE_SHIFT))
    }

    pub(super) fn is_int(b: &mut FunctionBuilder, word: ClValue) -> ClValue {
        let page = Self::page(b, word);
        b.ins().icmp_imm_s(IntCC::Equal, page, w::INT_PAGE as i64)
    }

    pub(super) fn is_num(b: &mut FunctionBuilder, word: ClValue) -> ClValue {
        let page = Self::page(b, word);
        let rel = b.ins().iadd_imm_s(page, -(w::NUM_PAGE_MIN as i64));
        b.ins().icmp_imm_s(
            IntCC::UnsignedLessThanOrEqual,
            rel,
            (w::NUM_PAGE_MAX - w::NUM_PAGE_MIN) as i64,
        )
    }

    /// A small Int or a Num.
    pub(super) fn is_number(b: &mut FunctionBuilder, word: ClValue) -> ClValue {
        let page = Self::page(b, word);
        let rel = b.ins().iadd_imm_s(page, -(w::INT_PAGE as i64));
        b.ins().icmp_imm_s(
            IntCC::UnsignedLessThanOrEqual,
            rel,
            (w::NUM_PAGE_MAX - w::INT_PAGE) as i64,
        )
    }

    pub(super) fn is_bool(b: &mut FunctionBuilder, word: ClValue) -> ClValue {
        let masked = b.ins().band_imm_u(word, w::KIND_MASK as i64);
        b.ins()
            .icmp_imm_s(IntCC::Equal, masked, w::BOOL_PATTERN as i64)
    }

    /// Whether `word` owns nothing: an Int or Num, a Bool or a type object
    /// (`TierB::branch_on_refcount_free`).
    pub(super) fn is_free(b: &mut FunctionBuilder, word: ClValue) -> ClValue {
        let number = Self::is_number(b, word);
        let masked = b.ins().band_imm_u(word, w::KIND_MASK as i64);
        let rel = b
            .ins()
            .iadd_imm_s(masked, (w::BOOL_PATTERN as i64).wrapping_neg());
        let inline_kind = b.ins().icmp_imm_s(
            IntCC::UnsignedLessThanOrEqual,
            rel,
            w::BOOL_PACKAGE_SPAN as i64,
        );
        b.ins().bor(number, inline_kind)
    }

    /// The Int of a small Int's word.
    pub(super) fn sx48(b: &mut FunctionBuilder, word: ClValue) -> ClValue {
        let hi = b.ins().ishl_imm_u(word, 16);
        b.ins().sshr_imm_u(hi, 16)
    }

    pub(super) fn decode_num(b: &mut FunctionBuilder, word: ClValue) -> ClValue {
        let bits = b.ins().iadd_imm_s(word, -(w::DOUBLE_OFFSET as i64));
        b.ins().bitcast(types::F64, MemFlagsData::new(), bits)
    }

    /// The value's word of `x`.
    pub(super) fn bits(b: &mut FunctionBuilder, x: Word) -> ClValue {
        match x {
            Word::Any(word) | Word::Free(word) => word,
            Word::Int(v) => {
                let payload = b.ins().band_imm_u(v, w::PAYLOAD48_MASK as i64);
                b.ins()
                    .bor_imm_u(payload, (w::INT_PAGE << w::PAGE_SHIFT) as i64)
            }
            // NaN collapses to the canonical word, as `Value::num` does.
            Word::Num(f) => {
                let bits = b.ins().bitcast(types::I64, MemFlagsData::new(), f);
                let word = b.ins().iadd_imm_s(bits, w::DOUBLE_OFFSET as i64);
                let not_nan = b.ins().fcmp(FloatCC::Equal, f, f);
                let nan = Self::word(b, w::NUM_CANONICAL_NAN_WORD);
                b.ins().select(not_nan, word, nan)
            }
            Word::Bool(t) => {
                let yes = Self::word(b, w::TRUE_BITS);
                let no = Self::word(b, w::FALSE_BITS);
                b.ins().select(t, yes, no)
            }
        }
    }

    /// Go on only when `holds`, else to `slow`.
    pub(super) fn guard(b: &mut FunctionBuilder, holds: ClValue, slow: Block) {
        let on = b.create_block();
        b.ins().brif(holds, on, &[], slow, &[]);
        b.switch_to_block(on);
    }

    /// Address of stack item `idx` of the stack at `base`.
    fn item_addr(b: &mut FunctionBuilder, base: ClValue, idx: ClValue) -> ClValue {
        let off = b.ins().ishl_imm_u(idx, 3);
        let at = b.ins().iadd(base, off);
        b.ins().iadd_imm_s(at, i64::from(SpecStack::ITEMS_OFFSET))
    }

    fn stack_len(&self, b: &mut FunctionBuilder) -> (ClValue, ClValue) {
        let base = b.ins().load(self.ptr, self.mf, self.ctxp, self.ctx_stack);
        let len = b
            .ins()
            .load(types::I64, self.mf, base, SpecStack::LEN_OFFSET);
        (base, len)
    }

    /// Move `words` onto the run's stack, bottom first. The slots past its
    /// length hold `Nil`, which owns nothing. The body's depth was bounded
    /// when it was compiled (`MAX_SPEC_STACK`); the trap only keeps a mistake
    /// there from writing past the array.
    pub(super) fn flush(&self, b: &mut FunctionBuilder, words: &[Word]) {
        if words.is_empty() {
            return;
        }
        let (base, len) = self.stack_len(b);
        let after = b.ins().iadd_imm_s(len, words.len() as i64);
        let over = b
            .ins()
            .icmp_imm_s(IntCC::UnsignedGreaterThan, after, STACK_CAP);
        b.ins().trapnz(over, TrapCode::unwrap_user(1));
        let at = Self::item_addr(b, base, len);
        for (i, x) in words.iter().enumerate() {
            let word = Self::bits(b, *x);
            b.ins().store(self.mf, word, at, i as i32 * 8);
        }
        b.ins().store(self.mf, after, base, SpecStack::LEN_OFFSET);
    }

    /// Make `words` hold at least `n` operands, moving the missing ones off
    /// the run's stack (under the ones already there). The body's compiler
    /// proved they are there; see [`Self::flush`] for the trap.
    pub(super) fn need(&self, b: &mut FunctionBuilder, words: &mut Vec<Word>, n: usize) {
        let missing = n.saturating_sub(words.len());
        if missing == 0 {
            return;
        }
        let (base, len) = self.stack_len(b);
        let short = b
            .ins()
            .icmp_imm_s(IntCC::UnsignedLessThan, len, missing as i64);
        b.ins().trapnz(short, TrapCode::unwrap_user(1));
        let after = b.ins().iadd_imm_s(len, -(missing as i64));
        let at = Self::item_addr(b, base, after);
        let nil = Self::word(b, crate::value::Value::NIL.nanbox_bits());
        let moved: Vec<Word> = (0..missing)
            .map(|i| {
                let word = b.ins().load(types::I64, self.mf, at, i as i32 * 8);
                b.ins().store(self.mf, nil, at, i as i32 * 8);
                Word::Any(word)
            })
            .collect();
        b.ins().store(self.mf, after, base, SpecStack::LEN_OFFSET);
        words.splice(0..0, moved);
    }
}
