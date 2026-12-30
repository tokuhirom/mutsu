//! The ops a native specialized body (`vm_spec_native`, ADR-22989) emits
//! itself, over operands in registers (`vm_spec_native_words`). Each emitter
//! checks its operands first and, when they are not the shape it handles,
//! branches to the op's `slow` block, which puts the operands back as the op
//! found them and hands it to the executor's arm.

use super::vm_method_kernel_value::NumCmp;
use super::vm_spec_native_words::Word;
use super::vm_spec_ops::StepSeed;
use crate::value::jit_words as w;
use cranelift_codegen::ir::condcodes::{FloatCC, IntCC};
use cranelift_codegen::ir::{Block, InstBuilder, MemFlagsData, Value as ClValue, types};
use cranelift_frontend::FunctionBuilder;

/// The pieces every emitter shares: the context pointer and the offsets of
/// the stack and locals pointers in it.
pub(super) struct Emit {
    pub(super) ctxp: ClValue,
    pub(super) mf: MemFlagsData,
    pub(super) ptr: types::Type,
    pub(super) ctx_stack: i32,
    pub(super) ctx_locals: i32,
    /// Offset of the arguments pointer.
    pub(super) ctx_args: i32,
    /// Offset of the receiver pointer.
    pub(super) ctx_receiver: i32,
    /// Offset of the constants pointer.
    pub(super) ctx_constants: i32,
    pub(super) reads: super::vm_spec_native_reads::Reads,
}

impl Emit {
    /// `x` as an `f64`: a Num, or an Int converted (48 bits convert exactly),
    /// as `kv::num_arith` and `num_cmp` read a mixed pair.
    fn to_f64(b: &mut FunctionBuilder, x: Word, slow: Block) -> ClValue {
        let word = match x {
            Word::Num(f) => return f,
            Word::Int(i) => return b.ins().fcvt_from_sint(types::F64, i),
            Word::Any(word) | Word::Free(word) => word,
            Word::Bool(_) => {
                // A Bool operand is the executor's (which declines it). The
                // code after the jump is never reached.
                let dead = b.create_block();
                b.ins().jump(slow, &[]);
                b.switch_to_block(dead);
                return b.ins().f64const(0.0);
            }
        };
        let num = b.create_block();
        let int_chk = b.create_block();
        let int = b.create_block();
        let done = b.create_block();
        b.append_block_param(done, types::F64);
        let is_num = Self::is_num(b, word);
        b.ins().brif(is_num, num, &[], int_chk, &[]);
        b.switch_to_block(num);
        let f = Self::decode_num(b, word);
        b.ins().jump(done, &[f.into()]);
        b.switch_to_block(int_chk);
        let is_int = Self::is_int(b, word);
        b.ins().brif(is_int, int, &[], slow, &[]);
        b.switch_to_block(int);
        let i = Self::sx48(b, word);
        let f = b.ins().fcvt_from_sint(types::F64, i);
        b.ins().jump(done, &[f.into()]);
        b.switch_to_block(done);
        b.block_params(done)[0]
    }

    /// Whether `x` is a small Int at run time; `None` when it is known not
    /// to be one.
    fn maybe_int(b: &mut FunctionBuilder, x: Word) -> Option<ClValue> {
        match x {
            Word::Int(_) => Some(b.ins().iconst(types::I8, 1)),
            Word::Any(word) | Word::Free(word) => Some(Self::is_int(b, word)),
            Word::Num(_) | Word::Bool(_) => None,
        }
    }

    /// The Int of `x`, known to be a small Int.
    fn int_of(b: &mut FunctionBuilder, x: Word) -> ClValue {
        match x {
            Word::Any(word) | Word::Free(word) => Self::sx48(b, word),
            Word::Int(v) | Word::Num(v) | Word::Bool(v) => v,
        }
    }

    /// `x op y` on two small Ints whose result is one; else `slow`.
    fn int_arith(b: &mut FunctionBuilder, op: u8, x: ClValue, y: ClValue, slow: Block) -> ClValue {
        // 48-bit operands cannot overflow an i64 sum or difference; only the
        // result's small-Int range needs checking.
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
        Self::guard(b, ok, slow);
        r
    }

    fn num_arith(b: &mut FunctionBuilder, op: u8, x: ClValue, y: ClValue) -> ClValue {
        match op {
            b'+' => b.ins().fadd(x, y),
            b'-' => b.ins().fsub(x, y),
            _ => b.ins().fmul(x, y),
        }
    }

    /// `x op y` for `+ - *`: `kv::num_arith`'s answer for small Ints and
    /// Nums.
    pub(super) fn arith(
        b: &mut FunctionBuilder,
        op: u8,
        (x, y): (Word, Word),
        slow: Block,
    ) -> Word {
        if let (Word::Int(i), Word::Int(j)) = (x, y) {
            return Word::Int(Self::int_arith(b, op, i, j, slow));
        }
        let (Some(xi), Some(yi)) = (Self::maybe_int(b, x), Self::maybe_int(b, y)) else {
            let f = Self::to_f64(b, x, slow);
            let g = Self::to_f64(b, y, slow);
            return Word::Num(Self::num_arith(b, op, f, g));
        };
        let int = b.create_block();
        let num = b.create_block();
        let done = b.create_block();
        b.append_block_param(done, types::I64);
        let both = b.ins().band(xi, yi);
        b.ins().brif(both, int, &[], num, &[]);
        b.switch_to_block(int);
        let (i, j) = (Self::int_of(b, x), Self::int_of(b, y));
        let r = Self::int_arith(b, op, i, j, slow);
        let r = Self::bits(b, Word::Int(r));
        b.ins().jump(done, &[r.into()]);
        b.switch_to_block(num);
        let f = Self::to_f64(b, x, slow);
        let g = Self::to_f64(b, y, slow);
        let r = Self::num_arith(b, op, f, g);
        let r = Self::bits(b, Word::Num(r));
        b.ins().jump(done, &[r.into()]);
        b.switch_to_block(done);
        Word::Free(b.block_params(done)[0])
    }

    /// `x cmp y`: `kv::num_cmp`'s answer for small Ints and Nums (a NaN
    /// compares false, except under `!=`).
    pub(super) fn num_cmp(
        b: &mut FunctionBuilder,
        op: NumCmp,
        (x, y): (Word, Word),
        slow: Block,
    ) -> Word {
        let icc = match op {
            NumCmp::Eq => IntCC::Equal,
            NumCmp::Ne => IntCC::NotEqual,
            NumCmp::Lt => IntCC::SignedLessThan,
            NumCmp::Le => IntCC::SignedLessThanOrEqual,
            NumCmp::Gt => IntCC::SignedGreaterThan,
            NumCmp::Ge => IntCC::SignedGreaterThanOrEqual,
        };
        // `FloatCC::Equal` and the orderings are ordered (false on a NaN);
        // `FloatCC::NotEqual` is unordered (true on a NaN), as Rust's `!=`.
        let fcc = match op {
            NumCmp::Eq => FloatCC::Equal,
            NumCmp::Ne => FloatCC::NotEqual,
            NumCmp::Lt => FloatCC::LessThan,
            NumCmp::Le => FloatCC::LessThanOrEqual,
            NumCmp::Gt => FloatCC::GreaterThan,
            NumCmp::Ge => FloatCC::GreaterThanOrEqual,
        };
        if let (Word::Int(i), Word::Int(j)) = (x, y) {
            return Word::Bool(b.ins().icmp(icc, i, j));
        }
        let (Some(xi), Some(yi)) = (Self::maybe_int(b, x), Self::maybe_int(b, y)) else {
            let f = Self::to_f64(b, x, slow);
            let g = Self::to_f64(b, y, slow);
            return Word::Bool(b.ins().fcmp(fcc, f, g));
        };
        let int = b.create_block();
        let num = b.create_block();
        let done = b.create_block();
        b.append_block_param(done, types::I8);
        let both = b.ins().band(xi, yi);
        b.ins().brif(both, int, &[], num, &[]);
        b.switch_to_block(int);
        let (i, j) = (Self::int_of(b, x), Self::int_of(b, y));
        let r = b.ins().icmp(icc, i, j);
        b.ins().jump(done, &[r.into()]);
        b.switch_to_block(num);
        let f = Self::to_f64(b, x, slow);
        let g = Self::to_f64(b, y, slow);
        let r = b.ins().fcmp(fcc, f, g);
        b.ins().jump(done, &[r.into()]);
        b.switch_to_block(done);
        Word::Bool(b.block_params(done)[0])
    }

    /// `x` as 0 or 1 when it is a Bool, else `slow`.
    pub(super) fn truth(b: &mut FunctionBuilder, x: Word, slow: Block) -> ClValue {
        match x {
            Word::Bool(t) => t,
            _ => {
                let word = Self::bits(b, x);
                let is_bool = Self::is_bool(b, word);
                Self::guard(b, is_bool, slow);
                b.ins().icmp_imm_s(IntCC::Equal, word, w::TRUE_BITS as i64)
            }
        }
    }

    /// `x` shown to own nothing, else `slow`.
    pub(super) fn free(b: &mut FunctionBuilder, x: Word, slow: Block) -> Word {
        let Word::Any(word) = x else {
            return x;
        };
        let free = Self::is_free(b, word);
        Self::guard(b, free, slow);
        Word::Free(word)
    }

    fn local(&self, b: &mut FunctionBuilder, k: u8) -> (ClValue, ClValue) {
        let locals = b.ins().load(self.ptr, self.mf, self.ctxp, self.ctx_locals);
        let word = b.ins().load(types::I64, self.mf, locals, i32::from(k) * 8);
        (locals, word)
    }

    /// `LocalGet(k)`: a copy of the local's value.
    pub(super) fn local_get(&self, b: &mut FunctionBuilder, k: u8) -> Word {
        let (locals, word) = self.local(b, k);
        let owned = b.create_block();
        let done = b.create_block();
        b.append_block_param(done, types::I64);
        let free = Self::is_free(b, word);
        b.ins().brif(free, done, &[word.into()], owned, &[]);
        b.switch_to_block(owned);
        let at = b.ins().iadd_imm_s(locals, i64::from(k) * 8);
        let copy = self.copy_of(b, at);
        b.ins().jump(done, &[copy.into()]);
        b.switch_to_block(done);
        Word::Any(b.block_params(done)[0])
    }

    /// The word of local `k` when it holds a small Int, else `slow`.
    pub(super) fn local_int(&self, b: &mut FunctionBuilder, k: u8, slow: Block) -> ClValue {
        let (_, word) = self.local(b, k);
        let int = Self::is_int(b, word);
        Self::guard(b, int, slow);
        Self::sx48(b, word)
    }

    /// `LocalMeta(k, seed)`: the local's number, or the seed while it is
    /// undefined (`Any` or another type object).
    pub(super) fn local_meta(
        &self,
        b: &mut FunctionBuilder,
        (k, seed): (u8, StepSeed),
        slow: Block,
    ) -> Word {
        let (_, word) = self.local(b, k);
        let undef = b.create_block();
        let done = b.create_block();
        b.append_block_param(done, types::I64);
        let number = Self::is_number(b, word);
        b.ins().brif(number, done, &[word.into()], undef, &[]);
        b.switch_to_block(undef);
        let masked = b.ins().band_imm_u(word, w::KIND_MASK as i64);
        let package = b
            .ins()
            .icmp_imm_s(IntCC::Equal, masked, w::PACKAGE_PATTERN as i64);
        let seed = Self::word(b, seed.value().nanbox_bits());
        b.ins().brif(package, done, &[seed.into()], slow, &[]);
        b.switch_to_block(done);
        Word::Free(b.block_params(done)[0])
    }

    /// Go on only when `x` is an Int, a Num or a Bool, else to `slow`.
    pub(super) fn plain_word(&self, b: &mut FunctionBuilder, x: Word, slow: Block) {
        if let Word::Any(word) | Word::Free(word) = x {
            let number = Self::is_number(b, word);
            let is_bool = Self::is_bool(b, word);
            let plain = b.ins().bor(number, is_bool);
            Self::guard(b, plain, slow);
        }
    }

    /// `LocalSet(k)` of an Int, a Num or a Bool over a local that owns
    /// nothing: the executor's arm accepts those values as they are.
    pub(super) fn local_set(&self, b: &mut FunctionBuilder, k: u8, x: Word, slow: Block) {
        let word = Self::bits(b, x);
        self.plain_word(b, x, slow);
        let (locals, old) = self.local(b, k);
        let old_free = Self::is_free(b, old);
        Self::guard(b, old_free, slow);
        b.ins().store(self.mf, word, locals, i32::from(k) * 8);
    }

    /// The kind of argument `i` when `param` reads it: the run's arguments
    /// are of the body's entry kinds (`kinds`, `spec_profile::observed_kind`),
    /// none up to `i` is a Pair (which would shift the position), and it is a
    /// number or a Bool.
    // Cost: O(i).
    pub(super) fn param_kind(i: u16, kinds: &[u32]) -> Option<u32> {
        use crate::opcode::spec_profile as sp;
        let upto = kinds.get(..=usize::from(i))?;
        let kind = *upto.last()?;
        (upto.iter().all(|k| param_kind_is_positional(*k))
            && matches!(kind, sp::KIND_INT | sp::KIND_NUM | sp::KIND_BOOL))
        .then_some(kind)
    }

    /// `Param(i)`, of kind `kind` ([`Self::param_kind`]).
    pub(super) fn param(&self, b: &mut FunctionBuilder, i: u16, kind: u32, slow: Block) -> Word {
        use crate::opcode::spec_profile as sp;
        let args = b.ins().load(self.ptr, self.mf, self.ctxp, self.ctx_args);
        let word = b.ins().load(types::I64, self.mf, args, i32::from(i) * 8);
        // The word is checked, not taken from the kind: an Int may be boxed.
        let ok = match kind {
            sp::KIND_INT => Self::is_int(b, word),
            sp::KIND_NUM => Self::is_num(b, word),
            _ => Self::is_bool(b, word),
        };
        Self::guard(b, ok, slow);
        match kind {
            sp::KIND_INT => Word::Int(Self::sx48(b, word)),
            sp::KIND_NUM => Word::Num(Self::decode_num(b, word)),
            _ => Word::Free(word),
        }
    }

    /// The remembered answer of the type memo at `memo` for `x`, an Int or a
    /// Num, and `x` with its kind known. Another value, or a memo that does
    /// not hold its kind, goes to `slow` (which fills the memo).
    pub(super) fn type_memo(
        &self,
        b: &mut FunctionBuilder,
        memo: *const std::sync::atomic::AtomicU64,
        x: Word,
        slow: Block,
    ) -> (ClValue, Word) {
        use super::vm_spec_exec_typed::memo_word;
        use crate::opcode::spec_profile as sp;
        let (want, x) = match x {
            Word::Int(_) => (Self::word(b, memo_word(sp::KIND_INT, false)), x),
            Word::Num(_) => (Self::word(b, memo_word(sp::KIND_NUM, false)), x),
            Word::Bool(_) => (Self::word(b, memo_word(sp::KIND_BOOL, false)), x),
            Word::Any(word) | Word::Free(word) => {
                let number = Self::is_number(b, word);
                Self::guard(b, number, slow);
                let int = Self::is_int(b, word);
                let i = Self::word(b, memo_word(sp::KIND_INT, false));
                let n = Self::word(b, memo_word(sp::KIND_NUM, false));
                (b.ins().select(int, i, n), Word::Free(word))
            }
        };
        // The memo lives in the body this code belongs to. Its word is
        // written with a relaxed store and read here as one aligned load.
        let at = b.ins().iconst(self.ptr, memo as usize as i64);
        let have = b.ins().load(types::I64, self.mf, at, 0);
        let kind = b.ins().band_imm_s(have, !1);
        let hit = b.ins().icmp(IntCC::Equal, kind, want);
        Self::guard(b, hit, slow);
        let answer = b.ins().ireduce(types::I8, have);
        (b.ins().band_imm_u(answer, 1), x)
    }

    /// `MatchNums`: whether `x` is one of `nums` (a NaN matches a NaN).
    pub(super) fn match_nums(
        b: &mut FunctionBuilder,
        nums: &[f64],
        x: Word,
        slow: Block,
    ) -> ClValue {
        let f = Self::to_f64(b, x, slow);
        let mut any = b.ins().iconst(types::I8, 0);
        for n in nums {
            let hit = if n.is_nan() {
                b.ins().fcmp(FloatCC::NotEqual, f, f)
            } else {
                let n = b.ins().f64const(*n);
                b.ins().fcmp(FloatCC::Equal, f, n)
            };
            any = b.ins().bor(any, hit);
        }
        any
    }
}

/// An argument of this kind is positional for certain: a number, a Bool, a
/// string, an array, a hash, an object or a type object, never a Pair.
// Cost: O(1).
pub(super) fn param_kind_is_positional(k: u32) -> bool {
    use crate::opcode::spec_profile as sp;
    matches!(
        k,
        sp::KIND_INT | sp::KIND_NUM | sp::KIND_BOOL | sp::KIND_STR | sp::KIND_ARRAY | sp::KIND_HASH
    ) || (k != sp::KIND_MEGAMORPHIC && k & (sp::KIND_INSTANCE | sp::KIND_TYPE) != 0)
}
