//! Reads a native specialized body (`vm_spec_native`, ADR-22989 N3) asks the
//! runtime for directly: the receiver, a `my` scalar holding a counted value,
//! an attribute, and an element of an attribute's array. Each helper returns
//! the value's word, which native code then owns, or 0 (no value's
//! word: page 0 is unused) when the op must go to the executor's arm. That
//! saves the arm's dispatch and its step, and leaves the stack untouched on
//! a refusal, like every other emitter (`vm_spec_native_ops`).

use super::vm_spec_native::{NativeCtx, StepEnv};
use super::vm_spec_native_ops::Emit;
use super::vm_spec_native_words::Word;
use super::*;
use cranelift_codegen::ir::{AbiParam, Block, InstBuilder, SigRef, Value as ClValue, types};
use cranelift_frontend::FunctionBuilder;

/// Not the word of any value.
pub(super) const NO_WORD: u64 = 0;

/// The signatures of the helpers below.
#[derive(Clone, Copy)]
pub(super) struct Reads {
    /// `fn(*const Value) -> u64`
    pub(super) copy: SigRef,
    /// `fn(u64) -> u64`
    word: SigRef,
    /// `fn(*mut NativeCtx, u32) -> u64`
    attr: SigRef,
    /// `fn(*mut NativeCtx, u32, i64) -> u64`
    attr_index: SigRef,
    /// `fn(*const Value, *const Value) -> u64`
    pub(super) pair: SigRef,
    /// `fn(u64, u64) -> u64`
    pub(super) words: SigRef,
    /// `fn(*mut NativeCtx, u64, u32) -> u64`
    pub(super) word_op: SigRef,
    /// `fn(*mut NativeCtx, *const InlineSite, u64) -> u64`
    pub(super) site_word: SigRef,
    /// `fn(*mut NativeCtx, *const InlineSite, u64, u32) -> u64`
    pub(super) site_op: SigRef,
    /// `fn(*mut NativeCtx, *const InlineSite, u64, u64, u32) -> u64`
    pub(super) site_store: SigRef,
    /// `fn(*mut NativeCtx, *const InlineSite, u64, u64) -> u64`
    pub(super) site_words: SigRef,
}

impl Reads {
    // Cost: O(1).
    pub(super) fn import(
        b: &mut FunctionBuilder,
        conv: cranelift_codegen::isa::CallConv,
        ptr: types::Type,
    ) -> Self {
        let mut sig = |params: &[types::Type]| {
            let mut s = cranelift_codegen::ir::Signature::new(conv);
            s.params.extend(params.iter().map(|t| AbiParam::new(*t)));
            s.returns.push(AbiParam::new(types::I64));
            b.import_signature(s)
        };
        Self {
            copy: sig(&[ptr]),
            word: sig(&[types::I64]),
            attr: sig(&[ptr, types::I32]),
            attr_index: sig(&[ptr, types::I32, types::I64]),
            pair: sig(&[ptr, ptr]),
            words: sig(&[types::I64, types::I64]),
            word_op: sig(&[ptr, types::I64, types::I32]),
            site_word: sig(&[ptr, ptr, types::I64]),
            site_op: sig(&[ptr, ptr, types::I64, types::I32]),
            site_store: sig(&[ptr, ptr, types::I64, types::I64, types::I32]),
            site_words: sig(&[ptr, ptr, types::I64, types::I64]),
        }
    }
}

/// `v`'s word, now owned by whoever holds it; `NO_WORD` for `None`.
// Cost: O(1).
pub(super) fn into_word(v: Option<Value>) -> u64 {
    match v {
        Some(v) => {
            let word = v.nanbox_bits();
            std::mem::forget(v);
            word
        }
        None => NO_WORD,
    }
}

/// A copy of `*at`.
// Cost: O(1).
extern "C" fn spec_native_copy(at: *const Value) -> u64 {
    // SAFETY: native code passes the address of one of the run's locals or
    // of its receiver, both live for the whole native call, and nothing
    // writes them during this call.
    let v = unsafe { &*at };
    into_word(Some(v.clone()))
}

/// The value whose word native code owns and hands over.
// Cost: O(1).
pub(super) fn from_word(word: u64) -> Value {
    const _: () = assert!(std::mem::size_of::<Value>() == std::mem::size_of::<u64>());
    // SAFETY: `word` is the word of a value native code owns (it came from
    // `into_word`, or was moved off the run's stack) and gives up with this
    // call; a `Value` is exactly its word.
    unsafe { std::mem::transmute::<u64, Value>(word) }
}

/// A second copy of the value of `word`, which its holder keeps.
// Cost: O(1).
extern "C" fn spec_native_dup(word: u64) -> u64 {
    let v = std::mem::ManuallyDrop::new(from_word(word));
    into_word(Some(Value::clone(&v)))
}

/// Drop the value of `word`. A destructor's panic must not unwind into
/// native code; there is nothing to go on with, so it is left at that.
// Cost: that of the drop.
extern "C" fn spec_native_drop(word: u64) -> u64 {
    let v = from_word(word);
    let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(move || drop(v)));
    0
}

/// What the container of `word` holds, or the value itself.
// Cost: O(1).
extern "C" fn spec_native_decont(word: u64) -> u64 {
    into_word(Some(from_word(word).deref_container()))
}

/// [`spec_native_decont`] of a routine's result, which keeps a parameter's
/// read-only `Scalar`.
// Cost: O(1).
extern "C" fn spec_native_decont_result(word: u64) -> u64 {
    let v = from_word(word);
    into_word(Some(if v.is_parameter_scalar() {
        v
    } else {
        v.deref_container()
    }))
}

/// 1 when `word`, which its holder keeps, is a Pair.
// Cost: O(1).
extern "C" fn spec_native_is_pair(word: u64) -> u64 {
    let v = std::mem::ManuallyDrop::new(from_word(word));
    u64::from(v.is_any_pair_value())
}

/// 1 when `word`, which its holder keeps, holds a `Slip`.
// Cost: O(1).
extern "C" fn spec_native_holds_slip(word: u64) -> u64 {
    let v = std::mem::ManuallyDrop::new(from_word(word));
    u64::from(super::vm_spec_exec_guard::holds_slip(&v))
}

/// 1 when `word`, which its holder keeps, could be an array's share source.
// Cost: O(1).
extern "C" fn spec_native_may_share(word: u64) -> u64 {
    let v = std::mem::ManuallyDrop::new(from_word(word));
    u64::from(!v.is_never_array_share_source())
}

/// `SOp::ReplaceBelow` of the entry `below` by `top`, both given up: the one
/// that stays.
// Cost: O(1).
extern "C" fn spec_native_replace(below: u64, top: u64) -> u64 {
    let (below, top) = (from_word(below), from_word(top));
    let keep = super::vm_spec_stack::keeps_its_place(&below);
    let (stays, goes) = if keep { (below, top) } else { (top, below) };
    // As in `spec_native_drop`.
    let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(move || drop(goes)));
    into_word(Some(stays))
}

/// The parameter value of `word` in the read-only Scalar a routine hands it
/// out in (`SOp::ParamCell`).
// Cost: O(1).
extern "C" fn spec_native_param_cell(word: u64) -> u64 {
    into_word(Some(Interpreter::readonly_param_cell(from_word(word))))
}

/// Run `f` on the run's environment. A panic gives no value: the executor's
/// arm runs the op again and raises it on its own, guarded path.
// Cost: that of `f`.
fn read_env(
    ctx: *mut NativeCtx,
    f: impl FnOnce(&StepEnv<'_, '_>) -> Option<Value>,
) -> Option<Value> {
    // SAFETY: `ctx` is the `NativeCtx` `run_native` built on its own stack
    // frame and `env` that call's `StepEnv`, both live for the whole native
    // call; nothing else borrows them while a helper runs, and this one only
    // reads.
    let env = unsafe { &*(*ctx).env.cast::<StepEnv<'_, '_>>() };
    std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| f(env))).unwrap_or(None)
}

/// `SOp::Attr(idx)`.
// Cost: O(1).
extern "C" fn spec_native_attr(ctx: *mut NativeCtx, idx: u32) -> u64 {
    into_word(read_env(ctx, |env| match env.stores.get(idx) {
        Some(v) => Some(v.clone()),
        None => env.interp.spec_attr_read(env.run, idx as usize),
    }))
}

/// `SOp::Free(i)`.
// Cost: that of `spec_free_read`.
extern "C" fn spec_native_free(ctx: *mut NativeCtx, i: u32) -> u64 {
    into_word(read_env(ctx, |env| {
        env.interp.spec_free_read(env.run, u16::try_from(i).ok()?)
    }))
}

/// `SOp::AttrIndex` of attribute `idx` at `i`.
// Cost: O(1).
extern "C" fn spec_native_attr_index(ctx: *mut NativeCtx, idx: u32, i: i64) -> u64 {
    into_word(read_env(ctx, |env| match env.stores.get(idx) {
        Some(_) => None,
        None => env.interp.spec_attr_index(env.run, idx as usize, i),
    }))
}

impl Emit {
    pub(super) fn call_read(
        &self,
        b: &mut FunctionBuilder,
        (sig, f): (SigRef, *const ()),
        args: &[ClValue],
    ) -> ClValue {
        let f = b.ins().iconst(self.ptr, f as usize as i64);
        let call = b.ins().call_indirect(sig, f, args);
        b.inst_results(call)[0]
    }

    /// The word of a copy of the value at address `at`.
    pub(super) fn copy_of(&self, b: &mut FunctionBuilder, at: ClValue) -> ClValue {
        self.call_read(b, (self.reads.copy, spec_native_copy as *const ()), &[at])
    }

    /// Run `call` on `word` when it owns something; its answer, or `word`.
    fn on_owned(
        &self,
        b: &mut FunctionBuilder,
        word: ClValue,
        call: impl FnOnce(&Self, &mut FunctionBuilder) -> ClValue,
    ) -> ClValue {
        let owned = b.create_block();
        let done = b.create_block();
        b.append_block_param(done, types::I64);
        let free = Self::is_free(b, word);
        b.ins().brif(free, done, &[word.into()], owned, &[]);
        b.switch_to_block(owned);
        let got = call(self, b);
        b.ins().jump(done, &[got.into()]);
        b.switch_to_block(done);
        b.block_params(done)[0]
    }

    fn call_word(&self, b: &mut FunctionBuilder, f: *const (), word: ClValue) -> ClValue {
        self.call_read(b, (self.reads.word, f), &[word])
    }

    /// A second copy of `x`.
    pub(super) fn dup(&self, b: &mut FunctionBuilder, x: Word) -> Word {
        let Word::Any(word) = x else {
            return x;
        };
        Word::Any(self.on_owned(b, word, |e, b| {
            e.call_word(b, spec_native_dup as *const (), word)
        }))
    }

    /// Drop `x`.
    pub(super) fn drop_word(&self, b: &mut FunctionBuilder, x: Word) {
        if let Word::Any(word) = x {
            self.on_owned(b, word, |e, b| {
                e.call_word(b, spec_native_drop as *const (), word)
            });
        }
    }

    /// What `x`'s container holds, or `x`; the `result` of a routine keeps a
    /// parameter's read-only `Scalar`.
    pub(super) fn decont(&self, b: &mut FunctionBuilder, x: Word, result: bool) -> Word {
        let Word::Any(word) = x else {
            return x;
        };
        let helper = if result {
            spec_native_decont_result as *const ()
        } else {
            spec_native_decont as *const ()
        };
        Word::Any(self.on_owned(b, word, |e, b| e.call_word(b, helper, word)))
    }

    /// Go on only when `x` is no Pair, else to `slow`.
    pub(super) fn not_pair(&self, b: &mut FunctionBuilder, x: Word, slow: Block) {
        self.unless(b, x, spec_native_is_pair as *const (), slow);
    }

    /// Go on only when `x` holds no `Slip`, else to `slow`.
    pub(super) fn not_slip(&self, b: &mut FunctionBuilder, x: Word, slow: Block) {
        self.unless(b, x, spec_native_holds_slip as *const (), slow);
    }

    /// Go on only when `x` can never be an array's share source.
    pub(super) fn never_shared(&self, b: &mut FunctionBuilder, x: Word, slow: Block) {
        self.unless(b, x, spec_native_may_share as *const (), slow);
    }

    /// The entry `below` after `ReplaceBelow` by `top`.
    pub(super) fn replace(&self, b: &mut FunctionBuilder, below: Word, top: Word) -> Word {
        let Word::Any(word) = below else {
            return top;
        };
        let top = Self::bits(b, top);
        let owned = b.create_block();
        let done = b.create_block();
        b.append_block_param(done, types::I64);
        let free = Self::is_free(b, word);
        b.ins().brif(free, done, &[top.into()], owned, &[]);
        b.switch_to_block(owned);
        let f = (self.reads.words, spec_native_replace as *const ());
        let got = self.call_read(b, f, &[word, top]);
        b.ins().jump(done, &[got.into()]);
        b.switch_to_block(done);
        Word::Any(b.block_params(done)[0])
    }

    /// `x` in the Scalar of a returned parameter.
    pub(super) fn param_cell(&self, b: &mut FunctionBuilder, x: Word) -> Word {
        let word = Self::bits(b, x);
        Word::Any(self.call_word(b, spec_native_param_cell as *const (), word))
    }

    /// Go on only when `test`, false for a value that owns nothing, answers 0
    /// for `x`, else to `slow`.
    fn unless(&self, b: &mut FunctionBuilder, x: Word, test: *const (), slow: Block) {
        let Word::Any(word) = x else {
            return;
        };
        let owned = b.create_block();
        let done = b.create_block();
        let free = Self::is_free(b, word);
        b.ins().brif(free, done, &[], owned, &[]);
        b.switch_to_block(owned);
        let holds = self.call_word(b, test, word);
        b.ins().brif(holds, slow, &[], done, &[]);
        b.switch_to_block(done);
    }

    /// The receiver.
    pub(super) fn receiver(&self, b: &mut FunctionBuilder) -> Word {
        let at = b
            .ins()
            .load(self.ptr, self.mf, self.ctxp, self.ctx_receiver);
        Word::Any(self.copy_of(b, at))
    }

    /// `Attr(idx)`.
    pub(super) fn attr(&self, b: &mut FunctionBuilder, idx: u32, slow: Block) -> Word {
        let idx = b.ins().iconst(types::I32, i64::from(idx));
        let word = self.call_read(
            b,
            (self.reads.attr, spec_native_attr as *const ()),
            &[self.ctxp, idx],
        );
        Self::guard(b, word, slow);
        Word::Any(word)
    }

    /// `Free(i)`.
    pub(super) fn free_read(&self, b: &mut FunctionBuilder, i: u16, slow: Block) -> Word {
        let i = b.ins().iconst(types::I32, i64::from(i));
        let word = self.call_read(
            b,
            (self.reads.attr, spec_native_free as *const ()),
            &[self.ctxp, i],
        );
        Self::guard(b, word, slow);
        Word::Any(word)
    }

    /// `AttrIndex` of attribute `attr` at the Int `i`.
    pub(super) fn attr_index(
        &self,
        b: &mut FunctionBuilder,
        attr: u32,
        i: ClValue,
        slow: Block,
    ) -> Word {
        let attr = b.ins().iconst(types::I32, i64::from(attr));
        let word = self.call_read(
            b,
            (self.reads.attr_index, spec_native_attr_index as *const ()),
            &[self.ctxp, attr, i],
        );
        Self::guard(b, word, slow);
        Word::Any(word)
    }
}
