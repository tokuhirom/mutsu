//! Reads a native specialized body (`vm_spec_native`, ADR-22989 N3) asks the
//! runtime for directly: the receiver, a `my` scalar holding a counted value,
//! an attribute, and an element of an attribute's array. Each helper returns
//! the value's word, which native code then owns and pushes, or 0 (no value's
//! word: page 0 is unused) when the op must go to the executor's arm. That
//! saves the arm's dispatch and its step, and leaves the stack untouched on
//! a refusal, like every other emitter (`vm_spec_native_ops`).

use super::vm_spec_native::{NativeCtx, StepEnv};
use super::vm_spec_native_ops::{Emit, STACK_CAP};
use super::*;
use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{AbiParam, Block, InstBuilder, SigRef, Value as ClValue, types};
use cranelift_frontend::FunctionBuilder;

/// Not the word of any value.
const NO_WORD: u64 = 0;

/// The signatures of the helpers below.
#[derive(Clone, Copy)]
pub(super) struct Reads {
    /// `fn(*const Value) -> u64`
    copy: SigRef,
    /// `fn(*mut NativeCtx, u32) -> u64`
    attr: SigRef,
    /// `fn(*mut NativeCtx, u32, i64) -> u64`
    attr_index: SigRef,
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
            attr: sig(&[ptr, types::I32]),
            attr_index: sig(&[ptr, types::I32, types::I64]),
        }
    }
}

/// The index of an `AttrIndex`, as native code finds it.
pub(super) enum NativeIndex {
    /// In a `my` scalar.
    Local(u8),
    /// A constant.
    Int(i64),
}

/// `v`'s word, now owned by whoever holds it; `NO_WORD` for `None`.
// Cost: O(1).
fn into_word(v: Option<Value>) -> u64 {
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

/// `SOp::AttrIndex` of attribute `idx` at `i`.
// Cost: O(1).
extern "C" fn spec_native_attr_index(ctx: *mut NativeCtx, idx: u32, i: i64) -> u64 {
    into_word(read_env(ctx, |env| match env.stores.get(idx) {
        Some(_) => None,
        None => env.interp.spec_attr_index(env.run, idx as usize, i),
    }))
}

impl Emit {
    /// Push the word `read` gives, which owns its value. The room check comes
    /// first: a word that could not be pushed would leak.
    fn push_read(
        &self,
        b: &mut FunctionBuilder,
        (next, slow): (Block, Block),
        read: impl FnOnce(&mut FunctionBuilder) -> ClValue,
    ) {
        let p = self.peek_stack(b);
        let room = b.create_block();
        let full = b
            .ins()
            .icmp_imm_s(IntCC::SignedGreaterThanOrEqual, p.len, STACK_CAP);
        b.ins().brif(full, slow, &[], room, &[]);
        b.switch_to_block(room);
        let word = read(b);
        let got = b.create_block();
        b.ins().brif(word, got, &[], slow, &[]);
        b.switch_to_block(got);
        // The slot past `len` holds `Nil`, which owns nothing.
        let at = self.item_addr(b, p.base, p.len);
        b.ins().store(self.mf, word, at, 0);
        self.set_len(b, &p, 1);
        b.ins().jump(next, &[]);
    }

    fn call_read(
        &self,
        b: &mut FunctionBuilder,
        (sig, f): (SigRef, *const ()),
        args: &[ClValue],
    ) -> ClValue {
        let f = b.ins().iconst(self.ptr, f as usize as i64);
        let call = b.ins().call_indirect(sig, f, args);
        b.inst_results(call)[0]
    }

    /// Push a copy of the value at address `at`.
    pub(super) fn push_copy_of(
        &self,
        b: &mut FunctionBuilder,
        at: ClValue,
        next: Block,
        slow: Block,
    ) {
        self.push_read(b, (next, slow), |b| {
            self.call_read(b, (self.reads.copy, spec_native_copy as *const ()), &[at])
        });
    }

    /// Push the receiver.
    pub(super) fn receiver(&self, b: &mut FunctionBuilder, next: Block, slow: Block) {
        let at = b
            .ins()
            .load(self.ptr, self.mf, self.ctxp, self.ctx_receiver);
        self.push_copy_of(b, at, next, slow);
    }

    /// `Attr(idx)`.
    pub(super) fn attr(&self, b: &mut FunctionBuilder, idx: u32, next: Block, slow: Block) {
        self.push_read(b, (next, slow), |b| {
            let idx = b.ins().iconst(types::I32, i64::from(idx));
            self.call_read(
                b,
                (self.reads.attr, spec_native_attr as *const ()),
                &[self.ctxp, idx],
            )
        });
    }

    /// `AttrIndex` of attribute `attr` at a small Int index; on to `next`,
    /// past the ops it stands for.
    pub(super) fn attr_index(
        &self,
        b: &mut FunctionBuilder,
        (attr, from): (u32, NativeIndex),
        next: Block,
        slow: Block,
    ) {
        let i = match from {
            NativeIndex::Int(i) => b.ins().iconst(types::I64, i),
            NativeIndex::Local(k) => {
                let locals = b.ins().load(self.ptr, self.mf, self.ctxp, self.ctx_locals);
                let word = b.ins().load(types::I64, self.mf, locals, i32::from(k) * 8);
                let int = Self::is_int(b, word);
                let ok = b.create_block();
                b.ins().brif(int, ok, &[], slow, &[]);
                b.switch_to_block(ok);
                Self::sx48(b, word)
            }
        };
        self.push_read(b, (next, slow), |b| {
            let attr = b.ins().iconst(types::I32, i64::from(attr));
            self.call_read(
                b,
                (self.reads.attr_index, spec_native_attr_index as *const ()),
                &[self.ctxp, attr, i],
            )
        });
    }
}
