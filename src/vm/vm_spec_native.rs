//! ADR-22989 N2, first slice: a specialized body (`SpecBody`, ADR-22739)
//! lowered to native code.
//!
//! The native function runs the body's control flow itself and emits the
//! ops that only move refcount-free words (`Nil`, `Bool`, a refcount-free
//! `Const`, `LocalGet` of one, `Dup`/`Pop` of one, `Jump`, and the branches
//! on a `Bool`). Every other op, and every inline op that meets a word with
//! a refcount, calls [`spec_native_step`]. That shim runs the executor's own
//! arm (`Interpreter::spec_one_op`) on the same stack and locals, so the two
//! executors cannot drift. A step that is not "next" or "jump" (a return, an
//! error, a drain, or an op that cannot run here) ends the native run and
//! hands the step back to `run_spec_body`, which handles it as before.
//!
//! `MUTSU_SPEC_NATIVE=off` keeps every body on the Rust executor, and so
//! does the stress mode (`MUTSU_SPEC_STRESS=1`), whose per-op stop check
//! lives in the Rust loop.

use super::vm_spec_body::{MAX_SPEC_LOCALS, SOp, SpecBody};
use super::vm_spec_body_loop::LoopRun;
use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_run::SpecStores;
use super::*;
use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{
    AbiParam, Block, InstBuilder, JumpTableData, MemFlagsData, Value as ClValue, types,
};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext};
use cranelift_module::{Linkage, Module};
use std::sync::atomic::Ordering::Relaxed;

/// Runs of a body before it is lowered.
const NATIVE_AFTER_RUNS: u32 = 32;

/// Statuses of [`spec_native_step`] and of the native function.
const ST_NEXT: u32 = 0;
const ST_JUMP: u32 = 1;
const ST_EXIT: u32 = 2;
/// The native function ran off the body's end.
const ST_OFF_END: u32 = 0;

const _: () = assert!(std::mem::size_of::<Value>() == 8);

/// What the native function and its shim share. `stack`, `locals` and
/// `jump` are read and written by native code at fixed offsets.
#[repr(C)]
struct NativeCtx {
    stack: *mut SpecStack,
    locals: *mut Value,
    jump: u64,
    env: *mut (),
}
const CTX_STACK: i32 = std::mem::offset_of!(NativeCtx, stack) as i32;
const CTX_LOCALS: i32 = std::mem::offset_of!(NativeCtx, locals) as i32;
const CTX_JUMP: i32 = std::mem::offset_of!(NativeCtx, jump) as i32;

/// The Rust side of one native run, behind `NativeCtx::env`.
struct StepEnv<'a, 'r> {
    interp: &'a mut Interpreter,
    run: &'a SpecRun<'r>,
    stores: &'a mut SpecStores,
    effected: &'a mut bool,
    lr: &'a mut LoopRun,
    /// The op and step that ended the run.
    exit: Option<(usize, Option<Step>)>,
}

/// How a native run ended.
pub(super) enum NativeExit {
    /// Off the end of the body: the last value is the result.
    OffEnd,
    /// Op `pc` gave `step` (`None`: it cannot run here).
    Step(usize, Option<Step>),
}

/// Whether bodies may be lowered at all.
// Cost: O(1) after the first call.
fn native_enabled() -> bool {
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ON.get_or_init(|| {
        !std::env::var("MUTSU_SPEC_NATIVE").is_ok_and(|v| v.eq_ignore_ascii_case("off"))
    }) && !super::vm_spec_tier::spec_stress()
}

impl SpecBody {
    /// The body's native entry once it has run often enough, compiling it on
    /// the run that reaches the count. `None`: not yet, or it cannot be
    /// lowered (then never).
    // Cost: O(1), plus the compile once per body.
    pub(super) fn native_entry(&self, body: &CompiledCode) -> Option<usize> {
        if let Some(entry) = self.native.get() {
            return *entry;
        }
        if !native_enabled() || self.native_runs.fetch_add(1, Relaxed) + 1 < NATIVE_AFTER_RUNS {
            return None;
        }
        *self.native.get_or_init(|| lower(self, body))
    }
}

/// Run the native body `entry` from op `pc`.
// Cost: O(ops run), each inline op a few instructions, each other op its
// executor arm plus one call.
pub(super) fn run_native(
    entry: usize,
    interp: &mut Interpreter,
    run: &SpecRun<'_>,
    pc: usize,
    (stack, locals): (&mut SpecStack, &mut [Value; MAX_SPEC_LOCALS]),
    stores: &mut SpecStores,
    effected: &mut bool,
    lr: &mut LoopRun,
) -> NativeExit {
    let mut env = StepEnv {
        interp,
        run,
        stores,
        effected,
        lr,
        exit: None,
    };
    let mut ctx = NativeCtx {
        stack: stack as *mut SpecStack,
        locals: locals.as_mut_ptr(),
        jump: 0,
        env: (&mut env as *mut StepEnv<'_, '_>).cast(),
    };
    // SAFETY: `entry` is a function `lower` built with the signature
    // `extern "C" fn(*mut NativeCtx, u32) -> u32`, finalized in the
    // process-lifetime JIT module. `ctx` and everything it points to outlive
    // the call, and nothing else touches them while it runs: native code
    // reads and writes only `stack`'s words, `locals`' words and `jump`, and
    // the shim reaches the rest through `env` (see `spec_native_step`).
    let f: extern "C" fn(*mut NativeCtx, u32) -> u32 = unsafe { std::mem::transmute(entry) };
    let status = f(&mut ctx, u32::try_from(pc).unwrap_or(u32::MAX));
    match (status, env.exit.take()) {
        (ST_EXIT, Some((at, step))) => NativeExit::Step(at, step),
        _ => NativeExit::OffEnd,
    }
}

/// One op the native body does not emit: the executor's arm for op `pc`.
/// `ST_NEXT`, `ST_JUMP` (target in `ctx.jump`) or `ST_EXIT` (the step in
/// the env).
// Cost: the op's executor arm.
extern "C" fn spec_native_step(ctx: *mut NativeCtx, pc: u32) -> u32 {
    // SAFETY: `ctx` is the `NativeCtx` `run_native` built on its own stack
    // frame, live for the whole native call; its `env` is that call's
    // `StepEnv`, and `stack`/`locals` are the run's, borrowed mutably by
    // `run_native` and touched by nothing else while native code runs (which
    // does not hold any of their words across this call).
    let ctx = unsafe { &mut *ctx };
    // SAFETY: as above: `env` points at the live `StepEnv` of this run.
    let env = unsafe { &mut *ctx.env.cast::<StepEnv<'_, '_>>() };
    // SAFETY: as above: the run's stack and locals, exclusively ours here.
    let stack = unsafe { &mut *ctx.stack };
    // SAFETY: as above; `locals` points at a `[Value; MAX_SPEC_LOCALS]`.
    let locals = unsafe { &mut *ctx.locals.cast::<[Value; MAX_SPEC_LOCALS]>() };
    let pc = pc as usize;
    let Some(op) = env.run.spec.ops.get(pc).copied() else {
        env.exit = Some((pc, None));
        return ST_EXIT;
    };
    let step = env
        .interp
        .spec_one_op(env.run, op, pc, (stack, locals), env.stores, env.effected, env.lr);
    match step {
        Some(Step::Next) => ST_NEXT,
        Some(Step::Jump(t)) => {
            ctx.jump = u64::from(t);
            ST_JUMP
        }
        other => {
            env.exit = Some((pc, other));
            ST_EXIT
        }
    }
}

/// Lower `spec` (compiled from `body`). `None`: it has an op shape this
/// slice does not lower.
// Cost: O(n) Cranelift work, n = ops.
fn lower(spec: &SpecBody, body: &CompiledCode) -> Option<usize> {
    if spec.ops.is_empty() || spec.ops.len() > usize::from(u16::MAX) {
        return None;
    }
    super::vm_jit_compile::with_engine(|module, n| build(module, n, spec, body))
}

/// The word of constant `idx` when it owns nothing.
// Cost: O(1).
fn free_const_word(body: &CompiledCode, idx: u32) -> Option<u64> {
    let word = body.constants.get(idx as usize)?.nanbox_bits();
    crate::value::jit_words::is_refcount_free(word).then_some(word)
}

struct Emit {
    ctxp: ClValue,
    mf: MemFlagsData,
    step_sig: cranelift_codegen::ir::SigRef,
    ptr: types::Type,
}

impl Emit {
    fn stack_base(&self, b: &mut FunctionBuilder) -> ClValue {
        b.ins().load(self.ptr, self.mf, self.ctxp, CTX_STACK)
    }

    fn len(&self, b: &mut FunctionBuilder, base: ClValue) -> ClValue {
        b.ins()
            .load(types::I64, self.mf, base, SpecStack::LEN_OFFSET)
    }

    /// Address of stack item `idx` (a value) of the stack at `base`.
    fn item_addr(&self, b: &mut FunctionBuilder, base: ClValue, idx: ClValue) -> ClValue {
        let off = b.ins().ishl_imm_u(idx, 3);
        let at = b.ins().iadd(base, off);
        b.ins().iadd_imm_s(at, i64::from(SpecStack::ITEMS_OFFSET))
    }

    /// Push the word `w`: the slot past `len` holds `Nil`, which owns nothing.
    fn push(&self, b: &mut FunctionBuilder, w: ClValue) {
        let base = self.stack_base(b);
        let len = self.len(b, base);
        let at = self.item_addr(b, base, len);
        b.ins().store(self.mf, w, at, 0);
        let len = b.ins().iadd_imm_s(len, 1);
        b.ins()
            .store(self.mf, len, base, SpecStack::LEN_OFFSET);
    }

    /// Branch to `yes` when `word` owns nothing, else to `no`
    /// (`TierB::branch_on_refcount_free`).
    fn branch_free(&self, b: &mut FunctionBuilder, word: ClValue, yes: Block, no: Block) {
        use crate::value::jit_words as w;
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
}

/// Build the native function for `spec`.
// Cost: O(n) Cranelift work, n = ops.
fn build(
    module: &mut cranelift_jit::JITModule,
    n: u64,
    spec: &SpecBody,
    body: &CompiledCode,
) -> Option<usize> {
    let config = module.target_config();
    let ptr = config.pointer_type();
    let mut ctx = module.make_context();
    ctx.func.signature.params.push(AbiParam::new(ptr));
    ctx.func.signature.params.push(AbiParam::new(types::I32));
    ctx.func.signature.returns.push(AbiParam::new(types::I32));
    let id = module
        .declare_function(&format!("mutsu_spec_{n}"), Linkage::Local, &ctx.func.signature)
        .ok()?;
    let mut fb_ctx = FunctionBuilderContext::new();
    let mut b = FunctionBuilder::new(&mut ctx.func, &mut fb_ctx);
    let mut step_sig = cranelift_codegen::ir::Signature::new(module.isa().default_call_conv());
    step_sig.params.push(AbiParam::new(ptr));
    step_sig.params.push(AbiParam::new(types::I32));
    step_sig.returns.push(AbiParam::new(types::I32));
    let step_sig = b.import_signature(step_sig);

    let count = spec.ops.len();
    let entry = b.create_block();
    b.append_block_params_for_function_params(entry);
    let blocks: Vec<Block> = (0..count).map(|_| b.create_block()).collect();
    let off_end = b.create_block();
    let exit = b.create_block();
    let dispatch = b.create_block();
    b.append_block_param(dispatch, types::I32);
    // Block of op `t`; `count` is the body's end.
    let at = |t: usize| if t < count { blocks[t] } else { off_end };

    b.switch_to_block(entry);
    let ctxp = b.block_params(entry)[0];
    let start = b.block_params(entry)[1];
    let e = Emit {
        ctxp,
        mf: MemFlagsData::trusted(),
        step_sig,
        ptr,
    };
    b.ins().jump(dispatch, &[start.into()]);

    // A jump to a pc known only at run time: the start, or a shim's jump.
    b.switch_to_block(dispatch);
    let target = b.block_params(dispatch)[0];
    let calls: Vec<_> = blocks
        .iter()
        .map(|blk| b.func.dfg.block_call(*blk, &[]))
        .collect();
    let default = b.func.dfg.block_call(off_end, &[]);
    let jt = b.create_jump_table(JumpTableData::new(default, &calls));
    b.ins().br_table(target, jt);

    // The shim for op `i`, then on to its successor, the shim's jump target
    // or the exit.
    let shim = |b: &mut FunctionBuilder, i: usize| {
        let pc = b.ins().iconst(types::I32, i as i64);
        let f = b
            .ins()
            .iconst(e.ptr, spec_native_step as *const () as usize as i64);
        let call = b.ins().call_indirect(e.step_sig, f, &[e.ctxp, pc]);
        let status = b.inst_results(call)[0];
        let not_next = b.create_block();
        let is_jump = b.create_block();
        b.ins().brif(status, not_next, &[], at(i + 1), &[]);
        b.switch_to_block(not_next);
        let jump = b.ins().icmp_imm_s(IntCC::Equal, status, i64::from(ST_JUMP));
        b.ins().brif(jump, is_jump, &[], exit, &[]);
        b.switch_to_block(is_jump);
        let t = b.ins().load(types::I32, e.mf, e.ctxp, CTX_JUMP);
        b.ins().jump(dispatch, &[t.into()]);
    };

    for (i, op) in spec.ops.iter().enumerate() {
        b.switch_to_block(blocks[i]);
        match *op {
            SOp::Jump(t) => {
                b.ins().jump(at(usize::from(t)), &[]);
            }
            SOp::Nil => {
                let w = b.ins().iconst(types::I64, Value::NIL.nanbox_bits() as i64);
                e.push(&mut b, w);
                b.ins().jump(at(i + 1), &[]);
            }
            SOp::Bool(t) => {
                let w = b
                    .ins()
                    .iconst(types::I64, Value::truth(t).nanbox_bits() as i64);
                e.push(&mut b, w);
                b.ins().jump(at(i + 1), &[]);
            }
            SOp::Const(idx) if let Some(word) = free_const_word(body, idx) => {
                let w = b.ins().iconst(types::I64, word as i64);
                e.push(&mut b, w);
                b.ins().jump(at(i + 1), &[]);
            }
            SOp::LocalGet(k) if usize::from(k) < MAX_SPEC_LOCALS => {
                let locals = b.ins().load(ptr, e.mf, ctxp, CTX_LOCALS);
                let word = b.ins().load(types::I64, e.mf, locals, i32::from(k) * 8);
                let fast = b.create_block();
                let slow = b.create_block();
                e.branch_free(&mut b, word, fast, slow);
                b.switch_to_block(fast);
                e.push(&mut b, word);
                b.ins().jump(at(i + 1), &[]);
                b.switch_to_block(slow);
                shim(&mut b, i);
            }
            SOp::Dup | SOp::Pop => {
                let base = e.stack_base(&mut b);
                let len = e.len(&mut b, base);
                let fast = b.create_block();
                let slow = b.create_block();
                let has = b.create_block();
                let empty = b.ins().icmp_imm_s(IntCC::Equal, len, 0);
                b.ins().brif(empty, slow, &[], has, &[]);
                b.switch_to_block(has);
                let top = b.ins().iadd_imm_s(len, -1);
                let top_at = e.item_addr(&mut b, base, top);
                let word = b.ins().load(types::I64, e.mf, top_at, 0);
                e.branch_free(&mut b, word, fast, slow);
                b.switch_to_block(fast);
                if matches!(op, SOp::Dup) {
                    e.push(&mut b, word);
                } else {
                    let nil = b.ins().iconst(types::I64, Value::NIL.nanbox_bits() as i64);
                    b.ins().store(e.mf, nil, top_at, 0);
                    b.ins().store(e.mf, top, base, SpecStack::LEN_OFFSET);
                }
                b.ins().jump(at(i + 1), &[]);
                b.switch_to_block(slow);
                shim(&mut b, i);
            }
            // A branch on a `Bool` word; anything else asks the executor's
            // truthiness. `JumpIfFalse` pops its operand, `JumpIfTrue` keeps it.
            SOp::JumpIfFalse(t) | SOp::JumpIfTrue(t) => {
                use crate::value::jit_words as w;
                let base = e.stack_base(&mut b);
                let len = e.len(&mut b, base);
                let slow = b.create_block();
                let has = b.create_block();
                let is_bool = b.create_block();
                let empty = b.ins().icmp_imm_s(IntCC::Equal, len, 0);
                b.ins().brif(empty, slow, &[], has, &[]);
                b.switch_to_block(has);
                let top = b.ins().iadd_imm_s(len, -1);
                let top_at = e.item_addr(&mut b, base, top);
                let word = b.ins().load(types::I64, e.mf, top_at, 0);
                let masked = b.ins().band_imm_u(word, w::KIND_MASK as i64);
                let bool_word = b.ins().icmp_imm_s(IntCC::Equal, masked, w::BOOL_PATTERN as i64);
                b.ins().brif(bool_word, is_bool, &[], slow, &[]);
                b.switch_to_block(is_bool);
                let truth = b.ins().icmp_imm_s(IntCC::Equal, word, w::TRUE_BITS as i64);
                let taken = at(usize::from(t));
                if matches!(op, SOp::JumpIfFalse(_)) {
                    let nil = b.ins().iconst(types::I64, Value::NIL.nanbox_bits() as i64);
                    b.ins().store(e.mf, nil, top_at, 0);
                    b.ins().store(e.mf, top, base, SpecStack::LEN_OFFSET);
                    b.ins().brif(truth, at(i + 1), &[], taken, &[]);
                } else {
                    b.ins().brif(truth, taken, &[], at(i + 1), &[]);
                }
                b.switch_to_block(slow);
                shim(&mut b, i);
            }
            _ => shim(&mut b, i),
        }
    }

    b.switch_to_block(off_end);
    let r = b.ins().iconst(types::I32, i64::from(ST_OFF_END));
    b.ins().return_(&[r]);
    b.switch_to_block(exit);
    let r = b.ins().iconst(types::I32, i64::from(ST_EXIT));
    b.ins().return_(&[r]);
    b.seal_all_blocks();
    b.finalize(config);

    super::vm_jit_verify::define_function_checked(module, id, &mut ctx, "spec body")?;
    module.clear_context(&mut ctx);
    module.finalize_definitions().ok()?;
    Some(module.get_finalized_function(id) as usize)
}
