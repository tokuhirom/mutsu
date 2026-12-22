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
//! `MUTSU_SPEC_NATIVE=off` keeps every body on the Rust executor
//! (`MUTSU_SPEC_NATIVE=<n>` lowers a body after `n` runs), and so does the
//! stress mode (`MUTSU_SPEC_STRESS=1`), whose per-op stop check
//! lives in the Rust loop.

use super::vm_spec_body::{MAX_SPEC_LOCALS, SOp, SpecBody};
use super::vm_spec_body_loop::LoopRun;
use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_native_ops::Emit;
use super::vm_spec_native_reads::{NativeIndex, Reads};
use super::vm_spec_ops::IndexFrom;
use super::vm_spec_run::SpecStores;
use super::*;
use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{AbiParam, Block, InstBuilder, JumpTableData, MemFlagsData, types};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext};
use cranelift_module::{Linkage, Module};
use std::sync::atomic::Ordering::Relaxed;

/// Runs of a body before it is lowered.
const NATIVE_AFTER_RUNS: u32 = 32;

/// Statuses of [`spec_native_step`] and of the native function. On
/// `ST_NEXT` and `ST_JUMP` the pc to go on from is in `NativeCtx::jump`.
const ST_NEXT: u32 = 0;
const ST_JUMP: u32 = 1;
const ST_EXIT: u32 = 2;
/// The native function ran off the body's end.
const ST_OFF_END: u32 = 0;

const _: () = assert!(std::mem::size_of::<Value>() == 8);

/// What the native function and its shim share. `stack`, `locals` and
/// `jump` are read and written by native code at fixed offsets.
#[repr(C)]
pub(super) struct NativeCtx {
    stack: *mut SpecStack,
    locals: *mut Value,
    jump: u64,
    pub(super) env: *mut (),
    /// The call's positional arguments (read only).
    args: *const Value,
    nargs: u64,
    /// The call's receiver (read only).
    receiver: *const Value,
}
const CTX_STACK: i32 = std::mem::offset_of!(NativeCtx, stack) as i32;
const CTX_LOCALS: i32 = std::mem::offset_of!(NativeCtx, locals) as i32;
const CTX_JUMP: i32 = std::mem::offset_of!(NativeCtx, jump) as i32;
const CTX_ARGS: i32 = std::mem::offset_of!(NativeCtx, args) as i32;
const CTX_RECEIVER: i32 = std::mem::offset_of!(NativeCtx, receiver) as i32;
const CTX_NARGS: i32 = std::mem::offset_of!(NativeCtx, nargs) as i32;

/// The Rust side of one native run, behind `NativeCtx::env`.
pub(super) struct StepEnv<'a, 'r> {
    pub(super) interp: &'a mut Interpreter,
    pub(super) run: &'a SpecRun<'r>,
    pub(super) stores: &'a mut SpecStores,
    effected: &'a mut bool,
    lr: &'a mut LoopRun,
    /// The op and step that ended the run.
    exit: Option<(usize, Option<Step>)>,
    /// A panic an op raised, resumed on the Rust side of the native frame
    /// (a panic must not unwind through it: `vm_jit_helpers`' boundary).
    panic: Option<Box<dyn std::any::Any + Send>>,
}

/// How a native run ended.
pub(super) enum NativeExit {
    /// Off the end of the body: the last value is the result.
    OffEnd,
    /// Op `pc` gave `step` (`None`: it cannot run here).
    Step(usize, Option<Step>),
}

/// Runs of a body before it is lowered: `NATIVE_AFTER_RUNS`, or the count
/// `MUTSU_SPEC_NATIVE=<n>` names; `None` when bodies are never lowered
/// (`MUTSU_SPEC_NATIVE=off`, or the stress mode).
// Cost: O(1) after the first call.
fn native_after_runs() -> Option<u32> {
    static AFTER: std::sync::OnceLock<Option<u32>> = std::sync::OnceLock::new();
    if super::vm_spec_tier::spec_stress() {
        return None;
    }
    *AFTER.get_or_init(|| match std::env::var("MUTSU_SPEC_NATIVE") {
        Ok(v) if v.eq_ignore_ascii_case("off") => None,
        Ok(v) => Some(v.parse().unwrap_or(NATIVE_AFTER_RUNS)),
        Err(_) => Some(NATIVE_AFTER_RUNS),
    })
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
        let after = native_after_runs()?;
        if self.native_runs.fetch_add(1, Relaxed).saturating_add(1) < after {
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
    (stores, effected, lr): (&mut SpecStores, &mut bool, &mut LoopRun),
) -> NativeExit {
    let mut env = StepEnv {
        interp,
        run,
        stores,
        effected,
        lr,
        exit: None,
        panic: None,
    };
    let mut ctx = NativeCtx {
        stack: stack as *mut SpecStack,
        locals: locals.as_mut_ptr(),
        jump: 0,
        env: (&mut env as *mut StepEnv<'_, '_>).cast(),
        args: run.args.as_ptr(),
        nargs: run.args.len() as u64,
        receiver: run.receiver as *const Value,
    };
    // SAFETY: `entry` is a function `lower` built with the signature
    // `extern "C" fn(*mut NativeCtx, u32) -> u32`, finalized in the
    // process-lifetime JIT module. `ctx` and everything it points to outlive
    // the call, and nothing else touches them while it runs: native code
    // reads and writes only `stack`'s words, `locals`' words and `jump`, and
    // the shim reaches the rest through `env` (see `spec_native_step`).
    let f: extern "C" fn(*mut NativeCtx, u32) -> u32 = unsafe { std::mem::transmute(entry) };
    let status = f(&mut ctx, u32::try_from(pc).unwrap_or(u32::MAX));
    if let Some(payload) = env.panic.take() {
        std::panic::resume_unwind(payload);
    }
    match (status, env.exit.take()) {
        (ST_EXIT, Some((at, step))) => NativeExit::Step(at, step),
        _ => NativeExit::OffEnd,
    }
}

/// One op the native body does not emit: the executor's arm for op `pc`.
/// `ST_NEXT` or `ST_JUMP` (the pc to go on from in `ctx.jump`), or
/// `ST_EXIT` (the step in the env).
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
    let ran = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        env.interp.spec_one_op(
            env.run,
            op,
            pc,
            (stack, locals),
            env.stores,
            env.effected,
            env.lr,
        )
    }));
    let step = match ran {
        Ok(step) => step,
        Err(payload) => {
            env.panic = Some(payload);
            env.exit = Some((pc, None));
            return ST_EXIT;
        }
    };
    // `Next` and `Jump` own nothing: settle them without the step's drop.
    let status = match &step {
        Some(Step::Next) => {
            ctx.jump = pc as u64 + 1;
            ST_NEXT
        }
        Some(Step::Jump(t)) => {
            ctx.jump = u64::from(*t);
            ST_JUMP
        }
        _ => ST_EXIT,
    };
    if status == ST_EXIT {
        env.exit = Some((pc, step));
    } else {
        std::mem::forget(step);
    }
    status
}

/// Lower `spec` (compiled from `body`). `None`: it has an op shape this
/// slice does not lower.
// Cost: O(n) Cranelift work, n = ops.
fn lower(spec: &SpecBody, body: &CompiledCode) -> Option<usize> {
    if spec.ops.is_empty() || spec.ops.len() > usize::from(u16::MAX) {
        return None;
    }
    // A body whose ops mostly go back to the executor gains nothing from
    // native control flow and pays a call per op: keep it on the executor.
    let inline = spec.ops.iter().filter(|op| emits_inline(op, body)).count();
    if inline * 2 < spec.ops.len() {
        return None;
    }
    super::vm_jit_compile::with_engine(|module, n| build(module, n, spec, body))
}

/// Whether `build` emits `op` itself (for some operand shapes).
// Cost: O(1).
fn emits_inline(op: &SOp, body: &CompiledCode) -> bool {
    match *op {
        SOp::Const(idx) => free_const_word(body, idx).is_some(),
        SOp::LocalGet(k) | SOp::LocalSet(k) => usize::from(k) < MAX_SPEC_LOCALS,
        SOp::Arith(sym) => matches!(sym, b'+' | b'-' | b'*'),
        SOp::Jump(_)
        | SOp::Param(_)
        | SOp::SelfValue
        | SOp::Attr(_)
        | SOp::AttrIndex { .. }
        | SOp::Nil
        | SOp::Bool(_)
        | SOp::Dup
        | SOp::Pop
        | SOp::Decont
        | SOp::Not
        | SOp::NumCmp(_)
        | SOp::JumpIfFalse(_)
        | SOp::JumpIfTrue(_) => true,
        _ => false,
    }
}

/// The word of constant `idx` when it owns nothing.
// Cost: O(1).
fn free_const_word(body: &CompiledCode, idx: u32) -> Option<u64> {
    let word = body.constants.get(idx as usize)?.nanbox_bits();
    crate::value::jit_words::is_refcount_free(word).then_some(word)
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
        .declare_function(
            &format!("mutsu_spec_{n}"),
            Linkage::Local,
            &ctx.func.signature,
        )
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
    let mf = MemFlagsData::trusted();
    let e = Emit {
        ctxp,
        mf,
        ptr,
        ctx_stack: CTX_STACK,
        ctx_locals: CTX_LOCALS,
        ctx_args: (CTX_ARGS, CTX_NARGS),
        ctx_receiver: CTX_RECEIVER,
        reads: Reads::import(&mut b, module.isa().default_call_conv(), ptr),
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

    // One shared block runs the executor's arm for op `pc` (its parameter)
    // and continues at the pc the shim leaves in `ctx.jump`, or exits. A
    // shared block keeps the code (and the compile) linear in the ops.
    let slow_block = b.create_block();
    b.append_block_param(slow_block, types::I32);
    for (i, op) in spec.ops.iter().enumerate() {
        b.switch_to_block(blocks[i]);
        let next = at(i + 1);
        // The op's way to the executor's arm, entered with the stack as
        // the op found it.
        let slow = b.create_block();
        match *op {
            SOp::Jump(t) => {
                b.ins().jump(at(usize::from(t)), &[]);
            }
            SOp::Nil => {
                let w = b.ins().iconst(types::I64, Value::NIL.nanbox_bits() as i64);
                e.push(&mut b, w, next, slow);
            }
            SOp::Bool(t) => {
                let w = b
                    .ins()
                    .iconst(types::I64, Value::truth(t).nanbox_bits() as i64);
                e.push(&mut b, w, next, slow);
            }
            SOp::Const(idx) if let Some(word) = free_const_word(body, idx) => {
                let w = b.ins().iconst(types::I64, word as i64);
                e.push(&mut b, w, next, slow);
            }
            SOp::LocalGet(k) if usize::from(k) < MAX_SPEC_LOCALS => {
                e.local_get(&mut b, k, next, slow);
            }
            SOp::LocalSet(k) if usize::from(k) < MAX_SPEC_LOCALS => {
                e.local_set(&mut b, k, next, slow);
            }
            SOp::SelfValue => e.receiver(&mut b, next, slow),
            SOp::Attr(idx) => e.attr(&mut b, idx, next, slow),
            SOp::AttrIndex { attr, from } => {
                let from = match from {
                    IndexFrom::Local(k) => Some(NativeIndex::Local(k)),
                    IndexFrom::Const(c) => body
                        .constants
                        .get(usize::from(c))
                        .and_then(Value::as_int)
                        .map(NativeIndex::Int),
                };
                match from {
                    Some(from) => e.attr_index(&mut b, (attr, from), at(i + 3), slow),
                    None => {
                        b.ins().jump(slow, &[]);
                    }
                }
            }
            SOp::Param(i) => e.param(&mut b, i, next, slow),
            SOp::Dup => e.dup_pop(&mut b, true, next, slow),
            SOp::Pop => e.dup_pop(&mut b, false, next, slow),
            SOp::Decont => e.decont(&mut b, next, slow),
            SOp::Not => e.not(&mut b, next, slow),
            SOp::Arith(sym) => e.arith(&mut b, sym, next, slow),
            SOp::NumCmp(cmp) => e.num_cmp(&mut b, cmp, next, slow),
            SOp::JumpIfFalse(t) => e.branch(&mut b, true, (at(usize::from(t)), next), slow),
            SOp::JumpIfTrue(t) => e.branch(&mut b, false, (at(usize::from(t)), next), slow),
            _ => {
                b.ins().jump(slow, &[]);
            }
        }
        b.switch_to_block(slow);
        let pc = b.ins().iconst(types::I32, i as i64);
        b.ins().jump(slow_block, &[pc.into()]);
    }

    b.switch_to_block(slow_block);
    let pc = b.block_params(slow_block)[0];
    let f = b
        .ins()
        .iconst(ptr, spec_native_step as *const () as usize as i64);
    let call = b.ins().call_indirect(step_sig, f, &[ctxp, pc]);
    let status = b.inst_results(call)[0];
    let go_on = b.create_block();
    let done = b.ins().icmp_imm_s(IntCC::Equal, status, i64::from(ST_EXIT));
    b.ins().brif(done, exit, &[], go_on, &[]);
    b.switch_to_block(go_on);
    let t = b.ins().load(types::I32, mf, ctxp, CTX_JUMP);
    b.ins().jump(dispatch, &[t.into()]);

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
