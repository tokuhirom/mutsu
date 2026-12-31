//! ADR-22989: a specialized body (`SpecBody`, ADR-22739) lowered to native
//! code (`vm_spec_native_build`), and its run.
//!
//! The native function runs the body's control flow itself and emits the
//! arithmetic, compares, type tests, variable and attribute reads on
//! operands it holds in registers (`vm_spec_native_words`). Every other op,
//! and every emitted op that meets an operand it does not handle, calls
//! [`spec_native_step`]. That shim runs the executor's own
//! arm (`Interpreter::spec_one_op`) on the same stack and locals, so the two
//! executors cannot drift. A step that is not "next" or "jump" (a return, an
//! error, a drain, or an op that cannot run here) ends the native run and
//! hands the step back to `run_spec_body`, which handles it as before.
//!
//! `MUTSU_SPEC_NATIVE=off` keeps every body on the Rust executor
//! (`MUTSU_SPEC_NATIVE=<n>` lowers a body after `n` runs), and so does the
//! stress mode (`MUTSU_SPEC_STRESS=1`), whose per-op stop check
//! lives in the Rust loop.

use super::vm_spec_body::{MAX_SPEC_LOCALS, SpecBody};
use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_loop_run::LoopRun;
use super::vm_spec_run::SpecStores;
use super::*;
use std::sync::atomic::Ordering::Relaxed;

/// Runs of a body, plus iterations of its loops, before it is lowered.
/// Lowering one costs about 7M instructions (callgrind, a 40-op body) and
/// saves some thousand per run or iteration, so a body has to be warm for it
/// to pay; at 32 runs, 1D-integrals lost 1% to bodies run a few hundred
/// times.
const NATIVE_AFTER_RUNS: u32 = 1500;
/// [`NATIVE_AFTER_RUNS`] under `MUTSU_SPEC_EAGER=1`: the first runs fill the
/// call memos that inlining reads, once the callee is compiled too.
const NATIVE_AFTER_RUNS_EAGER: u32 = 3;

/// Statuses of [`spec_native_step`] and of the native function. On
/// `ST_NEXT` and `ST_JUMP` the pc to go on from is in `NativeCtx::jump`.
const ST_NEXT: u32 = 0;
const ST_JUMP: u32 = 1;
pub(super) const ST_EXIT: u32 = 2;
/// The native function ran off the body's end.
pub(super) const ST_OFF_END: u32 = 0;

const _: () = assert!(std::mem::size_of::<Value>() == 8);

/// What the native function and its shim share. `stack`, `locals` and
/// `jump` are read and written by native code at fixed offsets.
#[repr(C)]
pub(super) struct NativeCtx {
    stack: *mut SpecStack,
    locals: *mut Value,
    jump: u64,
    pub(super) env: *mut (),
    /// The call's positional arguments (read only), as many as the body's
    /// entry tuple has kinds.
    args: *const Value,
    /// The call's receiver (read only).
    receiver: *const Value,
    /// The constants of the body's code (read only).
    constants: *const Value,
}
/// The offsets native code reads and writes `NativeCtx` at.
pub(super) struct CtxOffsets {
    pub(super) stack: i32,
    pub(super) locals: i32,
    pub(super) jump: i32,
    pub(super) args: i32,
    pub(super) receiver: i32,
    pub(super) constants: i32,
}
pub(super) const CTX: CtxOffsets = CtxOffsets {
    stack: std::mem::offset_of!(NativeCtx, stack) as i32,
    locals: std::mem::offset_of!(NativeCtx, locals) as i32,
    jump: std::mem::offset_of!(NativeCtx, jump) as i32,
    args: std::mem::offset_of!(NativeCtx, args) as i32,
    receiver: std::mem::offset_of!(NativeCtx, receiver) as i32,
    constants: std::mem::offset_of!(NativeCtx, constants) as i32,
};

/// The Rust side of one native run, behind `NativeCtx::env`.
pub(super) struct StepEnv<'a, 'r> {
    pub(super) interp: &'a mut Interpreter,
    pub(super) run: &'a SpecRun<'r>,
    pub(super) stores: &'a mut SpecStores,
    pub(super) effected: &'a mut bool,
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

/// The count a body is lowered at: `NATIVE_AFTER_RUNS`
/// (`NATIVE_AFTER_RUNS_EAGER` under `MUTSU_SPEC_EAGER=1`), or the count
/// `MUTSU_SPEC_NATIVE=<n>` names; `None` when bodies are never lowered
/// (`MUTSU_SPEC_NATIVE=off`, or the stress mode).
// Cost: O(1) after the first call.
fn native_after_runs() -> Option<u32> {
    static AFTER: std::sync::OnceLock<Option<u32>> = std::sync::OnceLock::new();
    if super::vm_spec_tier::spec_stress() {
        return None;
    }
    *AFTER.get_or_init(|| {
        let default = if crate::opcode::spec_profile::eager() {
            NATIVE_AFTER_RUNS_EAGER
        } else {
            NATIVE_AFTER_RUNS
        };
        match std::env::var("MUTSU_SPEC_NATIVE") {
            Ok(v) if v.eq_ignore_ascii_case("off") => None,
            Ok(v) => Some(v.parse().unwrap_or(default)),
            Err(_) => Some(default),
        }
    })
}

impl SpecBody {
    /// Count one iteration of a loop toward the body's lowering. A count
    /// that races another thread's only delays it.
    // Cost: O(1).
    #[inline]
    pub(super) fn count_native_iteration(&self) {
        self.native_runs
            .store(self.native_runs.load(Relaxed).saturating_add(1), Relaxed);
    }

    /// The body's native entry once it has run often enough, compiling it on
    /// the run that reaches the count. `None`: not yet, or it cannot be
    /// lowered (then never).
    // Cost: O(1), plus the compile once per body.
    pub(super) fn native_entry(&self, interp: &Interpreter, body: &CompiledCode) -> Option<usize> {
        if let Some(entry) = self.native.get() {
            return *entry;
        }
        let after = native_after_runs()?;
        if self.native_runs.fetch_add(1, Relaxed).saturating_add(1) < after {
            return None;
        }
        *self.native.get_or_init(|| {
            let sites = self.inlined.get_or_init(|| interp.inline_sites(self));
            super::vm_spec_native_build::lower(self, body, sites)
        })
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
        receiver: run.receiver as *const Value,
        constants: run.body.constants.as_ptr(),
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
pub(super) extern "C" fn spec_native_step(ctx: *mut NativeCtx, pc: u32) -> u32 {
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
