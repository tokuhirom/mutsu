//! Native int kernels: admission and Cranelift lowering (ADR-19288 stage 1).
//!
//! A sub whose signature and bytecode pass `vm_kernel_admit` is lowered to one native
//! function over `i64` values: `extern "C" fn(ctx, a0, .., an) -> i64`. Every
//! value of the body is a machine integer or a comparison result, so nothing is
//! boxed, nothing is dispatched and a self-call is a direct machine call. Any
//! condition the kernel cannot express (an overflowing `+`/`-`/`*`, a zero
//! divisor, the depth bound) sets `KernelCtx::bail` and unwinds; the entry point
//! (`vm_kernel.rs`) then reruns the whole call on the generic path, which raises
//! the exception, promotes to a big integer or reports the recursion. Nothing is
//! ever resumed from the middle of a kernel (ADR-0004 §2.3 holds).
//!
//! Admission is a closed op list (ADR-19288 D1): an op not matched below
//! declines the routine, so a new opcode can only make kernels rarer.

use super::vm_jit_compile::with_engine;
use super::vm_kernel_admit::{
    Shape, admit_signature, int_const, plain_decl, scan, scan_predicate, scan_sub,
};
use super::*;

use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{AbiParam, Block, InstBuilder, MemFlagsData, Value as ClValue, types};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext, Variable};
use cranelift_module::{Linkage, Module};

/// The most parameters a kernel takes (the native ABI passes each in a register).
pub(super) const MAX_KERNEL_PARAMS: usize = 6;

/// Kernel calls between two runs of the ordinary call-boundary safepoint.
pub(super) const POLL_EVERY: u32 = 4096;

/// Per-entry state shared by every native frame of one kernel run.
#[repr(C)]
pub(super) struct KernelCtx {
    /// Non-zero once a frame has bailed: every frame returns at once.
    pub(super) bail: u32,
    /// Native frames currently open.
    pub(super) depth: u32,
    /// Calls left before the next safepoint poll.
    pub(super) poll: u32,
    /// The depth past which a frame bails (from the native stack headroom).
    pub(super) depth_limit: u32,
    /// Written by every `Return`: 1 when the returned i64 is a parameter
    /// returned bare (`ReadonlyParamCell`), whose read-only Scalar the
    /// kernel->interpreter boundary hands out (ADR-19288 amendment A2).
    pub(super) ret_param: u32,
}

const CTX_BAIL: i32 = 0;
const CTX_DEPTH: i32 = 4;
const CTX_POLL: i32 = 8;
const CTX_DEPTH_LIMIT: i32 = 12;
const CTX_RET_PARAM: i32 = 16;

pub(crate) use crate::opcode::kernel_slot::KernelInfo;

/// Where a returned i64 came from, for [`KernelCtx::ret_param`].
#[derive(Clone, Copy, PartialEq, Eq)]
enum Origin {
    /// A parameter returned bare (`ReadonlyParamCell`).
    ParamCell,
    /// A kernel call's result: the callee already wrote the bit.
    Call,
    /// Anything else: a computed value.
    Plain,
}

/// The cold safepoint a kernel frame calls every [`POLL_EVERY`] calls. A
/// kernel frame holds no `Value`, so the thread may park and a collection may
/// run under it.
extern "C" fn kernel_poll(ctx: *mut KernelCtx) {
    // SAFETY: `ctx` is the `KernelCtx` the entry point passed to the kernel,
    // live on its Rust frame for the whole native run.
    unsafe { (*ctx).poll = POLL_EVERY };
    crate::vm::vm_poll::poll(crate::gc::SafepointKind::Call, 0);
}

/// Admit and compile `cf` as a kernel. `None` declines (permanently).
// Cost: O(n) admission plus one Cranelift compile, n = ops.
pub(super) fn compile(cf: &CompiledFunction) -> Option<KernelInfo> {
    let params = admit_signature(cf)?;
    let code = &*cf.code;
    let shape = scan_sub(code, &params)?;
    let arity = params.len();
    let entry = with_engine(|module, n| build(module, n, code, &params, &shape))?;
    Some(KernelInfo {
        entry,
        arity: arity as u8,
        self_name: shape.self_name,
        returns_bool: false,
    })
}

/// Compile a `.map` callback's recompiled body (`vm_map_kernel`) as a
/// one-parameter kernel over the topic in `topic_slot`, with the same
/// admission and lowering as a sub. A body that calls anything declines: an
/// admitted `CallFunc` is a self-call, and a callback has no self.
// Cost: O(n) admission plus one Cranelift compile, n = ops.
///
/// `predicate` (a `.grep` callback) also admits a body whose value is a
/// comparison result, returned as 0 or 1 ([`KernelInfo::returns_bool`]).
pub(super) fn compile_callback(
    code: &CompiledCode,
    topic_slot: usize,
    predicate: bool,
) -> Option<KernelInfo> {
    let params = [topic_slot];
    let shape = if predicate {
        scan_predicate(code, &params)?
    } else {
        scan(code, &params)?
    };
    if shape.self_name.is_some() {
        return None;
    }
    let entry = with_engine(|module, n| build(module, n, code, &params, &shape))?;
    Some(KernelInfo {
        entry,
        arity: 1,
        self_name: None,
        returns_bool: shape.result_bool,
    })
}

fn build(
    module: &mut cranelift_jit::JITModule,
    n: u64,
    code: &CompiledCode,
    params: &[usize],
    shape: &Shape,
) -> Option<usize> {
    let frontend_config = module.target_config();
    let ptr = frontend_config.pointer_type();
    let mut ctx = module.make_context();
    ctx.func.signature.params.push(AbiParam::new(ptr));
    for _ in params {
        ctx.func.signature.params.push(AbiParam::new(types::I64));
    }
    ctx.func.signature.returns.push(AbiParam::new(types::I64));
    let name = format!("mutsu_kernel_{n}");
    let id = module
        .declare_function(&name, Linkage::Local, &ctx.func.signature)
        .ok()?;

    let mut fb_ctx = FunctionBuilderContext::new();
    let mut b = FunctionBuilder::new(&mut ctx.func, &mut fb_ctx);
    let self_ref = module.declare_func_in_func(id, b.func);
    let mut poll_sig = cranelift_codegen::ir::Signature::new(module.isa().default_call_conv());
    poll_sig.params.push(AbiParam::new(ptr));
    let poll_sig = b.import_signature(poll_sig);
    let mf = MemFlagsData::trusted();

    let vars: Vec<Variable> = (0..code.locals.len())
        .map(|_| b.declare_var(types::I64))
        .collect();

    let entry = b.create_block();
    b.append_block_params_for_function_params(entry);
    b.switch_to_block(entry);
    let ctxp = b.block_params(entry)[0];
    let args: Vec<ClValue> = b.block_params(entry)[1..].to_vec();
    for v in &vars {
        let zero = b.ins().iconst(types::I64, 0);
        b.def_var(*v, zero);
    }
    for (slot, a) in params.iter().zip(args) {
        b.def_var(vars[*slot], a);
    }

    let bail = b.create_block();
    // An expression join (`?? !!`) takes the values its edges carry as block
    // parameters (`Shape::join_depth`).
    let blocks: std::collections::BTreeMap<usize, Block> = shape
        .targets
        .iter()
        .map(|t| {
            let blk = b.create_block();
            for _ in 0..shape.join_depth.get(t).copied().unwrap_or(0) {
                b.append_block_param(blk, types::I64);
            }
            (*t, blk)
        })
        .collect();
    let block_args = |stack: &[ClValue]| -> Vec<cranelift_codegen::ir::BlockArg> {
        stack.iter().map(|v| (*v).into()).collect()
    };

    // Prologue: the depth bound and the safepoint countdown.
    let depth = b.ins().load(types::I32, mf, ctxp, CTX_DEPTH);
    let depth = b.ins().iadd_imm_s(depth, 1);
    b.ins().store(mf, depth, ctxp, CTX_DEPTH);
    let limit = b.ins().load(types::I32, mf, ctxp, CTX_DEPTH_LIMIT);
    let too_deep = b.ins().icmp(IntCC::UnsignedGreaterThan, depth, limit);
    let body = b.create_block();
    b.ins().brif(too_deep, bail, &[], body, &[]);
    b.switch_to_block(body);
    let left = b.ins().load(types::I32, mf, ctxp, CTX_POLL);
    let left = b.ins().iadd_imm_s(left, -1);
    b.ins().store(mf, left, ctxp, CTX_POLL);
    let poll_blk = b.create_block();
    let start = b.create_block();
    b.ins().brif(left, start, &[], poll_blk, &[]);
    b.switch_to_block(poll_blk);
    let poll_fn = b
        .ins()
        .iconst(ptr, kernel_poll as *const () as usize as i64);
    b.ins().call_indirect(poll_sig, poll_fn, &[ctxp]);
    b.ins().jump(start, &[]);
    b.switch_to_block(start);

    // Return `v`: record where it came from (amendment A2) and close this
    // frame's depth first. A kernel call's result keeps the bit its callee
    // wrote, so a returned call passes the callee's Scalar through.
    // A kernel with no `ReadonlyParamCell` never sets the bit, and calls only
    // itself, so the bit stays the 0 the entry seeded and no return need
    // write it (`bench-fib`'s `Int $n` paid 2% for the store otherwise).
    let tracks_param_cells = code.ops.iter().any(|op| {
        matches!(
            op,
            OpCode::ReadonlyParamCell | OpCode::ReadonlyParamLocal(_)
        )
    });
    let ret = |b: &mut FunctionBuilder, v: ClValue, origin: Origin| {
        match origin {
            _ if !tracks_param_cells => {}
            Origin::ParamCell | Origin::Plain => {
                let bit = b
                    .ins()
                    .iconst(types::I32, i64::from(origin == Origin::ParamCell));
                b.ins().store(mf, bit, ctxp, CTX_RET_PARAM);
            }
            Origin::Call => {}
        }
        let d = b.ins().load(types::I32, mf, ctxp, CTX_DEPTH);
        let d = b.ins().iadd_imm_s(d, -1);
        b.ins().store(mf, d, ctxp, CTX_DEPTH);
        b.ins().return_(&[v]);
    };
    // Continue only when `ok` holds; otherwise bail.
    let guard = |b: &mut FunctionBuilder, ok: ClValue| {
        let cont = b.create_block();
        b.ins().brif(ok, cont, &[], bail, &[]);
        b.switch_to_block(cont);
    };

    let mut stack: Vec<ClValue> = Vec::new();
    // The values a `ReadonlyParamCell` or a kernel call produced (each a
    // fresh SSA value), for the result bit at `Return`.
    let mut param_cells: std::collections::HashSet<ClValue> = Default::default();
    let mut call_results: std::collections::HashSet<ClValue> = Default::default();
    let origin_of = |v: ClValue,
                     param_cells: &std::collections::HashSet<ClValue>,
                     call_results: &std::collections::HashSet<ClValue>| {
        if param_cells.contains(&v) {
            Origin::ParamCell
        } else if call_results.contains(&v) {
            Origin::Call
        } else {
            Origin::Plain
        }
    };
    let mut open = true;
    let mut pending_decl: Option<u32> = None;
    let len = code.ops.len();
    for (i, op) in code
        .ops
        .iter()
        .enumerate()
        .map(|(i, op)| (i, Some(op)))
        .chain([(len, None)])
    {
        if let Some(&blk) = blocks.get(&i) {
            if open {
                let args = block_args(&stack);
                b.ins().jump(blk, &args);
            }
            b.switch_to_block(blk);
            stack = b.block_params(blk).to_vec();
            open = true;
        }
        let Some(op) = op else { break };
        if !open {
            continue;
        }
        match op {
            OpCode::GetLocal(s) => stack.push(b.use_var(vars[*s as usize])),
            OpCode::LoadConst(k) => {
                let n = int_const(code, *k)?;
                stack.push(b.ins().iconst(types::I64, n));
            }
            OpCode::Add | OpCode::Sub | OpCode::Mul => {
                let y = stack.pop()?;
                let x = stack.pop()?;
                let (r, of) = match op {
                    OpCode::Add => b.ins().sadd_overflow(x, y),
                    OpCode::Sub => b.ins().ssub_overflow(x, y),
                    _ => b.ins().smul_overflow(x, y),
                };
                let ok = b.ins().icmp_imm_s(IntCC::Equal, of, 0);
                guard(&mut b, ok);
                stack.push(r);
            }
            OpCode::IntDiv | OpCode::IntMod | OpCode::Mod => {
                // Raku's floored `div`/`mod`, as Tier B's `emit_int_divmod`
                // and `Integer::div_floor`/`mod_floor`: a zero divisor and
                // `i64::MIN div -1` bail to the generic path.
                let y = stack.pop()?;
                let x = stack.pop()?;
                let nonzero = b.ins().icmp_imm_s(IntCC::NotEqual, y, 0);
                guard(&mut b, nonzero);
                let is_min = b.ins().icmp_imm_s(IntCC::Equal, x, i64::MIN);
                let is_m1 = b.ins().icmp_imm_s(IntCC::Equal, y, -1);
                let both = b.ins().band(is_min, is_m1);
                let fine = b.ins().icmp_imm_s(IntCC::Equal, both, 0);
                guard(&mut b, fine);
                let rem = b.ins().srem(x, y);
                let rem_nz = b.ins().icmp_imm_s(IntCC::NotEqual, rem, 0);
                let sx = b.ins().bxor(x, y);
                let differ = b.ins().icmp_imm_s(IntCC::SignedLessThan, sx, 0);
                let correct = b.ins().band(rem_nz, differ);
                let zero = b.ins().iconst(types::I64, 0);
                let r = if matches!(op, OpCode::IntDiv) {
                    let q = b.ins().sdiv(x, y);
                    let one = b.ins().iconst(types::I64, 1);
                    let adj = b.ins().select(correct, one, zero);
                    b.ins().isub(q, adj)
                } else {
                    let adj = b.ins().select(correct, y, zero);
                    b.ins().iadd(rem, adj)
                };
                stack.push(r);
            }
            OpCode::DivisibleBy => {
                // `%%`: a zero divisor raises on the generic path, and
                // `i64::MIN %% -1` bails with the floored `mod` above.
                let y = stack.pop()?;
                let x = stack.pop()?;
                let nonzero = b.ins().icmp_imm_s(IntCC::NotEqual, y, 0);
                guard(&mut b, nonzero);
                let is_min = b.ins().icmp_imm_s(IntCC::Equal, x, i64::MIN);
                let is_m1 = b.ins().icmp_imm_s(IntCC::Equal, y, -1);
                let both = b.ins().band(is_min, is_m1);
                let fine = b.ins().icmp_imm_s(IntCC::Equal, both, 0);
                guard(&mut b, fine);
                let rem = b.ins().srem(x, y);
                stack.push(b.ins().icmp_imm_s(IntCC::Equal, rem, 0));
            }
            OpCode::NumLt
            | OpCode::NumLe
            | OpCode::NumGt
            | OpCode::NumGe
            | OpCode::NumEq
            | OpCode::NumNe => {
                let y = stack.pop()?;
                let x = stack.pop()?;
                let cc = match op {
                    OpCode::NumLt => IntCC::SignedLessThan,
                    OpCode::NumLe => IntCC::SignedLessThanOrEqual,
                    OpCode::NumGt => IntCC::SignedGreaterThan,
                    OpCode::NumGe => IntCC::SignedGreaterThanOrEqual,
                    OpCode::NumEq => IntCC::Equal,
                    _ => IntCC::NotEqual,
                };
                stack.push(b.ins().icmp(cc, x, y));
            }
            // `DerefResult` keeps a parameter's read-only Scalar, so the value
            // keeps its origin too.
            OpCode::ContainerizePair | OpCode::DerefResult => {}
            OpCode::DerefContainer => {
                // The bare value: a fresh SSA value has no origin.
                let v = stack.pop()?;
                stack.push(b.ins().iadd_imm_s(v, 0));
            }
            OpCode::ReadonlyParamLocal(s) => {
                let v = b.use_var(vars[*s as usize]);
                let cell = b.ins().iadd_imm_s(v, 0);
                param_cells.insert(cell);
                stack.push(cell);
            }
            OpCode::ReadonlyParamCell => {
                // A fresh SSA value, so a later read of the same slot through
                // a plain `GetLocal` is not taken for the cell.
                let v = stack.pop()?;
                let cell = b.ins().iadd_imm_s(v, 0);
                param_cells.insert(cell);
                stack.push(cell);
            }
            OpCode::JumpIfFalse(t) | OpCode::JumpIfTrue(t) => {
                let c = stack.pop()?;
                let target = *blocks.get(&(*t as usize))?;
                let next = b.create_block();
                let args = block_args(&stack);
                if matches!(op, OpCode::JumpIfFalse(_)) {
                    b.ins().brif(c, next, &[], target, &args);
                } else {
                    b.ins().brif(c, target, &args, next, &[]);
                }
                b.switch_to_block(next);
            }
            OpCode::Jump(t) => {
                let target = *blocks.get(&(*t as usize))?;
                let args = block_args(&stack);
                b.ins().jump(target, &args);
                stack.clear();
                open = false;
            }
            OpCode::Return => {
                let v = stack.pop()?;
                let origin = origin_of(v, &param_cells, &call_results);
                ret(&mut b, v, origin);
                open = false;
            }
            OpCode::SetVarDynamic { .. } => pending_decl = plain_decl(op),
            OpCode::SetLocalDecl { slot, .. } => {
                debug_assert_eq!(pending_decl, Some(*slot));
                pending_decl = None;
                let v = stack.pop()?;
                b.def_var(vars[*slot as usize], v);
            }
            OpCode::CallFunc { arity, .. } => {
                let at = stack.len().checked_sub(*arity as usize)?;
                let mut cargs = vec![ctxp];
                cargs.extend(stack.drain(at..));
                let call = b.ins().call(self_ref, &cargs);
                let r = b.inst_results(call)[0];
                let flag = b.ins().load(types::I32, mf, ctxp, CTX_BAIL);
                let ok = b.ins().icmp_imm_s(IntCC::Equal, flag, 0);
                guard(&mut b, ok);
                call_results.insert(r);
                stack.push(r);
            }
            _ => return None,
        }
    }
    if open {
        let v = stack.pop()?;
        // A predicate's comparison result is returned as 0 or 1.
        let origin = if shape.result_bool {
            Origin::Plain
        } else {
            origin_of(v, &param_cells, &call_results)
        };
        let v = if shape.result_bool {
            b.ins().uextend(types::I64, v)
        } else {
            v
        };
        ret(&mut b, v, origin);
    }
    b.switch_to_block(bail);
    let one = b.ins().iconst(types::I32, 1);
    b.ins().store(mf, one, ctxp, CTX_BAIL);
    let zero = b.ins().iconst(types::I64, 0);
    b.ins().return_(&[zero]);
    b.seal_all_blocks();
    b.finalize(frontend_config);

    super::vm_jit_verify::define_function_checked(module, id, &mut ctx, "sub kernel")?;
    module.clear_context(&mut ctx);
    module.finalize_definitions().ok()?;
    Some(module.get_finalized_function(id) as usize)
}
