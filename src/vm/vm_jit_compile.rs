//! Tier A bytecode-to-native translation on Cranelift (ADR-0004 §2.3, J1).
//!
//! A supported chunk is lowered opcode-by-opcode into a sequence of calls to
//! the `vm_jit_helpers` shims (subroutine threading); `Jump`/`JumpIfFalse`
//! become native branches between basic blocks, with a GC safepoint poll on
//! every backedge (ADR-0004 §2.4). No guards, no deopt: a chunk containing
//! any opcode outside the Tier A set is rejected up front and permanently
//! left to the interpreter.

use super::vm_jit::JitEntryFn;
use super::vm_jit_engine::{Engine, Tier, tier_for, with_tier};
use super::vm_jit_helpers as helpers;
use super::vm_jit_support::{noarg_shim, step_supported};
use super::vm_jit_tier_b::{IntArith, IntDivMod, NqpIntOp, NumCmp, TierB};
use super::*;

use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{AbiParam, Block, InstBuilder, SigRef, Type, types};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext};
use cranelift_jit::JITModule;
use cranelift_module::{Linkage, Module};

/// Run `f` with the process-wide JIT module and a fresh function-name number,
/// for a compiler other than this file's (the native kernels, ADR-19288).
/// `None` when the engine cannot be created on this host.
/// Kernels always compile in the speed tier (`vm_jit_engine`).
pub(super) fn with_engine<R>(f: impl FnOnce(&mut JITModule, u64) -> Option<R>) -> Option<R> {
    with_tier(Tier::Speed, |engine| {
        engine.fn_counter += 1;
        let n = engine.fn_counter;
        f(&mut engine.module, n)
    })
}

/// Compile `code` to a native Tier A body in `tier` (a call-count-triggered
/// chunk starts in the fast tier and moves up, `vm_jit::try_enter`). `None` =
/// bailout (unsupported opcode, or an internal Cranelift failure): the caller
/// marks the chunk so it is never scanned again.
// Cost: O(n) Cranelift work, n = the chunk's opcodes.
pub(super) fn compile_chunk_in(
    code: &CompiledCode,
    arms: &SiteArms,
    tier: super::vm_jit_engine::Tier,
) -> Option<JitEntryFn> {
    let targets = super::vm_jit_range_scan::scan_range(code, 0, code.ops.len())?;
    let addr = build_tier(code, 0, code.ops.len(), &targets, arms, None, tier)?;
    // SAFETY: as in `compile_range`.
    Some(unsafe { std::mem::transmute::<*const u8, JitEntryFn>(addr) })
}

/// The method-site arms of a compilation, by op index
/// (`Interpreter::jit_site_arms`): the helper the site calls, and the
/// address of the arm it passes.
pub(super) type SiteArms = rustc_hash::FxHashMap<usize, (usize, usize)>;

/// Compile the opcode sub-range `[start, end)` of `code` to a native body
/// (ADR-0004 J4b hot-loop entry: a compound loop's body/cond executed by
/// `run_range`). Same acceptance rules as a whole chunk, plus: every jump
/// must stay inside the range (a target of exactly `end` is the normal
/// fall-through exit). `None` = bailout, cached per range by the caller.
pub(super) fn compile_range(
    code: &CompiledCode,
    start: usize,
    end: usize,
    arms: &SiteArms,
) -> Option<JitEntryFn> {
    let targets = super::vm_jit_range_scan::scan_range(code, start, end)?;
    let addr = build(code, start, end, &targets, arms, None)?;
    // SAFETY: `addr` is finalized code for the three-parameter signature
    // `build_in` declares without a driver, which matches `JitEntryFn`; the
    // module (and thus the code memory) lives for the process lifetime.
    Some(unsafe { std::mem::transmute::<*const u8, JitEntryFn>(addr) })
}

/// Compile the body `[start, end)` of an int-range `for` loop together with
/// its loop: the native code runs iteration after iteration, advancing and
/// binding the loop variable in `slot` through `vm_jit_loop_driver::advance`
/// at its back-edge, instead of returning to the driver after each one
/// (#19537). Same acceptance rules as [`compile_range`].
// Cost: O(b), b = the body's opcodes.
pub(super) fn compile_range_driver(
    code: &CompiledCode,
    start: usize,
    end: usize,
    arms: &SiteArms,
) -> Option<super::vm_jit_loop_driver::JitLoopFn> {
    let mut targets = super::vm_jit_range_scan::scan_range(code, start, end)?;
    // Every iteration after the first enters the body at its first op.
    targets.insert(start);
    let addr = build(code, start, end, &targets, arms, Some(Driver::IntRange))?;
    // SAFETY: `addr` is finalized code for the four-parameter signature
    // `build_in` declares with a driver, which matches `JitLoopFn`; the
    // module (and thus the code memory) lives for the process lifetime.
    Some(unsafe { std::mem::transmute::<*const u8, super::vm_jit_loop_driver::JitLoopFn>(addr) })
}

/// The loop a driver body is compiled with.
#[derive(Clone, Copy)]
pub(super) enum Driver {
    /// An int-range `for` ([`compile_range_driver`]).
    IntRange,
    /// A condition loop whose body starts at `cond_end`
    /// (`vm_jit_while_driver::compile_while_driver`). A C-style loop's step
    /// starts at `step_start`, where the driver body marks the step phase
    /// (`vm_jit_while_driver::cstyle_step`).
    While {
        cond_end: usize,
        step_start: Option<usize>,
    },
}

/// The op after the `CallMethodMut` of the borrowable call shape whose
/// receiver `GetLocal` is at `i` (ADR-19599 D1), when that op lies inside the
/// range `[.., end]` being compiled: the shim's SKIP target.
// Cost: O(log s), s = the chunk's borrowable shapes.
pub(super) fn borrow_call_skip(code: &CompiledCode, i: usize, end: usize) -> Option<usize> {
    let skip = code.borrow_call_site(i)?.call_ip as usize + 1;
    (skip <= end).then_some(skip)
}

/// The op after the `GetLexFree{@out}; LoadConst|GetLexFree; NqpOp{push_s}`
/// run starting at `i` (`vm_push_s_lexfree`), when the run lies inside the
/// range `[.., end]` being compiled: the SKIP target of its shim.
// Cost: O(1).
pub(super) fn push_s_lexfree_skip(code: &CompiledCode, i: usize, end: usize) -> Option<usize> {
    (super::vm_push_s_lexfree::push_s_lexfree_shape(code, i) && i + 3 <= end).then_some(i + 3)
}

/// Static half of the Tier B `GetLocal` fast-path eligibility (ADR-0004
/// J4d): [`CompiledCode::local_read_plain`], which the interpreter's own
/// `GetLocal` fast path (#8332) shares — the two must agree on which slots
/// have no name-shaped guard work, so there is one definition of it.
///
/// Everything dynamic (cells, atomics, thunks, Nil) is handled by the
/// emitted word/latch checks — see `TierB::emit_get_local`.
fn get_local_tier_b_eligible(code: &CompiledCode, idx: usize) -> bool {
    code.local_read_plain(idx)
}

/// The word and bit of the atomic-name set that the emitted inline read of
/// slot `idx` tests (see `TierB::emit_get_local`): the slot's own name, as the
/// interpreter's `GetLocal` arm asks `atomic_name_possible`.
// Cost: O(m), m = name bytes, once per compiled read.
fn get_local_atomic_probe(code: &CompiledCode, idx: usize) -> (usize, u64) {
    crate::runtime::atomic_names::atomic_name_probe(
        code.locals.get(idx).map_or("", |name| name.as_str()),
    )
}

/// Helper-call signatures used by the emitted code, imported once per
/// function. All shims take the interpreter pointer first; fallible ones
/// return an `i32` status (see `vm_jit::JIT_STATUS_*`).
struct Sigs {
    /// `(interp) -> ()`
    v1: SigRef,
    /// `(interp) -> i32`
    s1: SigRef,
    /// `(interp, ptr) -> i32`
    s1_ptr: SigRef,
    /// `(interp, code, u32) -> ()`
    v_code_u32: SigRef,
    /// `(interp, code, u32) -> i32`
    s_code_u32: SigRef,
    /// `(interp, code, u32, u32) -> i32`
    s_code_u32_u32: SigRef,
    /// `(interp, code, u32, fns) -> i32`
    s_call: SigRef,
    /// `(interp, code, u32, u32, fns) -> i32`
    s_run: SigRef,
}

fn make_sigs(module: &JITModule, b: &mut FunctionBuilder, ptr: Type) -> Sigs {
    let mut sig = |params: &[Type], ret: Option<Type>| {
        let mut s = module.make_signature();
        for p in params {
            s.params.push(AbiParam::new(*p));
        }
        if let Some(r) = ret {
            s.returns.push(AbiParam::new(r));
        }
        b.import_signature(s)
    };
    Sigs {
        v1: sig(&[ptr], None),
        s1: sig(&[ptr], Some(types::I32)),
        s1_ptr: sig(&[ptr, ptr], Some(types::I32)),
        v_code_u32: sig(&[ptr, ptr, types::I32], None),
        s_code_u32: sig(&[ptr, ptr, types::I32], Some(types::I32)),
        s_code_u32_u32: sig(&[ptr, ptr, types::I32, types::I32], Some(types::I32)),
        s_call: sig(&[ptr, ptr, types::I32, ptr], Some(types::I32)),
        s_run: sig(&[ptr, ptr, types::I32, types::I32, ptr], Some(types::I32)),
    }
}

/// `driver`: `Some` compiles the range as a loop driver body
/// ([`compile_range_driver`]), with the loop state as a fourth parameter.
pub(super) fn build(
    code: &CompiledCode,
    start: usize,
    end: usize,
    targets: &std::collections::HashSet<usize>,
    arms: &SiteArms,
    driver: Option<Driver>,
) -> Option<*const u8> {
    // Around a statement that a shim runs (`vm_jit_compound_step`) the code is
    // mostly calls of shims, which the speed tier's optimizer cannot improve;
    // the statement's own body compiles in its own right once it is hot.
    let tier = if super::vm_jit_heat::runs_statements(code, start, end) {
        super::vm_jit_engine::Tier::Fast
    } else {
        tier_for(end - start)
    };
    build_tier(code, start, end, targets, arms, driver, tier)
}

/// [`build`] in an explicit tier.
fn build_tier(
    code: &CompiledCode,
    start: usize,
    end: usize,
    targets: &std::collections::HashSet<usize>,
    arms: &SiteArms,
    driver: Option<Driver>,
    tier: super::vm_jit_engine::Tier,
) -> Option<*const u8> {
    with_tier(tier, |engine| {
        build_in(engine, tier, code, (start, end), targets, arms, driver)
    })
}

fn build_in(
    engine: &mut Engine,
    tier: Tier,
    code: &CompiledCode,
    (start, end): (usize, usize),
    targets: &std::collections::HashSet<usize>,
    arms: &SiteArms,
    driver: Option<Driver>,
) -> Option<*const u8> {
    // `MUTSU_JIT_DUMP` (#7737): when on, every emitted instruction is tagged
    // with its source opcode index so the dump can report a per-opcode byte
    // range (and a profiler a per-opcode cost). Off by default; the only cost
    // then is this `OnceLock` read.
    let dump = super::vm_jit_dump::mode();
    let module = &mut engine.module;

    let frontend_config = module.target_config();
    let ptr = frontend_config.pointer_type();
    let mut ctx = module.make_context();
    ctx.func.signature.params.push(AbiParam::new(ptr)); // interp
    ctx.func.signature.params.push(AbiParam::new(ptr)); // code
    ctx.func.signature.params.push(AbiParam::new(ptr)); // compiled_fns
    if driver.is_some() {
        ctx.func.signature.params.push(AbiParam::new(ptr)); // loop state
    }
    ctx.func.signature.returns.push(AbiParam::new(types::I32));

    let mut fb_ctx = FunctionBuilderContext::new();
    let mut b = FunctionBuilder::new(&mut ctx.func, &mut fb_ctx);
    let sigs = make_sigs(module, &mut b, ptr);

    let entry = b.create_block();
    b.append_block_params_for_function_params(entry);
    b.switch_to_block(entry);
    let interp = b.block_params(entry)[0];
    let codep = b.block_params(entry)[1];
    let fnsp = b.block_params(entry)[2];
    let statep = driver.map(|_| b.block_params(entry)[3]);
    // A condition loop's body block: the block at `cond_end` holds the test,
    // since every jump to the end of the condition must reach it.
    let while_body = match driver {
        Some(Driver::While { cond_end, .. }) => Some((cond_end, b.create_block())),
        _ => None,
    };
    let step_start = match driver {
        Some(Driver::While { step_start, .. }) => step_start,
        _ => None,
    };
    let poll_with_code = crate::vm::vm_poll::profiler_armed();

    // Tier B inline emitter (ADR-0004 J4): available when the stack layout
    // probe succeeded on this target. `None` degrades every opcode below to
    // its Tier A helper-call form.
    let tier_b = if ptr == types::I64 {
        super::vm_jit_layout::layout().map(|lay| TierB {
            interp,
            codep,
            ptr_ty: ptr,
            lay,
            s1: sigs.s1,
            v1: sigs.v1,
            poll_with_code,
            v_code_u32: sigs.v_code_u32,
            s_code_u32: sigs.s_code_u32,
        })
    } else {
        None
    };

    let block_at: std::collections::HashMap<usize, Block> =
        targets.iter().map(|t| (*t, b.create_block())).collect();

    // Emits `call helper(args)`, with the callee address as an inline
    // constant (no symbol table needed for a process-local JIT).
    let call_helper = |b: &mut FunctionBuilder,
                       sig: SigRef,
                       f: usize,
                       args: &[cranelift_codegen::ir::Value]|
     -> Option<cranelift_codegen::ir::Value> {
        let callee = b.ins().iconst(ptr, f as i64);
        let call = b.ins().call_indirect(sig, callee, args);
        b.inst_results(call).first().copied()
    };
    // status != 0 -> return status; else continue in a fresh block.
    let check_status = |b: &mut FunctionBuilder, status: cranelift_codegen::ir::Value| {
        let err = b.create_block();
        let cont = b.create_block();
        b.ins().brif(status, err, &[], cont, &[]);
        b.switch_to_block(err);
        b.ins().return_(&[status]);
        b.switch_to_block(cont);
    };

    let emit_safepoint =
        |b: &mut FunctionBuilder, f: usize, site: u32| -> Option<cranelift_codegen::ir::Value> {
            if poll_with_code {
                let site = b.ins().iconst(types::I32, site as i64);
                call_helper(b, sigs.v_code_u32, f, &[interp, codep, site])
            } else {
                call_helper(b, sigs.v1, f, &[interp])
            }
        };
    let emit_profile_line = |b: &mut FunctionBuilder, site: u32| {
        if poll_with_code {
            let site = b.ins().iconst(types::I32, site as i64);
            let _ = call_helper(
                b,
                sigs.v_code_u32,
                helpers::profile_line as *const () as usize,
                &[interp, codep, site],
            );
        }
    };
    let safepoint_fn = if poll_with_code {
        helpers::profile_safepoint as *const () as usize
    } else {
        helpers::safepoint as *const () as usize
    };

    // `open` = the current block still needs a terminator.
    let mut open = true;
    // The op just emitted together with the one before it (a fused
    // element store and its sink): skip it.
    let mut fused_next = false;
    // The fast tier batches straight-line runs into one `step_run` call
    // (`vm_jit_step_run`); the ops before this index were part of one. Not
    // under an armed profiler, whose per-line hooks sit between ops.
    let batch_runs = tier == Tier::Fast && !poll_with_code;
    let mut run_until = start;
    // A computed element bind declaration waiting for its subscript
    // (`computed_element_bind_decl_at`): (declaration, subscript).
    let mut computed_elem_decl: Option<(usize, usize)> = None;
    for (i, op) in code.ops[start..end]
        .iter()
        .enumerate()
        .map(|(k, op)| (start + k, op))
    {
        if i < run_until {
            continue;
        }
        if std::mem::take(&mut fused_next) {
            continue;
        }
        if let Some(&blk) = block_at.get(&i) {
            if open {
                b.ins().jump(blk, &[]);
            }
            b.switch_to_block(blk);
            open = true;
        }
        if !open {
            // Straight-line code right after a terminator with no incoming
            // jump: unreachable, skip.
            continue;
        }
        if let (Some((cond_end, body)), Some(statep)) = (while_body, statep)
            && i == cond_end
        {
            let status = call_helper(
                &mut b,
                sigs.s1_ptr,
                super::vm_jit_while_driver::while_test as *const () as usize,
                &[interp, statep],
            )?;
            let exit = b.create_block();
            b.ins().brif(status, exit, &[], body, &[]);
            b.switch_to_block(exit);
            b.ins().return_(&[status]);
            b.switch_to_block(body);
        }
        if let (Some(step), Some(statep)) = (step_start, statep)
            && i == step
        {
            let _ = call_helper(
                &mut b,
                sigs.s1_ptr,
                super::vm_jit_while_driver::cstyle_step as *const () as usize,
                &[interp, statep],
            )?;
        }
        // A native line hook is needed at chunk entry, every jump target, and
        // every sequential line transition.  The runtime counter still
        // compares its last location, so a same-line branch target does not
        // create a false hit while a branch from another line counts exactly
        // once.  These hooks are emitted only for an armed profiler.
        if poll_with_code
            && (i == start
                || block_at.contains_key(&i)
                || code.line_at(i) != code.line_at(i.saturating_sub(1)))
        {
            emit_profile_line(&mut b, i as u32);
        }
        if dump.on() {
            b.set_srcloc(cranelift_codegen::ir::SourceLoc::new(i as u32));
        }
        if let Some(tail) =
            super::vm_jit_bind_decl_step::computed_element_bind_decl_at(code, i, end, |t| {
                block_at.contains_key(&t)
            })
        {
            // `my $x := @a[EXPR]` with a short pure key (#22399): the
            // declaration waits for the subscript, where one shim stands for
            // both; the key ops between compile as usual.
            computed_elem_decl = Some((i, tail));
            continue;
        }
        if let Some((decl, tail)) = computed_elem_decl
            && i == tail
        {
            computed_elem_decl = None;
            let opidx = b.ins().iconst(types::I32, decl as i64);
            let status = call_helper(
                &mut b,
                sigs.s_call,
                super::vm_jit_bind_decl_step::computed_element_bind_decl as *const () as usize,
                &[interp, codep, opidx, fnsp],
            )?;
            check_status(&mut b, status);
            run_until = i + super::vm_jit_bind_decl_step::COMPUTED_ELEMENT_TAIL_LEN;
            continue;
        }
        if let Some((shim, len)) =
            super::vm_jit_bind_decl_step::fused_bind_decl_at(code, i, end, |t| {
                block_at.contains_key(&t)
            })
        {
            // A whole `my $x := $y` / `my $x := %h<k>` statement, as one
            // shim (#17874).
            let opidx = b.ins().iconst(types::I32, i as i64);
            let status = call_helper(&mut b, sigs.s_call, shim, &[interp, codep, opidx, fnsp])?;
            check_status(&mut b, status);
            run_until = i + len;
            continue;
        }
        if super::vm_jit_native_int_step::native_int_update_at(code, i, end, |t| {
            block_at.contains_key(&t)
        }) {
            // A whole `$i = $i + k;` on a proven `my int` local, as one shim.
            let opidx = b.ins().iconst(types::I32, i as i64);
            let status = call_helper(
                &mut b,
                sigs.s_call,
                super::vm_jit_native_int_step::native_int_update as *const () as usize,
                &[interp, codep, opidx, fnsp],
            )?;
            check_status(&mut b, status);
            run_until = i + super::vm_jit_native_int_step::NATIVE_INT_UPDATE_LEN;
            continue;
        }
        if batch_runs {
            let j = super::vm_jit_step_run::run_end(code, i, end, |t| block_at.contains_key(&t));
            if j >= i + 2 {
                let from = b.ins().iconst(types::I32, i as i64);
                let to = b.ins().iconst(types::I32, j as i64);
                let status = call_helper(
                    &mut b,
                    sigs.s_run,
                    super::vm_jit_step_run::step_run as *const () as usize,
                    &[interp, codep, from, to, fnsp],
                )?;
                check_status(&mut b, status);
                run_until = j;
                continue;
            }
        }
        match op {
            OpCode::LoadConst(idx) => {
                let word = code.constants[*idx as usize].nanbox_bits();
                if let Some(tb) = &tier_b
                    && crate::value::jit_words::is_refcount_free(word)
                {
                    tb.emit_load_const(
                        &mut b,
                        word,
                        codep,
                        *idx,
                        helpers::load_const as *const () as usize,
                    );
                } else {
                    let idxv = b.ins().iconst(types::I32, *idx as i64);
                    call_helper(
                        &mut b,
                        sigs.v_code_u32,
                        helpers::load_const as *const () as usize,
                        &[interp, codep, idxv],
                    );
                }
            }
            OpCode::ContainerizePair => {
                if let Some(tb) = &tier_b {
                    tb.emit_containerize_pair(
                        &mut b,
                        helpers::containerize_pair as *const () as usize,
                    );
                } else {
                    call_helper(
                        &mut b,
                        sigs.v1,
                        helpers::containerize_pair as *const () as usize,
                        &[interp],
                    );
                }
            }
            // Tier B inline arithmetic / comparison (Int and Num fast paths
            // in native code; everything else through the Tier A shim).
            OpCode::Add if tier_b.is_some() => {
                let tb = tier_b.as_ref().unwrap();
                tb.emit_int_num_arith(&mut b, IntArith::Add, helpers::add as *const () as usize);
            }
            OpCode::Sub if tier_b.is_some() => {
                let tb = tier_b.as_ref().unwrap();
                tb.emit_int_num_arith(&mut b, IntArith::Sub, helpers::sub as *const () as usize);
            }
            OpCode::Mul if tier_b.is_some() => {
                let tb = tier_b.as_ref().unwrap();
                tb.emit_int_num_arith(&mut b, IntArith::Mul, helpers::mul as *const () as usize);
            }
            OpCode::BitAnd | OpCode::BitOr | OpCode::BitXor if let Some(tb) = &tier_b => {
                use super::vm_jit_tier_b_bitop::IntBitOp;
                let (bop, shim) = match op {
                    OpCode::BitAnd => (IntBitOp::And, helpers::bit_and as *const () as usize),
                    OpCode::BitOr => (IntBitOp::Or, helpers::bit_or as *const () as usize),
                    _ => (IntBitOp::Xor, helpers::bit_xor as *const () as usize),
                };
                tb.emit_int_bitop(&mut b, bop, shim);
            }
            OpCode::IntDiv if tier_b.is_some() => {
                let tb = tier_b.as_ref().unwrap();
                tb.emit_int_divmod(
                    &mut b,
                    IntDivMod::Div,
                    helpers::int_div as *const () as usize,
                );
            }
            OpCode::IntMod if tier_b.is_some() => {
                let tb = tier_b.as_ref().unwrap();
                tb.emit_int_divmod(
                    &mut b,
                    IntDivMod::Mod,
                    helpers::int_mod as *const () as usize,
                );
            }
            OpCode::NumLt if tier_b.is_some() => {
                let tb = tier_b.as_ref().unwrap();
                tb.emit_compare(&mut b, NumCmp::Lt, helpers::num_lt as *const () as usize);
            }
            OpCode::NumLe if tier_b.is_some() => {
                let tb = tier_b.as_ref().unwrap();
                tb.emit_compare(&mut b, NumCmp::Le, helpers::num_le as *const () as usize);
            }
            OpCode::NumGt if tier_b.is_some() => {
                let tb = tier_b.as_ref().unwrap();
                tb.emit_compare(&mut b, NumCmp::Gt, helpers::num_gt as *const () as usize);
            }
            OpCode::NumGe if tier_b.is_some() => {
                let tb = tier_b.as_ref().unwrap();
                tb.emit_compare(&mut b, NumCmp::Ge, helpers::num_ge as *const () as usize);
            }
            OpCode::NumEq if tier_b.is_some() => {
                let tb = tier_b.as_ref().unwrap();
                tb.emit_compare(&mut b, NumCmp::Eq, helpers::num_eq as *const () as usize);
            }
            OpCode::NumNe if tier_b.is_some() => {
                let tb = tier_b.as_ref().unwrap();
                tb.emit_compare(&mut b, NumCmp::Ne, helpers::num_ne as *const () as usize);
            }
            // Tier B inline stack shape: a refcount-free top word is copied or
            // dropped in native code, anything else steps the interpreter arm.
            OpCode::Dup | OpCode::Pop if tier_b.is_some() => {
                let tb = tier_b.as_ref().unwrap();
                let fb = super::vm_jit_tier_b_stack::StepFallback {
                    sig: sigs.s_call,
                    step_fn: helpers::step as *const () as usize,
                    fnsp,
                    opidx: i as u32,
                };
                if matches!(op, OpCode::Dup) {
                    tb.emit_dup(&mut b, &fb);
                } else {
                    tb.emit_pop(&mut b, &fb);
                }
            }
            OpCode::GetLocal(_) if let Some(skip) = borrow_call_skip(code, i, end) => {
                // A borrowable call shape's receiver (ADR-19599 D1): the shim
                // either runs the call on the borrowed slots (SKIP: continue
                // after the `CallMethodMut`) or performs this `GetLocal`. The
                // receiver it borrows is an instance, which Tier B never
                // reads inline, so the read went through a shim before too.
                // When its call site has a kernel arm, the arm's direct path
                // runs on the borrowed slots (`vm_jit_borrowed_arm`).
                let opidx = b.ins().iconst(types::I32, i as i64);
                let status = match arms.get(&(skip - 1)) {
                    Some(&(helper, arm))
                        if helper
                            == super::vm_jit_site_arm::call_method_arm as *const () as usize =>
                    {
                        let arm = b.ins().iconst(ptr, arm as i64);
                        call_helper(
                            &mut b,
                            sigs.s_call,
                            super::vm_jit_borrowed_arm::get_local_or_borrowed_arm as *const ()
                                as usize,
                            &[interp, codep, opidx, arm],
                        )?
                    }
                    _ => call_helper(
                        &mut b,
                        sigs.s_code_u32,
                        helpers::get_local_or_borrowed_call as *const () as usize,
                        &[interp, codep, opidx],
                    )?,
                };
                let is_skip = b.ins().icmp_imm_u(
                    cranelift_codegen::ir::condcodes::IntCC::Equal,
                    status,
                    super::vm_jit::JIT_STATUS_SKIP as i64,
                );
                let next = b.create_block();
                b.ins().brif(is_skip, block_at[&skip], &[], next, &[]);
                b.switch_to_block(next);
                check_status(&mut b, status);
            }
            OpCode::GetLexFree { .. } if let Some(skip) = push_s_lexfree_skip(code, i, end) => {
                // A `push_s` of a string onto a captured `str` array
                // (`vm_push_s_lexfree`): the shim either runs the whole run
                // (SKIP: continue after the `NqpOp`) or this `GetLexFree`.
                let opidx = b.ins().iconst(types::I32, i as i64);
                let status = call_helper(
                    &mut b,
                    sigs.s_call,
                    helpers::get_lex_free_or_push_s as *const () as usize,
                    &[interp, codep, opidx, fnsp],
                )?;
                let is_skip = b.ins().icmp_imm_u(
                    cranelift_codegen::ir::condcodes::IntCC::Equal,
                    status,
                    super::vm_jit::JIT_STATUS_SKIP as i64,
                );
                let next = b.create_block();
                b.ins().brif(is_skip, block_at[&skip], &[], next, &[]);
                b.switch_to_block(next);
                check_status(&mut b, status);
            }
            OpCode::GetLocal(idx) => {
                if let Some(tb) = &tier_b
                    && get_local_tier_b_eligible(code, *idx as usize)
                {
                    // Tier B inline fast path (ADR-0004 J4d): plain scalar
                    // slot read as two loads + a store, shim otherwise.
                    tb.emit_get_local(
                        &mut b,
                        codep,
                        *idx,
                        helpers::get_local as *const () as usize,
                        get_local_atomic_probe(code, *idx as usize),
                    );
                } else {
                    let idxv = b.ins().iconst(types::I32, *idx as i64);
                    let status = call_helper(
                        &mut b,
                        sigs.s_code_u32,
                        helpers::get_local as *const () as usize,
                        &[interp, codep, idxv],
                    )?;
                    check_status(&mut b, status);
                }
            }
            // Fused local read + METAOP_ASSIGN identity seed: keep the Tier B
            // inline slot read (a plain `step` here would cost more than the
            // unfused pair it replaces) and add one small shim for the seed.
            OpCode::GetLocalMetaAssign { slot, identity } => {
                if let Some(tb) = &tier_b
                    && get_local_tier_b_eligible(code, *slot as usize)
                {
                    tb.emit_get_local(
                        &mut b,
                        codep,
                        *slot,
                        helpers::get_local as *const () as usize,
                        get_local_atomic_probe(code, *slot as usize),
                    );
                } else {
                    let idxv = b.ins().iconst(types::I32, *slot as i64);
                    let status = call_helper(
                        &mut b,
                        sigs.s_code_u32,
                        helpers::get_local as *const () as usize,
                        &[interp, codep, idxv],
                    )?;
                    check_status(&mut b, status);
                }
                if identity.is_infallible() {
                    let slow_fn = helpers::meta_assign_identity as *const () as usize;
                    if let Some(tb) = &tier_b {
                        tb.emit_meta_assign_identity(&mut b, codep, identity.as_u32(), slow_fn);
                    } else {
                        let idv = b.ins().iconst(types::I32, identity.as_u32() as i64);
                        call_helper(&mut b, sigs.v_code_u32, slow_fn, &[interp, codep, idv]);
                    }
                } else {
                    let idv = b.ins().iconst(types::I32, identity.as_u32() as i64);
                    let status = call_helper(
                        &mut b,
                        sigs.s_code_u32,
                        helpers::meta_assign_identity_fallible as *const () as usize,
                        &[interp, codep, idv],
                    )?;
                    check_status(&mut b, status);
                }
            }
            // Every whole-variable assignment runs one: a dedicated shim, not a
            // generic `step` (#10955).
            OpCode::CheckReadOnly(name_idx) | OpCode::CheckReadOnlyModify(name_idx) => {
                let helper = if matches!(op, OpCode::CheckReadOnlyModify(_)) {
                    helpers::check_read_only_modify as *const () as usize
                } else {
                    helpers::check_read_only as *const () as usize
                };
                let opidx = b.ins().iconst(types::I32, i as i64);
                let namev = b.ins().iconst(types::I32, *name_idx as i64);
                let status = call_helper(
                    &mut b,
                    sigs.s_code_u32_u32,
                    helper,
                    &[interp, codep, opidx, namev],
                )?;
                check_status(&mut b, status);
            }
            // Infallible: a void shim, no status check (#10955).
            OpCode::MarkArrayShareSource(name_idx) => {
                let idxv = b.ins().iconst(types::I32, *name_idx as i64);
                call_helper(
                    &mut b,
                    sigs.v_code_u32,
                    helpers::mark_array_share_source as *const () as usize,
                    &[interp, codep, idxv],
                );
            }
            OpCode::MetaAssignIdentity(identity) => {
                if identity.is_infallible() {
                    let slow_fn = helpers::meta_assign_identity as *const () as usize;
                    if let Some(tb) = &tier_b {
                        tb.emit_meta_assign_identity(&mut b, codep, identity.as_u32(), slow_fn);
                    } else {
                        let idv = b.ins().iconst(types::I32, identity.as_u32() as i64);
                        call_helper(&mut b, sigs.v_code_u32, slow_fn, &[interp, codep, idv]);
                    }
                } else {
                    let idv = b.ins().iconst(types::I32, identity.as_u32() as i64);
                    let status = call_helper(
                        &mut b,
                        sigs.s_code_u32,
                        helpers::meta_assign_identity_fallible as *const () as usize,
                        &[interp, codep, idv],
                    )?;
                    check_status(&mut b, status);
                }
            }
            OpCode::SetLocal(idx) => {
                let idxv = b.ins().iconst(types::I32, *idx as i64);
                // A slot whose static store facts are clear takes the lean
                // shim (`vm_lean_store_slot`).
                let helper = if super::vm_lean_store_slot::LeanStoreSlot::of(code, *idx as usize)
                    .is_some()
                {
                    helpers::set_local_lean as *const () as usize
                } else {
                    helpers::set_local as *const () as usize
                };
                let status = call_helper(&mut b, sigs.s_code_u32, helper, &[interp, codep, idxv])?;
                check_status(&mut b, status);
            }
            OpCode::SetLocalRaw(idx) => {
                let idxv = b.ins().iconst(types::I32, *idx as i64);
                let status = call_helper(
                    &mut b,
                    sigs.s_code_u32,
                    helpers::set_local_raw as *const () as usize,
                    &[interp, codep, idxv],
                )?;
                check_status(&mut b, status);
            }
            // The fused `$local ~= rhs` (#8695): one shim, like `SetLocal`.
            // The append's own fast path lives in the interpreter handler, so
            // there is nothing to inline here — this exists so a loop that
            // contains one still gets a JIT body at all.
            OpCode::ConcatAssignLocal(slot, seed) => {
                let slotv = b.ins().iconst(types::I32, *slot as i64);
                let helper = if *seed {
                    helpers::concat_assign_local as *const () as usize
                } else {
                    helpers::concat_reassign_local as *const () as usize
                };
                let status = call_helper(&mut b, sigs.s_code_u32, helper, &[interp, codep, slotv])?;
                check_status(&mut b, status);
            }
            OpCode::SetLocalDecl {
                slot,
                explicit_init,
                typechecked,
            } => {
                let slotv = b.ins().iconst(types::I32, *slot as i64);
                // bit 0: explicit initializer; bit 1: already type-checked.
                let flags = i64::from(*explicit_init) | (i64::from(*typechecked) << 1);
                let initv = b.ins().iconst(types::I32, flags);
                let status = call_helper(
                    &mut b,
                    sigs.s_code_u32_u32,
                    helpers::set_local_decl as *const () as usize,
                    &[interp, codep, slotv, initv],
                )?;
                check_status(&mut b, status);
            }
            OpCode::CallFunc { .. } | OpCode::CallFuncNamed { .. } => {
                let opidx = b.ins().iconst(types::I32, i as i64);
                let status = call_helper(
                    &mut b,
                    sigs.s_call,
                    helpers::call_func as *const () as usize,
                    &[interp, codep, opidx, fnsp],
                )?;
                check_status(&mut b, status);
            }
            OpCode::LexImportBuiltinOp { .. } => {
                // While no import set in the process binds an operator
                // (#18211), the op at i + 1 runs as itself: one inline load
                // and branch, no helper call.
                let flag_addr = std::ptr::addr_of!(
                    crate::runtime::lexical_operator_import_flag::OPERATOR_IMPORT_POSSIBLE
                ) as usize;
                let flag_addr = b.ins().iconst(ptr, flag_addr as i64);
                let possible = b.ins().load(
                    types::I32,
                    cranelift_codegen::ir::MemFlagsData::trusted(),
                    flag_addr,
                    0,
                );
                let probe = b.create_block();
                let after = b.create_block();
                b.ins().brif(possible, probe, &[], after, &[]);
                b.switch_to_block(probe);
                let opidx = b.ins().iconst(types::I32, i as i64);
                let status = call_helper(
                    &mut b,
                    sigs.s_call,
                    helpers::lex_import_builtin_op as *const () as usize,
                    &[interp, codep, opidx, fnsp],
                )?;
                // SKIP: the shim ran the operator op at i + 1 itself.
                let skip = b.ins().icmp_imm_u(
                    cranelift_codegen::ir::condcodes::IntCC::Equal,
                    status,
                    super::vm_jit::JIT_STATUS_SKIP as i64,
                );
                let next = b.create_block();
                b.ins().brif(skip, block_at[&(i + 2)], &[], next, &[]);
                b.switch_to_block(next);
                check_status(&mut b, status);
                b.ins().jump(after, &[]);
                b.switch_to_block(after);
            }
            OpCode::ProtectRegion { body_end, end, .. } => {
                // The shim runs the body itself (SKIP: continue at `end`; 0:
                // the ordinary call at `body_end`); the body's own ops are
                // unreachable here.
                let opidx = b.ins().iconst(types::I32, i as i64);
                let status = call_helper(
                    &mut b,
                    sigs.s_call,
                    super::vm_protect_region::protect_region_step as *const () as usize,
                    &[interp, codep, opidx, fnsp],
                )?;
                let skip = b.ins().icmp_imm_u(
                    cranelift_codegen::ir::condcodes::IntCC::Equal,
                    status,
                    super::vm_jit::JIT_STATUS_SKIP as i64,
                );
                let next = b.create_block();
                b.ins()
                    .brif(skip, block_at[&(*end as usize)], &[], next, &[]);
                b.switch_to_block(next);
                check_status(&mut b, status);
                b.ins().jump(block_at[&(*body_end as usize)], &[]);
                open = false;
            }
            op if let Some((body_end, shim)) = super::vm_jit_compound_step::compound_shim(op) => {
                // The shim runs the body itself (SKIP: continue at
                // `body_end`, a target registered by the scan); the body's
                // own ops are unreachable here.
                let opidx = b.ins().iconst(types::I32, i as i64);
                let status = call_helper(&mut b, sigs.s_call, shim, &[interp, codep, opidx, fnsp])?;
                let skip = b.ins().icmp_imm_u(
                    cranelift_codegen::ir::condcodes::IntCC::Equal,
                    status,
                    super::vm_jit::JIT_STATUS_SKIP as i64,
                );
                let next = b.create_block();
                let after = block_at[&body_end];
                b.ins().brif(skip, after, &[], next, &[]);
                b.switch_to_block(next);
                check_status(&mut b, status);
                b.ins().jump(after, &[]);
                open = false;
            }
            OpCode::LexImportCall { .. } | OpCode::LexImportInfix { .. } => {
                let shim = match op {
                    OpCode::LexImportCall { .. } => helpers::lex_import_call as *const () as usize,
                    _ => super::vm_jit_compound_step::lex_import_infix_step as *const () as usize,
                };
                let opidx = b.ins().iconst(types::I32, i as i64);
                let status = call_helper(&mut b, sigs.s_call, shim, &[interp, codep, opidx, fnsp])?;
                // SKIP: the shim ran the op at i + 1 itself; continue at i + 2
                // (a target registered by the pre-pass).
                let skip = b.ins().icmp_imm_u(
                    cranelift_codegen::ir::condcodes::IntCC::Equal,
                    status,
                    super::vm_jit::JIT_STATUS_SKIP as i64,
                );
                let next = b.create_block();
                b.ins().brif(skip, block_at[&(i + 2)], &[], next, &[]);
                b.switch_to_block(next);
                check_status(&mut b, status);
            }
            OpCode::CallMethod { .. } | OpCode::CallMethodMut { .. } if arms.contains_key(&i) => {
                let (helper, arm) = arms[&i];
                let opidx = b.ins().iconst(types::I32, i as i64);
                let arm = b.ins().iconst(ptr, arm as i64);
                let status =
                    call_helper(&mut b, sigs.s_call, helper, &[interp, codep, opidx, arm])?;
                check_status(&mut b, status);
            }
            OpCode::CallMethod { .. } | OpCode::CallMethodMut { .. } => {
                let f = if matches!(op, OpCode::CallMethod { .. }) {
                    helpers::call_method as *const () as usize
                } else {
                    helpers::call_method_mut as *const () as usize
                };
                let opidx = b.ins().iconst(types::I32, i as i64);
                let status = call_helper(&mut b, sigs.s_code_u32, f, &[interp, codep, opidx])?;
                check_status(&mut b, status);
            }
            OpCode::Return => {
                // OK status = a rebound `&return` ran and execution falls
                // through; otherwise the parked return signal exits the
                // native body via the status check. The shim needs the chunk
                // for the EVAL-context return target (ADR-0037 Slice 4).
                let opidx = b.ins().iconst(types::I32, i as i64);
                let status = call_helper(
                    &mut b,
                    sigs.s_code_u32,
                    helpers::ret as *const () as usize,
                    &[interp, codep, opidx],
                )?;
                check_status(&mut b, status);
            }
            OpCode::Jump(t) => {
                let t = *t as usize;
                if t <= i {
                    // Backedge: poll the shared VM network so a native loop
                    // keeps participating in cooperative STW and future
                    // profiler consumers (ADR-0004 §2.4, ADR-0106 §5).
                    let _ = emit_safepoint(&mut b, safepoint_fn, i as u32);
                }
                b.ins().jump(block_at[&t], &[]);
                open = false;
            }
            OpCode::JumpIfFalse(t) if tier_b.is_some() => {
                let tb = tier_b.as_ref().unwrap();
                let t = *t as usize;
                tb.emit_jump_if_false(
                    &mut b,
                    block_at[&t],
                    t <= i,
                    i as u32,
                    safepoint_fn,
                    helpers::mark_failure_top as *const () as usize,
                    helpers::jump_if_false_cond as *const () as usize,
                );
            }
            OpCode::JumpIfTrue(t) if tier_b.is_some() => {
                let tb = tier_b.as_ref().unwrap();
                let t = *t as usize;
                tb.emit_jump_if_true(
                    &mut b,
                    block_at[&t],
                    t <= i,
                    i as u32,
                    safepoint_fn,
                    helpers::jump_if_true_cond as *const () as usize,
                );
            }
            OpCode::JumpIfNotNil(t) => {
                // `//`'s condition shim answers with a status, because a
                // `Proxy` operand's FETCH can throw (#19611): `JIT_STATUS_TAKEN`
                // branches, `JIT_STATUS_OK` falls through, anything else is an
                // error status the function returns.
                let t = *t as usize;
                let status = call_helper(
                    &mut b,
                    sigs.s1,
                    helpers::jump_if_not_nil_cond as *const () as usize,
                    &[interp],
                )?;
                let taken = b.ins().icmp_imm_u(
                    cranelift_codegen::ir::condcodes::IntCC::Equal,
                    status,
                    super::vm_jit::JIT_STATUS_TAKEN as i64,
                );
                let fall = b.create_block();
                if t <= i {
                    let poll = b.create_block();
                    b.ins().brif(taken, poll, &[], fall, &[]);
                    b.switch_to_block(poll);
                    let _ = emit_safepoint(&mut b, safepoint_fn, i as u32);
                    b.ins().jump(block_at[&t], &[]);
                } else {
                    b.ins().brif(taken, block_at[&t], &[], fall, &[]);
                }
                b.switch_to_block(fall);
                check_status(&mut b, status);
            }
            OpCode::JumpIfFalse(t) | OpCode::JumpIfTrue(t) => {
                // Conditional branch: the cond helper answers whether the jump
                // must be taken, or the error the tested value's `Bool` raised
                // (JumpIfFalse pops the tested value; JumpIfTrue peeks,
                // mirroring their interpreter arms).
                let cond_fn = match op {
                    OpCode::JumpIfFalse(_) => helpers::jump_if_false_cond as *const () as usize,
                    _ => helpers::jump_if_true_cond as *const () as usize,
                };
                let t = *t as usize;
                let status = call_helper(&mut b, sigs.s1, cond_fn, &[interp])?;
                let next = b.create_block();
                let poll = (t <= i).then(|| b.create_block());
                super::vm_jit_tier_b_flow::branch_on_cond_status(
                    &mut b,
                    status,
                    poll.unwrap_or(block_at[&t]),
                    next,
                );
                if let Some(poll) = poll {
                    b.switch_to_block(poll);
                    let _ = emit_safepoint(&mut b, safepoint_fn, i as u32);
                    b.ins().jump(block_at[&t], &[]);
                }
                b.switch_to_block(next);
            }
            OpCode::StateVarInitGuard(_, jump_to)
                if (*jump_to as usize) > i && block_at.contains_key(&(*jump_to as usize + 1)) =>
            {
                // A forward guard with a block after its `StateVarInit`: the
                // three-way form. The cond helper returns 2 to jump past the
                // `StateVarInit` (its steady state, done by the helper), 1 to
                // jump to it (the NIL placeholder pushed), 0 to fall through
                // and run the initializer (#7573).
                let opidx = b.ins().iconst(types::I32, i as i64);
                let cond = call_helper(
                    &mut b,
                    sigs.s_code_u32,
                    helpers::state_var_init_guard_cond3 as *const () as usize,
                    &[interp, codep, opidx],
                )?;
                let t = *jump_to as usize;
                let past = b.ins().icmp_imm_u(
                    IntCC::Equal,
                    cond,
                    i64::from(super::vm_call_site_ops::GUARD_PAST_INIT),
                );
                let not_past = b.create_block();
                b.ins().brif(past, block_at[&(t + 1)], &[], not_past, &[]);
                b.switch_to_block(not_past);
                let next = b.create_block();
                b.ins().brif(cond, block_at[&t], &[], next, &[]);
                b.switch_to_block(next);
            }
            OpCode::StateVarInitGuard(_, jump_to) => {
                // Conditional branch keyed on `state`-var init-once status
                // (the opcode's own `key_idx`, not a stack value): the cond
                // helper returns 1 when the jump must be taken (already
                // initialized -- it also pushes the NIL placeholder the
                // interpreter arm pushes on that path), 0 to fall through
                // and run the initializer.
                let opidx = b.ins().iconst(types::I32, i as i64);
                let cond = call_helper(
                    &mut b,
                    sigs.s_code_u32,
                    helpers::state_var_init_guard_cond as *const () as usize,
                    &[interp, codep, opidx],
                )?;
                let t = *jump_to as usize;
                let next = b.create_block();
                if t <= i {
                    let poll = b.create_block();
                    b.ins().brif(cond, poll, &[], next, &[]);
                    b.switch_to_block(poll);
                    let _ = emit_safepoint(&mut b, safepoint_fn, i as u32);
                    b.ins().jump(block_at[&t], &[]);
                } else {
                    b.ins().brif(cond, block_at[&t], &[], next, &[]);
                }
                b.switch_to_block(next);
            }
            op => {
                // Tier B inline `nqp::*_i`. Which op a site means is settled at
                // bytecode-compile time (the opcode carries a dense registry
                // index, not a callee string), so the whitelist is resolved
                // here, once per JIT compilation, rather than per execution.
                if let Some(tb) = &tier_b
                    && let Some(pending_line) = tb.lay.pending_line_tag
                    && let OpCode::NqpOp { id, arity: 2 } = op
                    && let Some(nqp_op) =
                        crate::runtime::nqp_pure::pure_op(*id).and_then(NqpIntOp::from_pure)
                {
                    tb.emit_nqp_int_binop(
                        &mut b,
                        nqp_op,
                        pending_line,
                        sigs.s_call,
                        helpers::step as *const () as usize,
                        i as u32,
                        fnsp,
                    );
                } else if let Some(f) = noarg_shim(op) {
                    // Dedicated payload-free shim (arith / compare).
                    let status = call_helper(&mut b, sigs.s1, f, &[interp])?;
                    check_status(&mut b, status);
                } else if let Some((slot, _)) =
                    super::vm_jit_native_int_step::native_int_step_operands(op)
                    && code.native_int_step_slot(slot as usize)
                {
                    // A `++`/`--` of a proven `my int` local (ADR-18357): the
                    // narrow arm without the interpreter dispatch. A statement
                    // `$i++;` fuses its `SinkPop`: nothing is pushed to pop.
                    let sunk = super::vm_jit_native_int_step::sunk_step_at(code, i, end)
                        && !block_at.contains_key(&(i + 1));
                    let helper = if sunk {
                        super::vm_jit_native_int_step::native_int_step_sunk as *const () as usize
                    } else {
                        super::vm_jit_native_int_step::native_int_step as *const () as usize
                    };
                    let opidx = b.ins().iconst(types::I32, i as i64);
                    let status =
                        call_helper(&mut b, sigs.s_call, helper, &[interp, codep, opidx, fnsp])?;
                    check_status(&mut b, status);
                    fused_next = sunk;
                } else if super::vm_jit_element_step::sunk_element_store_at(code, i, end)
                    && !block_at.contains_key(&(i + 1))
                {
                    // An element store statement and its sink, as one shim.
                    let opidx = b.ins().iconst(types::I32, i as i64);
                    let status = call_helper(
                        &mut b,
                        sigs.s_call,
                        super::vm_jit_element_step::element_store_sunk as *const () as usize,
                        &[interp, codep, opidx, fnsp],
                    )?;
                    check_status(&mut b, status);
                    fused_next = true;
                } else if matches!(op, OpCode::GetBareWord(..)) {
                    // A bare word: its site memo's hit without the
                    // interpreter dispatch, else the generic op.
                    let opidx = b.ins().iconst(types::I32, i as i64);
                    let status = call_helper(
                        &mut b,
                        sigs.s_call,
                        super::vm_jit_bareword_step::bareword_step as *const () as usize,
                        &[interp, codep, opidx, fnsp],
                    )?;
                    check_status(&mut b, status);
                } else if code.set_var_dynamic_is_inert(op) {
                    // A lean anonymous `state $`'s declaration: nothing to
                    // emit (`CompiledCode::set_var_dynamic_is_inert`).
                } else if matches!(op, OpCode::SetVarDynamic { .. }) {
                    // A `my` declaration's binding step: its body without the
                    // interpreter dispatch.
                    let opidx = b.ins().iconst(types::I32, i as i64);
                    let status = call_helper(
                        &mut b,
                        sigs.s_call,
                        super::vm_jit_set_var_dynamic_step::set_var_dynamic_step as *const ()
                            as usize,
                        &[interp, codep, opidx, fnsp],
                    )?;
                    check_status(&mut b, status);
                } else if matches!(op, OpCode::StateVarInit(..)) {
                    // A `state` declaration's init/load step: its body
                    // without the interpreter dispatch (#7573).
                    let opidx = b.ins().iconst(types::I32, i as i64);
                    let status = call_helper(
                        &mut b,
                        sigs.s_call,
                        super::vm_jit_state_init_step::state_var_init_step as *const () as usize,
                        &[interp, codep, opidx, fnsp],
                    )?;
                    check_status(&mut b, status);
                } else if matches!(op, OpCode::StringConcat(_)) {
                    // A string interpolation: the op's body without the
                    // interpreter dispatch.
                    let opidx = b.ins().iconst(types::I32, i as i64);
                    let status = call_helper(
                        &mut b,
                        sigs.s_call,
                        super::vm_jit_concat_step::concat_step as *const () as usize,
                        &[interp, codep, opidx, fnsp],
                    )?;
                    check_status(&mut b, status);
                } else if matches!(
                    op,
                    OpCode::StrEqLocalConst { .. } | OpCode::StrCmpLocals { .. }
                ) {
                    // A fused `$local eq 'lit'` or `$a lt $b`: its narrow arm
                    // without the interpreter dispatch (ADR-18357 D1), else
                    // the generic op.
                    let shim = if matches!(op, OpCode::StrCmpLocals { .. }) {
                        super::vm_jit_str_eq_step::str_cmp_locals_step as *const () as usize
                    } else {
                        super::vm_jit_str_eq_step::str_eq_local_const_step as *const () as usize
                    };
                    let opidx = b.ins().iconst(types::I32, i as i64);
                    let status =
                        call_helper(&mut b, sigs.s_call, shim, &[interp, codep, opidx, fnsp])?;
                    check_status(&mut b, status);
                } else if super::vm_jit_element_step::is_element_step_op(op) {
                    // An element read or store: its fast lane without the
                    // interpreter dispatch (#19286), else the generic op.
                    let opidx = b.ins().iconst(types::I32, i as i64);
                    let status = call_helper(
                        &mut b,
                        sigs.s_call,
                        super::vm_jit_element_step::element_step as *const () as usize,
                        &[interp, codep, opidx, fnsp],
                    )?;
                    check_status(&mut b, status);
                } else if step_supported(op) {
                    // Generic straight-line step: one interpreter dispatch.
                    let opidx = b.ins().iconst(types::I32, i as i64);
                    let status = call_helper(
                        &mut b,
                        sigs.s_call,
                        helpers::step as *const () as usize,
                        &[interp, codep, opidx, fnsp],
                    )?;
                    check_status(&mut b, status);
                } else {
                    // The support scan rejected everything else.
                    unreachable!("unsupported opcode reached JIT emission")
                }
            }
        }
    }
    if let Some(statep) = statep {
        // A loop driver: the end of the body is the loop's back-edge.
        // `advance` ends the iteration and binds the next item (OK), or
        // reports the range exhausted (`LOOP_DONE`, returned as OK) or a
        // parked panic; then the back-edge poll and the next iteration.
        let latch = b.create_block();
        if open {
            b.ins().jump(latch, &[]);
        }
        if let Some(&blk) = block_at.get(&end) {
            b.switch_to_block(blk);
            b.ins().jump(latch, &[]);
        }
        b.switch_to_block(latch);
        let advance = if while_body.is_some() {
            super::vm_jit_while_driver::while_advance as *const () as usize
        } else {
            super::vm_jit_loop_driver::advance as *const () as usize
        };
        let status = call_helper(&mut b, sigs.s1_ptr, advance, &[interp, statep])?;
        let exit = b.create_block();
        let next = b.create_block();
        b.ins().brif(status, exit, &[], next, &[]);
        b.switch_to_block(exit);
        // A condition loop's driver hands every status back as it is: its
        // caller tells `LOOP_DONE` from a yield and an error.
        if while_body.is_some() {
            b.ins().return_(&[status]);
            b.switch_to_block(next);
            // The back-edge's own site is the body's last op, as for the
            // interpreter's back-edge poll: an armed profiler records that
            // line here and the condition's line at the head block's hook,
            // so the condition line is counted once per iteration.
            emit_safepoint(&mut b, safepoint_fn, (end - 1) as u32);
            b.ins().jump(block_at[&start], &[]);
        } else {
            let done = b.ins().icmp_imm_u(
                IntCC::Equal,
                status,
                super::vm_jit_loop_driver::LOOP_DONE as i64,
            );
            let zero = b.ins().iconst(types::I32, 0);
            let ret = b.ins().select(done, zero, status);
            b.ins().return_(&[ret]);
            b.switch_to_block(next);
            emit_safepoint(&mut b, safepoint_fn, start as u32);
            b.ins().jump(block_at[&start], &[]);
        }
    } else {
        // Fall off the end of the chunk: OK status (result is on the stack).
        if open {
            let zero = b.ins().iconst(types::I32, 0);
            b.ins().return_(&[zero]);
        }
        // A jump target one past the range's last opcode is a normal
        // fall-through exit (`end == code.ops.len()` for a whole chunk).
        if let Some(&blk) = block_at.get(&end) {
            b.switch_to_block(blk);
            let zero = b.ins().iconst(types::I32, 0);
            b.ins().return_(&[zero]);
        }
    }
    b.seal_all_blocks();
    b.finalize(frontend_config);

    engine.fn_counter += 1;
    let name = match tier {
        Tier::Speed => format!("mutsu_jit_{}", engine.fn_counter),
        Tier::Fast => format!("mutsu_jit_fast_{}", engine.fn_counter),
    };
    let module = &mut engine.module;
    let id = module
        .declare_function(&name, Linkage::Local, &ctx.func.signature)
        .ok()?;
    super::vm_jit_dump::before_define(dump, &name, code, start, end, &mut ctx);
    super::vm_jit_verify::define_function_checked(module, id, &mut ctx, "bytecode JIT")?;
    let code_len = super::vm_jit_dump::after_define(dump, &name, &ctx);
    module.clear_context(&mut ctx);
    module.finalize_definitions().ok()?;
    let addr = module.get_finalized_function(id);
    super::vm_jit_dump::after_finalize(dump, &name, addr, code_len);
    Some(addr)
}
