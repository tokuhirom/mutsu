//! Loop kernels: Cranelift lowering (ADR-19288 D5).
//!
//! A typed region (`vm_loop_kernel_types`) becomes one native function
//! `extern "C" fn(ctx: *mut LoopCtx, buf: *mut u64) -> u32` that runs the
//! whole loop over machine words. `buf` carries the state in and out:
//!
//! | word | in | out (status 0, done) | out (status 1, bailed) |
//! |---|---|---|---|
//! | 0 | the first counter value (`for`) | the counter past the end | the counter of the iteration that bailed |
//! | 1 | 0 | iterations run | iterations completed |
//! | 2.. | each carried slot | its final value | its value at the start of the bailed iteration |
//! | then | - | each declaration's final value | - |
//!
//! A bail (an overflowing `+`/`-`/`*`, a zero divisor, `MIN div -1`) returns
//! the state as it was when the iteration began, so the driver reruns that
//! iteration generically from its start. Nothing is resumed mid-iteration.
//! Every back-edge counts down to the ordinary safepoint poll; a kernel frame
//! holds no `Value`.

use super::vm_jit_compile::with_engine;
use super::vm_loop_kernel_emit::Em;
use super::vm_loop_kernel_types::{K, ListKind, LoopShape, LoopVar};
use super::vm_loop_kernel_typing::Typed;
use super::*;
use crate::opcode::kernel_slot::SlotKind;

use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{AbiParam, InstBuilder, MemFlagsData, types};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext, Variable};
use cranelift_module::{Linkage, Module};

/// Back-edges between two runs of the ordinary safepoint poll.
pub(super) const LOOP_POLL_EVERY: u32 = 4096;

/// The most sub calls one loop kernel makes (its callee table's size).
pub(super) const MAX_CALLS: usize = 8;

/// Per-run state of a loop kernel.
#[repr(C)]
pub(super) struct LoopCtx {
    /// Back-edges left before the next poll.
    pub(super) poll: u32,
    /// 1 when the range's end is inclusive.
    pub(super) inclusive: u32,
    /// The range's end.
    pub(super) end: i64,
    /// The context every sub kernel the loop calls runs with.
    pub(super) kctx: super::vm_kernel_compile::KernelCtx,
    /// Each call's sub-kernel entry, resolved at entry.
    pub(super) callees: [usize; MAX_CALLS],
    /// The interpreter and the code the element helpers act on
    /// (`vm_kernel_elem`); set by the entry for the length of the run.
    pub(super) interp: *mut Interpreter,
    pub(super) code: *const CompiledCode,
    /// An `Int` list loop's items (`ListKind::Int`), each a plain `Int`,
    /// indexed by the counter; null otherwise.
    pub(super) list: *const i64,
    /// A `Str` list loop's items (`ListKind::Str`), read in place by the hash
    /// helpers at the counter; null otherwise.
    pub(super) items: *const Value,
    /// The arrays the region only reads, resolved at entry
    /// (`vm_kernel_elem::kernel_elem_view`); the array read helpers index them
    /// instead of resolving the slot per access.
    pub(super) elem_views: [super::vm_kernel_elem::ElemView; super::vm_kernel_elem::ELEM_VIEWS],
    /// The arrays the region stores into, and those it reads while other
    /// threads exist, resolved at entry
    /// (`vm_kernel_elem_store::StoreTable`); the array helpers go through it
    /// instead of resolving the slot per access.
    pub(super) elem_stores: super::vm_kernel_elem_store::StoreTable,
    /// The back-edges between two polls.
    pub(super) poll_every: u32,
    /// The buffer of the append-only `Str` slot the run is appending to,
    /// moved out of the slot for the run (`vm_kernel_str`, ADR-19681 D6).
    /// Every exit, poll and general-path append puts it back.
    pub(super) str_held: super::vm_kernel_str::HeldStr,
    /// What the inlined calls on carried objects were resolved under, which
    /// each of their reads re-checks (`vm_loop_kernel_obj`, ADR-22416 D5).
    pub(super) obj_guard: super::vm_loop_kernel_obj::ObjGuard,
    /// The `Str` value lanes of the run (`vm_kernel_strv`, ADR-22513).
    pub(super) strv: super::vm_kernel_strv::StrLanes,
    /// The inlined calls the kernel was compiled with, whose `Str`
    /// constants a `~` reads (ADR-22513 D3).
    pub(super) objs: *const crate::opcode::kernel_slot::ObjPrograms,
    /// One bit per `$t := @a` bind of the region that already ran in this
    /// run (`vm_loop_kernel_bind`).
    pub(super) binds_done: u64,
    /// The pushes and counts of the current iteration, which a bail takes back
    /// (`vm_loop_kernel_undo`).
    pub(super) undo: super::vm_loop_kernel_undo::UndoLog,
    /// Where each free scalar's word is (`vm_loop_kernel_free_read`),
    /// resolved at entry and fixed for the run.
    pub(super) free_words: super::vm_loop_kernel_free_read::FreeWords,
}

pub(super) const CTX_POLL: i32 = 0;
const CTX_INCLUSIVE: i32 = 4;
const CTX_END: i32 = 8;
const CTX_LIST: i32 = std::mem::offset_of!(LoopCtx, list) as i32;

extern "C" fn loop_poll(ctx: *mut LoopCtx) {
    // SAFETY: `ctx` is the `LoopCtx` the entry point passed in, live on its
    // Rust frame for the whole native run.
    // A poll is the one point in a run where anything but the region runs,
    // so a `Str` buffer the run holds goes back into its slot first
    // (ADR-19681 D6); the next append takes it out again.
    unsafe {
        (*ctx).poll = (*ctx).poll_every;
        // No thread stops at a safepoint with a container guard held.
        (*ctx).elem_stores.release();
        (*ctx).str_held.put_back(&mut *(*ctx).interp);
    }
    crate::vm::vm_poll::poll(crate::gc::SafepointKind::Backedge, 0);
    // SAFETY: as above.
    unsafe {
        if (*(*ctx).interp).control.is_halted() {
            (*ctx).poll = 0;
        }
    }
}

/// The buffer words a slot of kind `k` takes: a `Rat` two (ADR-22521 D1).
pub(super) fn words(k: SlotKind) -> usize {
    if k == SlotKind::Rat { 2 } else { 1 }
}

/// The word offset of each of `kinds` laid out one after another from `base`.
pub(super) fn word_offsets(base: usize, kinds: impl Iterator<Item = SlotKind>) -> Vec<usize> {
    let mut at = base;
    kinds
        .map(|k| {
            let o = at;
            at += words(k);
            o
        })
        .collect()
}

/// A zero of kind `k`, a variable's initial value.
fn zero(b: &mut FunctionBuilder, k: SlotKind) -> cranelift_codegen::ir::Value {
    match k {
        SlotKind::Num => b.ins().f64const(0.0),
        SlotKind::Rat => {
            let z = b.ins().iconst(types::I64, 0);
            b.ins().iconcat(z, z)
        }
        _ => b.ins().iconst(types::I64, 0),
    }
}

/// Load the slot of kind `k` at word `w` of `buf`.
fn load_word(
    b: &mut FunctionBuilder,
    k: SlotKind,
    buf: cranelift_codegen::ir::Value,
    w: usize,
) -> cranelift_codegen::ir::Value {
    let mf = MemFlagsData::trusted();
    if k == SlotKind::Rat {
        let n = b.ins().load(types::I64, mf, buf, 8 * w as i32);
        let d = b.ins().load(types::I64, mf, buf, 8 * (w as i32 + 1));
        b.ins().iconcat(n, d)
    } else {
        b.ins().load(ty(k), mf, buf, 8 * w as i32)
    }
}

/// Store `v`, a slot of kind `k`, at word `w` of `buf`.
fn store_word(
    b: &mut FunctionBuilder,
    k: SlotKind,
    v: cranelift_codegen::ir::Value,
    buf: cranelift_codegen::ir::Value,
    w: usize,
) {
    let mf = MemFlagsData::trusted();
    if k == SlotKind::Rat {
        let (n, d) = b.ins().isplit(v);
        b.ins().store(mf, n, buf, 8 * w as i32);
        b.ins().store(mf, d, buf, 8 * (w as i32 + 1));
    } else {
        b.ins().store(mf, v, buf, 8 * w as i32);
    }
}

fn ty(k: SlotKind) -> types::Type {
    match k {
        SlotKind::Int | SlotKind::StrLen | SlotKind::Obj | SlotKind::Str | SlotKind::Val => {
            types::I64
        }
        SlotKind::Num => types::F64,
        SlotKind::Rat => types::I128,
    }
}

/// Compile the typed region. `None` declines.
pub(super) fn compile(
    code: &CompiledCode,
    shape: &LoopShape,
    carried: &[(u32, SlotKind)],
    elem_reads: &[super::vm_loop_kernel_types::ElemRead],
    typed: &Typed,
) -> Option<usize> {
    with_engine(|module, n| build(module, n, code, shape, carried, elem_reads, typed))
}

fn build(
    module: &mut cranelift_jit::JITModule,
    n: u64,
    code: &CompiledCode,
    shape: &LoopShape,
    carried: &[(u32, SlotKind)],
    elem_reads: &[super::vm_loop_kernel_types::ElemRead],
    typed: &Typed,
) -> Option<usize> {
    let frontend_config = module.target_config();
    let ptr = frontend_config.pointer_type();
    let mut ctx = module.make_context();
    ctx.func.signature.params.push(AbiParam::new(ptr));
    ctx.func.signature.params.push(AbiParam::new(ptr));
    ctx.func.signature.returns.push(AbiParam::new(types::I32));
    let mut fb_ctx = FunctionBuilderContext::new();
    let mut b = FunctionBuilder::new(&mut ctx.func, &mut fb_ctx);
    let mut poll_sig = cranelift_codegen::ir::Signature::new(module.isa().default_call_conv());
    poll_sig.params.push(AbiParam::new(ptr));
    let poll_sig = b.import_signature(poll_sig);
    let call_sigs: Vec<_> = (0..=super::vm_kernel_compile::MAX_KERNEL_PARAMS)
        .map(|n| {
            let mut sig = cranelift_codegen::ir::Signature::new(module.isa().default_call_conv());
            sig.params.push(AbiParam::new(ptr));
            for _ in 0..n {
                sig.params.push(AbiParam::new(types::I64));
            }
            sig.returns.push(AbiParam::new(types::I64));
            b.import_signature(sig)
        })
        .collect();
    let elem_sig = |b: &mut FunctionBuilder, value: types::Type| {
        let mut sig = cranelift_codegen::ir::Signature::new(module.isa().default_call_conv());
        for t in [ptr, ptr, types::I32, types::I64, value] {
            sig.params.push(AbiParam::new(t));
        }
        sig.returns.push(AbiParam::new(types::I32));
        b.import_signature(sig)
    };
    let elem = super::vm_loop_kernel_emit_elem::ElemSigs {
        str_push: {
            let mut sig = cranelift_codegen::ir::Signature::new(module.isa().default_call_conv());
            for t in [ptr, ptr, types::I32, types::I64, types::I64] {
                sig.params.push(AbiParam::new(t));
            }
            sig.returns.push(AbiParam::new(types::I64));
            b.import_signature(sig)
        },
        read: elem_sig(&mut b, ptr),
        store_int: elem_sig(&mut b, types::I64),
        store_num: elem_sig(&mut b, types::F64),
        read2: {
            let mut sig = cranelift_codegen::ir::Signature::new(module.isa().default_call_conv());
            for t in [ptr, ptr, types::I32, types::I64, types::I64, ptr] {
                sig.params.push(AbiParam::new(t));
            }
            sig.returns.push(AbiParam::new(types::I32));
            b.import_signature(sig)
        },
        read_prefixed: {
            let mut sig = cranelift_codegen::ir::Signature::new(module.isa().default_call_conv());
            for t in [ptr, ptr, types::I32, types::I32, types::I64, ptr] {
                sig.params.push(AbiParam::new(t));
            }
            sig.returns.push(AbiParam::new(types::I32));
            b.import_signature(sig)
        },
        store_prefixed_int: {
            let mut sig = cranelift_codegen::ir::Signature::new(module.isa().default_call_conv());
            for t in [ptr, ptr, types::I32, types::I32, types::I64, types::I64] {
                sig.params.push(AbiParam::new(t));
            }
            sig.returns.push(AbiParam::new(types::I32));
            b.import_signature(sig)
        },
        store_prefixed_num: {
            let mut sig = cranelift_codegen::ir::Signature::new(module.isa().default_call_conv());
            for t in [ptr, ptr, types::I32, types::I32, types::I64, types::F64] {
                sig.params.push(AbiParam::new(t));
            }
            sig.returns.push(AbiParam::new(types::I32));
            b.import_signature(sig)
        },
        incdec_item: {
            let mut sig = cranelift_codegen::ir::Signature::new(module.isa().default_call_conv());
            for t in [ptr, ptr, types::I32, ptr, types::I64, types::I32] {
                sig.params.push(AbiParam::new(t));
            }
            sig.returns.push(AbiParam::new(types::I32));
            b.import_signature(sig)
        },
        incdec_int: {
            let mut sig = cranelift_codegen::ir::Signature::new(module.isa().default_call_conv());
            for t in [ptr, ptr, types::I32, types::I64, types::I32] {
                sig.params.push(AbiParam::new(t));
            }
            sig.returns.push(AbiParam::new(types::I32));
            b.import_signature(sig)
        },
        store_item: {
            let mut sig = cranelift_codegen::ir::Signature::new(module.isa().default_call_conv());
            for t in [
                ptr,
                ptr,
                types::I32,
                ptr,
                types::I64,
                types::I64,
                types::I32,
            ] {
                sig.params.push(AbiParam::new(t));
            }
            sig.returns.push(AbiParam::new(types::I32));
            b.import_signature(sig)
        },
        items_offset: std::mem::offset_of!(LoopCtx, items) as i32,
        interp_offset: std::mem::offset_of!(LoopCtx, interp) as i32,
        code_offset: std::mem::offset_of!(LoopCtx, code) as i32,
        views_offset: std::mem::offset_of!(LoopCtx, elem_views) as i32,
        store_table_offset: std::mem::offset_of!(LoopCtx, elem_stores) as i32,
        undo_offset: std::mem::offset_of!(LoopCtx, undo) as i32,
    };
    let rat_sig = {
        let mut sig = cranelift_codegen::ir::Signature::new(module.isa().default_call_conv());
        sig.params.push(AbiParam::new(types::I32));
        for _ in 0..4 {
            sig.params.push(AbiParam::new(types::I64));
        }
        sig.params.push(AbiParam::new(ptr));
        sig.returns.push(AbiParam::new(types::I32));
        b.import_signature(sig)
    };
    let mf = MemFlagsData::trusted();

    let entry = b.create_block();
    b.append_block_params_for_function_params(entry);
    b.switch_to_block(entry);
    let ctxp = b.block_params(entry)[0];
    let buf = b.block_params(entry)[1];

    let counter = b.declare_var(types::I64);
    let iters = b.declare_var(types::I64);
    let w0 = b.ins().load(types::I64, mf, buf, 0);
    b.def_var(counter, w0);
    let zero_w = b.ins().iconst(types::I64, 0);
    b.def_var(iters, zero_w);

    let mut vars: std::collections::BTreeMap<u32, (Variable, SlotKind)> = Default::default();
    for (&slot, &k) in &typed.slot_kind {
        let v = b.declare_var(ty(k));
        let init = zero(&mut b, k);
        b.def_var(v, init);
        vars.insert(slot, (v, k));
    }
    // An alias bind's target reads its source's lane (#22399).
    for &(t, src) in &typed.aliases {
        let lane = *vars.get(&src)?;
        vars.insert(t, lane);
    }
    // The lanes of each scalar-replaced object (ADR-22416 D2).
    let mut virt_vars: std::collections::BTreeMap<u32, Vec<(Variable, K)>> = Default::default();
    for (&slot, kinds) in &typed.virt_lanes {
        let mut lanes = Vec::with_capacity(kinds.len());
        for &k in kinds {
            let v = b.declare_var(ty(k));
            let init = if k == SlotKind::Num {
                b.ins().f64const(0.0)
            } else {
                b.ins().iconst(types::I64, 0)
            };
            b.def_var(v, init);
            lanes.push((v, K::of(k)));
        }
        virt_vars.insert(slot, lanes);
    }
    // Carried slots in, after the two counter words.
    let carried_at = word_offsets(2, carried.iter().map(|c| c.1));
    for ((slot, k), &at) in carried.iter().zip(&carried_at) {
        let w = load_word(&mut b, *k, buf, at);
        b.def_var(vars.get(slot)?.0, w);
    }
    // Snapshots of the counter and the carried slots at the iteration start.
    let snap_counter = b.declare_var(types::I64);
    let snaps: Vec<Variable> = carried.iter().map(|(_, k)| b.declare_var(ty(*k))).collect();
    // The run's poll countdown and range bounds, read once: nothing but this
    // run changes them, and `loop_poll` resets the countdown it hands back.
    let poll_left = b.declare_var(types::I32);
    let left = b.ins().load(types::I32, mf, ctxp, CTX_POLL);
    b.def_var(poll_left, left);
    let range_end = b.ins().load(types::I64, mf, ctxp, CTX_END);
    let range_incl = b.ins().load(types::I32, mf, ctxp, CTX_INCLUSIVE);
    let cmp_memo = super::vm_loop_kernel_strv_cmp::cmp_memo(&mut b, code, shape, &typed.strv);
    let nqp_writes =
        super::vm_loop_kernel_nqp_commit::declare_write_vars(&mut b, &typed.objs.writes);
    let nqp_defer = if super::vm_loop_kernel_nqp_commit::defer_writes(code, shape, &typed.objs) {
        super::vm_loop_kernel_nqp_commit::declare_defer_vars(&mut b, typed.objs.writes.len())
    } else {
        Vec::new()
    };
    let nqp_hash_bufs =
        super::vm_loop_kernel_nqp_hash_emit::declare_hash_vars(&mut b, typed.hash.writes.len());
    let val_memo = super::vm_loop_kernel_val::val_memo_ok(&mut b, code, shape, typed);
    let read_memos = super::vm_loop_kernel_obj_memo::read_memos(&mut b, code, shape, typed);
    let header = b.create_block();
    let bail = b.create_block();
    let exit = b.create_block();
    let last = b.create_block();
    b.ins().jump(header, &[]);

    // -- header: snapshot, poll, the loop test --
    b.switch_to_block(header);
    let c = b.use_var(counter);
    b.def_var(snap_counter, c);
    for ((slot, _), snap) in carried.iter().zip(&snaps) {
        let v = b.use_var(vars.get(slot)?.0);
        b.def_var(*snap, v);
    }
    // An `nqp::create` object's lanes at the iteration start: what a bail
    // stores, the last completed iteration's object (ADR-9291 K3).
    let nqp_snaps = super::vm_loop_kernel_nqp_virt::snapshot_lanes(&mut b, typed, &virt_vars)?;
    let mut em = Em {
        b,
        code,
        vars,
        bail,
        bails: typed.bails.clone(),
        call_conv: module.isa().default_call_conv(),
        exits: vec![last],
        var: shape.loop_var(),
        str_var: match (*shape, shape.loop_var()) {
            (
                LoopShape::Range {
                    list: ListKind::Str,
                    ..
                },
                Some(LoopVar::Slot(s)),
            ) => Some(s),
            _ => None,
        },
        counter,
        ctxp,
        poll_sig,
        poll_fn: loop_poll as *const () as usize,
        poll_left,
        ptr,
        callees_offset: std::mem::offset_of!(LoopCtx, callees) as i32,
        kctx_offset: std::mem::offset_of!(LoopCtx, kctx) as i32,
        call_sigs,
        next_call: 0,
        elem_reads: elem_reads.to_vec(),
        elem,
        objs: typed.objs.clone(),
        virt_vars,
        temps: Default::default(),
        rat_sig,
        strv: typed.strv.clone(),
        cmp_memo,
        nqp_writes,
        nqp_defer,
        val_memo,
        read_memos,
        t_hash: typed.hash.clone(),
        nqp_hash_bufs,
        free_reads: typed.free_reads.clone(),
    };
    // A region that logs its steps tells the log which iteration this is.
    let logs = shape.segments().iter().any(|&(start, end, _)| {
        code.ops[start..end]
            .iter()
            .any(super::vm_loop_kernel_undo::op_logs)
    });
    if logs {
        let it = em.b.use_var(iters);
        let at = std::mem::offset_of!(LoopCtx, undo)
            + std::mem::offset_of!(super::vm_loop_kernel_undo::UndoLog, iteration);
        em.b.ins().store(mf, it, ctxp, at as i32);
    }
    // Each iteration starts with an empty store buffer (ADR-9291 K2).
    em.nqp_writes_reset();
    em.nqp_hash_reset();
    // Each iteration starts from the `Str` value slots' current values
    // (ADR-22513 D4).
    if typed.strv.written {
        em.strv_commit();
    }
    em.poll();
    let body_blk = em.b.create_block();
    match *shape {
        LoopShape::Range { var, list, .. } => {
            let i = em.b.use_var(counter);
            let le = em.b.ins().icmp(IntCC::SignedLessThanOrEqual, i, range_end);
            let lt = em.b.ins().icmp(IntCC::SignedLessThan, i, range_end);
            let more = em.b.ins().select(range_incl, le, lt);
            em.b.ins().brif(more, body_blk, &[], exit, &[]);
            em.b.switch_to_block(body_blk);
            match var {
                // A `Str` list's variable is the counter itself, read as the
                // item's index (`K::StrItem`): nothing to load.
                LoopVar::Slot(_) if list == ListKind::Str => {}
                // An `Int` list loop's variable is the item at the counter:
                // the entry checked `0 <= counter < end = len` holds for every
                // index the loop test admits.
                LoopVar::Slot(s) if list == ListKind::Int => {
                    let (v, _) = *em.vars.get(&s)?;
                    let base = em.b.ins().load(ptr, mf, ctxp, CTX_LIST);
                    let off = em.b.ins().ishl_imm_u(i, 3);
                    let addr = em.b.ins().iadd(base, off);
                    let item = em.b.ins().load(types::I64, mf, addr, 0);
                    em.b.def_var(v, item);
                }
                LoopVar::Slot(s) => {
                    let (v, _) = *em.vars.get(&s)?;
                    em.b.def_var(v, i);
                }
                // A list loop always reads its topic through a slot.
                LoopVar::Topic if list != ListKind::No => return None,
                LoopVar::Topic => {}
            }
            let segs = shape.segments();
            em.segment(segs[0].0, segs[0].1, &typed.joins)?;
            // The back-edge: the next integer (overflow past `i64::MAX` bails).
            let i = em.b.use_var(counter);
            let one = em.b.ins().iconst(types::I64, 1);
            let (next, of) = em.b.ins().sadd_overflow(i, one);
            let ok = em.b.ins().icmp_imm_s(IntCC::Equal, of, 0);
            em.guard(ok);
            em.b.def_var(counter, next);
        }
        LoopShape::While { cond, body_end } => {
            let mut left = em.segment(cond.0, cond.1, &typed.joins)?;
            let (v, k) = left.pop()?;
            let t = em.truthy(v, k);
            em.b.ins().brif(t, body_blk, &[], exit, &[]);
            em.b.switch_to_block(body_blk);
            em.segment(cond.1, body_end, &typed.joins)?;
        }
    }
    // The iteration's commit, its last bail point (ADR-9291 §A1.3).
    em.nqp_commit();
    let it = em.b.use_var(iters);
    let it = em.b.ins().iadd_imm_s(it, 1);
    em.b.def_var(iters, it);
    em.b.ins().jump(header, &[]);

    // -- last: the iteration that ran it counts, and commits --
    em.b.switch_to_block(last);
    em.nqp_commit();
    let it = em.b.use_var(iters);
    let it = em.b.ins().iadd_imm_s(it, 1);
    em.b.def_var(iters, it);
    em.b.ins().jump(exit, &[]);

    // -- exit: the final state out --
    em.b.switch_to_block(exit);
    let c = em.b.use_var(counter);
    em.b.ins().store(mf, c, buf, 0);
    let it = em.b.use_var(iters);
    em.b.ins().store(mf, it, buf, 8);
    for ((slot, k), &at) in carried.iter().zip(&carried_at) {
        let v = em.b.use_var(em.vars.get(slot)?.0);
        store_word(&mut em.b, *k, v, buf, at);
    }
    let decls_base = carried_at
        .last()
        .zip(carried.last())
        .map_or(2, |(&at, c)| at + words(c.1));
    let decl_kinds: Vec<SlotKind> = typed
        .decls
        .iter()
        .map(|(_, slot)| em.vars.get(slot).map(|v| v.1))
        .collect::<Option<_>>()?;
    let decls_at = word_offsets(decls_base, decl_kinds.iter().copied());
    for (((_, slot), &k), &at) in typed.decls.iter().zip(&decl_kinds).zip(&decls_at) {
        let v = em.b.use_var(em.vars.get(slot)?.0);
        store_word(&mut em.b, k, v, buf, at);
    }
    // Then each scalar-replaced declaration's lanes, materialized by the entry.
    let mut word = decls_base + decl_kinds.iter().map(|k| words(*k)).sum::<usize>();
    for (_, slot) in &typed.virt_decls {
        for &(var, _) in em.virt_vars.get(slot)?.clone().iter() {
            let v = em.b.use_var(var);
            em.b.ins().store(mf, v, buf, 8 * word as i32);
            word += 1;
        }
    }
    super::vm_loop_kernel_nqp_commit::store_deferred(&mut em.b, &em.nqp_defer, buf);
    let ok = em.b.ins().iconst(types::I32, 0);
    em.b.ins().return_(&[ok]);

    // -- bail: the state at the start of the bailed iteration --
    em.b.switch_to_block(bail);
    let c = em.b.use_var(snap_counter);
    em.b.ins().store(mf, c, buf, 0);
    let it = em.b.use_var(iters);
    em.b.ins().store(mf, it, buf, 8);
    for ((snap, (_, k)), &at) in snaps.iter().zip(carried).zip(&carried_at) {
        let v = em.b.use_var(*snap);
        store_word(&mut em.b, *k, v, buf, at);
    }
    // The `nqp::create` objects' snapshots, where the exit stores lanes.
    let lanes_base = decls_base + decl_kinds.iter().map(|k| words(*k)).sum::<usize>();
    super::vm_loop_kernel_nqp_virt::store_snapshots(&mut em.b, typed, &nqp_snaps, buf, lanes_base);
    super::vm_loop_kernel_nqp_commit::store_deferred(&mut em.b, &em.nqp_defer, buf);
    let one = em.b.ins().iconst(types::I32, 1);
    em.b.ins().return_(&[one]);

    let mut b = em.b;
    b.seal_all_blocks();
    b.finalize(frontend_config);
    let name = format!("mutsu_loop_kernel_{n}");
    let id = module
        .declare_function(&name, Linkage::Local, &ctx.func.signature)
        .ok()?;
    // `MUTSU_JIT_DUMP` covers loop kernels too: the region's ops, the CLIF
    // and the machine code, as for the bytecode JIT.
    let dump = super::vm_jit_dump::mode();
    let (start, end) = shape
        .segments()
        .into_iter()
        .fold((usize::MAX, 0), |(lo, hi), (s, e, _)| {
            (lo.min(s), hi.max(e))
        });
    super::vm_jit_dump::before_define(dump, &name, code, start.min(end), end, &mut ctx);
    super::vm_jit_verify::define_function_checked(module, id, &mut ctx, "loop kernel")?;
    let code_len = super::vm_jit_dump::after_define(dump, &name, &ctx);
    module.clear_context(&mut ctx);
    module.finalize_definitions().ok()?;
    let addr = module.get_finalized_function(id);
    super::vm_jit_dump::after_finalize(dump, &name, addr, code_len);
    Some(addr as usize)
}
