//! The compiler of a native specialized body (`vm_spec_native`, ADR-22989):
//! the blocks, the walk over the ops, and which of them it emits.

use super::vm_method_kernel_value::NumCmp;
use super::vm_spec_body::{MAX_SPEC_LOCALS, SOp, SpecBody};
use super::vm_spec_native::{CTX, ST_EXIT, ST_OFF_END, spec_native_step};
use super::vm_spec_native_callee::emit_inline_call;
use super::vm_spec_native_inline::{InlineSite, accessor_name_ok};
use super::vm_spec_native_ops::Emit;
use super::vm_spec_native_reads::Reads;
use super::vm_spec_native_str::{NativeStrCmp, native_str_cmps};
use super::vm_spec_native_words::Word;
use super::vm_spec_ops::IndexFrom;
use super::*;
use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{AbiParam, Block, InstBuilder, JumpTableData, MemFlagsData, types};
use cranelift_frontend::{FunctionBuilder, FunctionBuilderContext};
use cranelift_module::{Linkage, Module};

/// Lower `spec` (compiled from `body`). `None`: it has an op shape this
/// slice does not lower.
// Cost: O(n) Cranelift work, n = ops.
pub(super) fn lower(spec: &SpecBody, body: &CompiledCode, sites: &[InlineSite]) -> Option<usize> {
    if spec.ops.is_empty() || spec.ops.len() > usize::from(u16::MAX) {
        return None;
    }
    // A body whose ops mostly go back to the executor gains nothing from
    // native control flow and pays a call per op: keep it on the executor.
    let strs = native_str_cmps(spec, body);
    let inline = (0..spec.ops.len())
        .filter(|&i| {
            covered(&strs, i)
                || site_at(sites, i).is_some()
                || emits_inline(&spec.ops[i], spec, body)
        })
        .count();
    if inline * 2 < spec.ops.len() {
        return None;
    }
    let build_with = |sites: &[InlineSite]| {
        super::vm_jit_compile::with_engine(|module, n| {
            build(module, n, (spec, body), (&strs, sites))
        })
    };
    // A callee of a shape the emitter does not take is left a call.
    let built = build_with(sites);
    if built.is_some() {
        super::vm_spec_tier::record_inlined(sites.len());
    }
    if built.is_some() || sites.is_empty() {
        return built;
    }
    if super::vm_spec_tier::spec_tier_why() {
        let callees: Vec<_> = sites.iter().map(|site| &site.spec.ops).collect();
        eprintln!("[mutsu spec-tier] could not inline one of {callees:?}");
    }
    build_with(&[])
}

/// The inlined call at op `i`.
// Cost: O(s), s = inlined calls.
fn site_at(sites: &[InlineSite], i: usize) -> Option<&InlineSite> {
    sites.iter().find(|site| site.at == i)
}

/// Whether op `i` is part of a string comparison `strs` emits.
// Cost: O(1).
fn covered(strs: &[Option<NativeStrCmp>], i: usize) -> bool {
    (i.saturating_sub(2)..=i).any(|at| strs[at].is_some_and(|s| at + s.width > i))
}

/// Whether `build` emits `op` itself (for some operand shapes).
// Cost: O(1).
fn emits_inline(op: &SOp, spec: &SpecBody, body: &CompiledCode) -> bool {
    match *op {
        SOp::Const(idx) => free_const_word(body, idx).is_some(),
        SOp::Param(i) => Emit::param_kind(i, &spec.entry_tuple).is_some(),
        SOp::LocalGet(k) | SOp::LocalSet(k) | SOp::LocalStep(k, _) => {
            usize::from(k) < MAX_SPEC_LOCALS
        }
        SOp::Arith(sym) => matches!(sym, b'+' | b'-' | b'*'),
        SOp::AttrIndex { from, .. } => match from {
            IndexFrom::Local(k) => usize::from(k) < MAX_SPEC_LOCALS,
            IndexFrom::Const(c) => body
                .constants
                .get(usize::from(c))
                .is_some_and(|c| c.as_int().is_some()),
        },
        SOp::LocalMeta(k, _) => usize::from(k) < MAX_SPEC_LOCALS,
        SOp::LitMatch(k, c) => {
            usize::from(k) < MAX_SPEC_LOCALS
                && body
                    .constants
                    .get(usize::from(c))
                    .is_some_and(|c| c.as_int().is_some())
        }
        SOp::Accessor(name, ..) => accessor_name_ok(name),
        SOp::Jump(_)
        | SOp::SelfValue
        | SOp::Attr(_)
        | SOp::Free(_)
        | SOp::Nil
        | SOp::Bool(_)
        | SOp::Dup
        | SOp::Pop
        | SOp::Nip
        | SOp::Decont
        | SOp::DecontResult
        | SOp::Not
        | SOp::NumCmp(_)
        | SOp::PosArg
        | SOp::NoArrayShare
        | SOp::ReplaceBelow(_)
        | SOp::NoSlip
        | SOp::Sink
        | SOp::Unscalar
        | SOp::TypeCheck { .. }
        | SOp::TypeMatch { .. }
        | SOp::MatchNums { .. }
        | SOp::JumpIfFalse(_)
        | SOp::JumpIfTrue(_) => true,
        _ => false,
    }
}

/// The word of constant `idx` when it owns nothing.
// Cost: O(1).
pub(super) fn free_const_word(body: &CompiledCode, idx: u32) -> Option<u64> {
    let word = body.constants.get(idx as usize)?.nanbox_bits();
    crate::value::jit_words::is_refcount_free(word).then_some(word)
}

/// Per op, whether code can enter at it with every operand on the stack: the
/// first op, a jump's target, and the op after a branch or after one that goes
/// (or for an object goes) to the executor.
// Cost: O(n), n = ops.
fn leaders(spec: &SpecBody, body: &CompiledCode, strs: &[Option<NativeStrCmp>]) -> Vec<bool> {
    let ops = &spec.ops;
    let mut leads = vec![false; ops.len()];
    let mut mark = |t: usize| {
        if let Some(l) = leads.get_mut(t) {
            *l = true;
        }
    };
    mark(0);
    for (i, op) in ops.iter().enumerate() {
        match *op {
            SOp::Jump(t) => mark(usize::from(t)),
            SOp::JumpIfFalse(t) | SOp::JumpIfTrue(t) | SOp::JumpIfDefined(t) => {
                mark(usize::from(t));
                mark(i + 1);
            }
            // These go to the executor for an object, which is an ordinary
            // operand of theirs: the ops after it must be found again.
            // (An accessor op goes there for a value that is no such object.)
            SOp::LocalSet(_)
            | SOp::Sink
            | SOp::TypeCheck { .. }
            | SOp::Unscalar
            | SOp::Accessor(..) => mark(i + 1),
            SOp::ForStart { end, .. } => {
                mark(usize::from(end));
                mark(i + 1);
            }
            SOp::Try(t) => {
                if let Some(region) = spec.tries.get(usize::from(t)) {
                    mark(usize::from(region.end_pc));
                }
                mark(i + 1);
            }
            SOp::ForNext { body, .. } => {
                mark(usize::from(body));
                mark(i + 1);
            }
            _ if !covered(strs, i) && !emits_inline(op, spec, body) => mark(i + 1),
            _ => {}
        }
    }
    leads
}

/// The operands `op`, which `emit_op` emits, reads.
// Cost: O(1).
fn operands(op: SOp) -> usize {
    super::vm_spec_body_shape::stack_effect(op).0
}

/// Where the code goes after an emitted op.
pub(super) enum Flow {
    /// On to the op this many further.
    On(usize),
    /// Nowhere: it jumped.
    Ends,
}

/// Emit `op` over the operands `held`, going to `slow` where they are not of
/// a shape it handles. `None`, with nothing emitted that has an effect, when
/// this op always goes there.
// Cost: O(1) Cranelift instructions.
pub(super) fn emit_op(
    e: &Emit,
    b: &mut FunctionBuilder,
    (spec, body): (&SpecBody, &CompiledCode),
    op: SOp,
    (held, slow): (&mut Vec<Word>, Block),
    (next, at): (Block, &dyn Fn(u16) -> Block),
) -> Option<Flow> {
    match op {
        SOp::Jump(t) => {
            e.flush(b, held);
            b.ins().jump(at(t), &[]);
            return Some(Flow::Ends);
        }
        SOp::Nil => held.push(Word::Free(Emit::word(b, Value::NIL.nanbox_bits()))),
        SOp::Bool(t) => held.push(Word::Bool(b.ins().iconst(types::I8, i64::from(t)))),
        SOp::Const(idx) => held.push(const_word(b, body, idx)?),
        SOp::LocalGet(k) => held.push(e.local_get(b, k)),
        SOp::LocalMeta(k, seed) => held.push(e.local_meta(b, (k, seed), slow)),
        SOp::LocalSet(k) => {
            e.local_set(b, k, *held.last()?, slow);
            held.pop();
        }
        // An `Int` that stays in the small range; any other value is the
        // executor's.
        SOp::LocalStep(k, up) => {
            let x = e.local_int(b, k, slow);
            let one = Word::Int(b.ins().iconst(types::I64, 1));
            let sym = if up { b'+' } else { b'-' };
            let r = Emit::arith(b, sym, (Word::Int(x), one), slow);
            e.local_set(b, k, r, slow);
        }
        SOp::SelfValue => held.push(e.receiver(b)),
        SOp::Attr(idx) => held.push(e.attr(b, idx, slow)),
        SOp::Free(i) => held.push(e.free_read(b, i, slow)),
        SOp::AttrIndex { attr, from } => {
            let i = match from {
                IndexFrom::Local(k) if usize::from(k) < MAX_SPEC_LOCALS => e.local_int(b, k, slow),
                IndexFrom::Local(_) => return None,
                IndexFrom::Const(c) => {
                    let i = body.constants.get(usize::from(c))?.as_int()?;
                    b.ins().iconst(types::I64, i)
                }
            };
            held.push(e.attr_index(b, attr, i, slow));
            // Past the two ops it stands for.
            return Some(Flow::On(3));
        }
        SOp::Param(i) => {
            let kind = Emit::param_kind(i, &spec.entry_tuple)?;
            held.push(e.param(b, i, kind, slow));
        }
        SOp::Dup => {
            let x = *held.last()?;
            held.push(e.dup(b, x));
        }
        SOp::Pop => {
            let x = held.pop()?;
            e.drop_word(b, x);
        }
        SOp::Nip => {
            let (v, below) = (held.pop()?, held.pop()?);
            e.drop_word(b, below);
            held.push(v);
        }
        SOp::Sink => {
            Emit::free(b, held.pop()?, slow);
        }
        SOp::Decont => {
            let x = held.pop()?;
            held.push(e.decont(b, x, false));
        }
        SOp::DecontResult => {
            let x = held.pop()?;
            held.push(e.decont(b, x, true));
        }
        SOp::NoSlip => {
            e.not_slip(b, *held.last()?, slow);
            let x = held.pop()?;
            e.drop_word(b, x);
        }
        SOp::PosArg => e.not_pair(b, *held.last()?, slow),
        SOp::NoArrayShare => e.never_shared(b, *held.last()?, slow),
        SOp::ReplaceBelow(n) => {
            let at = held.len().checked_sub(usize::from(n) + 1)?;
            let top = held.pop()?;
            let below = *held.get(at)?;
            held[at] = e.replace(b, below, top);
        }
        // A value that owns nothing is its own value.
        SOp::Unscalar => {
            let x = Emit::free(b, held.pop()?, slow);
            held.push(x);
        }
        SOp::Not => {
            let t = Emit::truth(b, held.pop()?, slow);
            held.push(Word::Bool(b.ins().bxor_imm_u(t, 1)));
        }
        SOp::Arith(sym) => {
            let (y, x) = (held.pop()?, held.pop()?);
            held.push(Emit::arith(b, sym, (x, y), slow));
        }
        SOp::NumCmp(cmp) => {
            let (y, x) = (held.pop()?, held.pop()?);
            held.push(Emit::num_cmp(b, cmp, (x, y), slow));
        }
        SOp::TypeCheck { memo, .. } => {
            let memo = spec.kind_memos.get(usize::from(memo))?;
            let (ok, x) = e.type_memo(b, memo, held.pop()?, slow);
            Emit::guard(b, ok, slow);
            held.push(x);
        }
        SOp::TypeMatch { memo, negate, .. } => {
            let memo = spec.kind_memos.get(usize::from(memo))?;
            let (t, _) = e.type_memo(b, memo, held.pop()?, slow);
            held.push(Word::Bool(b.ins().bxor_imm_u(t, i64::from(negate))));
        }
        SOp::LitMatch(k, c) => {
            let want = body.constants.get(usize::from(c))?.as_int()?;
            let have = e.local_int(b, k, slow);
            let want = Word::Int(b.ins().iconst(types::I64, want));
            held.push(Emit::num_cmp(b, NumCmp::Eq, (Word::Int(have), want), slow));
        }
        SOp::MatchNums { at, negate } => {
            let (_, nums) = spec.match_nums.iter().find(|(a, _)| *a == at)?;
            let t = Emit::match_nums(b, nums, held.pop()?, slow);
            held.push(Word::Bool(b.ins().bxor_imm_u(t, i64::from(negate))));
        }
        // The branch pops its operand; the rest goes to the stack, which is
        // where both ways look for it.
        SOp::JumpIfFalse(t) => {
            let c = Emit::truth(b, held.pop()?, slow);
            e.flush(b, held);
            b.ins().brif(c, next, &[], at(t), &[]);
            return Some(Flow::Ends);
        }
        // It keeps its operand.
        SOp::JumpIfTrue(t) => {
            let c = Emit::truth(b, *held.last()?, slow);
            e.flush(b, held);
            b.ins().brif(c, at(t), &[], next, &[]);
            return Some(Flow::Ends);
        }
        _ => return None,
    }
    Some(Flow::On(1))
}

/// Constant `idx`, which owns nothing, as an operand.
// Cost: O(1).
fn const_word(b: &mut FunctionBuilder, body: &CompiledCode, idx: u32) -> Option<Word> {
    let bits = free_const_word(body, idx)?;
    let v = body.constants.get(idx as usize)?;
    Some(match (v.as_num(), v.as_int()) {
        (Some(f), _) => Word::Num(b.ins().f64const(f)),
        (None, Some(i)) => Word::Int(b.ins().iconst(types::I64, i)),
        _ => Word::Free(Emit::word(b, bits)),
    })
}

/// Build the native function for `spec`.
// Cost: O(n) Cranelift work, n = ops.
fn build(
    module: &mut cranelift_jit::JITModule,
    n: u64,
    (spec, body): (&SpecBody, &CompiledCode),
    (strs, sites): (&[Option<NativeStrCmp>], &[InlineSite]),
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
    // Only a leader (`leaders`) has a block to enter it by: every other op's
    // operands may be in registers where the code reaches it.
    let blocks: Vec<Option<Block>> = leaders(spec, body, strs)
        .into_iter()
        .map(|leads| leads.then(|| b.create_block()))
        .collect();
    let off_end = b.create_block();
    let exit = b.create_block();
    let dispatch = b.create_block();
    b.append_block_param(dispatch, types::I32);
    // One shared block runs the executor's arm for op `pc` (its parameter)
    // and continues at the pc the shim leaves in `ctx.jump`, or exits. A
    // shared block keeps the code (and the compile) linear in the ops.
    let slow_block = b.create_block();
    b.append_block_param(slow_block, types::I32);

    b.switch_to_block(entry);
    let ctxp = b.block_params(entry)[0];
    let start = b.block_params(entry)[1];
    let mf = MemFlagsData::trusted();
    let e = Emit {
        ctxp,
        mf,
        ptr,
        ctx_stack: CTX.stack,
        ctx_locals: CTX.locals,
        ctx_args: CTX.args,
        ctx_receiver: CTX.receiver,
        ctx_constants: CTX.constants,
        reads: Reads::import(&mut b, module.isa().default_call_conv(), ptr),
    };
    b.ins().jump(dispatch, &[start.into()]);

    // A jump to a pc known only at run time: the start, or a shim's jump. An
    // op with no block of its own runs on the executor's arm, and so do the
    // ones after it up to the next leader.
    b.switch_to_block(dispatch);
    let target = b.block_params(dispatch)[0];
    let calls: Vec<_> = blocks
        .iter()
        .map(|blk| match blk {
            Some(blk) => b.func.dfg.block_call(*blk, &[]),
            None => b.func.dfg.block_call(slow_block, &[target.into()]),
        })
        .collect();
    let default = b.func.dfg.block_call(off_end, &[]);
    let jt = b.create_jump_table(JumpTableData::new(default, &calls));
    b.ins().br_table(target, jt);

    let mut slows: Vec<(Block, usize, Vec<Word>)> = Vec::new();
    // The operands in registers where the code now stands; `None` where it
    // cannot get to from the op before.
    let mut words: Option<Vec<Word>> = None;
    let mut i = 0;
    while i < count {
        if let Some(blk) = blocks[i] {
            if let Some(held) = words.take() {
                e.flush(&mut b, &held);
                b.ins().jump(blk, &[]);
            }
            b.switch_to_block(blk);
            words = Some(Vec::new());
        }
        let Some(held) = words.as_mut() else {
            i += 1;
            continue;
        };
        if let Some(op) = strs[i] {
            let slow = b.create_block();
            slows.push((slow, i, held.clone()));
            held.push(e.str_cmp(&mut b, op, slow));
            i += op.width;
            continue;
        }
        if let Some(site) = site_at(sites, i) {
            e.need(&mut b, held, site.arity + 1);
            let slow = b.create_block();
            slows.push((slow, i, held.clone()));
            emit_inline_call(&e, &mut b, site, held, slow)?;
            i += 1;
            continue;
        }
        let op = spec.ops[i];
        if matches!(op, SOp::Accessor(..)) && emits_inline(&op, spec, body) {
            e.need(&mut b, held, 1);
            let slow = b.create_block();
            slows.push((slow, i, held.clone()));
            e.accessor(&mut b, i, held, slow)?;
            i += 1;
            continue;
        }
        if !emits_inline(&op, spec, body) {
            e.flush(&mut b, held);
            let pc = b.ins().iconst(types::I32, i as i64);
            b.ins().jump(slow_block, &[pc.into()]);
            words = None;
            i += 1;
            continue;
        }
        e.need(&mut b, held, operands(op));
        // The op's way to the executor's arm, with the operands as the op
        // found them.
        let slow = b.create_block();
        slows.push((slow, i, held.clone()));
        let block_of = |t: usize| blocks.get(t).copied().flatten().unwrap_or(off_end);
        let at = |t: u16| block_of(usize::from(t));
        let next = block_of(i + 1);
        match emit_op(&e, &mut b, (spec, body), op, (held, slow), (next, &at)) {
            Some(Flow::On(n)) => i += n,
            Some(Flow::Ends) => {
                words = None;
                i += 1;
            }
            None => {
                b.ins().jump(slow, &[]);
                words = None;
                i += 1;
            }
        }
    }
    if let Some(held) = words.take() {
        e.flush(&mut b, &held);
        b.ins().jump(off_end, &[]);
    }
    for (slow, i, held) in slows {
        b.switch_to_block(slow);
        e.flush(&mut b, &held);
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
    let t = b.ins().load(types::I32, mf, ctxp, CTX.jump);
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
