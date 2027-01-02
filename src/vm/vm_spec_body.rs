//! The specializing tier's compiled routine body (ADR-22739 D1-D3, stage S2):
//! a planned slot-frame method body translated, once its type feedback has
//! settled, into a list of [`SOp`]s that runs without a frame.
//!
//! # What stage S2 compiles
//!
//! S2 admits bodies with no deoptimization point after an effect: every op
//! that can fail its expectation (a value of an unexpected kind, an overflow,
//! a cold attribute site) comes before the body's first effect, so a failure
//! *bails*: nothing has changed, and the caller runs the call on the frame the
//! plan decided, from the start. The body's attribute stores are buffered and
//! committed together once it has run, as a phase-step kernel commits its own
//! (ADR-22710 D2-D3), so a store is not an effect until the commit. A body
//! whose bails could come after an effect is declined.
//!
//! The body is the slot frame's own copy (`vm_method_slot_frame`) when the
//! plan has one, else the method's own code, which the lean frame runs. Only
//! a closed list of ops is admitted, none of which reads or writes a name,
//! declares anything or creates a closure; attribute reads and stores go
//! through the body's attribute-site cache, as the slot frame's reads and the
//! store lane's writes (`vm_attr_store_lane`) do. The method has no return
//! spec and its class registers no attribute defaults; both keep the frame.
//!
//! An entry is specialized for an *entry tuple* (D1): the observed kinds of
//! the arguments of the call that compiled it. A call whose arguments differ
//! runs the frame (a tuple miss, not a deopt).

use super::vm_method_kernel_value::NumCmp;
use super::vm_operator_values::StrCmp;
use super::vm_spec_attr_step::stores_attribute;
use super::vm_spec_body_finish::{ops_have_calls, patch_jumps, spec_return_of};
use super::vm_spec_body_given::{SpecGiven, given_shape};
use super::vm_spec_body_kinds::{is_guard, ops_are_leaf};
use super::vm_spec_body_ladder::{ClauseTest, clause_test, ladder_region};
use super::vm_spec_body_loop::{
    LoopScopes, LoopShape, LoopSource, MAX_SPEC_LOOPS, SpecLoop, close_loop, for_loop_shape,
    loop_param_key, stored_before_read, topic_key, while_shape, while_test,
};
use super::vm_spec_body_nested::{
    SpecTopic, destructure, destructure_temp, handed_out_variable, item_of_container, native_arith,
    nested_op, steps_stay_in_type, sunk_step, topic_region,
};
pub(crate) use super::vm_spec_body_shape::SpecReturn;
pub(super) use super::vm_spec_body_shape::kind_fixes_type_check;
use super::vm_spec_body_shape::{
    action_op, call_op, folds_into_make, guard_op, is_builtin_answer, local_index, match_value_at,
    plain_scalar_name, stack_effect,
};
use super::vm_spec_body_typed::{
    TypedScope, deopt_join, local_decl, scalar_type_of, transparent_block, typed_op,
};
pub(crate) use super::vm_spec_cell::SpecCell;
pub(crate) use super::vm_spec_ops::SpecBody;
use super::vm_spec_ops::{DivOp, MAX_SPEC_OPS};
pub(super) use super::vm_spec_ops::{
    MAX_SPEC_BAIL_STREAK, MAX_SPEC_LOCALS, MAX_SPEC_STACK, MAX_SPEC_STORES, SOp,
};
use super::vm_spec_order::OrderOp;
use super::*;
use crate::vm::vm_method_frame_plan::LocalInit;
use std::sync::atomic::{AtomicBool, AtomicU32, AtomicU64};

impl SpecBody {
    /// The compiled body of the routine `target` (compiled as `cc`) whose
    /// frame runs `body`, specialized for the
    /// arguments `args`; `None` when an op is outside what S2 compiles. The
    /// loops starting at the body ops in `skip` are left to the frame;
    /// `in_loop` is the loop being compiled when the compile fails.
    // Cost: O(n), n = body ops, once per plan.
    pub(super) fn compile_once(
        target: super::vm_spec_target::SpecTarget<'_>,
        (cc, body): (&CompiledCode, &CompiledCode),
        args: &[Value],
        (skip, in_loop): (&[usize], &mut Option<usize>),
        region: &super::vm_spec_body_finish::SpecRegion,
    ) -> Option<Self> {
        let def = target.def;
        // The ops compiled: the routine's, or those of one loop of it.
        let (from, n) = (region.at, region.end);
        let ret = spec_return_of(def)?;
        if n == 0 || n - from > MAX_SPEC_OPS {
            if super::vm_spec_tier::spec_tier_why() {
                eprintln!("[mutsu spec-tier] declined: {n} ops");
            }
            return None;
        }
        let plan = def.frame_plan(target.owner, cc);
        let inv_offset = usize::from(def.param_defs.iter().any(|pd| pd.is_invocant));
        // The signature whose `&f` parameters the body may call.
        let code_params =
            super::vm_spec_param_code::CodeParams::of(target, &plan.locals, region.running);
        // An action's `method m($/)`: its one positional is `$/`.
        let match_param = def
            .param_defs
            .iter()
            .filter(|pd| !pd.is_invocant && !pd.named && !pd.slurpy && !pd.double_slurpy)
            .map(|pd| pd.name.as_str())
            .eq(["/"]);
        let mut ops: Vec<SOp> = Vec::with_capacity(n);
        let mut accessors: u16 = 0;
        let mut stored: Vec<u32> = Vec::new();
        // The local slots of the body's `my` scalars, in declaration order:
        // index `k` of `LocalGet(k)`/`LocalSet(k)`.
        let mut declared: Vec<u32> = Vec::new();
        // Per body op, the compiled op it starts at (`None`: folded into the
        // op before it); `n` maps to the end.
        let mut start_of: Vec<Option<u16>> = vec![None; n + 1];
        let mut jumps: Vec<(usize, usize)> = Vec::new();
        // Stack depth along the straight line, and at each pending target.
        let mut depth: usize = 0;
        let mut max_depth: usize = 0;
        let mut at_target: Vec<(usize, usize)> = Vec::new();
        let mut live = true;
        let mut src_ip: Vec<u16> = Vec::with_capacity(n + 1);
        let mut loops: Vec<SpecLoop> = Vec::new();
        // The loop whose body is being compiled, and its end.
        let mut open_loop: Option<(usize, usize)> = None;
        // The variables whose scope is a loop's body.
        let mut scopes = LoopScopes::default();
        // The loops around it, each with its first body op.
        let mut outer_loops: Vec<((usize, usize), Option<usize>)> = Vec::new();
        // The loops' parameters, which are readonly: a store into one is the
        // frame's to refuse.
        let mut loop_params: Vec<u32> = Vec::new();
        // The declared slots with a type constraint, and the type memos.
        let mut typed: Vec<u32> = Vec::new();
        let mut memos: u16 = 0;
        let mut typed_decls: Vec<u16> = Vec::new();
        let mut arrays: Vec<u32> = Vec::new();
        let mut hashes: Vec<u32> = Vec::new();
        let mut seeds: Vec<(u8, u16)> = Vec::new();
        let mut stored_seeds: u16 = 0;
        let mut givens: Vec<SpecGiven> = Vec::new();
        let mut foreign: Vec<(usize, usize)> = Vec::new();
        let mut maps: Vec<super::vm_spec_map_decl::SpecMap> = Vec::new();
        let mut tries: Vec<super::vm_spec_try::SpecTry> = Vec::new();
        let mut frees: Vec<super::vm_spec_free::SpecFree> = Vec::new();
        let mut topics: Vec<SpecTopic> = Vec::new();
        // The last of `givens` is being compiled.
        let mut in_given = false;
        if region.running {
            // The frame's variables come first among the run's.
            for &(slot, stores) in &region.held {
                declared.push(slot);
                if !stores {
                    loop_params.push(slot);
                }
                if super::vm_spec_body_typed::decl_type_constant(body, slot).is_some() {
                    typed.push(slot);
                }
            }
            if declared.len() > MAX_SPEC_LOCALS {
                return None;
            }
        }
        // `$/`, when the body reads the Match of a literal.
        let match_k = match region.running || target.closure {
            true => None,
            false => super::vm_spec_match_truth::match_local(body, from..n, &mut declared),
        };
        let mut i = from;
        while i < n || (i == n && open_loop.is_some()) {
            // The end of a `do given`: its `default` clause falls through
            // with the topic below its value.
            if in_given && givens.last()?.end == i {
                in_given = false;
                if live {
                    ops.push(SOp::Nip);
                    src_ip.push(u16::try_from(i).ok()?);
                    depth = depth.checked_sub(1)?;
                }
            }
            start_of[i] = Some(u16::try_from(ops.len()).ok()?);
            let at = u16::try_from(i).ok()?;
            if !super::vm_method_kernel_stack::join_depths(&mut at_target, i, &mut depth, &mut live)
            {
                // No jump reaches an op after a `return` (the `Jump` past
                // the other branch): it compiles to nothing.
                if !live {
                    i += 1;
                    continue;
                }
                return None;
            }
            // The end of a loop with no `RestoreForParam`: its `ForNext`, then
            // the op after the loop.
            while let Some((l, end)) = open_loop
                && end == i
                && !loops.get(l)?.restore
            {
                (open_loop, *in_loop) = match outer_loops.pop() {
                    Some((outer, at)) => (Some(outer), at),
                    None => (None, None),
                };
                scopes.end(l, &mut loop_params);
                let next = close_loop(&mut loops, l, (depth, ops.len()))?;
                ops.push(next);
                src_ip.push(at);
            }
            if i == n {
                break;
            }
            // The end of a `while` condition: its test, then the body.
            if let Some((l, _)) = open_loop
                && let LoopSource::While { cond_end } = loops.get(l)?.source
                && cond_end as usize == i
            {
                ops.push(while_test(&ops, &loops, l, depth)?);
                // A stop here continues the frame with this test.
                src_ip.push(at);
                depth -= 1;
                let lp = loops.get(l)?;
                at_target.push((lp.body_end as usize, depth));
                if lp.step != lp.body_end {
                    at_target.push((lp.step as usize, depth));
                }
            }
            if let Some((l, _)) = open_loop
                && let lp = loops.get_mut(l)?
                && lp.step as usize == i
            {
                lp.step_op = u16::try_from(ops.len()).ok()?;
            }
            let op = &body.ops[i];
            // `$/.values[k]`: three body ops as one.
            let fused = match_value_at(body, i, match_param);
            // The body ops the compiled op covers, when not one.
            let mut width = 1usize;
            let mut deopt_skip = 0usize;
            let s = match op {
                // A clause of a ladder that only a frame can run.
                _ if let Some((_, to)) = foreign.iter().find(|(from, _)| *from == i) => {
                    deopt_skip = to - i;
                    SOp::Deopt
                }
                _ if let Some(topic) = topics.last().filter(|t| t.leave > i)
                    && let Some((test, w)) =
                        clause_test(body, i, *declared.get(usize::from(topic.local))?) =>
                {
                    width = w;
                    match test {
                        ClauseTest::Literal(c) => {
                            SOp::LitMatch(topic.local, u16::try_from(c).ok()?)
                        }
                        ClauseTest::Type(at_type) => {
                            ops.push(SOp::LocalGet(topic.local));
                            src_ip.push(at);
                            depth += 1;
                            max_depth = max_depth.max(depth);
                            SOp::TypeMatch {
                                at: u16::try_from(at_type).ok()?,
                                negate: false,
                                memo: super::vm_spec_body_typed::next_type_memo(&mut memos)?,
                            }
                        }
                    }
                }
                _ if let Some(k) = fused => SOp::MatchValue(k),
                OpCode::SmartMatchExpr { .. }
                    if let Some(k) = match_k
                        && let Some(keep) =
                            super::vm_spec_match_truth::match_keep_at(body, i, k) =>
                {
                    width = 2;
                    keep
                }
                OpCode::GetGlobal(..) | OpCode::GetCaptureVar(..)
                    if let Some(k) = match_k
                        && let Some((read, w)) =
                            super::vm_spec_match_truth::match_read(body, i, k) =>
                {
                    width = w;
                    read
                }
                OpCode::StrCoerce => SOp::StrOf,
                OpCode::NumCoerce => SOp::NumOf,
                // `do given $x { when T { ... } ... }` (`vm_spec_body_given`).
                OpCode::TagContainerRef(..) | OpCode::DoGivenExpr { .. }
                    if !in_given
                        && open_loop.is_none()
                        && let Some(given) = given_shape(body, i, depth)
                        && !at_target.iter().any(|(t, _)| *t > i && *t < given.end) =>
                {
                    i = given.first;
                    givens.push(given);
                    in_given = true;
                    continue;
                }
                // `try { ... }`: its ops follow, and its end is reached by an
                // error too.
                OpCode::TryCatch { .. }
                    if !in_given
                        && open_loop.is_none()
                        && !target.closure
                        && let Some(error) = super::vm_spec_try::error_local(&mut declared)
                        && let Some(region) =
                            super::vm_spec_try::SpecTry::shape(body, i, depth, error)
                        && !at_target.iter().any(|(t, _)| *t > i && *t < region.end) =>
                {
                    match at_target.iter().find(|(t, _)| *t == region.end) {
                        Some(&(_, d)) if d != depth + 1 => return None,
                        Some(_) => {}
                        None => at_target.push((region.end, depth + 1)),
                    }
                    max_depth = max_depth.max(depth + 1);
                    tries.push(region);
                    SOp::Try(u8::try_from(tries.len() - 1).ok()?)
                }
                // `do { ... }` in value position: as a `try` that catches
                // nothing.
                OpCode::DoBlockExpr { .. }
                    if !in_given
                        && open_loop.is_none()
                        && !target.closure
                        && let Some(region) = super::vm_spec_do::do_shape(body, i, depth)
                        && !at_target.iter().any(|(t, _)| *t > i && *t < region.end) =>
                {
                    max_depth = max_depth.max(depth + 1);
                    tries.push(region);
                    SOp::Try(u8::try_from(tries.len() - 1).ok()?)
                }
                // `$!`: `Nil` until a `try` of the body sets it.
                OpCode::GetGlobal(name, _)
                    if !target.closure
                        && body.const_sym(*name) == crate::symbol::wk::error_var() =>
                {
                    match local_index(&declared, super::vm_spec_try::ERROR_SLOT) {
                        Some(k) => SOp::LocalGet(k),
                        None => SOp::Nil,
                    }
                }
                OpCode::Default { .. } if in_given && givens.last()?.default_at(i) => {
                    i += 1;
                    continue;
                }
                OpCode::GetBareWord(..) | OpCode::LexImportCall { .. }
                    if in_given && let Some(clause) = givens.last()?.when_at(i) =>
                {
                    let memo = super::vm_spec_body_typed::next_type_memo(&mut memos)?;
                    ops.push(SOp::Dup);
                    ops.push(SOp::TypeMatch {
                        at,
                        negate: false,
                        memo,
                    });
                    src_ip.extend([at, at]);
                    depth += 1;
                    max_depth = max_depth.max(depth);
                    jumps.push((ops.len(), clause.to + 1));
                    width = clause.from - i;
                    SOp::JumpIfFalse(0)
                }
                OpCode::Pop if in_given && givens.last()?.when_ends_at(i) => {
                    ops.push(SOp::Nip);
                    src_ip.push(at);
                    depth = depth.checked_sub(1)?;
                    jumps.push((ops.len(), givens.last()?.end));
                    SOp::Jump(0)
                }
                // The block-entry registration of a later `my T $x` that this
                // body declares itself (`local_decl`): only a by-name reader
                // could see it, and a frame that continues the body registers
                // the constraint (`SpecResume`).
                OpCode::SetVarTypeHoisted {
                    name_idx,
                    scoped: true,
                    ..
                } if super::vm_spec_body_typed::hoisted_decl_in_body(
                    body,
                    (i, *name_idx),
                    &plan.locals,
                ) =>
                {
                    i += 1;
                    continue;
                }
                // `my T $x` (its declaration ops fold away) and `my @x`.
                OpCode::SetVarDynamic { .. }
                    if declared.len() < MAX_SPEC_LOCALS
                        && let Some((slot, array)) = local_decl(body, i, &plan.locals)
                        && !declared.contains(&slot) =>
                {
                    declared.push(slot);
                    typed.push(slot);
                    if array {
                        arrays.push(slot);
                        i += 1;
                    } else {
                        typed_decls.push(u16::try_from(i + 1).ok()?);
                        i += 2;
                    }
                    continue;
                }
                // The list of `my ($a, $b) = f()` is read once, by the
                // `Destructure` that stores the variables.
                OpCode::SetVarDynamic { .. } if destructure_temp(body, i).is_some() => {
                    i += 1;
                    continue;
                }
                OpCode::Index { .. } | OpCode::IndexInvocantRef { .. }
                    if let Some(s) = super::vm_spec_slice::slice_op(body, i, &arrays) =>
                {
                    s
                }
                OpCode::ListAssignRhs | OpCode::CallFunc { arity: 1, .. }
                    if (matches!(op, OpCode::ListAssignRhs)
                        || super::vm_spec_slice::list_assign_rhs_call(body, i))
                        && let Some((s, w)) = destructure(body, i, (&declared, &typed)) =>
                {
                    width = w;
                    s
                }
                // The same `my %h` or `my @x` in another branch, which shares
                // its slot.
                OpCode::SetVarDynamic { .. }
                    if super::vm_spec_body_make::hash_decl_slot(body, i, &plan.locals)
                        .is_some_and(|slot| hashes.contains(&slot))
                        || local_decl(body, i, &plan.locals)
                            .is_some_and(|(slot, array)| array && arrays.contains(&slot)) =>
                {
                    i += 1;
                    continue;
                }
                // A `with` condition's temp, declared by its first store.
                OpCode::SetLocalRaw(_)
                    if declared.len() < MAX_SPEC_LOCALS
                        && let Some(slot) =
                            super::vm_spec_body_hash::with_temp_slot(body, i, &plan.locals)
                        && !declared.contains(&slot) =>
                {
                    declared.push(slot);
                    typed.push(slot);
                    SOp::TempSet(local_index(&declared, slot)?)
                }
                // The temporary that holds what `$o.children` returned while
                // its argument runs: declared here, stored by its binding.
                OpCode::SetVarDynamic { .. }
                    if declared.len() < MAX_SPEC_LOCALS
                        && let Some(slot) =
                            super::vm_spec_body_hash::call_result_decl(body, i, &plan.locals)
                        && !declared.contains(&slot) =>
                {
                    declared.push(slot);
                    typed.push(slot);
                    i += 1;
                    continue;
                }
                OpCode::MarkBindContext
                    if let Some(k) = super::vm_spec_body_hash::call_result_bind(body, i)
                        .and_then(|slot| local_index(&declared, slot)) =>
                {
                    width = 4;
                    SOp::TempSet(k)
                }
                // `my %h` (its store is `HashDecl`).
                OpCode::SetVarDynamic { .. }
                    if declared.len() < MAX_SPEC_LOCALS
                        && let Some(slot) =
                            super::vm_spec_body_make::hash_decl_slot(body, i, &plan.locals)
                        && !declared.contains(&slot) =>
                {
                    declared.push(slot);
                    typed.push(slot);
                    hashes.push(slot);
                    i += 1;
                    continue;
                }
                _ if let Some((s, w)) =
                    super::vm_spec_list_elem::list_elem_op(body, i, region.running)
                    && !at_target.iter().any(|(t, _)| *t > i && *t < i + w) =>
                {
                    width = w;
                    s
                }
                _ if let Some((s, w)) = super::vm_spec_body_make::make_op(
                    body,
                    i,
                    &super::vm_spec_body_make::MakeScope {
                        declared: &declared,
                        hashes: &hashes,
                        arrays: &arrays,
                    },
                ) =>
                {
                    width = w;
                    s
                }
                _ if let Some(s) =
                    super::vm_spec_slip_call::slip_call_op(body, i, &code_params) =>
                {
                    s
                }
                _ if let Some(s) =
                    super::vm_spec_param_code::code_param_op(body, i, &code_params) =>
                {
                    s
                }
                _ if let Some((s, w)) = super::vm_spec_body_hash::hash_op(
                    body,
                    i,
                    &super::vm_spec_body_make::MakeScope {
                        declared: &declared,
                        hashes: &hashes,
                        arrays: &arrays,
                    },
                ) =>
                {
                    width = w;
                    s
                }
                OpCode::CallMethod { .. }
                | OpCode::CallMethodMut { .. }
                | OpCode::MakeAnonSubParams(..)
                | OpCode::MakeAnonSub(..)
                | OpCode::MakeLambda(..)
                    if let Some((map, w)) = super::vm_spec_map_decl::map_decl_shape(
                        body,
                        i,
                        (&declared, &arrays, &hashes),
                        (&plan, inv_offset, target.receiver, def),
                    ) =>
                {
                    width = w;
                    let m = u8::try_from(maps.len()).ok()?;
                    let stores = map.end().stores();
                    maps.push(map);
                    match stores {
                        true => SOp::MapDecl { m },
                        false => SOp::MapValue { m },
                    }
                }
                _ if let Some((s, w)) = typed_op(
                    body,
                    cc,
                    i,
                    &mut TypedScope {
                        declared: &declared,
                        typed: &typed,
                        arrays: &arrays,
                        memos: &mut memos,
                    },
                ) =>
                {
                    // A loop over the refilled array keeps the old elements.
                    if open_loop.is_some()
                        && matches!(s, SOp::ArrayRefill { k, .. }
                            if super::vm_spec_body_hash::loop_reads_local(&ops, k))
                    {
                        return None;
                    }
                    if matches!(s, SOp::MatchNums { .. }) {
                        for (chain, name) in super::vm_spec_body_typed::match_nums_imports(body, i)
                        {
                            ops.push(SOp::NoOpImport { chain, name });
                            src_ip.push(at);
                        }
                    }
                    width = w;
                    s
                }
                // `for ^$n -> $i {`, `for @l -> $x {` and the other sources of
                // `LoopSource`, entered only here.
                OpCode::UptoRange
                | OpCode::MakeRange
                | OpCode::MakeRangeExcl
                | OpCode::TagContainerRef(..)
                | OpCode::HeldCells(..)
                | OpCode::ForLoop(_)
                | OpCode::MarkAccessorRefContext
                | OpCode::MarkValuesReadContext
                | OpCode::CallMethod { .. }
                | OpCode::CallMethodMut { .. }
                    if (open_loop.is_none() || !in_given)
                        && !skip.contains(&i)
                        && loops.len() < MAX_SPEC_LOOPS
                        && let Some(LoopShape {
                            param,
                            params,
                            arrays: at_params,
                            end,
                            restore,
                            loop_at,
                            source,
                            cell,
                            named,
                        }) = for_loop_shape(body, i)
                        && declared.len() + params as usize <= MAX_SPEC_LOCALS
                        && let Some(param) =
                            loop_param_key(&plan.locals, (param, params), cell.is_some())
                        && (param..param + params).all(|p| {
                            !declared.contains(&p)
                                || params == 1 && scopes.is_free(p) && !typed.contains(&p)
                        })
                        && !at_target.iter().any(|(t, _)| *t > i && *t <= end) =>
                {
                    scopes.start();
                    let first_param = match local_index(&declared, param) {
                        Some(k) => k,
                        None => {
                            let k = u8::try_from(declared.len()).ok()?;
                            declared.extend(param..param + params);
                            k
                        }
                    };
                    (param..param + params).for_each(|p| scopes.declare(p));
                    loop_params.extend(param..param + params);
                    let takes = source.takes();
                    let l = loops.len();
                    loops.push(SpecLoop {
                        loop_ip: u32::try_from(loop_at).ok()?,
                        body_end: u32::try_from(end).ok()?,
                        step: u32::try_from(end).ok()?,
                        step_op: 0,
                        param: first_param,
                        arrays: at_params,
                        restore,
                        depth: u8::try_from(depth.checked_sub(usize::from(takes))?).ok()?,
                        first: u16::try_from(ops.len() + 1).ok()?,
                        next: 0,
                        source,
                        cell,
                        named,
                        outer: match open_loop {
                            Some((o, _)) => Some(u8::try_from(o).ok()?),
                            None => None,
                        },
                    });
                    if let Some(outer) = open_loop.replace((l, end)) {
                        outer_loops.push((outer, *in_loop));
                    }
                    *in_loop = Some(i);
                    // Past the loop: past its `RestoreForParam`, or past the
                    // `ForNext` its end has (`patch_jumps`).
                    jumps.push((ops.len(), end + usize::from(restore)));
                    // The source's call and the `ForLoop` op are one op here.
                    width = loop_at + 1 - i;
                    SOp::ForStart {
                        l: u8::try_from(l).ok()?,
                        end: 0,
                        takes,
                    }
                }
                OpCode::WhileLoop { .. } | OpCode::CStyleLoop { .. }
                    if (open_loop.is_none() || !in_given)
                        && !skip.contains(&i)
                        && loops.len() < MAX_SPEC_LOOPS
                        && let Some((cond_end, end, step)) = while_shape(body, i)
                        && !at_target.iter().any(|(t, _)| *t > i && *t < end) =>
                {
                    let l = loops.len();
                    scopes.start();
                    loops.push(SpecLoop {
                        loop_ip: u32::from(at),
                        body_end: u32::try_from(end).ok()?,
                        step,
                        step_op: 0,
                        param: 0,
                        arrays: 0,
                        restore: false,
                        depth: u8::try_from(depth).ok()?,
                        first: u16::try_from(ops.len() + 1).ok()?,
                        next: 0,
                        source: LoopSource::While { cond_end },
                        cell: None,
                        named: false,
                        outer: match open_loop {
                            Some((o, _)) => Some(u8::try_from(o).ok()?),
                            None => None,
                        },
                    });
                    if let Some(outer) = open_loop.replace((l, end)) {
                        outer_loops.push((outer, *in_loop));
                    }
                    *in_loop = Some(i);
                    SOp::WhileStart(u8::try_from(l).ok()?)
                }
                OpCode::RestoreForParam if open_loop.is_some_and(|(_, end)| end == i) => {
                    let (l, _) = open_loop?;
                    (open_loop, *in_loop) = match outer_loops.pop() {
                        Some((outer, at)) => (Some(outer), at),
                        None => (None, None),
                    };
                    scopes.end(l, &mut loop_params);
                    close_loop(&mut loops, l, (depth, ops.len()))?
                }
                // `next` and `last` of the loop, on a branch of its body.
                OpCode::Next(None) | OpCode::Last(None)
                    if let Some((l, _)) = open_loop
                        && let Some(lp) = loops.get(l)
                        && depth == usize::from(lp.depth) =>
                {
                    if matches!(op, OpCode::Next(_)) {
                        jumps.push((ops.len(), lp.step as usize));
                        SOp::Jump(0)
                    } else {
                        SOp::ForLast(u8::try_from(l).ok()?)
                    }
                }
                OpCode::LoadConst(idx) => {
                    body.constants.get(*idx as usize)?;
                    SOp::Const(*idx)
                }
                OpCode::LoadNil => SOp::Nil,
                OpCode::LoadTrue => SOp::Bool(true),
                OpCode::LoadFalse => SOp::Bool(false),
                OpCode::GetUpvalue { index, .. }
                    if target.closure
                        || super::vm_spec_captures::reads_capture(&target, body, *index) =>
                {
                    SOp::Upvalue(u16::try_from(*index).ok()?)
                }
                OpCode::GetLexFree { .. }
                    if !region.running
                        && !target.closure
                        && !target.receiver
                        && let Some(i) = super::vm_spec_free::free_read_index(op, &mut frees) =>
                {
                    SOp::Free(i)
                }
                OpCode::KeyUpvalueAt { .. }
                | OpCode::IndexUpvalue { .. }
                | OpCode::KeyUpvalue { .. }
                    if let Some(s) = super::vm_spec_map_decl::upvalue_index_op(
                        op,
                        &declared,
                        def.param_defs.len(),
                    )
                    .and_then(|s| match target.closure {
                        true => Some(s),
                        false => super::vm_spec_captures::method_element_op(
                            &target,
                            body,
                            s,
                            (&plan.locals, inv_offset),
                        ),
                    }) =>
                {
                    s
                }
                OpCode::GetLocal(idx) if declared.contains(&topic_key(*idx)) => {
                    SOp::TopicCell(local_index(&declared, topic_key(*idx))?)
                }
                OpCode::GetLocal(idx) if declared.contains(idx) => {
                    SOp::LocalGet(local_index(&declared, *idx)?)
                }
                OpCode::GetLocal(idx) if region.running => {
                    SOp::Upvalue(u16::try_from(region.cells.iter().position(|s| s == idx)?).ok()?)
                }
                OpCode::GetLocal(idx) => match plan.locals.get(*idx as usize)? {
                    LocalInit::Param(p)
                        if def.param_defs.get(*p as usize).is_some_and(|pd| {
                            pd.named || crate::opcode::FastParamCheck::is_copied_array(pd)
                        }) =>
                    {
                        let p16 = u16::try_from(*p).ok()?;
                        if super::vm_spec_exec_named::spec_named_param_ok(def, *p as usize) {
                            SOp::Named(p16)
                        } else if declared.len() < MAX_SPEC_LOCALS
                            && super::vm_spec_body_hash::spec_seed_ok(def, *p as usize)
                        {
                            // Bound once, at entry; the frame makes any
                            // store into it, as into a loop's parameter.
                            declared.push(*idx);
                            loop_params.push(*idx);
                            let k = local_index(&declared, *idx)?;
                            seeds.push((k, p16));
                            SOp::LocalGet(k)
                        } else {
                            return None;
                        }
                    }
                    LocalInit::Param(p) => {
                        SOp::Param(u16::try_from((*p as usize).checked_sub(inv_offset)?).ok()?)
                    }
                    LocalInit::Invocant if target.receiver => SOp::SelfValue,
                    // The rest reads the receiver's attributes.
                    _ if !target.receiver => return None,
                    _ if super::vm_method_slot_frame::slot_attr_read(cc, *idx as usize) => {
                        SOp::Attr(*idx)
                    }
                    // `@!a` / `%!h`: the attribute's Array or Hash itself,
                    // as the frame seeds it.
                    _ if matches!(cc.local_attr_key(*idx as usize), Some((_, _, '@' | '%'))) => {
                        SOp::Attr(*idx)
                    }
                    _ => return None,
                },
                // The target of a subscript that hands its element on: a
                // parameter that nothing here stores into is its argument.
                OpCode::GetLocalDeferred(idx)
                    if target.closure
                        && !declared.contains(idx)
                        && let Some(LocalInit::Param(p)) = plan.locals.get(*idx as usize)
                        && !def.param_defs.get(*p as usize).is_some_and(|pd| {
                            pd.named || crate::opcode::FastParamCheck::is_copied_array(pd)
                        }) =>
                {
                    SOp::Param(u16::try_from((*p as usize).checked_sub(inv_offset)?).ok()?)
                }
                OpCode::ReadonlyParamLocal(idx)
                    if !declared.contains(idx)
                        && let Some(LocalInit::Param(p)) = plan.locals.get(*idx as usize)
                        && !def.param_defs.get(*p as usize).is_some_and(|pd| {
                            pd.named || crate::opcode::FastParamCheck::is_copied_array(pd)
                        }) =>
                {
                    SOp::ParamCell(u16::try_from((*p as usize).checked_sub(inv_offset)?).ok()?)
                }
                // `$o.children.push: ...`: the accessor's own Hash or Array.
                OpCode::MarkAccessorRefContext
                    if let Some(
                        OpCode::CallMethodMut {
                            name_idx,
                            arity: 0,
                            modifier_idx: None,
                            quoted: false,
                            arg_sources_idx: None,
                            named_spec_idx: None,
                            ..
                        }
                        | OpCode::CallMethod {
                            name_idx,
                            arity: 0,
                            modifier_idx: None,
                            quoted: false,
                            arg_sources_idx: None,
                        },
                    ) = body.ops.get(i + 1)
                        && !is_builtin_answer(body.const_sym(*name_idx)) =>
                {
                    width = 2;
                    accessors += 1;
                    SOp::AggAccessor(body.const_sym(*name_idx), accessors - 1, at + 1)
                }
                // A generated accessor of the value just read
                // (`$!right.rank`, `$other.x`, `self.x`).
                OpCode::CallMethod {
                    name_idx,
                    arity: 0,
                    modifier_idx: None,
                    quoted: false,
                    arg_sources_idx: None,
                } if !is_builtin_answer(body.const_sym(*name_idx))
                    && !super::vm_spec_body_shape::spec_ctor_site(body, i) =>
                {
                    accessors += 1;
                    SOp::Accessor(body.const_sym(*name_idx), accessors - 1, at)
                }
                OpCode::CallMethodMut { .. } if item_of_container(body, i) => SOp::ItemOf,
                // The same on a variable (`$!right.rank` in the method's own
                // code): a generated accessor writes nothing back.
                OpCode::CallMethodMut {
                    name_idx,
                    arity: 0,
                    modifier_idx: None,
                    quoted: false,
                    arg_sources_idx: None,
                    named_spec_idx: None,
                    ..
                } if !is_builtin_answer(body.const_sym(*name_idx))
                    && !super::vm_spec_body_shape::spec_ctor_site(body, i) =>
                {
                    accessors += 1;
                    SOp::Accessor(body.const_sym(*name_idx), accessors - 1, at)
                }
                // `my $x`: a plain scalar of this body, no type, no dynamic
                // name. Nothing outside the body can name it (a body admits
                // no closure, EVAL or symbolic lookup), so it lives in the
                // run's own locals.
                OpCode::SetVarDynamic {
                    dynamic: false,
                    local_slot: Some(slot),
                    type_follows: false,
                    bind_declaration: false,
                    shadows_by_name: false,
                    ..
                } if matches!(
                    plan.locals.get(*slot as usize),
                    Some(LocalInit::Declared | LocalInit::Nil | LocalInit::Outer)
                ) && body
                    .locals
                    .get(*slot as usize)
                    .is_some_and(|name| plain_scalar_name(name))
                    && (!declared.contains(slot) && declared.len() < MAX_SPEC_LOCALS
                        || !typed.contains(slot)
                            && (scopes.is_free(*slot)
                                || !loop_params.contains(slot)
                                    && stored_before_read(body, i, *slot))) =>
                {
                    if !declared.contains(slot) {
                        declared.push(*slot);
                    }
                    scopes.declare(*slot);
                    i += 1;
                    continue;
                }
                OpCode::SetLocalDecl {
                    slot,
                    typechecked: false,
                    ..
                } if declared.contains(slot) => SOp::LocalSet(local_index(&declared, *slot)?),
                // A method call with positional arguments, or a private
                // method call (`self!m(...)`), through its site's plan.
                OpCode::CallMethodMut { .. }
                    if let Some(s @ SOp::FreePush(_)) = nested_op(body, i, &frees) =>
                {
                    s
                }
                OpCode::CallMethodMut {
                    name_idx,
                    arity,
                    target_slot,
                    modifier_idx,
                    quoted: false,
                    ..
                } if (*arity > 0 || modifier_idx.is_some())
                    // On an attribute's object (`$!row.push: $f`) the call
                    // writes nothing back: `spec_call` runs a planned method
                    // of an instance or type object only. An aggregate's
                    // own mutators are the frame's; a method that only reads
                    // it is its row (`spec_aggregate_row`).
                    && target_slot.is_none_or(|t| {
                        body.local_attr_key(t as usize)
                            .is_none_or(|(_, _, sigil)| sigil == '$')
                            || super::vm_method_site_static::method_site_static_ok(body, i)
                    })
                    // `Type.new(...)` is the construction lane's (`SOp::New`).
                    && !super::vm_spec_body_shape::spec_ctor_site(body, i) =>
                {
                    call_op(body, i, *name_idx, *modifier_idx, *arity)?
                }
                OpCode::CallMethod {
                    name_idx,
                    arity,
                    modifier_idx,
                    quoted: false,
                    ..
                } if (*arity > 0 || modifier_idx.is_some())
                    && !super::vm_spec_body_shape::spec_ctor_site(body, i) =>
                {
                    call_op(body, i, *name_idx, *modifier_idx, *arity)?
                }
                // The spread that a `Slip` calls for is the frame's.
                OpCode::IsSlip => {
                    width = match body.ops.get(i + 1)? {
                        OpCode::Not => 3,
                        OpCode::JumpIfFalse(t) => {
                            super::vm_method_slot_frame::forward_target(*t, i, n)? - i
                        }
                        _ => return None,
                    };
                    SOp::NoSlip
                }
                OpCode::ContainerizePair => SOp::PosArg,
                OpCode::SinkPop(..) | OpCode::SinkPopKeepProxy(..) | OpCode::SinkPopAssign => {
                    SOp::Sink
                }
                OpCode::CallFunc {
                    name_idx, arity: 5, ..
                } if let Some(positional) =
                    super::vm_index_assign_method_site::index_assign_method_form(
                        body.const_sym(*name_idx),
                    ) =>
                {
                    SOp::AccessorElemStore {
                        at: u16::try_from(i).ok()?,
                        positional,
                    }
                }
                OpCode::MarkArrayShareSource(_) => SOp::NoArrayShare,
                OpCode::HyperMethodCall { .. }
                    if let Some((s, w)) = super::vm_spec_hyper::hyper_shape(body, i) =>
                {
                    width = w;
                    s
                }
                OpCode::SlipPositionals
                | OpCode::MakeListSlip(0)
                | OpCode::LexImportBuiltinOp { .. }
                | OpCode::Reduction(_)
                    if let Some((s, w)) = super::vm_spec_reduce::reduce_shape(body, i)
                        && !at_target.iter().any(|(t, _)| *t > i && *t < i + w) =>
                {
                    width = w;
                    s
                }
                // `@x = |e` on the run's own copy of an `@` parameter.
                OpCode::MakeListSlip(0)
                    if let Some(k) = super::vm_spec_body_hash::slip_refill_slot(body, i)
                        .and_then(|slot| local_index(&declared, slot))
                        && seeds.iter().any(|(s, _)| *s == k)
                        && !super::vm_spec_body_hash::loop_reads_local(&ops, k) =>
                {
                    width = 3;
                    SOp::SlipRefill(k)
                }
                // `$p = e` on an `is copy` parameter.
                OpCode::CheckReadOnly(_)
                    if let Some(OpCode::SetLocal(idx)) = body.ops.get(i + 1)
                        && let Some(LocalInit::Param(p)) = plan.locals.get(*idx as usize)
                        && super::vm_spec_body_hash::seed_store_ok(def, *p as usize)
                        && (declared.contains(idx) || declared.len() < MAX_SPEC_LOCALS) =>
                {
                    let param = u16::try_from(*p).ok()?;
                    let k = match local_index(&declared, *idx) {
                        Some(k) => k,
                        None => {
                            declared.push(*idx);
                            loop_params.push(*idx);
                            let k = local_index(&declared, *idx)?;
                            seeds.push((k, param));
                            k
                        }
                    };
                    stored_seeds |= 1 << k;
                    width = 2;
                    SOp::SeedSet { k, param }
                }
                // `$!a = e`: the readonly check of a private scalar attribute,
                // which a method's own attributes never fail (`$!a` is
                // writable in its class), then its store.
                // `$x = e` on the body's own `my`.
                OpCode::CheckReadOnly(_)
                    if matches!(body.ops.get(i + 1),
                        Some(OpCode::SetLocal(idx))
                            if declared.contains(idx)
                                && !typed.contains(idx)
                                && !loop_params.contains(idx)) =>
                {
                    let Some(OpCode::SetLocal(idx)) = body.ops.get(i + 1) else {
                        return None;
                    };
                    i += 1;
                    SOp::LocalSet(local_index(&declared, *idx)?)
                }
                OpCode::PostIncrement(_, Some(slot))
                | OpCode::PostDecrement(_, Some(slot))
                | OpCode::PreIncrement(_, Some(slot))
                | OpCode::PreDecrement(_, Some(slot))
                    if stores_attribute(cc, body, *slot)
                        && !stored.contains(slot)
                        && stored.len() < MAX_SPEC_STORES =>
                {
                    stored.push(*slot);
                    SOp::AttrStep {
                        slot: *slot,
                        up: matches!(op, OpCode::PostIncrement(..) | OpCode::PreIncrement(..)),
                        post: matches!(op, OpCode::PostIncrement(..) | OpCode::PostDecrement(..)),
                    }
                }
                OpCode::CheckReadOnly(_) | OpCode::CheckReadOnlyModify(_) => {
                    match body.ops.get(i + 1) {
                        Some(OpCode::SetLocal(idx))
                            if stores_attribute(cc, body, *idx)
                                && !stored.contains(idx)
                                && stored.len() < MAX_SPEC_STORES =>
                        {
                            stored.push(*idx);
                            i += 1;
                            SOp::AttrStore(*idx)
                        }
                        // `%!h = e` (`vm_spec_exec_attr_hash`).
                        Some(OpCode::SetGlobal(name_idx, _))
                            if matches!(op, OpCode::CheckReadOnly(_)) =>
                        {
                            i += 1;
                            // `@!a = e` (`vm_spec_exec_attr_array`).
                            if let Some(k) =
                                super::vm_spec_exec_attr_array::attr_array_name(body, *name_idx)
                            {
                                SOp::AttrArrayAssign(k)
                            } else {
                                SOp::AttrHashAssign(super::vm_spec_exec_attr_hash::attr_hash_name(
                                    body, *name_idx,
                                )?)
                            }
                        }
                        _ => return None,
                    }
                }
                // A branch's block scope (`if c { my $x; ... }`): its `my`
                // scalars are the run's own locals like any other, so the
                // scope has nothing to set up or take back, unless it
                // declares a routine or `state` or can take a `succeed`.
                OpCode::BlockLocalScope { body_end, .. }
                    if open_loop.is_none_or(|(_, end)| *body_end as usize <= end)
                        && transparent_block(body, i, *body_end as usize) =>
                {
                    i += 1;
                    continue;
                }
                OpCode::DerefContainer => SOp::Decont,
                OpCode::ListRepeat { thunk: false, .. } => SOp::ListRepeat {
                    stored: matches!(
                        body.ops.get(i + 1),
                        Some(OpCode::SetLocalDecl { slot, .. }) if arrays.contains(slot)
                    ),
                },
                OpCode::DerefResult => SOp::DecontResult,
                OpCode::Add => SOp::Arith(b'+'),
                OpCode::Sub => SOp::Arith(b'-'),
                OpCode::Mul => SOp::Arith(b'*'),
                // Of `my int`s: it wraps where this one stops.
                OpCode::NativeIntArithmetic {
                    op: nop,
                    unsigned: false,
                } if let Some(sym) = native_arith(*nop) => SOp::Arith(sym),
                OpCode::NativeIntArithmetic {
                    op: crate::opcode::CompoundBaseOp::Pow,
                    unsigned: false,
                } => SOp::Divide(DivOp::NativePow),
                OpCode::Div => SOp::Divide(DivOp::Div),
                OpCode::IntDiv => SOp::Divide(DivOp::IntDiv),
                OpCode::IntMod => SOp::Divide(DivOp::IntMod),
                OpCode::Mod => SOp::Divide(DivOp::Mod),
                OpCode::Pow => SOp::Divide(DivOp::Pow),
                OpCode::DivisibleBy => SOp::Divide(DivOp::Divisible(true)),
                OpCode::NotDivisibleBy => SOp::Divide(DivOp::Divisible(false)),
                OpCode::Negate => SOp::Negate,
                OpCode::NumEq => SOp::NumCmp(NumCmp::Eq),
                OpCode::NumNe => SOp::NumCmp(NumCmp::Ne),
                OpCode::NumLt => SOp::NumCmp(NumCmp::Lt),
                OpCode::NumLe => SOp::NumCmp(NumCmp::Le),
                OpCode::NumGt => SOp::NumCmp(NumCmp::Gt),
                OpCode::NumGe => SOp::NumCmp(NumCmp::Ge),
                OpCode::Cmp => SOp::Order(OrderOp::Cmp),
                OpCode::Spaceship => SOp::Order(OrderOp::Numeric),
                OpCode::Leg => SOp::Order(OrderOp::Str),
                OpCode::StrEq => SOp::StrCmp(StrCmp::Eq),
                OpCode::StrNe => SOp::StrCmp(StrCmp::Ne),
                OpCode::StrLt => SOp::StrCmp(StrCmp::Lt),
                OpCode::StrGt => SOp::StrCmp(StrCmp::Gt),
                OpCode::StrLe => SOp::StrCmp(StrCmp::Le),
                OpCode::StrGe => SOp::StrCmp(StrCmp::Ge),
                OpCode::StrEqLocalConst { .. } | OpCode::StrCmpLocals { .. }
                    if let Some(s) = super::vm_spec_str_cmp::str_cmp_op(
                        body,
                        op,
                        (&declared, &plan),
                        (def, inv_offset),
                    ) =>
                {
                    s
                }
                OpCode::ReplaceBelow(n) if (1..=depth).contains(&(*n as usize + 1)) => {
                    SOp::ReplaceBelow(u8::try_from(*n).ok()?)
                }
                OpCode::DecontBelow(n) => SOp::DecontBelow(u8::try_from(*n).ok()?),
                OpCode::Not => SOp::Not,
                OpCode::InfixMin { chained: false } => SOp::MinMax(true),
                OpCode::InfixMax { chained: false } => SOp::MinMax(false),
                OpCode::Concat => SOp::Concat,
                OpCode::SetElem => SOp::ElemOf,
                OpCode::StringConcat(n) => SOp::Join(u8::try_from(*n).ok()?),
                OpCode::GetHashVar(name_idx)
                    if let Some(read) =
                        super::vm_spec_free::hash_var_read(body, *name_idx, &target) =>
                {
                    read
                }
                OpCode::BoolCoerce => SOp::Truthy,
                OpCode::Dup => SOp::Dup,
                OpCode::Pop => SOp::Pop,
                OpCode::JumpIfFalse(t)
                | OpCode::JumpIfTrue(t)
                | OpCode::JumpIfNotNil(t)
                | OpCode::Jump(t) => {
                    let t = super::vm_method_slot_frame::forward_target(*t, i, n)?;
                    // A jump out of a loop's body (`last`) is not compiled.
                    if open_loop.is_some_and(|(_, end)| t > end) {
                        return None;
                    }
                    jumps.push((ops.len(), t));
                    match op {
                        OpCode::JumpIfFalse(_) => SOp::JumpIfFalse(0),
                        OpCode::JumpIfTrue(_) => SOp::JumpIfTrue(0),
                        OpCode::JumpIfNotNil(_) => SOp::JumpIfDefined(0),
                        _ => SOp::Jump(0),
                    }
                }
                // As the body's last op its value is the result anyway.
                OpCode::Return if i + 1 == n && !region.running => {
                    i += 1;
                    continue;
                }
                OpCode::Return if depth == 1 && !region.running => SOp::Ret,
                // The topic's variable, named for a ladder that never writes
                // through `$_`.
                OpCode::TagContainerRef(..)
                    if matches!(body.ops.get(i + 1), Some(OpCode::GivenEnter { .. }))
                        && ladder_region(body, i + 1).is_some() =>
                {
                    i += 1;
                    continue;
                }
                OpCode::GivenEnter { .. }
                    if let Some(ladder) =
                        ladder_region(body, i).or_else(|| topic_region(body, i))
                        && let slot = ladder.slot
                        && !(!ladder.after_calls.is_empty()
                            && (open_loop.is_some() || in_given))
                        && (declared.contains(&slot)
                            || declared.len() < MAX_SPEC_LOCALS
                                && matches!(
                                    plan.locals.get(slot as usize),
                                    Some(LocalInit::Declared | LocalInit::Nil | LocalInit::Outer)
                                )) =>
                {
                    if !declared.contains(&slot) {
                        declared.push(slot);
                        loop_params.push(slot);
                    }
                    let local = local_index(&declared, slot)?;
                    let below = depth.checked_sub(1)?;
                    if !ladder.after_calls.is_empty() {
                        givens.push(SpecGiven::of_ladder(body, i, &ladder, (local, below))?);
                    }
                    topics.push(SpecTopic {
                        enter: ladder.start,
                        leave: ladder.leave,
                        local,
                        depth: below,
                    });
                    foreign.extend(ladder.foreign);
                    SOp::TempSet(local)
                }
                OpCode::GivenLeave if topics.last().is_some_and(|t| t.leave == i) => {
                    i += 1;
                    continue;
                }
                _ if let Some((slot, up)) = sunk_step(body, i)
                    && let Some(k) = local_index(&declared, slot)
                    && !arrays.contains(&slot)
                    && !hashes.contains(&slot)
                    && !loop_params.contains(&slot)
                    && steps_stay_in_type(body, scalar_type_of(body, &typed, slot)?) =>
                {
                    width = 2;
                    SOp::LocalStep(k, up)
                }
                OpCode::WrapVarRef { .. }
                    if let Some((slot, w)) = handed_out_variable(body, i)
                        && let Some(k) = local_index(&declared, slot)
                        && !arrays.contains(&slot)
                        && !hashes.contains(&slot)
                        && !loop_params.contains(&slot) =>
                {
                    width = w;
                    SOp::VarCell {
                        k,
                        tc: scalar_type_of(body, &typed, slot)?.unwrap_or(u32::MAX),
                    }
                }
                OpCode::WrapVarRef { slot, .. }
                    if matches!(ops.last(), Some(SOp::Attr(s)) if s == slot)
                        && super::vm_spec_attr_cell::cell_goes_into_list(body, i) =>
                {
                    SOp::AttrCell(*slot)
                }
                _ if let Some((check, read)) =
                    super::vm_spec_sub_enter::sub_index_arg(body, i, &code_params) =>
                {
                    ops.push(check);
                    src_ip.push(at);
                    read
                }
                _ if let Some(s) = guard_op(body, op, i, &code_params) => s,
                _ if let Some(s) = action_op(body, op, (i, match_param)) => s,
                _ if let Some(s) = super::vm_spec_sub_enter::marked_call(body, i)
                    && !at_target.iter().any(|(t, _)| *t == i + 1) =>
                {
                    width = 2;
                    s
                }
                _ if let Some(s) = super::vm_spec_sub_call::sub_call_op(body, i) => {
                    if matches!(s, SOp::CallImport { .. }) {
                        width = 2;
                    }
                    s
                }
                _ if let Some(s) = nested_op(body, i, &frees) => s,
                // `make`'s argument marker: `make` binds its argument raw,
                // and the value is all a compiled `Make` takes.
                _ if folds_into_make(body, op, (i, match_param)) => {
                    i += 1;
                    continue;
                }
                // On a branch (a forward jump's target is pending), the
                // frame runs the op: the branch's ops up to the join are
                // not compiled.
                _ if let Some(t) = deopt_join(&at_target, i, open_loop) => {
                    if super::vm_spec_tier::spec_tier_why() {
                        eprintln!("[mutsu spec-tier] frame runs ops {i}..{t} from {op:?}");
                    }
                    deopt_skip = t - i;
                    SOp::Deopt
                }
                // Off any branch and loop, the frame finishes the body from
                // here (a `die` after the branches that return).
                _ if open_loop.is_none() => {
                    if super::vm_spec_tier::spec_tier_why() {
                        eprintln!("[mutsu spec-tier] frame finishes from op {i}: {op:?}");
                    }
                    deopt_skip = n - i;
                    SOp::Deopt
                }
                _ => {
                    if super::vm_spec_tier::spec_tier_why() {
                        eprintln!("[mutsu spec-tier] declined at op {i}: {op:?}");
                    }
                    return None;
                }
            };
            let (takes, gives) = stack_effect(s);
            depth = depth.checked_sub(takes)? + gives;
            max_depth = max_depth.max(depth);
            match s {
                SOp::JumpIfFalse(_)
                | SOp::JumpIfTrue(_)
                | SOp::JumpIfDefined(_)
                | SOp::Jump(_)
                | SOp::ForStart { .. } => {
                    let (_, t) = *jumps.last()?;
                    match at_target.iter().find(|(at, _)| *at == t) {
                        Some(&(_, d)) if d != depth => return None,
                        Some(_) => {}
                        None => at_target.push((t, depth)),
                    }
                    if matches!(s, SOp::Jump(_)) {
                        live = false;
                    }
                }
                SOp::Ret | SOp::Deopt | SOp::ForLast(_) => live = false,
                _ => {}
            }
            ops.push(s);
            src_ip.push(at);
            i += match s {
                _ if fused.is_some() => 3,
                // Nothing after it on its branch runs here: on to the join.
                SOp::Deopt => deopt_skip,
                _ => width,
            };
        }
        if open_loop.is_some() {
            return None;
        }
        src_ip.push(u16::try_from(n).ok()?);
        if !region.running {
            start_of[n] = Some(u16::try_from(ops.len()).ok()?);
        }
        // Not live at the end: every path returned or left the body to the
        // frame.
        let joined =
            super::vm_method_kernel_stack::join_depths(&mut at_target, n, &mut depth, &mut live);
        if (!joined && live)
            || !at_target.is_empty()
            || (live && depth != usize::from(!region.running))
            || max_depth > MAX_SPEC_STACK
        {
            if super::vm_spec_tier::spec_tier_why() {
                eprintln!("[mutsu spec-tier] declined at the end: depth {depth}, max {max_depth}");
            }
            return None;
        }
        patch_jumps(&mut ops, &jumps, &start_of, &loops)?;
        super::vm_spec_attr_cell::cells_without_stores(&mut ops);
        super::vm_spec_body_finish::fuse_attr_index(&mut ops);
        let has_calls = ops_have_calls(&ops);
        let asks_names = super::vm_spec_body_finish::ops_ask_names(&ops);
        let reads_package = ops.iter().any(|s| matches!(s, SOp::HashVar(_)));
        let rets = ops.iter().filter(|s| matches!(s, SOp::Ret)).count();
        let returns_self = jumps.is_empty()
            && match ops.as_slice() {
                [.., SOp::SelfValue, SOp::Ret] => rets == 1,
                [.., SOp::SelfValue] => rets == 0,
                _ => false,
            };
        let leaf = ops_are_leaf(&ops);
        let captured = super::vm_spec_captures::captured_of(&target, &ops);
        let lazy_frame = super::vm_spec_body_kinds::frame_can_wait(&ops);
        let match_nums = super::vm_spec_body_typed::match_nums_of(body, &ops)?;
        for given in &mut givens {
            given.place(&start_of);
        }
        // The blocks of `maps` would read `$!` by name.
        if tries.iter().any(|t| t.catches()) && !maps.is_empty() {
            return None;
        }
        for region in &mut tries {
            // A region the frame finishes may take its end with it: no op of
            // it then runs up to the end.
            region.end_pc = start_of[region.end..].iter().find_map(|pc| *pc)?;
        }
        static NEXT_ID: AtomicU64 = AtomicU64::new(0);
        let id = NEXT_ID.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        Some(SpecBody {
            id,
            returns_self,
            leaf,
            lazy_frame,
            light_misses: AtomicU32::new(0),
            ops: ops.into_boxed_slice(),
            entry_tuple: args
                .iter()
                .map(crate::opcode::spec_profile::observed_kind)
                .collect(),
            accessor_slots: (0..accessors).map(|_| AtomicU64::new(0)).collect(),
            stores: !stored.is_empty(),
            locals: u8::try_from(declared.len()).ok()?,
            local_slots: declared
                .iter()
                .map(|s| super::vm_spec_body_loop::frame_slot(*s))
                .collect(),
            src_ip: src_ip.into_boxed_slice(),
            has_calls,
            asks_names,
            reads_package,
            accessor_calls: AtomicBool::new(false),
            attr_code_memo: AtomicU64::new(0),
            code_params,
            #[cfg(feature = "jit")]
            native_runs: AtomicU32::new(0),
            #[cfg(feature = "jit")]
            native: std::sync::OnceLock::new(),
            #[cfg(feature = "jit")]
            inlined: std::sync::OnceLock::new(),
            ret,
            ret_kinds: [AtomicU32::new(0), AtomicU32::new(0)],
            args_proved: AtomicBool::new(false),
            bail_streak: AtomicU32::new(0),
            disabled: AtomicBool::new(false),
            make_gate: std::array::from_fn(|_| AtomicU64::new(u64::MAX)),
            loops: loops.into_boxed_slice(),
            match_nums,
            kind_memos: (0..memos).map(|_| AtomicU64::new(0)).collect(),
            typed_decls: typed_decls.into_boxed_slice(),
            array_locals: arrays
                .iter()
                .filter_map(|s| local_index(&declared, *s))
                .fold(0u16, |m, k| m | (1 << k)),
            hash_locals: hashes
                .iter()
                .filter_map(|s| local_index(&declared, *s))
                .fold(0u16, |m, k| m | (1 << k)),
            seeds: seeds.into_boxed_slice(),
            running: region.running,
            stored_seeds,
            givens: givens.into_boxed_slice(),
            tries: tries.into_boxed_slice(),
            frees: frees.into_boxed_slice(),
            captured,
            captures_checked: AtomicU64::new(u64::MAX),
            topics: topics.into_boxed_slice(),
            maps: maps.into_boxed_slice(),
        })
    }

    /// The ops that may bail: S2's guards (ADR-22739 D3).
    // Cost: O(n), n = ops.
    pub(super) fn guard_count(&self) -> u64 {
        self.ops.iter().filter(|s| is_guard(**s)).count() as u64 + u64::from(self.stores)
    }
}
