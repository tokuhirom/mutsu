//! The compile side of `vm_spec_exec_hash`: a method that takes its named
//! arguments as its own copies, builds a hash of them and fills it in a loop
//! (Math::NIntegrate's `transform` family), as one compiled op each.

use super::vm_spec_body::SOp;
use super::vm_spec_body_make::MakeScope;
use super::vm_spec_body_shape::local_index;
use super::*;

/// Whether parameter `idx` of `def`, a named one or a positional
/// `@x is copy`, can be bound at the run's entry
/// into a local of the run's own (`spec_seed_param`): one the frame's fast
/// binder binds without a container of the caller, an attribute or code. The
/// run's argument gate (`lean_args_ok`) has admitted the arguments by then.
// Cost: O(t), t = traits.
pub(super) fn spec_seed_ok(def: &crate::runtime::MethodDef, idx: usize) -> bool {
    let Some(pd) = def.param_defs.get(idx) else {
        return false;
    };
    if crate::opcode::FastParamCheck::is_copied_array(pd) {
        return true;
    }
    let alias = crate::vm::named_alias_inner(pd).is_some();
    pd.named
        && !pd.slurpy
        && !pd.double_slurpy
        && !pd.sigilless
        && !pd.does_target
        && pd.trait_args.is_empty()
        && pd.traits.iter().all(|t| t == "copy")
        && (alias || (!pd.named_alias && pd.sub_signature.is_none()))
        && pd.where_constraint.is_none()
        && pd.captured_type_name().is_none()
        && !pd.binds_caller_container()
        && !pd.name.starts_with(['%', '&', '|'])
        && crate::value::attr_twigil_base(&pd.name).is_none()
        // An alias or a scalar needs its plan: the default it takes when
        // omitted is then a constant or a type object.
        && if pd.name.starts_with('@') {
            pd.default.is_none() && pd.type_constraint.is_none()
        } else {
            def.named_fast(idx).is_some() || pd.default.is_none()
        }
}

/// `%h.values` at body op `at` on a declared `%`, `.flat(:hammer)` of it, or
/// `.any` (`all`, `one`, `none`) of either: a chain the element-view and Seq
/// lanes answer without running user code.
// Cost: O(1).
fn values_chain(body: &CompiledCode, at: usize, sc: &MakeScope<'_>) -> bool {
    let name = |i: usize| match body.ops.get(i) {
        Some(
            OpCode::CallMethod {
                name_idx,
                arity,
                modifier_idx: None,
                quoted: false,
                ..
            }
            | OpCode::CallMethodMut {
                name_idx,
                arity,
                modifier_idx: None,
                quoted: false,
                ..
            },
        ) => Some((body.const_sym(*name_idx), *arity)),
        _ => None,
    };
    match name(at) {
        Some((m, 0)) if m == crate::sym!("values") => {
            matches!(at.checked_sub(1).and_then(|p| body.ops.get(p)),
                Some(OpCode::GetLocal(s)) if sc.hashes.contains(s))
        }
        Some((m, 1)) if m == crate::sym!("flat") => {
            matches!(
                at.checked_sub(1).and_then(|p| body.ops.get(p)),
                Some(OpCode::MakeNamedArg { .. })
            ) && at.checked_sub(4).is_some_and(|p| values_chain(body, p, sc))
        }
        Some((m, 0)) if crate::sym_in!(m, "any" | "all" | "one" | "none") => {
            at.checked_sub(1).is_some_and(|p| {
                name(p).is_some_and(|(m, _)| crate::sym_in!(m, "values" | "flat"))
                    && values_chain(body, p, sc)
            })
        }
        _ => false,
    }
}

/// The `SetLocalDecl` slot of a `my %h = k => v, ...` (or `= k => v`) whose list of Pairs
/// body op `at` is part of, and the number of Pairs.
// Cost: O(d), d = ops up to the declaration's store.
fn pair_list_decl(body: &CompiledCode, at: usize) -> Option<(u32, usize)> {
    let mut j = at;
    loop {
        match body.ops.get(j)? {
            OpCode::LoadConst(_)
            | OpCode::GetLocal(_)
            | OpCode::WrapVarRef { .. }
            | OpCode::LexImportInfix { .. }
            | OpCode::MakePair => j += 1,
            // `my %h = :$x`: the one Pair itself.
            OpCode::SetLocalDecl {
                slot,
                typechecked: false,
                ..
            } if j > at || matches!(body.ops.get(at.checked_sub(1)?), Some(OpCode::MakePair)) => {
                return matches!(body.ops.get(j.checked_sub(1)?), Some(OpCode::MakePair))
                    .then_some((*slot, 1));
            }
            OpCode::MakeArray(n) => {
                return match body.ops.get(j + 1)? {
                    OpCode::SetLocalDecl {
                        slot,
                        typechecked: false,
                        ..
                    } => Some((*slot, usize::try_from(*n).ok()?)),
                    _ => None,
                };
            }
            _ => return None,
        }
    }
}

/// The `MakePair` at body op `at`, maybe behind its lexical-import check.
// Cost: O(1).
fn list_pair(body: &CompiledCode, at: usize) -> Option<(SOp, usize)> {
    match body.ops.get(at)? {
        OpCode::MakePair => Some((
            SOp::ListPair {
                chain: u32::MAX,
                name: 0,
            },
            1,
        )),
        OpCode::LexImportInfix {
            chain_idx,
            name_idx,
        } if matches!(body.ops.get(at + 1), Some(OpCode::MakePair))
            && crate::vm::vm_value_helpers::const_str(body, *name_idx) == "infix:<=>>" =>
        {
            let (chain, name) = (*chain_idx, *name_idx);
            Some((SOp::ListPair { chain, name }, 2))
        }
        _ => None,
    }
}

/// Whether the Pair body op `at` makes is the body's value.
// Cost: O(1).
fn pair_is_value(body: &CompiledCode, at: usize) -> bool {
    let pair = at
        + usize::from(matches!(
            body.ops.get(at),
            Some(OpCode::LexImportInfix { .. })
        ));
    matches!(
        body.ops.get(pair..),
        Some([OpCode::MakePair] | [OpCode::MakePair, OpCode::ContainerizePair])
    )
}

/// The compiled op of body op `at` and the number of body ops it covers,
/// for the ops this module adds; `None` for any other op.
// Cost: O(d), d = ops up to a declaration's store; else O(1).
pub(super) fn hash_op(body: &CompiledCode, at: usize, sc: &MakeScope<'_>) -> Option<(SOp, usize)> {
    let at16 = u16::try_from(at).ok()?;
    let hash_local = |slot: &u32| {
        sc.hashes
            .contains(slot)
            .then(|| local_index(sc.declared, *slot))
            .flatten()
    };
    Some(match body.ops.get(at)? {
        OpCode::CallMethod { arity, .. } | OpCode::CallMethodMut { arity, .. }
            if values_chain(body, at, sc) =>
        {
            let arity = u8::try_from(*arity).ok()?;
            (SOp::ValuesChain { at: at16, arity }, 1)
        }
        // A Pair of the declaration's list: `k => $v` reads `$v` now, as the
        // hash store does with the variable the frame's Pair holds.
        OpCode::WrapVarRef { slot, .. }
            if matches!(at.checked_sub(1).and_then(|p| body.ops.get(p)),
                    Some(OpCode::GetLocal(s)) if s == slot)
                && sc.declared.contains(slot)
                && pair_list_decl(body, at).is_some_and(|(h, _)| sc.hashes.contains(&h)) =>
        {
            let (s, w) = list_pair(body, at + 1)?;
            (s, w + 1)
        }
        OpCode::MakePair | OpCode::LexImportInfix { .. }
            if pair_is_value(body, at)
                || pair_list_decl(body, at).is_some_and(|(h, _)| sc.hashes.contains(&h)) =>
        {
            list_pair(body, at)?
        }
        OpCode::MakeArray(_) => {
            let (h, n) = pair_list_decl(body, at)?;
            // Every element must be one of the Pairs above.
            let pairs = body.ops[..at]
                .iter()
                .rev()
                .take_while(|op| {
                    matches!(
                        op,
                        OpCode::LoadConst(_)
                            | OpCode::GetLocal(_)
                            | OpCode::WrapVarRef { .. }
                            | OpCode::LexImportInfix { .. }
                            | OpCode::MakePair
                    )
                })
                .filter(|op| matches!(op, OpCode::MakePair))
                .count();
            if pairs != n || n == 0 {
                return None;
            }
            let n = u8::try_from(n).ok()?;
            (
                SOp::HashDeclList {
                    k: hash_local(&h)?,
                    n,
                },
                2,
            )
        }
        OpCode::LexImportCall { chain_idx } => {
            let Some(OpCode::GetBareWord(name, _)) = body.ops.get(at + 1) else {
                return None;
            };
            let (chain, name) = (*chain_idx, *name);
            (SOp::ImportWord { chain, name }, 2)
        }
        // `|%h<k>`: the slip reads the entry through any container, so the
        // value serves where a method's receiver would need the cell.
        OpCode::IndexInvocantRef {
            is_positional: false,
            vivify: false,
            cell: false,
            ..
        } if matches!(
            (body.ops.get(at + 1), body.ops.get(at + 2)),
            (Some(OpCode::MakeSlip | OpCode::MakeListSlip(0)), _)
                | (
                    Some(OpCode::LexImportBuiltinOp { .. }),
                    Some(OpCode::MakeSlip | OpCode::MakeListSlip(0))
                )
        ) =>
        {
            (SOp::IndexKey, 1)
        }
        OpCode::SetLocalDecl { .. } => {
            let (h, n) = pair_list_decl(body, at)?;
            let k = hash_local(&h)?;
            let n = u8::try_from(n).ok()?;
            (SOp::HashDeclList { k, n }, 1)
        }
        OpCode::SetLocalRaw(slot) if sc.declared.contains(slot) => {
            (SOp::TempSet(local_index(sc.declared, *slot)?), 1)
        }
        OpCode::CallDefined => (SOp::Defined, 1),
        OpCode::IndexArgRef(m)
            if m.is_positional && matches!(m.mark.callee, crate::opcode::RwArgCallee::Code) =>
        {
            (
                SOp::IndexArgCode(u8::try_from(m.mark.stack_offset).ok()?),
                1,
            )
        }
        OpCode::RwArgCalleeBindsContainer(mark)
            if matches!(mark.callee, crate::opcode::RwArgCallee::Code) =>
        {
            (SOp::CodeArgPlain(u8::try_from(mark.stack_offset).ok()?), 1)
        }
        OpCode::CallOnValue {
            arity,
            arg_sources_idx: None,
            bare_args: false,
        } => {
            let arity = u8::try_from(*arity).ok()?;
            (SOp::CallValue { at: at16, arity }, 1)
        }
        OpCode::IndexAssignLocal {
            slot,
            is_positional: false,
            index_first: true,
            concat_append: false,
            element_share: false,
            ..
        } if matches!(body.local_attr_key(*slot as usize), Some((_, true, '%'))) => {
            (SOp::AttrHashStore(*slot), 1)
        }
        OpCode::IndexAssignLocal {
            slot,
            is_positional: false,
            index_first: true,
            concat_append: false,
            element_share: false,
            ..
        } => (SOp::HashStore(hash_local(slot)?), 1),
        OpCode::IndexAssignLocal {
            slot,
            is_positional: true,
            index_first: true,
            concat_append: false,
            element_share: false,
            ..
        } if matches!(body.local_attr_key(*slot as usize), Some((_, true, '@'))) => {
            (SOp::AttrElemStore(*slot), 1)
        }
        OpCode::IndexAssignExprNested {
            outer_positional: true,
            inner_positional: false,
            target_slot: Some(slot),
            ..
        } if sc.hashes.contains(slot) => (SOp::HashRowStore(hash_local(slot)?), 1),
        _ => {
            return super::vm_spec_own_array::own_array_op(body, at, sc)
                .or_else(|| super::vm_spec_elem_step::elem_step_op(body, at, sc))
                .or_else(|| super::vm_spec_carray::carray_op(body, at, sc))
                .or_else(|| super::vm_spec_nested_store::chain_store_op(body, at, sc));
        }
    })
}

/// Whether a body may store into scalar parameter `idx` (`SOp::SeedSet`): an
/// `is copy` one whose type, if any, its plan checks.
// Cost: O(t), t = traits.
pub(super) fn seed_store_ok(def: &crate::runtime::MethodDef, idx: usize) -> bool {
    def.param_defs.get(idx).is_some_and(|pd| {
        !pd.name.starts_with('@')
            && pd.traits.iter().any(|t| t == "copy")
            && (pd.type_constraint.is_none() || def.named_fast(idx).is_some())
    }) && spec_seed_ok(def, idx)
}

/// The slot `@x = |e` refills when its `MakeListSlip` is body op `at`.
// Cost: O(1).
pub(super) fn slip_refill_slot(body: &CompiledCode, at: usize) -> Option<u32> {
    match body.ops.get(at..at + 3)? {
        [
            OpCode::MakeListSlip(0),
            OpCode::CheckReadOnly(_),
            OpCode::SetLocal(slot),
        ] if body
            .locals
            .get(*slot as usize)
            .is_some_and(|n| n.starts_with('@')) =>
        {
            Some(*slot)
        }
        _ => None,
    }
}

/// Whether a compiled loop runs over the `my` `k` itself: a refill of it
/// inside the loop is the frame's, whose iterator keeps the old elements.
// Cost: O(n), n = ops.
pub(super) fn loop_reads_local(ops: &[SOp], k: u8) -> bool {
    ops.windows(2)
        .any(|w| matches!(w, [SOp::LocalGet(s), SOp::ForStart { .. }] if *s == k))
}

/// The slot of a `with` condition's temp that body op `at` first stores.
// Cost: O(n), n = bytes of the name.
pub(super) fn with_temp_slot(
    body: &CompiledCode,
    at: usize,
    locals: &[crate::vm::vm_method_frame_plan::LocalInit],
) -> Option<u32> {
    use crate::vm::vm_method_frame_plan::LocalInit;
    let OpCode::SetLocalRaw(slot) = body.ops.get(at)? else {
        return None;
    };
    let idx = *slot as usize;
    (crate::with_desugar::is_tmp_name(body.locals.get(idx)?)
        && matches!(
            locals.get(idx),
            Some(LocalInit::Declared | LocalInit::Nil | LocalInit::Outer)
        ))
    .then_some(*slot)
}

/// The slot of the temporary that body op `at` declares for what a call
/// returned (`$o.children.push: ...`), which no source names.
// Cost: O(n), n = bytes of the name.
pub(super) fn call_result_decl(
    body: &CompiledCode,
    at: usize,
    locals: &[crate::vm::vm_method_frame_plan::LocalInit],
) -> Option<u32> {
    use crate::vm::vm_method_frame_plan::LocalInit;
    let OpCode::SetVarDynamic {
        dynamic: false,
        local_slot: Some(slot),
        type_follows: false,
        bind_declaration: true,
        shadows_by_name: false,
        ..
    } = body.ops.get(at)?
    else {
        return None;
    };
    (holds_call_result(body, *slot)
        && matches!(
            locals.get(*slot as usize),
            Some(LocalInit::Declared | LocalInit::Nil | LocalInit::Outer)
        ))
    .then_some(*slot)
}

/// The slot of such a temporary that the four ops from body op `at` bind.
// Cost: O(n), n = bytes of the name.
pub(super) fn call_result_bind(body: &CompiledCode, at: usize) -> Option<u32> {
    let [
        OpCode::MarkBindContext,
        OpCode::MarkVarDeclContext,
        OpCode::MarkScalarBindContext,
        OpCode::SetLocal(slot),
    ] = body.ops.get(at..at + 4)?
    else {
        return None;
    };
    holds_call_result(body, *slot).then_some(*slot)
}

/// Whether local `slot` is such a temporary.
// Cost: O(n), n = bytes of the name.
pub(super) fn holds_call_result(body: &CompiledCode, slot: u32) -> bool {
    body.locals
        .get(slot as usize)
        .is_some_and(|name| crate::ast::call_result::is_call_result_name(name))
}
