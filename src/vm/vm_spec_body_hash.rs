//! The compile side of `vm_spec_exec_hash`: a method that takes its named
//! arguments as its own copies, builds a hash of them and fills it in a loop
//! (Math::NIntegrate's `transform` family), as one compiled op each.

use super::vm_spec_body::SOp;
use super::vm_spec_body_make::MakeScope;
use super::vm_spec_body_shape::local_index;
use super::*;

/// Whether named parameter `idx` of `def` can be bound at the run's entry
/// into a local of the run's own (`spec_seed_param`): one the frame's fast
/// binder binds without a container of the caller, an attribute or code. The
/// run's argument gate (`lean_args_ok`) has admitted the arguments by then.
// Cost: O(t), t = traits.
pub(super) fn spec_seed_ok(def: &crate::runtime::MethodDef, idx: usize) -> bool {
    let Some(pd) = def.param_defs.get(idx) else {
        return false;
    };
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

/// The `SetLocalDecl` slot of a `my %h = k => v, ...` whose list of Pairs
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
        OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        } if body.const_sym(*name_idx) == crate::sym!("elems") => (SOp::Elems, 1),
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
            if pair_list_decl(body, at).is_some_and(|(h, _)| sc.hashes.contains(&h)) =>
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
        } => (SOp::HashRowStore(hash_local(slot)?), 1),
        _ => return None,
    })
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
