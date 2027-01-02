//! The compile side of `vm_spec_exec_make`: the body ops of a method that
//! builds objects from a list (ML::TriesWithFrequencies' `make`), as one
//! compiled op each.

use super::vm_spec_body::SOp;
use super::vm_spec_body_shape::local_index;
use super::*;

/// What the compiler knows of the body's `my` variables while it compiles
/// one op.
pub(super) struct MakeScope<'a> {
    /// The local slots of the body's `my` variables.
    pub(super) declared: &'a [u32],
    /// The declared `%` slots.
    pub(super) hashes: &'a [u32],
    /// The declared `@` slots.
    pub(super) arrays: &'a [u32],
}

/// The compiled op of body op `at` and the number of body ops it covers,
/// for the ops this module adds; `None` for any other op.
// Cost: O(1).
pub(super) fn make_op(body: &CompiledCode, at: usize, sc: &MakeScope<'_>) -> Option<(SOp, usize)> {
    let ops = &body.ops;
    Some(match ops.get(at)? {
        OpCode::MakeNamedArg {
            readonly: false,
            lazy: false,
        } => (SOp::NamedPair, 1),
        OpCode::MakeHash(n) => (SOp::MakeHash(u16::try_from(*n).ok()?), 1),
        // `$array[$i] = v`: the frame asks a typed CArray's own store before
        // any imported subscript operator.
        // `$a .. $b` in a unit with imports: the built-in range, unless one of
        // them is an operator of that name.
        OpCode::LexImportInfix {
            chain_idx,
            name_idx,
        } if matches!(
            ops.get(at + 1),
            Some(OpCode::MakeRange | OpCode::MakeRangeExcl)
        ) =>
        {
            (
                SOp::NoOpImport {
                    chain: *chain_idx,
                    name: *name_idx,
                },
                1,
            )
        }
        OpCode::LexImportBuiltinOp { .. }
            if let Some((s, w)) = super::vm_spec_carray::carray_op(body, at + 1, sc)
                && matches!(s, SOp::CArrayStore(_)) =>
        {
            (s, w + 1)
        }
        OpCode::LexImportBuiltinOp {
            chain_idx,
            name_idx,
        } => (
            SOp::NoOpImport {
                chain: *chain_idx,
                name: *name_idx,
            },
            1,
        ),
        OpCode::MakeLambda(idx, cc_idx, true) => {
            let (k, upto) = super::vm_index_from_end::whatever_minus_const(body, *idx, *cc_idx)?;
            let k = u16::try_from(k).ok()?;
            let mut j = at + 1;
            if matches!(ops.get(j), Some(OpCode::LexImportBuiltinOp { .. })) {
                j += 1;
            }
            let after = ops.get(j + 1);
            let ok = match ops.get(j)? {
                OpCode::Index {
                    is_positional: true,
                }
                | OpCode::IndexInvocantRef {
                    is_positional: true,
                    vivify: false,
                    slice_cells: false,
                    cell: false,
                } => !upto || reverse_call(body, after),
                // The named argument's value (`key => @chars[*-1]`): the
                // subscript reads a WhateverCode index as a plain element.
                OpCode::IndexAutovivifyLazyTerminal {
                    is_positional: true,
                    raw_list_elem: false,
                } => {
                    !upto
                        && matches!(
                            after,
                            Some(OpCode::MakeNamedArg {
                                readonly: false,
                                lazy: false
                            })
                        )
                }
                _ => false,
            };
            if !ok {
                return None;
            }
            let at16 = u16::try_from(at).ok()?;
            (SOp::FromEnd { k, upto, at: at16 }, j + 1 - at)
        }
        // `k => $v` copied into a hash declaration or a `push`.
        OpCode::WrapVarRef { slot, .. }
            if at > 0
                && matches!(ops.get(at - 1), Some(OpCode::GetLocal(s)) if s == slot)
                && sc.declared.contains(slot) =>
        {
            let mut j = at + 1;
            let (chain, name) = match ops.get(j) {
                Some(OpCode::LexImportInfix {
                    chain_idx,
                    name_idx,
                }) if crate::vm::vm_value_helpers::const_str(body, *name_idx) == "infix:<=>>" => {
                    j += 1;
                    (*chain_idx, *name_idx)
                }
                _ => (u32::MAX, 0),
            };
            if !matches!(ops.get(j), Some(OpCode::MakePair)) {
                return None;
            }
            // The receiver held in a temporary meanwhile is read again before
            // the call.
            let call = match (ops.get(j + 3), ops.get(j + 4)) {
                (Some(OpCode::GetLocal(held)), Some(OpCode::ReplaceBelow(2)))
                    if super::vm_spec_body_hash::holds_call_result(body, *held) =>
                {
                    j + 5
                }
                _ => j + 3,
            };
            let copied = match (ops.get(j + 1), ops.get(j + 2), ops.get(call)) {
                (
                    Some(OpCode::ContainerizePair),
                    Some(OpCode::SetLocalDecl {
                        slot: h,
                        typechecked: false,
                        ..
                    }),
                    _,
                ) => sc.hashes.contains(h),
                (
                    Some(OpCode::ContainerizePair),
                    Some(OpCode::ContainerizePair),
                    Some(OpCode::CallMethod {
                        name_idx,
                        arity: 1,
                        modifier_idx: None,
                        quoted: false,
                        arg_sources_idx: None,
                    }),
                ) => body.const_sym(*name_idx) == crate::sym!("push"),
                _ => false,
            };
            if !copied {
                return None;
            }
            (SOp::PairOf { chain, name }, j + 1 - at)
        }
        OpCode::SetLocalDecl {
            slot,
            typechecked: false,
            ..
        } if sc.hashes.contains(slot)
            && !matches!(
                at.checked_sub(1).and_then(|p| ops.get(p)),
                Some(OpCode::MakePair)
            ) =>
        {
            (SOp::HashDecl(local_index(sc.declared, *slot)?), 1)
        }
        _ => return None,
    })
}

/// `.reverse` with no argument (a loop's source).
// Cost: O(1).
fn reverse_call(body: &CompiledCode, op: Option<&OpCode>) -> bool {
    matches!(
        op,
        Some(
            OpCode::CallMethod {
                name_idx,
                arity: 0,
                modifier_idx: None,
                quoted: false,
                arg_sources_idx: None,
            } | OpCode::CallMethodMut {
                name_idx,
                arity: 0,
                modifier_idx: None,
                quoted: false,
                arg_sources_idx: None,
                named_spec_idx: None,
                ..
            }
        ) if body.const_sym(*name_idx) == crate::sym!("reverse")
    )
}

/// The local slot `my %h` declares at body op `at` (its `SetVarDynamic`)
/// when its `my %h = e` store can be the tier's own (`SOp::HashDecl`): an
/// untyped plain `%` lexical the static half of the declaration lane admits
/// (`ENV_FREE_DECL_HASH`) and nothing reads by name. One a closure captures
/// (`ENV_FREE_DECL_CELLED`) serves too: the tier makes no closure, and a frame
/// that continues the body puts it in its cell first (`apply_spec_resume`).
// Cost: O(1).
pub(super) fn hash_decl_slot(
    body: &CompiledCode,
    at: usize,
    locals: &[crate::vm::vm_method_frame_plan::LocalInit],
) -> Option<u32> {
    use crate::vm::vm_method_frame_plan::LocalInit;
    let OpCode::SetVarDynamic {
        dynamic: false,
        local_slot: Some(slot),
        type_follows: false,
        bind_declaration: false,
        shadows_by_name: false,
        ..
    } = body.ops.get(at)?
    else {
        return None;
    };
    let idx = *slot as usize;
    let flags = body.env_free_decl_static(idx);
    (body.locals.get(idx)?.starts_with('%')
        && body
            .binding_descs
            .get(idx)
            .is_some_and(|d| d.flags.simple_hash_local())
        && body.declared_constraint(idx) == crate::binding_desc::DeclaredConstraint::Untyped
        && flags & (crate::opcode::ENV_FREE_DECL_HASH | crate::opcode::ENV_FREE_DECL_CELLED) != 0
        && matches!(
            locals.get(idx),
            Some(LocalInit::Declared | LocalInit::Nil | LocalInit::Outer)
        ))
    .then_some(*slot)
}
