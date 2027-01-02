//! Typed declarations, type tests and small built-in reads of compiled bodies
//! (ADR-22739 S3): the ops of a numerical-integration rule's loop body, as
//! `my Bool:D $w = @!error-weights[0] ~~ Numeric:D` and
//! `$sum += @!weights[$i] * $value if $value ~~ Numeric:D && !$value.isNaN`
//! spell them.

use super::vm_spec_body::SOp;
use super::vm_spec_body_shape::{local_index, plain_scalar_name};
use super::vm_spec_ops::StepSeed;
use super::*;

/// The most type memos (`SOp::TypeCheck`, `SOp::TypeMatch`) one body holds.
const MAX_SPEC_MEMOS: u16 = 16;

/// `SpecBody::match_nums`.
pub(super) type MatchNumsTable = Box<[(u16, Box<[f64]>)]>;

/// Whether a value's own magnitude, and not its kind alone, decides if type
/// `constraint` takes it, or as what: `UInt` refuses a negative `Int`, and a
/// sized native type wraps or rounds what is stored.
// Cost: O(|constraint|).
pub(super) fn value_decides_type(constraint: &str) -> bool {
    let root = constraint.split(':').next().unwrap_or(constraint);
    root == "UInt"
        || root == "num32"
        || (crate::runtime::native_types::is_native_int_type(root)
            && !crate::runtime::native_types::is_atomic_int_target_type(root))
}

/// Whether `constraint` is `UInt`, whose check a compiled store asks each value
/// itself (`spec_uint_check`).
// Cost: O(1).
pub(super) fn is_uint(constraint: &str) -> bool {
    matches!(constraint, "UInt" | "UInt:D" | "UInt:_")
}

/// Whether a compiled store checks a value for `constraint`.
// Cost: O(|constraint|).
fn checks_store(constraint: &str) -> bool {
    is_uint(constraint) || !value_decides_type(constraint)
}

/// What the compiler knows of the body's `my` scalars while it compiles one
/// op.
pub(super) struct TypedScope<'a> {
    /// The local slots of the body's `my` scalars (`LocalGet(k)` is `k`).
    pub(super) declared: &'a [u32],
    /// The declared slots with a type constraint, and the `@` ones: stored
    /// only through their declaration (`TypeCheck`, `ArrayDecl`).
    pub(super) typed: &'a [u32],
    /// The declared `@` slots.
    pub(super) arrays: &'a [u32],
    /// The type memos handed out so far.
    pub(super) memos: &'a mut u16,
}

/// The next free type memo of a body with `memos` of them taken.
// Cost: O(1).
pub(super) fn next_type_memo(memos: &mut u16) -> Option<u16> {
    let m = *memos;
    if m >= MAX_SPEC_MEMOS {
        return None;
    }
    *memos += 1;
    Some(m)
}

impl TypedScope<'_> {
    // Cost: O(1).
    fn next_memo(&mut self) -> Option<u16> {
        next_type_memo(self.memos)
    }

    /// A declared slot that is not typed: one a plain store may write.
    // Cost: O(k), k = declared locals.
    fn plain_local(&self, slot: u32) -> Option<u8> {
        if self.typed.contains(&slot) {
            return None;
        }
        local_index(self.declared, slot)
    }
}

/// The local slot `my T $x` declares at body op `at` (`SetVarDynamic` with
/// `type_follows`, then `SetVarTypeScoped`), for a plain scalar. The caller
/// folds both ops away: the body checks the value itself, and a frame that
/// continues the body registers the constraint first (`SpecResume`).
// Cost: O(1).
pub(super) fn typed_decl_slot(body: &CompiledCode, at: usize) -> Option<u32> {
    let OpCode::SetVarDynamic {
        name_idx,
        dynamic: false,
        local_slot: Some(slot),
        type_follows: true,
        bind_declaration: false,
        shadows_by_name: false,
        ..
    } = body.ops.get(at)?
    else {
        return None;
    };
    let Some(OpCode::SetVarTypeScoped {
        name_idx: typed_name,
        ..
    }) = body.ops.get(at + 1)
    else {
        return None;
    };
    (typed_name == name_idx
        && body
            .locals
            .get(*slot as usize)
            .is_some_and(|name| plain_scalar_name(name)))
    .then_some(*slot)
}

/// The type constant of the body's `my T $x` in local `slot`: the
/// `TypeCheck` its declaration's store runs. `None` for any other local.
// Cost: O(n), n = body ops.
fn scalar_decl_type(body: &CompiledCode, sc: &TypedScope<'_>, slot: u32) -> Option<u32> {
    if !sc.typed.contains(&slot) || sc.arrays.contains(&slot) {
        return None;
    }
    decl_type_constant(body, slot)
}

/// The type constant the declaration of local `slot` checks its value with.
// Cost: O(n), n = body ops.
pub(super) fn decl_type_constant(body: &CompiledCode, slot: u32) -> Option<u32> {
    body.ops.windows(2).find_map(|w| match w {
        [
            OpCode::TypeCheck(tc, Some(_), true, false),
            OpCode::SetLocalDecl {
                slot: s,
                typechecked: true,
                ..
            },
        ] if *s == slot => Some(*tc),
        _ => None,
    })
}

/// The type constant of the body's scalar in local `slot`: `Some(None)` when
/// it is not one of the `typed` ones, `None` when it is and its declaration
/// does not say.
// Cost: O(n), n = body ops.
pub(super) fn scalar_type_of(body: &CompiledCode, typed: &[u32], slot: u32) -> Option<Option<u32>> {
    if !typed.contains(&slot) {
        return Some(None);
    }
    decl_type_constant(body, slot).map(Some)
}

/// Whether the `SetVarTypeHoisted` of `name_idx` at `at` hoists a `my T $x`
/// declared later in `body` as a body local (`local_decl`).
// Cost: O(n), n = body ops after `at`.
pub(super) fn hoisted_decl_in_body(
    body: &CompiledCode,
    (at, name_idx): (usize, u32),
    locals: &[crate::vm::vm_method_frame_plan::LocalInit],
) -> bool {
    body.ops.iter().enumerate().skip(at + 1).any(|(j, op)| {
        matches!(op, OpCode::SetVarDynamic { name_idx: n, .. } if *n == name_idx)
            && matches!(local_decl(body, j, locals), Some((_, false)))
    })
}

/// The slot a `my T $x` (`typed_decl_slot`, `false`) or `my @x`
/// (`array_decl_slot`, `true`) declaration at `at` declares, when the frame
/// plan starts that slot empty.
// Cost: O(1).
pub(super) fn local_decl(
    body: &CompiledCode,
    at: usize,
    locals: &[crate::vm::vm_method_frame_plan::LocalInit],
) -> Option<(u32, bool)> {
    use crate::vm::vm_method_frame_plan::LocalInit;
    let typed = matches!(
        body.ops.get(at)?,
        OpCode::SetVarDynamic {
            type_follows: true,
            ..
        }
    );
    let decl = match typed.then(|| typed_decl_slot(body, at)).flatten() {
        Some(slot) => (slot, false),
        None => (array_decl_slot(body, at)?, true),
    };
    matches!(
        locals.get(decl.0 as usize),
        Some(LocalInit::Declared | LocalInit::Nil | LocalInit::Outer)
    )
    .then_some(decl)
}

/// The local slot `my @x` declares at body op `at` (its `SetVarDynamic`)
/// when its `my @x = e` store can be the tier's own (`SOp::ArrayDecl`): an
/// untyped plain `@` lexical the static half of the declaration lane admits
/// (`ENV_FREE_DECL_ARRAY`), or one a closure captures, as for
/// `hash_decl_slot`. An env mirror another op reads by name is written when a
/// frame goes on with the body (`apply_spec_resume`): no op of the tier does.
// Cost: O(1).
pub(super) fn array_decl_slot(body: &CompiledCode, at: usize) -> Option<u32> {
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
    (body.locals.get(idx)?.starts_with('@')
        && body
            .binding_descs
            .get(idx)
            .is_some_and(|d| d.flags.simple_array_local())
        && body.declared_constraint(idx) == crate::binding_desc::DeclaredConstraint::Untyped
        && flags & (crate::opcode::ENV_FREE_DECL_ARRAY | crate::opcode::ENV_FREE_DECL_CELLED) != 0)
        .then_some(*slot)
}

/// A zero-argument numeric method a compiled body answers itself for an
/// `Int` or a `Num` (`SOp::NumMethod`): `abs` (0), `isNaN` (1).
// Cost: O(1).
fn num_method(name: crate::symbol::Symbol) -> Option<u8> {
    if name == crate::sym!("abs") {
        Some(0)
    } else if name == crate::sym!("isNaN") {
        Some(1)
    } else {
        None
    }
}

/// The compiled op of body op `at` and the number of body ops it covers,
/// for the ops this module adds; `None` for any other op.
// Cost: O(k), k = declared locals.
pub(super) fn typed_op(
    body: &CompiledCode,
    cc: &CompiledCode,
    at: usize,
    sc: &mut TypedScope<'_>,
) -> Option<(SOp, usize)> {
    let next = body.ops.get(at + 1);
    Some(match body.ops.get(at)? {
        // `my T $x = e`'s check, then its store.
        OpCode::TypeCheck(tc, Some(_), true, false)
            if matches!(next, Some(OpCode::SetLocalDecl { slot, typechecked: true, .. })
                if sc.typed.contains(slot)) =>
        {
            if !checks_store(body.constants.get(*tc as usize)?.as_str()?) {
                return None;
            }
            let memo = sc.next_memo()?;
            (SOp::TypeCheck { tc: *tc, memo }, 1)
        }
        OpCode::SetLocalDecl {
            slot,
            typechecked: true,
            ..
        } if sc.typed.contains(slot) => (SOp::LocalSet(local_index(sc.declared, *slot)?), 1),
        // `$x = e` and `$x OP= e` on a `my T $x` of the body: the declaration's
        // check, then the store (the readonly check of a `my` never fails).
        OpCode::CheckReadOnly(_) | OpCode::CheckReadOnlyModify(_)
            if let Some(OpCode::SetLocal(idx)) = next
                && let Some(tc) = scalar_decl_type(body, sc, *idx) =>
        {
            if !checks_store(body.constants.get(tc as usize)?.as_str()?) {
                return None;
            }
            let memo = sc.next_memo()?;
            (SOp::TypeCheck { tc, memo }, 1)
        }
        OpCode::SetLocal(idx)
            if at > 0
                && matches!(
                    body.ops.get(at - 1),
                    Some(OpCode::CheckReadOnly(_) | OpCode::CheckReadOnlyModify(_))
                )
                && scalar_decl_type(body, sc, *idx).is_some() =>
        {
            (SOp::LocalSet(local_index(sc.declared, *idx)?), 1)
        }
        OpCode::SetLocalDecl {
            slot,
            typechecked: false,
            ..
        } if sc.arrays.contains(slot) => (
            SOp::ArrayDecl {
                k: local_index(sc.declared, *slot)?,
                at: u16::try_from(at).ok()?,
            },
            1,
        ),
        // `my @x = |e`.
        OpCode::MakeListSlip(0)
            if matches!(next, Some(OpCode::SetLocalDecl { slot, typechecked: false, .. })
                if sc.arrays.contains(slot)) =>
        {
            (SOp::SlipList, 1)
        }
        // `@x = e` on a `my @x` of the body (the readonly check of a `my`
        // never fails).
        OpCode::CheckReadOnly(_)
            if let Some(OpCode::SetLocal(slot)) = next
                && sc.arrays.contains(slot) =>
        {
            let k = local_index(sc.declared, *slot)?;
            let at = u16::try_from(at + 1).ok()?;
            (SOp::ArrayRefill { k, at, keep: false }, 2)
        }
        // The same in `c and @x = e`, whose value only a sink reads: naming
        // it (`TagContainerRef`) tells nobody anything.
        OpCode::AssignExprLocal(slot)
            if sc.arrays.contains(slot)
                && matches!(next, Some(OpCode::TagContainerRef(..)))
                && matches!(
                    body.ops.get(at + 2),
                    Some(OpCode::SinkPop(..) | OpCode::SinkPopKeepProxy(..))
                ) =>
        {
            let k = local_index(sc.declared, *slot)?;
            let at = u16::try_from(at).ok()?;
            (SOp::ArrayRefill { k, at, keep: true }, 2)
        }
        // `if e ~~ /.../`: only whether it matched.
        OpCode::SmartMatchExpr {
            rhs_pure_regex: true,
            negate,
            rhs_end,
            ..
        } => {
            super::vm_spec_match_truth::match_truth_at(body, at)?;
            let at16 = u16::try_from(at).ok()?;
            (
                SOp::MatchTruth {
                    at: at16,
                    negate: *negate,
                },
                *rhs_end as usize - at,
            )
        }
        // `e ~~ T` with a bare type name on the right (maybe behind its
        // lexical-import check): the type lane's match.
        OpCode::SmartMatchExpr {
            rhs_end,
            negate,
            rhs_is_match_regex: false,
            rhs_pure_regex: false,
            rhs_is_bare_topic: false,
            ..
        } => {
            let end = *rhs_end as usize;
            let bare = matches!(
                body.ops.get(at + 1..end)?,
                [OpCode::GetBareWord(..)] | [OpCode::LexImportCall { .. }, OpCode::GetBareWord(..)]
            ) || super::vm_spec_type_tests::joins_type_words(body.ops.get(at + 1..end)?)
                || super::vm_spec_type_tests::is_named_parameterization(
                    body,
                    body.ops.get(at + 1..end)?,
                );
            if !bare {
                // `e ~~ Inf | -Inf`: numeric constants on the right.
                const_num_rhs(body, at + 1, end)?;
                let at16 = u16::try_from(at).ok()?;
                return Some((
                    SOp::MatchNums {
                        at: at16,
                        negate: *negate,
                    },
                    end - at,
                ));
            }
            let memo = sc.next_memo()?;
            let at16 = u16::try_from(at).ok()?;
            (
                SOp::TypeMatch {
                    at: at16,
                    negate: *negate,
                    memo,
                },
                end - at,
            )
        }
        // `@!a.elems`.
        OpCode::GetLocal(idx)
            if super::vm_method_kernel_stack::attr_elems_call_after(cc, body, at, *idx) =>
        {
            (SOp::AttrElems(*idx), 2)
        }
        OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        }
        | OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
            named_spec_idx: None,
            ..
        } if let Some(m) = num_method(body.const_sym(*name_idx)) => (SOp::NumMethod(m), 1),
        // `$x OP= e` on the body's own `my`: its value, seeded with the
        // operator's identity while undefined.
        OpCode::GetLocalMetaAssign { slot, identity } => {
            let seed = StepSeed::of(*identity)?;
            if super::vm_spec_attr_step::stores_attribute(cc, body, *slot) {
                return Some((SOp::AttrMeta(*slot, seed), 1));
            }
            let k = match scalar_decl_type(body, sc, *slot) {
                Some(_) => local_index(sc.declared, *slot)?,
                None => sc.plain_local(*slot)?,
            };
            (SOp::LocalMeta(k, seed), 1)
        }
        // The same on an element read before it (`%h{$k} += e`).
        OpCode::MetaAssignIdentity(identity) => (SOp::MetaSeed(StepSeed::of(*identity)?), 1),
        OpCode::Decont => (SOp::Unscalar, 1),
        // `@!a.push(v)`, as a statement or for its value.
        OpCode::ArrayPush {
            target_slot: Some(slot),
            value_source_idx: None,
            ..
        } if matches!(cc.local_attr_key(*slot as usize), Some((_, _, '@'))) => match next {
            Some(OpCode::SinkPop(..) | OpCode::SinkPopKeepProxy(..)) => (SOp::AttrPush(*slot), 2),
            _ => (SOp::AttrPushValue(*slot), 1),
        },
        // `@!a.pop` / `@!a.shift` of the attribute just read.
        OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            target_slot: Some(slot),
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
            named_spec_idx: None,
            ..
        } if crate::sym_in!(body.const_sym(*name_idx), "pop" | "shift")
            && matches!(cc.local_attr_key(*slot as usize), Some((_, _, '@')))
            && matches!(at.checked_sub(1).and_then(|p| body.ops.get(p)),
                Some(OpCode::GetLocal(read)) if read == slot) =>
        {
            let first = body.const_sym(*name_idx) == crate::sym!("shift");
            (SOp::AttrTake(*slot, first), 1)
        }
        // `@!a = []`.
        OpCode::MakeRealArray(0) => match (next, body.ops.get(at + 2)) {
            (Some(OpCode::CheckReadOnly(_)), Some(OpCode::SetGlobal(name_idx, _))) => {
                let name = crate::vm::vm_value_helpers::const_str(body, *name_idx);
                let slot = body.locals.iter().position(|l| l == name)?;
                if !matches!(cc.local_attr_key(slot), Some((_, _, '@'))) {
                    return None;
                }
                (SOp::AttrClear(u32::try_from(slot).ok()?), 3)
            }
            _ => return None,
        },
        // Its store: the readonly check of a `my` never fails.
        OpCode::CheckReadOnlyModify(_) => match next {
            Some(OpCode::SetLocal(idx)) => (SOp::LocalSet(sc.plain_local(*idx)?), 2),
            // `$s ~= e`.
            Some(OpCode::ConcatAssignLocal(idx, seed)) => {
                let k = sc.plain_local(*idx)?;
                (SOp::ConcatLocal { k, seed: *seed }, 2)
            }
            // `$x .= name;`: the store of the call's value.
            Some(OpCode::AssignExprLocal(idx)) => match body.ops.get(at + 2..at + 4)? {
                [
                    OpCode::TagContainerRef(_, Some(tagged)),
                    OpCode::SinkPopAssign,
                ] if tagged == idx => (SOp::LocalSet(sc.plain_local(*idx)?), 4),
                _ => return None,
            },
            _ => return None,
        },
        _ => return None,
    })
}

/// Per `MatchNums` op of `ops`, its body op and the numbers it matches.
// Cost: O(o + r), o = ops, r = their right-side ops.
pub(super) fn match_nums_of(body: &CompiledCode, ops: &[SOp]) -> Option<MatchNumsTable> {
    ops.iter()
        .filter_map(|op| match op {
            SOp::MatchNums { at, .. } => Some(*at),
            _ => None,
        })
        .map(|at| {
            let i = usize::from(at);
            let Some(OpCode::SmartMatchExpr { rhs_end, .. }) = body.ops.get(i) else {
                return None;
            };
            let nums = const_num_rhs(body, i + 1, *rhs_end as usize)?;
            Some((at, nums.into_boxed_slice()))
        })
        .collect()
}

/// The numbers a smartmatch's right side `[from, to)` of `body` evaluates
/// to, when it is numeric constants, maybe negated, joined by `|`: an
/// `any` junction of them (a lone number is a one-element one). The
/// compiler emits `Negate` and `JunctionAny` only for the built-in
/// operators. `None` for any other right side.
// Cost: O(r), r = right-side ops.
fn const_num_rhs(body: &CompiledCode, from: usize, to: usize) -> Option<Vec<f64>> {
    // Each entry: the numbers of one operand.
    let mut stack: Vec<Vec<f64>> = Vec::new();
    for op in body.ops.get(from..to)? {
        match op {
            OpCode::LoadConst(idx) => {
                let c = body.constants.get(*idx as usize)?;
                let n = match (c.as_num(), c.as_int()) {
                    (Some(f), _) => f,
                    // Exactly representable, so `==` against a Num agrees.
                    (None, Some(i)) if i.unsigned_abs() < (1 << 53) => i as f64,
                    _ => return None,
                };
                stack.push(vec![n]);
            }
            OpCode::Negate => {
                let top = stack.last_mut()?;
                if top.len() != 1 {
                    return None;
                }
                top[0] = -top[0];
            }
            OpCode::JunctionAny => {
                let r = stack.pop()?;
                stack.last_mut()?.extend(r);
            }
            // The body checks these first (`match_nums_imports`).
            OpCode::LexImportInfix { .. } => {}
            _ => return None,
        }
    }
    match <[Vec<f64>; 1]>::try_from(stack) {
        Ok([nums]) => Some(nums),
        Err(_) => None,
    }
}

/// The import probes in front of the `|`s on the right side of the
/// `MatchNums` at body op `at`, as `(chain, name)`: the numbers are what the
/// side gives only while none finds an operator.
// Cost: O(r), r = right-side ops.
pub(super) fn match_nums_imports(
    body: &CompiledCode,
    at: usize,
) -> impl Iterator<Item = (u32, u32)> {
    let end = match body.ops.get(at) {
        Some(OpCode::SmartMatchExpr { rhs_end, .. }) => *rhs_end as usize,
        _ => at,
    };
    let side = body.ops.get(at + 1..end).unwrap_or_default();
    side.iter().filter_map(|op| match op {
        OpCode::LexImportInfix {
            chain_idx,
            name_idx,
        } => Some((*chain_idx, *name_idx)),
        _ => None,
    })
}

/// The join an op at body op `at` that the tier does not compile can skip
/// to: the nearest pending forward target (`pending`, `(target, depth)`
/// pairs), so `at` is on a branch that the frame finishes when it is taken.
/// Not past the end of the open loop's body (`open_loop`), whose
/// `RestoreForParam` must be compiled. `None` off any branch.
// Cost: O(t), t = pending targets.
pub(super) fn deopt_join(
    pending: &[(usize, usize)],
    at: usize,
    open_loop: Option<(usize, usize)>,
) -> Option<usize> {
    let t = pending.iter().map(|(t, _)| *t).filter(|t| *t > at).min()?;
    if open_loop.is_some_and(|(_, end)| t > end) {
        return None;
    }
    Some(t)
}

/// Whether the block scope at body op `at` ending at `end` can run as its
/// ops alone: it declares no routine or `state` (a topic it binds is the
/// binding op's to restore, not the scope's), and has no `when`/`default`/`succeed`/`proceed` whose signal it stops.
// Cost: O(b), b = ops of the block (its facts are indexed per chunk).
pub(super) fn transparent_block(body: &CompiledCode, at: usize, end: usize) -> bool {
    let facts = body.block_range_facts(at, end);
    !facts.declares_routines
        && facts.state_slots.is_empty()
        && body.ops.get(at + 1..end).is_some_and(|ops| {
            !ops.iter().any(|op| {
                matches!(
                    op,
                    OpCode::When { .. }
                        | OpCode::WhenTest { .. }
                        | OpCode::Default { .. }
                        | OpCode::Succeed
                        | OpCode::Proceed
                        | OpCode::SucceedBarrier { .. }
                )
            })
        })
}

/// Whether the five operands before the `__mutsu_subscript_adverb` call at
/// `at` end in a constant read-only adverb (`p`, `k`, `v`, `kv`), the
/// name of the subscripted variable (or `Nil`) and the associative marker, each pushed by its own
/// constant op and `ContainerizePair`; with `lexchain`, followed by a sixth,
/// the lexical-import chain marker (`__subscript_lexchain__N`).
// Cost: O(1).
pub(super) fn subscript_adverb_read_only(body: &CompiledCode, at: usize, lexchain: bool) -> bool {
    let const_str = |op: &OpCode| match op {
        OpCode::LoadConst(c) => body
            .constants
            .get(*c as usize)
            .and_then(|v| v.is_str_value().then(|| v.to_string_value())),
        _ => None,
    };
    let at = if lexchain {
        let chain_ok = matches!(
            at.checked_sub(2).and_then(|from| body.ops.get(from..at)),
            Some([chain, OpCode::ContainerizePair])
                if const_str(chain).is_some_and(|c| c.starts_with(crate::ast::SUBSCRIPT_LEXICAL_CHAIN_MARKER))
        );
        if !chain_ok {
            return false;
        }
        at - 2
    } else {
        at
    };
    let Some(from) = at.checked_sub(6) else {
        return false;
    };
    matches!(
        body.ops.get(from..at),
        Some([mode, OpCode::ContainerizePair, name, OpCode::ContainerizePair, marker, OpCode::ContainerizePair])
            if (matches!(name, OpCode::LoadNil) || const_str(name).is_some())
                && const_str(mode).is_some_and(|m| matches!(m.as_str(), "p" | "k" | "v" | "kv"))
                && const_str(marker).as_deref() == Some(crate::ast::SUBSCRIPT_ASSOCIATIVE_MARKER)
    )
}
