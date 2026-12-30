//! Which blocks `vm_spec_map_decl` runs over a list in place of the frame, and
//! what may take their results: read from the compiled body, before it runs.

use super::vm_spec_body_shape::local_index;
use super::*;

/// What consumes the list.
#[derive(Debug, Clone, Copy)]
pub(super) enum MapEnd {
    /// The body's `my @`, by its index.
    Decl(u8),
    /// The body's `my %`, which takes Pairs.
    HashDecl(u8),
    Sum,
    Elems,
    Max,
    Min,
    /// A reduction that folds the results next, maybe after an `&&` or `||`
    /// between them has asked whether there are any.
    Reduction,
    /// `.join`, with this constant.
    Join(Option<u32>),
    /// `so`.
    Bool,
    /// The value is the one element of a `.first`; without one it is `Nil`
    /// when `nil`.
    Item {
        nil: bool,
    },
}

impl MapEnd {
    /// It stores a variable, and leaves no value.
    // Cost: O(1).
    pub(super) fn stores(self) -> bool {
        matches!(self, MapEnd::Decl(_) | MapEnd::HashDecl(_))
    }

    /// The method of the Seq it calls.
    // Cost: O(1).
    pub(super) fn method(self) -> Option<Symbol> {
        match self {
            MapEnd::Decl(_) | MapEnd::HashDecl(_) | MapEnd::Reduction | MapEnd::Item { .. } => None,
            MapEnd::Bool => Some(crate::sym!("Bool")),
            MapEnd::Max => Some(crate::sym!("max")),
            MapEnd::Min => Some(crate::sym!("min")),
            MapEnd::Sum => Some(crate::sym!("sum")),
            MapEnd::Elems => Some(crate::sym!("elems")),
            MapEnd::Join(_) => Some(crate::sym!("join")),
        }
    }
}

/// The op after body op `at`, or after it when it is a `ContainerizePair`.
// Cost: O(1).
pub(super) fn after_containerize(body: &CompiledCode, at: usize) -> usize {
    at + usize::from(matches!(body.ops.get(at), Some(OpCode::ContainerizePair)))
}

/// `cc`, or its twin with the attributes it reads as captures.
// Cost: O(l), l = its locals; O(n) for a twin, n = its ops.
fn captured_attrs(cc: &Arc<CompiledCode>) -> Option<Arc<CompiledCode>> {
    use crate::opcode::attr_capture_code::is_private_attr_local;
    if !cc.locals.iter().any(|name| is_private_attr_local(name)) {
        return Some(cc.clone());
    }
    cc.derive_attr_capture_code().map(Arc::new)
}

/// The code of the pure block of `arity` parameters that body op `at` makes: a
/// pointy block's or a WhateverCode's own, a `{ $_ }`'s topic twin.
// Cost: O(n), n = the block's ops and AST nodes.
pub(super) fn map_block(body: &CompiledCode, at: usize, arity: usize) -> Option<Arc<CompiledCode>> {
    let code = |idx: &u32| body.closure_compiled_codes.get(*idx as usize);
    let decl = |idx: &u32| body.stmt_pool.get(*idx as usize);
    match body.ops.get(at)? {
        OpCode::MakeAnonSubParams(
            idx,
            Some(cc),
            false,
            None,
            crate::ast::RoutineDeclarator::PointyBlock,
        )
        | OpCode::MakeLambda(idx, Some(cc), _) => {
            let cc = captured_attrs(code(cc)?)?;
            plain_block(decl(idx)?, &cc, arity).then_some(cc)
        }
        OpCode::MakeAnonSub(idx, Some(cc), true) if arity == 1 => {
            let Stmt::Block(stmts) = decl(idx)? else {
                return None;
            };
            let own = captured_attrs(code(cc)?)?;
            // Every reader copies the results (`MapEnd`), or takes elements of
            // the list by the block's verdict.
            let twin = super::vm_closure_topic_twin::topic_copy_twin(stmts, &own)?;
            (pure_shape(&twin, 1) && !has_phaser(stmts)).then_some(twin)
        }
        _ => None,
    }
}

/// [`map_block`] for a `{ $_ => ... }`, which only a hash that copies the Pairs
/// may take.
// Cost: O(n), n = the block's ops and AST nodes.
pub(super) fn pair_block(body: &CompiledCode, at: usize) -> Option<Arc<CompiledCode>> {
    let OpCode::MakeAnonSub(idx, Some(cc), true) = body.ops.get(at)? else {
        return None;
    };
    let Stmt::Block(stmts) = body.stmt_pool.get(*idx as usize)? else {
        return None;
    };
    let own = captured_attrs(body.closure_compiled_codes.get(*cc as usize)?)?;
    let twin = super::vm_closure_topic_twin::topic_pair_twin(stmts, &own)?;
    (pure_shape(&twin, 1) && !has_phaser(stmts)).then_some(twin)
}

/// How body op `at` takes the one element it finds on the stack: only ops that
/// read it, for the frame hands them the element's container.
// Cost: O(1).
pub(super) fn item_end(body: &CompiledCode, at: usize) -> Option<MapEnd> {
    match body.ops.get(at)? {
        OpCode::DerefResult | OpCode::JumpIfFalse(..) => Some(MapEnd::Item { nil: true }),
        OpCode::SetLocalDecl {
            typechecked: false, ..
        } => Some(MapEnd::Item { nil: false }),
        _ => None,
    }
}

/// What takes the list that body op `at` finds on the stack, and its last op.
// Cost: O(k), k = the body's variables.
pub(super) fn map_end(
    body: &CompiledCode,
    at: usize,
    (declared, arrays, hashes): (&[u32], &[u32], &[u32]),
) -> Option<(MapEnd, usize)> {
    match body.ops.get(at)? {
        OpCode::SetLocalDecl {
            slot,
            typechecked: false,
            ..
        } if arrays.contains(slot) => Some((MapEnd::Decl(local_index(declared, *slot)?), at)),
        OpCode::SetLocalDecl {
            slot,
            typechecked: false,
            ..
        } if hashes.contains(slot) => Some((MapEnd::HashDecl(local_index(declared, *slot)?), at)),
        OpCode::LoadConst(c) if body.constants.get(*c as usize)?.is_str_value() => {
            let call = after_containerize(body, at + 1);
            (plain_call(body, call, 1)? == crate::sym!("join"))
                .then_some((MapEnd::Join(Some(*c)), call))
        }
        OpCode::BoolCoerce => Some((MapEnd::Bool, at)),
        // (The list is the last op's: the fold is an op of its own.)
        _ if super::vm_spec_reduce::reduce_shape(body, at).is_some()
            || reduced_after_test(body, at) =>
        {
            Some((MapEnd::Reduction, at - 1))
        }
        _ => match plain_call(body, at, 0)? {
            name if name == crate::sym!("max") => Some((MapEnd::Max, at)),
            name if name == crate::sym!("min") => Some((MapEnd::Min, at)),
            name if name == crate::sym!("sum") => Some((MapEnd::Sum, at)),
            name if name == crate::sym!("elems") => Some((MapEnd::Elems, at)),
            name if name == crate::sym!("join") => Some((MapEnd::Join(None), at)),
            _ => None,
        },
    }
}

/// Whether body op `at` starts `l && e` or `l || e` over the list `l` it finds
/// on the stack, whose value ends as the operand of a `[&&]` or `[||]`, maybe
/// through more of them (`l && e && f`): each asks it for its truth alone, and
/// the fold reads it.
// Cost: O(t), t = the tests up to the fold.
fn reduced_after_test(body: &CompiledCode, mut at: usize) -> bool {
    let mut tested = false;
    while let Some(
        [
            OpCode::Dup,
            OpCode::JumpIfFalse(end) | OpCode::JumpIfTrue(end),
            ..,
        ],
    ) = body.ops.get(at..)
    {
        // (Forward only, so this ends.)
        match usize::try_from(*end) {
            Ok(end) if end > at => at = end,
            _ => return false,
        }
        tested = true;
    }
    tested
        && matches!(
            super::vm_spec_reduce::reduce_shape(body, at),
            Some((
                super::vm_spec_ops::SOp::Reduce {
                    op: b'&' | b'|',
                    ..
                },
                _
            ))
        )
}

/// Whether the one parameter of a block compiled as `cc` is only asked for an
/// element or its size (`*.[1]`, `*.elems == $n`): then it may be a list, for
/// nothing can tell how it is held.
// Cost: O(n), n = the block's ops.
pub(super) fn reads_rows(cc: &CompiledCode) -> bool {
    let ops = &cc.ops;
    !ops.is_empty()
        && ops.iter().enumerate().all(|(at, op)| match op {
            OpCode::GetLocal(0) => {
                plain_call(cc, at + 1, 0).is_some_and(|name| crate::sym_in!(name, "elems" | "end"))
                    || matches!(
                        ops.get(at + 1..at + 3),
                        Some([
                            OpCode::LoadConst(_) | OpCode::GetUpvalue { .. },
                            OpCode::Index {
                                is_positional: true
                            } | OpCode::IndexTailElem {
                                is_positional: true
                            },
                        ])
                    )
            }
            OpCode::CallMethod { .. } | OpCode::CallMethodMut { .. } => {
                at > 0 && matches!(ops.get(at - 1), Some(OpCode::GetLocal(0)))
            }
            OpCode::LoadConst(_)
            | OpCode::GetUpvalue { .. }
            | OpCode::Index {
                is_positional: true,
            }
            | OpCode::IndexTailElem {
                is_positional: true,
            }
            | OpCode::NumEq
            | OpCode::NumNe
            | OpCode::NumLt
            | OpCode::NumLe
            | OpCode::NumGt
            | OpCode::NumGe
            | OpCode::Add
            | OpCode::Sub
            | OpCode::Mul => true,
            _ => false,
        })
}

/// The name of the method that body op `at` calls with `arity` plain
/// positional arguments.
// Cost: O(1).
pub(super) fn plain_call(body: &CompiledCode, at: usize, arity: u32) -> Option<Symbol> {
    match body.ops.get(at)? {
        OpCode::CallMethod {
            name_idx,
            arity: n,
            modifier_idx: None,
            quoted: false,
            ..
        }
        | OpCode::CallMethodMut {
            name_idx,
            arity: n,
            modifier_idx: None,
            quoted: false,
            named_spec_idx: None,
            ..
        } if *n == arity => Some(body.const_sym(*name_idx)),
        _ => None,
    }
}

/// Whether `decl`, compiled as `cc`, is a pointy block of `arity` untyped
/// `$` parameters whose body the light closure call takes and calls nothing
/// from: then only its value can show that it ran.
// Cost: O(n), n = the block's ops and statements.
fn plain_block(decl: &Stmt, cc: &CompiledCode, arity: usize) -> bool {
    let Stmt::SubDecl {
        params,
        param_defs,
        custom_traits,
        return_type: None,
        is_rw: false,
        is_raw: false,
        multi: false,
        body,
        ..
    } = decl
    else {
        return false;
    };
    (cc.is_pointy_block || cc.is_whatever_code)
        && custom_traits.is_empty()
        && params.len() == arity
        && pure_shape(cc, arity)
        && !has_phaser(body)
        && params.iter().zip(&cc.locals).all(|(name, local)| {
            name == local
                && (super::vm_spec_body_shape::plain_scalar_name(name) || cc.is_whatever_code)
        })
        // (`-> $x` with nothing else to say has no definition.)
        && matches!(param_defs.len(), n if n == arity || (n == 0 && arity == 1))
        && param_defs.iter().all(|pd| {
            !(pd.named
                || pd.slurpy
                || pd.double_slurpy
                || pd.is_invocant
                || pd.sigilless
                || pd.onearg
                || pd.does_target
                || pd.optional_marker)
                && !pd.declares_self_lexical()
                && !pd.is_type_only()
                && pd.type_constraint.is_none()
                && pd.type_capture.is_none()
                && pd.default.is_none()
                && pd.literal_value.is_none()
                && pd.where_constraint.is_none()
                && pd.sub_signature.is_none()
                && pd.outer_sub_signature.is_none()
                && pd.code_signature.is_none()
                && pd.shape_constraints.is_none()
                && pd.traits.is_empty()
        })
}

/// Whether a block compiled as `cc` takes `arity` values and calls nothing but
/// methods of them: when its compiled body is a leaf too
/// (`SpecBody::runs_as_map_block`), which answers built-in rows and generated
/// accessors alone, only its value can show that it ran.
// Cost: O(1) after the block's first question, O(n) for that, n = its ops.
fn pure_shape(cc: &CompiledCode, arity: usize) -> bool {
    cc.light_closure_shape
        .get_or_init(|| crate::light_closure_shape::LightClosureShape::of(cc))
        .as_ref()
        .is_some_and(|shape| {
            shape.params as usize == arity
                && shape.first_param == 0
                && shape.lexical_calls.is_empty()
                && shape.named_captures.is_empty()
                && !shape.reads_self
                && shape.written_params == 0
                && shape.bare_words.is_empty()
                && shape.code_var_upvalues.is_empty()
                && !shape.needs_names
                && !shape.lists_topic
                && shape.deferred_slots == 0
        })
}

/// Whether a block of these statements has a phaser of its own.
// Cost: O(n), n = its statements.
fn has_phaser(body: &[Stmt]) -> bool {
    body.iter().any(|s| matches!(s, Stmt::Phaser { .. }))
}

/// What `end` makes of the block's results.
// Cost: O(e), e = `out`, plus the length of a joined text.
pub(super) fn map_value(body: &CompiledCode, end: MapEnd, out: Vec<Value>) -> Option<Value> {
    // Only numbers and strings: anything else may have a method to call.
    let plain = |v: &Value| v.is_str_value() || v.builtin_scalar_type().is_some();
    let number = |v: &Value| plain(v) && !v.is_str_value();
    let of_numbers = |method: Symbol, out: Vec<Value>| {
        out.iter().all(number).then_some(())?;
        crate::builtins::native_method_0arg(&Value::real_array(out), method)?.ok()
    };
    match end {
        MapEnd::Decl(_) | MapEnd::HashDecl(_) => None,
        MapEnd::Item { nil } => match out.into_iter().next() {
            None => nil.then_some(Value::NIL),
            item => item,
        },
        MapEnd::Bool => Some(Value::truth(!out.is_empty())),
        MapEnd::Elems => Some(Value::int(i64::try_from(out.len()).ok()?)),
        MapEnd::Reduction => out.iter().all(plain).then(|| Value::real_array(out)),
        MapEnd::Sum | MapEnd::Max | MapEnd::Min => of_numbers(end.method()?, out),
        MapEnd::Join(separator) => {
            out.iter().all(plain).then_some(())?;
            let list = Value::real_array(out);
            let join = crate::sym!("join");
            match separator {
                None => crate::builtins::native_method_0arg(&list, join)?.ok(),
                Some(c) => {
                    let separator = body.constants.get(c as usize)?;
                    crate::builtins::native_method_1arg(&list, join, separator)?.ok()
                }
            }
        }
    }
}
