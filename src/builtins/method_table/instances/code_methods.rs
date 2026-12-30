//! `Routine`'s `wrap`, `unwrap`, `is-wrapped`, `add_dispatchee`, `candidates`,
//! `dispatchees`, `cando`, `rw` and `yada`, `Block`'s `WHY` and phaser
//! methods, and `Code`'s `assuming`, `cando`, `prec`, `precedence`,
//! `associative` and `is-implementation-detail` (ADR-11276 §9.166).
//!
//! Rakudo declares `cando` twice: `Routine.cando` answers the candidates of a
//! routine's whole multi family that bind a capture, `Code.cando` only the code
//! object itself when its own signature does. A block reaches `Code`'s.
//!
//! A code object is a `&name` handle on a routine the registry holds or a
//! `Sub` carrying its own data, and the two answer each of these methods from
//! different state, so a row has one body per kind
//! (`Interpreter::routine_handle_*` and `sub_*`, `runtime/methods_code_*rows.rs`)
//! and its handler picks by kind ([`by_kind`]). The rows are reached through
//! the owner chain of [`super::code_class::owners_of`] from the callable
//! dispatch, ahead of the kind's own dispatcher. A method object (an instance
//! of a code class) is the third kind (`Interpreter::method_object_code_row`,
//! §9.167), and a regex the fourth ([`super::code_regex`]).

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::runtime::{CodeOp, Interpreter, PrecQuery, TraitQuery};
use crate::value::{RuntimeError, SubData, Value, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;
type HandleFn = fn(&mut Interpreter, &Value, &str, &str, CodeOp, Vec<Value>, bool) -> Answer;
type SubFn = fn(&mut Interpreter, &Value, &SubData, CodeOp, Vec<Value>) -> Answer;

const NULLARY: RowFlags = RowFlags::OWNER_ONLY;
const ARGS: RowFlags = RowFlags::OWNER_ONLY
    .or(RowFlags::ANY_ARGS)
    .or(RowFlags::OBJECT_ARGS)
    .or(RowFlags::JUNCTION_ARGS);

macro_rules! row {
    ($owner:literal, $name:literal, $op:ident, $arity:literal, $flags:expr, $handle:ident, $sub:ident) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: $arity,
            handler: Handler::Interp({
                fn handler(
                    interp: &mut Interpreter,
                    target: &Value,
                    args: &[Value],
                    named: Named<'_>,
                ) -> Answer {
                    let mut all = args.to_vec();
                    all.extend_from_slice(named.pairs());
                    by_kind(
                        interp,
                        target,
                        CodeOp::$op,
                        all,
                        Interpreter::$handle,
                        Interpreter::$sub,
                    )
                }
                handler
            }),
            flags: $flags,
            named: &[],
        }
    };
}

/// A `Code` precedence row: it passes its own [`PrecQuery`] to the body for
/// the receiver's kind, so no body reads the method name (ADR-11276 §9.218).
macro_rules! prec_row {
    ($name:literal, $query:ident) => {
        MethodRow {
            owner: "Code",
            name: $name,
            arity: 0,
            handler: Handler::Interp({
                fn handler(
                    interp: &mut Interpreter,
                    target: &Value,
                    args: &[Value],
                    named: Named<'_>,
                ) -> Answer {
                    prec_by_kind(interp, target, args, named, PrecQuery::$query)
                }
                handler
            }),
            flags: NULLARY,
            named: &[],
        }
    };
}

/// A row for the method a core `is` trait gives a routine; it declines for a
/// routine without the trait, which has no such method.
macro_rules! trait_row {
    ($name:literal, $query:ident) => {
        MethodRow {
            owner: "Routine",
            name: $name,
            arity: 0,
            handler: Handler::Interp({
                fn handler(
                    interp: &mut Interpreter,
                    target: &Value,
                    args: &[Value],
                    named: Named<'_>,
                ) -> Answer {
                    if !args.is_empty() || !named.pairs().is_empty() {
                        return None;
                    }
                    interp
                        .declared_trait_answer(target, TraitQuery::$query)
                        .map(Ok)
                }
                handler
            }),
            flags: NULLARY,
            named: &[],
        }
    };
}

/// `WRAPPERS`, a method of the role a wrapped routine does; it declines for a
/// routine that was never wrapped.
// Cost: as `routine_wrappers`.
fn wrappers(interp: &mut Interpreter, target: &Value, args: &[Value], named: Named<'_>) -> Answer {
    if !args.is_empty() || !named.pairs().is_empty() {
        return None;
    }
    interp.routine_wrappers(target)
}

pub(super) static ROWS: &[MethodRow] = &[
    row!(
        "Routine",
        "wrap",
        Wrap,
        0,
        ARGS.or(RowFlags::SLURPY),
        routine_handle_wrap,
        sub_wrap
    ),
    row!(
        "Routine",
        "unwrap",
        Unwrap,
        0,
        ARGS.or(RowFlags::SLURPY),
        routine_handle_wrap,
        sub_wrap
    ),
    row!(
        "Routine",
        "is-wrapped",
        IsWrapped,
        0,
        NULLARY,
        routine_handle_wrap,
        sub_wrap
    ),
    MethodRow {
        owner: "Routine",
        name: "WRAPPERS",
        arity: 0,
        handler: Handler::Interp(wrappers),
        flags: NULLARY,
        named: &[],
    },
    row!(
        "Routine",
        "add_dispatchee",
        AddDispatchee,
        1,
        ARGS,
        routine_handle_dispatchees,
        sub_dispatchees
    ),
    row!(
        "Routine",
        "candidates",
        Candidates,
        0,
        NULLARY,
        routine_handle_dispatchees,
        sub_dispatchees
    ),
    row!(
        "Routine",
        "dispatchees",
        Dispatchees,
        0,
        NULLARY,
        routine_handle_dispatchees,
        sub_dispatchees
    ),
    row!("Routine", "rw", Rw, 0, NULLARY, routine_handle_rw, sub_rw),
    row!(
        "Code",
        "assuming",
        Assuming,
        0,
        ARGS.or(RowFlags::SLURPY).or(RowFlags::ANY_NAMED),
        routine_handle_assuming,
        sub_assuming
    ),
    row!(
        "Routine",
        "cando",
        Cando,
        1,
        ARGS,
        routine_handle_cando,
        sub_cando
    ),
    MethodRow {
        owner: "Code",
        name: "cando",
        arity: 1,
        handler: Handler::Interp(code_cando),
        flags: ARGS,
        named: &[],
    },
    prec_row!("prec", Prec),
    prec_row!("precedence", Precedence),
    prec_row!("associative", Associative),
    prec_row!("is-implementation-detail", ImplementationDetail),
    prec_row!("category", Category),
    prec_row!("properties", Properties),
    prec_row!("thunky", Thunky),
    prec_row!("iffy", Iffy),
    prec_row!("reducer", Reducer),
    trait_row!("is-pure", Pure),
    trait_row!("nodal", Nodal),
    trait_row!("is-hidden-from-backtrace", HiddenFromBacktrace),
    trait_row!("DEPRECATED", Deprecated),
    MethodRow {
        owner: "Block",
        name: "phasers",
        arity: 1,
        handler: Handler::Interp(block_phasers),
        flags: ARGS,
        named: &[],
    },
    MethodRow {
        owner: "Block",
        name: "has-phaser",
        arity: 1,
        handler: Handler::Interp(block_has_phaser),
        flags: ARGS,
        named: &[],
    },
    MethodRow {
        owner: "Block",
        name: "has-phasers",
        arity: 0,
        handler: Handler::Interp(block_has_phasers),
        flags: NULLARY,
        named: &[],
    },
    MethodRow {
        owner: "Block",
        name: "has-loop-phasers",
        arity: 0,
        handler: Handler::Interp(block_has_loop_phasers),
        flags: NULLARY,
        named: &[],
    },
    MethodRow {
        owner: "WhateverCode",
        name: "has-phasers",
        arity: 0,
        handler: Handler::Pure(no_phasers),
        flags: NULLARY,
        named: &[],
    },
    MethodRow {
        owner: "WhateverCode",
        name: "has-loop-phasers",
        arity: 0,
        handler: Handler::Pure(no_phasers),
        flags: NULLARY,
        named: &[],
    },
    MethodRow {
        owner: "Block",
        name: "fire_phasers",
        arity: 1,
        handler: Handler::Interp(block_fire_phasers),
        flags: ARGS,
        named: &[],
    },
    MethodRow {
        owner: "Block",
        name: "callable_for_phaser",
        arity: 1,
        handler: Handler::Interp(block_callable_for_phaser),
        flags: ARGS,
        named: &[],
    },
    MethodRow {
        owner: "Block",
        name: "WHY",
        arity: 0,
        handler: Handler::Interp(block_why),
        flags: NULLARY,
        named: &[],
    },
    MethodRow {
        owner: "Routine",
        name: "yada",
        arity: 0,
        handler: Handler::Interp(yada),
        flags: NULLARY,
        named: &[],
    },
];

/// `Code.cando($capture)`: the block itself when its signature binds the
/// capture.
// Cost: as `Interpreter::code_cando`.
fn code_cando(interp: &mut Interpreter, target: &Value, args: &[Value], _: Named<'_>) -> Answer {
    let ValueView::Sub(_) = target.view() else {
        return None;
    };
    Some(interp.code_cando(target, args.first()?))
}

/// `Block.WHY`: the declarator documentation attached to the code object, or
/// `Nil` (`Interpreter::dispatch_why`, the answer of `Mu.WHY` too).
// Cost: as `Interpreter::dispatch_why`.
fn block_why(interp: &mut Interpreter, target: &Value, _: &[Value], _: Named<'_>) -> Answer {
    if !matches!(target.view(), ValueView::Sub(_)) {
        return None;
    }
    Some(interp.why_or_suggestion(target))
}

/// The code whose phasers a code object is asked for: a `Sub`, or the body of
/// a `Method` object. The inner `None` is a routine without any (a built-in
/// one, or the dispatcher of a `multi`); the outer one is no code object.
// Cost: O(1).
fn phaser_holder(target: &Value) -> Option<Option<crate::gc::Gc<crate::value::SubData>>> {
    match target.view() {
        ValueView::Sub(data) => Some(Some(data.clone())),
        ValueView::Routine { .. } | ValueView::Regex(..) | ValueView::RegexWithAdverbs(..) => {
            Some(None)
        }
        ValueView::Instance { attributes, .. } => {
            match attributes
                .as_map()
                .get(crate::sym!("__mutsu_method_callable"))?
                .view()
            {
                ValueView::Sub(data) => Some(Some(data.clone())),
                _ => Some(None),
            }
        }
        _ => None,
    }
}

/// `Block.phasers`: the `Block`s of the phasers of the given name, as a `List`.
// Cost: as `Interpreter::block_phasers`.
fn block_phasers(_: &mut Interpreter, target: &Value, args: &[Value], _: Named<'_>) -> Answer {
    let data = match phaser_holder(target)? {
        Some(data) => data,
        None => return Some(Ok(Value::array(Vec::new()))),
    };
    let name = args.first()?.to_string_value();
    Some(Ok(Value::array(Interpreter::block_phasers(&data, &name))))
}

/// `Block.callable_for_phaser`: the `Block` that runs the named phasers, or
/// `Nil`.
// Cost: as `Interpreter::block_callable_for_phaser`.
fn block_callable_for_phaser(
    _: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _: Named<'_>,
) -> Answer {
    let data = match phaser_holder(target)? {
        Some(data) => data,
        None => return Some(Ok(Value::NIL)),
    };
    let name = args.first()?.to_string_value();
    Some(Ok(Interpreter::block_callable_for_phaser(&data, &name)))
}

/// `Block.fire_phasers($name)`: run the phasers of that name.
// Cost: as `Interpreter::fire_block_phasers`.
fn block_fire_phasers(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _: Named<'_>,
) -> Answer {
    let data = match phaser_holder(target)? {
        Some(data) => data,
        None => return Some(Ok(Value::NIL)),
    };
    let name = args.first()?.to_string_value();
    Some(interp.fire_block_phasers(&data, &name))
}

/// `Block.has-phaser($name)`: whether the block carries a phaser of that name.
// Cost: as `Interpreter::block_has_phaser`.
fn block_has_phaser(_: &mut Interpreter, target: &Value, args: &[Value], _: Named<'_>) -> Answer {
    let data = match phaser_holder(target)? {
        Some(data) => data,
        None => return Some(Ok(Value::FALSE)),
    };
    let name = args.first()?.to_string_value();
    Some(Ok(Value::truth(Interpreter::block_has_phaser(
        &data,
        Some(&name),
    ))))
}

/// `Block.has-phasers`: whether the block carries any phaser.
// Cost: as `Interpreter::block_has_phaser`.
fn block_has_phasers(_: &mut Interpreter, target: &Value, _: &[Value], _: Named<'_>) -> Answer {
    let data = match phaser_holder(target)? {
        Some(data) => data,
        None => return Some(Ok(Value::FALSE)),
    };
    Some(Ok(Value::truth(Interpreter::block_has_phaser(&data, None))))
}

/// `Block.has-loop-phasers`: whether the block carries a phaser a loop runs.
// Cost: as `Interpreter::block_has_phaser`.
fn block_has_loop_phasers(
    _: &mut Interpreter,
    target: &Value,
    _: &[Value],
    _: Named<'_>,
) -> Answer {
    let has = phaser_holder(target)?.is_some_and(|data| {
        ["FIRST", "NEXT", "LAST"]
            .iter()
            .any(|name| Interpreter::block_has_phaser(&data, Some(name)))
    });
    Some(Ok(Value::truth(has)))
}

/// `WhateverCode.has-phasers` / `.has-loop-phasers`: an expression has none.
// Cost: O(1).
fn no_phasers(_: &Value, _: &[Value]) -> Result<Value, RuntimeError> {
    Ok(Value::FALSE)
}

/// `Routine.yada`.
// Cost: as `Interpreter::code_yada`.
fn yada(interp: &mut Interpreter, target: &Value, _args: &[Value], _named: Named<'_>) -> Answer {
    if super::code_regex::is_regex(target) {
        return super::code_regex::answer(target, CodeOp::Yada);
    }
    interp.code_yada(target).map(Ok)
}

/// The body for `target`'s kind: `handle` for a `&name` handle, `sub` for a
/// `Sub`; `None` for any other receiver.
// Cost: O(1), plus the body's own cost.
fn by_kind(
    interp: &mut Interpreter,
    target: &Value,
    op: CodeOp,
    args: Vec<Value>,
    handle: HandleFn,
    sub: SubFn,
) -> Answer {
    if op.lists_candidates() {
        return current_candidates(interp, target, op, args, handle, sub);
    }
    by_kind_body(interp, target, op, args, handle, sub)
}

/// `candidates` / `dispatchees`, each candidate as its routine currently is
/// (`Interpreter::candidate_as_current`): a role a `does` mixed into one is
/// on it when it is asked again (#19955), for every kind: a method object's
/// body answers its dispatcher's own method objects.
// Cost: O(c) candidates, plus the body's own cost.
fn current_candidates(
    interp: &mut Interpreter,
    target: &Value,
    op: CodeOp,
    args: Vec<Value>,
    handle: HandleFn,
    sub: SubFn,
) -> Answer {
    let answer = by_kind_body(interp, target, op, args, handle, sub)?;
    Some(answer.map(|list| {
        match list.clone().into_array() {
            Some((items, _)) => Value::array(
                items
                    .iter()
                    .map(|candidate| interp.candidate_as_current(candidate.clone()))
                    .collect(),
            ),
            None => list,
        }
    }))
}

/// A precedence row's body for `target`'s kind. A call with an argument, a
/// named one included, is none of these rows'.
// Cost: O(1), plus the body's own cost.
fn prec_by_kind(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    named: Named<'_>,
    query: PrecQuery,
) -> Answer {
    if !args.is_empty() || !named.pairs().is_empty() {
        return None;
    }
    match target.view() {
        ValueView::Routine { name, package, .. } => Some(Ok(interp.routine_handle_prec(
            name.as_str(),
            package.as_str(),
            query,
        ))),
        ValueView::Sub(data) => {
            let data = data.clone();
            Some(Ok(interp.sub_prec(&data, query)))
        }
        ValueView::Regex(_) | ValueView::RegexWithAdverbs(..) if query == PrecQuery::Reducer => {
            Some(Ok(interp.resolve_code_var("METAOP_REDUCE_LEFT")))
        }
        _ => other_kind(interp, target, CodeOp::Prec(query), Vec::new()),
    }
}

// Cost: O(1), plus the body's own cost.
fn by_kind_body(
    interp: &mut Interpreter,
    target: &Value,
    op: CodeOp,
    args: Vec<Value>,
    handle: HandleFn,
    sub: SubFn,
) -> Answer {
    let answer = match target.view() {
        ValueView::Routine {
            name,
            package,
            is_regex,
            ..
        } => {
            let (name, package) = (name.resolve(), package.resolve());
            match op {
                CodeOp::Cando if is_regex => Some(Ok(super::code_regex::cando(target, &args))),
                // A `proto token` answers no candidates, as in Rakudo; any
                // other rule is its own.
                CodeOp::Candidates | CodeOp::Dispatchees if is_regex => {
                    let is_proto = interp
                        .routine_is_dispatcher(target)
                        .is_some_and(|proto| proto.truthy());
                    if is_proto {
                        Some(Ok(Value::array(Vec::new())))
                    } else {
                        super::code_regex::answer(target, op)
                    }
                }
                _ => handle(interp, target, &name, &package, op, args, is_regex),
            }
        }
        ValueView::Sub(data) => {
            let data = data.clone();
            sub(interp, target, &data, op, args)
        }
        _ => other_kind(interp, target, op, args),
    };
    if op == CodeOp::Wrap
        && let Some(Ok(_)) = &answer
        && let Err(error) = interp.compose_wrapped_role(target)
    {
        return Some(Err(error));
    }
    answer
}

/// The body for a method object or a regex value, the kinds that answer by
/// the method's name.
// Cost: O(1), plus the body's own cost.
fn other_kind(interp: &mut Interpreter, target: &Value, op: CodeOp, args: Vec<Value>) -> Answer {
    match target.view() {
        ValueView::Instance { .. } => interp.method_object_code_row(target, op, args),
        _ if super::code_regex::is_regex(target) && op == CodeOp::Assuming => {
            Some(interp.regex_assuming(target, args))
        }
        _ if super::code_regex::is_regex(target)
            && matches!(op, CodeOp::Wrap | CodeOp::Unwrap | CodeOp::IsWrapped) =>
        {
            interp.wrap_regex_literal(target, op, args)
        }
        _ if super::code_regex::is_regex(target) && op == CodeOp::Cando => {
            Some(Ok(super::code_regex::cando(target, &args)))
        }
        _ if super::code_regex::is_regex(target) => super::code_regex::answer(target, op),
        _ => None,
    }
}
