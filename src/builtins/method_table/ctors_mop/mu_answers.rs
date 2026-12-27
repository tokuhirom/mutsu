//! `Mu.so`, `Mu.not`, `Mu.is-lazy` (ADR-11276 slice 5, §9.81), `Mu.item` and
//! `Mu.sink` (§9.82): the answers every receiver reaches by name.
//!
//! Rakudo declares them on `Mu`, so a type object, a `Junction`, a code
//! object and a closed shape answer them as well as a value: `Int.so` is
//! `False`, `(sub {}).is-lazy` is `False`. A shape whose own type declares one
//! (`Match.not`, `List.is-lazy`, `Seq.is-lazy`, `Range.is-lazy`) answers its own
//! row first. A receiver with no shape reaches them through
//! [`crate::builtins::method_table::answer_shapeless`].
//!
//! These are the arity-0 rows a call dispatches to; the arity-1 `so`/`not`
//! rows of `mu_base` are the last candidate of a user override's `callsame`
//! chain and are reached only by their owner.

use crate::builtins::method_table::{Handler, MethodRow, RowFlags};
use crate::value::{RuntimeError, Value, ValueView};

macro_rules! row {
    ($name:literal, $handler:expr) => {
        MethodRow {
            owner: "Mu",
            name: $name,
            arity: 0,
            handler: $handler,
            flags: RowFlags::TYPE_OBJECT_OK,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    row!("so", Handler::InterpPureFirst(so_pure, so_interp)),
    row!("not", Handler::InterpPureFirst(not_pure, not_interp)),
    row!("is-lazy", Handler::Narrow(is_lazy)),
    row!(
        "item",
        Handler::Narrow(crate::builtins::method_table::lazy::item)
    ),
    row!("sink", Handler::Narrow(sink)),
];

/// Asking a `Failure` for its truth handles it (Rakudo's `Failure.Bool` sets
/// `handled`), so it no longer throws when it is sunk or destroyed.
// Cost: O(1).
fn handle_failure(target: &Value) {
    if let ValueView::Instance { class_name, .. } = target.view()
        && crate::value::failure_class::is_failure_class(class_name)
    {
        target.mark_failure_handled();
    }
}

/// `Mu.so`: the receiver's truth, by the one truthiness rule
/// (`Value::truthy`). A user `Bool` override is called before the native
/// dispatch reaches the table.
// Cost: O(1).
pub(crate) fn so(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    handle_failure(target);
    Ok(Value::truth(target.truthy()))
}

/// `Mu.not`: the negation of [`so`].
// Cost: O(1).
pub(crate) fn not(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    handle_failure(target);
    Ok(Value::truth(!target.truthy()))
}

/// Whether the truth of `target` is the one that `eval_truthy` finds: an
/// object of an `is Proc` or `is Seq` class carries what decides it.
// Cost: O(1).
fn carries_its_truth(target: &Value) -> bool {
    matches!(target.view(), ValueView::Instance { class_name, attributes, .. }
        if class_name != crate::sym!("Proc")
            && (attributes.contains_key("exitcode")
                || attributes.contains_key(crate::symbol::wk::seq_payload())))
}

/// The pure half of `Mu.so`: every receiver but a regex, whose truth is a
/// match against its topic and needs the interpreter (`Regex.Bool`), and an
/// object that carries its truth.
// Cost: O(1).
fn so_pure(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    (!crate::runtime::Interpreter::is_boolifying_regex(target) && !carries_its_truth(target))
        .then(|| so(target, args))
}

/// The interpreter half of `Mu.so`: a regex asks `Regex.Bool`'s routine.
// Cost: O(m) for a regex, m = one match against its topic; O(1) otherwise.
fn so_interp(
    interp: &mut crate::runtime::Interpreter,
    target: &Value,
    args: &[Value],
    _named: crate::builtins::method_table::Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    if crate::runtime::Interpreter::is_boolifying_regex(target) {
        return Some(interp.regex_bool(target, true).map(Value::truth));
    }
    if carries_its_truth(target) {
        return Some(interp.eval_truthy_result(target).map(Value::truth));
    }
    Some(so(target, args))
}

/// The pure half of `Mu.not`, as [`so_pure`].
// Cost: O(1).
fn not_pure(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    (!crate::runtime::Interpreter::is_boolifying_regex(target) && !carries_its_truth(target))
        .then(|| not(target, args))
}

/// The interpreter half of `Mu.not`, as [`so_interp`].
// Cost: O(m) for a regex, m = one match against its topic; O(1) otherwise.
fn not_interp(
    interp: &mut crate::runtime::Interpreter,
    target: &Value,
    args: &[Value],
    _named: crate::builtins::method_table::Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    if crate::runtime::Interpreter::is_boolifying_regex(target) {
        return Some(interp.regex_bool(target, true).map(|b| Value::truth(!b)));
    }
    if carries_its_truth(target) {
        return Some(interp.eval_truthy_result(target).map(|b| Value::truth(!b)));
    }
    Some(not(target, args))
}

/// `Mu.is-lazy`: whether the receiver produces its values on demand without
/// a known end. An `Iterator` instance answers its stored flag; a consumed
/// Seq or `gather` list throws `X::Seq::Consumed`; any other `LazyList` asks
/// `is_lazy_now`, the one authority for it (a plain `gather` or a finite
/// `.map` pipe is not lazy); everything else is lazy only when it is a lazy
/// array, an infinite range or a lazy `Seq`.
// Cost: O(1), the invocant's own lazy flag or range end.
pub(in crate::builtins::method_table) fn is_lazy(
    target: &Value,
    _args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    match target.view() {
        ValueView::Seq(_) => super::super::collections::seq::is_lazy(target, &[]),
        ValueView::Instance { .. } if crate::value::native_iterator_is_lazy(target).is_some() => {
            Some(Ok(Value::truth(
                crate::value::native_iterator_is_lazy(target) == Some(true),
            )))
        }
        ValueView::LazyList(list) => {
            let is_gather = list.env.get("__mutsu_lazylist_from_gather").is_some();
            if is_gather && crate::value::lazylist_is_consumed(&list) {
                return Some(Err(crate::value::seq_consumed_error()));
            }
            Some(Ok(Value::truth(list.is_lazy_now())))
        }
        _ => Some(Ok(Value::truth(
            crate::builtins::methods_0arg::is_value_lazy(target),
        ))),
    }
}

/// `Iterator.is-deterministic` of a built-in iterator (rakudo's per-kind
/// answer: `False` for a `.map`/`.grep` stream, a hash's iterator, a `gather`).
// Cost: O(1), a few attribute probes.
pub(in crate::builtins::method_table) fn iterator_is_deterministic(
    target: &Value,
    _args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    crate::value::native_iterator_determinism(target).map(|(det, _)| Ok(Value::truth(det)))
}

/// `Iterator.is-monotonically-increasing` of a built-in iterator (`True` only
/// for a non-empty range's).
// Cost: O(1), a few attribute probes.
pub(in crate::builtins::method_table) fn iterator_is_monotonic(
    target: &Value,
    _args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    crate::value::native_iterator_determinism(target).map(|(_, mono)| Ok(Value::truth(mono)))
}

/// `Mu.sink`: evaluate the receiver for its effects and answer `Nil`. A plain
/// array has nothing to run; an unhandled `Failure` throws its exception (a
/// handled one is a no-op); an unsuccessful `Proc` throws
/// `X::Proc::Unsuccessful`; a `Seq` whose source is already settled marks itself
/// consumed. A `Seq` with a deferred source or a `LazyList` declines: the
/// interpreter pulls it, since its producer may run compiled code.
// Cost: O(1), except a reified `Seq`'s O(e) consumption mark, e = elements.
pub(crate) fn sink(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if let Some(answer) = crate::builtins::method_table::list::sink(target, args) {
        return Some(answer);
    }
    match target.view() {
        // Sinking a finished, unsuccessful `Proc` throws, as the sink
        // statement does (rakudo's `Proc.sink`).
        ValueView::Instance { class_name, .. } if class_name == crate::sym!("Proc") => Some(
            crate::runtime::native_methods::proc_unsuccessful_sink_error(target)
                .map_or(Ok(Value::NIL), Err),
        ),
        ValueView::Instance { class_name, .. }
            if crate::value::failure_class::is_failure_class(class_name) =>
        {
            Some(crate::runtime::Interpreter::unhandled_failure_error(target).map(|()| Value::NIL))
        }
        ValueView::Seq(body) => {
            if body.has_deferred_source() && !body.is_cached() {
                return None;
            }
            // No pull to run here (already reified, cache-requested or taken).
            let _ = body.sink_explicit(|_, _| {
                unreachable!("sink() only pulls a deferred, non-cached source, excluded above")
            });
            Some(Ok(Value::NIL))
        }
        ValueView::LazyList(_) => None,
        _ => Some(Ok(Value::NIL)),
    }
}
