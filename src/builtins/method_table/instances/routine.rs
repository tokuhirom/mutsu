//! `Routine`'s `is_dispatcher`, `dispatcher`, `multi` and `package` (ADR-11276
//! §9.121).
//!
//! A routine is a `Sub` or a `&name` handle on a routine the registry holds;
//! a `Method` object `.^methods` builds is an instance of a code class, which
//! answers only `package`. None has a dispatch shape, so the rows are reached
//! through their owner (`RowFlags::OWNER_ONLY`, `invoke_owner`): from the
//! callable dispatch for a `Sub` or a handle, and from the method-call fallback
//! for a code-class instance. The implementations are `Interpreter` methods in
//! `runtime/methods_routine_rows.rs`.

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::runtime::{CodeOp, Interpreter};
use crate::value::{RuntimeError, Value, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

macro_rules! row {
    ($name:literal, $handler:ident) => {
        MethodRow {
            owner: "Routine",
            name: $name,
            arity: 0,
            handler: Handler::Interp($handler),
            flags: RowFlags::OWNER_ONLY,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    row!("is_dispatcher", is_dispatcher),
    row!("dispatcher", dispatcher),
    row!("multi", multi),
    row!("package", package),
    row!("onlystar", onlystar),
    row!("soft", soft),
    row!("derive_dispatcher", derive_dispatcher),
];

/// `Routine.is_dispatcher`.
// Cost: O(c), c = multi candidates.
fn is_dispatcher(i: &mut Interpreter, t: &Value, _args: &[Value], _named: Named<'_>) -> Answer {
    if super::code_regex::is_regex(t) {
        return super::code_regex::answer(t, CodeOp::IsDispatcher);
    }
    i.routine_is_dispatcher(t).map(Ok)
}

/// `Routine.dispatcher`.
// Cost: O(c), c = multi candidates.
fn dispatcher(i: &mut Interpreter, t: &Value, _args: &[Value], _named: Named<'_>) -> Answer {
    if super::code_regex::is_regex(t) {
        return super::code_regex::answer(t, CodeOp::Dispatcher);
    }
    i.routine_dispatcher(t).map(Ok)
}

/// `Routine.multi`.
// Cost: O(1).
fn multi(i: &mut Interpreter, t: &Value, _args: &[Value], _named: Named<'_>) -> Answer {
    if super::code_regex::is_regex(t) {
        return super::code_regex::answer(t, CodeOp::Multi);
    }
    i.routine_multi(t).map(Ok)
}

/// `Routine.package`.
// Cost: O(n), n = the handle's name length.
fn package(i: &mut Interpreter, t: &Value, _args: &[Value], _named: Named<'_>) -> Answer {
    if super::code_regex::is_regex(t) {
        return super::code_regex::answer(t, CodeOp::Package);
    }
    i.routine_package(t).map(Ok)
}

/// `Routine.onlystar`: whether the routine is a `proto` whose body is `{*}`.
/// A built-in routine is a proto of its multi candidates, so it answers True.
// Cost: O(c), c = multi candidates (the proto lookup).
fn onlystar(i: &mut Interpreter, t: &Value, _args: &[Value], _named: Named<'_>) -> Answer {
    if super::code_regex::is_regex(t) {
        return super::code_regex::answer(t, CodeOp::Onlystar);
    }
    i.routine_onlystar(t).map(Ok)
}

/// `Routine.soft`: Rakudo answers `Nil` for every routine here.
// Cost: O(1).
fn soft(_i: &mut Interpreter, t: &Value, _args: &[Value], _named: Named<'_>) -> Answer {
    if super::code_regex::is_regex(t) {
        return super::code_regex::answer(t, CodeOp::Soft);
    }
    match t.view() {
        ValueView::Sub(_) | ValueView::Routine { .. } => true,
        ValueView::Instance { class_name, .. } => {
            crate::sym_in!(class_name, "Method" | "Submethod")
        }
        _ => false,
    }
    .then(|| Ok(Value::NIL))
}

/// `Routine.derive_dispatcher`: a new dispatcher starting from this one's
/// candidates, which then grows on its own (`add_dispatchee`).
// Cost: O(e), e = the dispatcher's captured env (one code object built).
fn derive_dispatcher(i: &mut Interpreter, t: &Value, _args: &[Value], _named: Named<'_>) -> Answer {
    if super::code_regex::is_regex(t) {
        return None;
    }
    i.routine_derive_dispatcher(t)
}
