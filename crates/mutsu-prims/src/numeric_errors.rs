//! Typed numeric-coercion errors shared by the arithmetic builtins and the
//! runtime: the `X::Multi::NoMatch` an operand with no `.Numeric` candidate
//! raises, and the lazy `X::Str::Numeric` `Failure` an unparsable `Str`
//! operand evaluates to. They need no interpreter, so they live with the
//! builtins (ADR-22566 slice 1) and the runtime re-exports them.

use crate::value::type_name::value_type_name;
use crate::value::{RuntimeError, Value, ValueView};

/// The typed `X::Multi::NoMatch` a value with no `.Numeric` candidate at all
/// raises when forced into a numeric context: every one of Rakudo's generic
/// numeric infix candidates ends in `.Numeric`, so an operand whose type
/// declares none fails that dispatch rather than numifying to some default.
/// `type_name` is the operand's own Raku type (`Whatever`, `Block`, `Sub`, a
/// user class name, ...).
pub fn numeric_no_match_error(type_name: &str) -> RuntimeError {
    mu_coercion_no_match_error("Numeric", type_name)
}

/// The `X::Multi::NoMatch` a plain object raises for `.Int` / `.Numeric`:
/// `Mu` declares only the `:U` candidate of each, so a defined instance of a
/// class with no such method matches nothing.
// Cost: O(1)
pub fn mu_coercion_no_match_error(method: &str, type_name: &str) -> RuntimeError {
    mu_coercion_no_match_error_named(method, type_name, "")
}

/// [`mu_coercion_no_match_error`] for a call that also passed named
/// arguments, spelled as Rakudo lists them after the invocant (`:fail-or-nil`).
// Cost: O(1)
pub fn mu_coercion_no_match_error_named(
    method: &str,
    type_name: &str,
    named: &str,
) -> RuntimeError {
    RuntimeError::typed_msg(
        "X::Multi::NoMatch",
        format!(
            "Cannot resolve caller {method}({type_name}:D: {named}); none of these signatures matches:{}",
            crate::builtin_method_sigs::candidate_lines("Mu", method),
        ),
    )
}

/// `Err` when `value` has no `.Numeric` candidate at all and would otherwise
/// silently numify to a wrong default: a bare `Whatever`/`HyperWhatever` held
/// in a variable (a curried `WhateverCode` is built at parse time and never
/// reaches here as itself) and a bare `Sub`/`Block`/`Method`/... (#9791). Every
/// other operand — including an `Instance`, whose own `.Numeric`/`.Bridge`
/// bridging lives in `coerce_infix_operand_numeric` — is `Ok(())`.
pub fn require_numeric_candidate(value: &Value) -> Result<(), RuntimeError> {
    if matches!(
        value.view(),
        ValueView::Whatever
            | ValueView::HyperWhatever
            | ValueView::Sub(_)
            | ValueView::WeakSub(_)
            | ValueView::Routine { .. }
    ) {
        return Err(numeric_no_match_error(value_type_name(value)));
    }
    Ok(())
}

/// The lazy `Failure` (wrapping X::Str::Numeric) an arithmetic operator
/// evaluates to when `value` is a `Str` (or allomorph wrapping one) that
/// cannot be parsed as a number; `None` for every other operand.
/// Cost: O(n), n = length of a Str operand; O(1) otherwise.
pub fn str_numeric_operand_failure(value: &Value) -> Option<Value> {
    // A Str-valued enum numifies through its value (`Enumeration.Numeric` is
    // `$!value.Numeric`), so `enum T (A => "text")` makes `A == A` the same
    // Failure as `"text" == "text"` -- and `A != A` is True, not a throw.
    if let ValueView::Enum {
        value: crate::value::EnumValue::Str(s),
        ..
    } = value.view()
    {
        crate::value::str_numeric::str_numeric_failure(s)?;
        return Some(crate::str_numeric_errors::str_numeric_failure(s));
    }
    // `Match.Numeric` is `self.Str.Numeric`: a plain match's text is parsed
    // as a number wherever the match is an operand.
    if value.match_dispatch_class() == "Match"
        && let Some(text) = value.match_str_value()
    {
        let text = text.to_string_value();
        crate::value::str_numeric::str_numeric_failure(&text)?;
        return Some(crate::str_numeric_errors::str_numeric_failure(&text));
    }
    let s = match value.view() {
        ValueView::Str(s) => s,
        ValueView::Mixin(inner, _) => match inner.view() {
            ValueView::Str(s) => s,
            _ => return None,
        },
        _ => return None,
    };
    crate::value::str_numeric::str_numeric_failure(&s)?;
    Some(crate::str_numeric_errors::str_numeric_failure(&s))
}
