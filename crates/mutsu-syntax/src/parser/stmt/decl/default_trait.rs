//! The argument of `is default(...)` on a variable or an attribute, evaluated
//! at parse time ([`crate::ast::default_trait`]).

use crate::ast::attr_trait::AttrTrait;
use crate::ast::default_trait::begin_argument;
use crate::ast::{Expr, Literal, Stmt};
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult};
use crate::parser::stmt::simple::{
    UnitBeginValue, at_line_of, restore_unit_effects_seen, run_unit_begin_value,
    take_unit_effects_seen,
};

/// The value of the trait's argument `expr`, evaluated now as a `BEGIN` there
/// would be. The argument itself when its value cannot depend on the time, or
/// when the compile-time loader does not take it (after a `BEGIN` it left to
/// the prologue, in an `EVAL`, for `.AST`). The argument is written from
/// `input` up to `rest`.
// Cost: O(n) besides the parse-time run, n = size of `expr`.
pub(super) fn value_at_parse(input: &str, rest: &str, expr: Expr) -> Result<Expr, PError> {
    crate::parser::heredoc_timing::check_declared(input, rest, &expr)?;
    if !crate::compile_time_loader::runs_value_begins_at_parse() {
        return Ok(expr);
    }
    let Some(argument) = begin_argument(&expr) else {
        return Ok(expr);
    };
    // An argument the loader declines is no prologue effect of the unit.
    let seen = take_unit_effects_seen();
    restore_unit_effects_seen(seen);
    match at_line_of(input, || {
        run_unit_begin_value(&[Stmt::Expr(argument)], true)
    }) {
        UnitBeginValue::Ran(value) => Ok(value),
        UnitBeginValue::Failed(message) => Err(PError::fatal_at(message, input)),
        UnitBeginValue::Kept => {
            restore_unit_effects_seen(seen);
            Ok(expr)
        }
    }
}

/// Whether the `is default` ahead of `r` has a value.
// Cost: O(w), w = white space at the start of `r`.
pub(super) fn written_trait(r: &str) -> Result<AttrTrait, PError> {
    Ok(if ws(r)?.0.starts_with('(') {
        AttrTrait::Default
    } else {
        AttrTrait::BareDefault
    })
}

/// What follows `is default` on an attribute: the value in its parentheses,
/// `True` when there are none.
// Cost: as `value_at_parse`, plus the parse of the argument.
pub(super) fn attribute_argument(r: &str) -> PResult<'_, Expr> {
    let (after_ws, _) = ws(r)?;
    let Some(inner) = after_ws.strip_prefix('(') else {
        return Ok((after_ws, Expr::Literal(Literal::TRUE)));
    };
    let (argument, _) = ws(inner)?;
    let (inner, value) = crate::parser::stmt::assign::parse_comma_or_expr(argument)?;
    let value = value_at_parse(argument, inner, value)?;
    let (inner, _) = ws(inner)?;
    let after = inner
        .strip_prefix(')')
        .ok_or_else(|| PError::expected("closing paren in is default"))?;
    let (after, _) = ws(after)?;
    Ok((after, value))
}
