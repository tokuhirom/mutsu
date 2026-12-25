//! The argument of `is default(...)` on a variable or an attribute, evaluated
//! at parse time ([`crate::ast::default_trait`]).

use crate::ast::default_trait::begin_argument;
use crate::ast::{Expr, Stmt};
use crate::parser::parse_result::PError;
use crate::parser::stmt::simple::{
    UnitBeginValue, restore_unit_effects_seen, run_unit_begin_value, take_unit_effects_seen,
};

/// The value of the trait's argument `expr`, evaluated now as a `BEGIN` there
/// would be. The argument itself when its value cannot depend on the time, or
/// when the compile-time loader does not take it (after a `BEGIN` it left to
/// the prologue, in an `EVAL`, for `.AST`). `input` is where the argument
/// starts.
// Cost: O(n) besides the parse-time run, n = size of `expr`.
pub(super) fn value_at_parse(input: &str, expr: Expr) -> Result<Expr, PError> {
    if !crate::compile_time_loader::runs_value_begins_at_parse() {
        return Ok(expr);
    }
    let Some(argument) = begin_argument(&expr) else {
        return Ok(expr);
    };
    // An argument the loader declines is no prologue effect of the unit.
    let seen = take_unit_effects_seen();
    restore_unit_effects_seen(seen);
    match run_unit_begin_value(&[Stmt::Expr(argument)], true) {
        UnitBeginValue::Ran(value) => Ok(value),
        UnitBeginValue::Failed(message) => Err(PError::fatal_at(message, input)),
        UnitBeginValue::Kept => {
            restore_unit_effects_seen(seen);
            Ok(expr)
        }
    }
}
