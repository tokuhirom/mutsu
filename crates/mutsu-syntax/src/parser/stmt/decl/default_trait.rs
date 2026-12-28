//! The argument of `is default(...)` on a variable or an attribute, evaluated
//! at parse time ([`crate::ast::default_trait`]).

use crate::ast::attr_trait::AttrTrait;
use crate::ast::default_trait::begin_argument;
use crate::ast::{Expr, Literal, Stmt};
use crate::compile_time_loader::TraitTarget;
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult};
use crate::parser::stmt::simple::{
    UnitBeginValue, at_line_of, for_trait_of, restore_unit_effects_seen, run_unit_begin_value,
    take_unit_effects_seen,
};

/// The value of the trait's argument `expr`, evaluated now as a `BEGIN` there
/// would be. The argument itself when its value cannot depend on the time, or
/// when the compile-time loader does not take it (after a `BEGIN` it left to
/// the prologue, in an `EVAL`, for `.AST`). The argument is written from
/// `input` up to `rest`; the trait is applied to `target`.
// Cost: O(n) besides the parse-time run, n = size of `expr`.
pub(in crate::parser::stmt) fn value_at_parse(
    input: &str,
    rest: &str,
    expr: Expr,
    target: TraitTarget,
) -> Result<Expr, PError> {
    crate::parser::heredoc_timing::check_declared(input, rest, &expr)?;
    match begin_argument(&expr) {
        Some(argument) => run_at_parse(input, expr, argument, target),
        None => Ok(expr),
    }
}

/// The value `argument` has now, or `expr`, the expression as written, when
/// the loader does not run it.
// Cost: O(n) besides the parse-time run, n = size of `argument`.
pub(in crate::parser::stmt) fn run_at_parse(
    input: &str,
    expr: Expr,
    argument: Expr,
    target: TraitTarget,
) -> Result<Expr, PError> {
    if !crate::compile_time_loader::runs_value_begins_at_parse() {
        return Ok(expr);
    }
    // An argument the loader declines is no prologue effect of the unit.
    let seen = take_unit_effects_seen();
    restore_unit_effects_seen(seen);
    let run = || run_unit_begin_value(&[Stmt::Expr(argument)], true);
    match at_line_of(input, || for_trait_of(target, run)) {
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

/// The attribute whose name `declared` starts with, as the target of a trait.
// Cost: O(n), n = length of the name.
pub(super) fn attribute_target(declared: &str) -> TraitTarget {
    let sigil = declared.len()
        - declared
            .trim_start_matches(['$', '@', '%', '&', '.', '!'])
            .len();
    let name = declared[sigil..]
        .find(|c: char| !crate::parser::helpers::is_raku_identifier_continue(c))
        .map_or(declared, |end| &declared[..sigil + end]);
    TraitTarget::Attribute(name.to_string())
}

/// What follows `is default` on the attribute `declared` starts with: the
/// value in its parentheses, `True` when there are none.
// Cost: as `value_at_parse`, plus the parse of the argument.
pub(super) fn attribute_argument<'a>(r: &'a str, declared: &str) -> PResult<'a, Expr> {
    let (after_ws, _) = ws(r)?;
    let Some(inner) = after_ws.strip_prefix('(') else {
        return Ok((after_ws, Expr::Literal(Literal::TRUE)));
    };
    let (argument, _) = ws(inner)?;
    let (inner, value) = crate::parser::stmt::assign::parse_comma_or_expr(argument)?;
    let value = value_at_parse(argument, inner, value, attribute_target(declared))?;
    let (inner, _) = ws(inner)?;
    let after = inner
        .strip_prefix(')')
        .ok_or_else(|| PError::expected("closing paren in is default"))?;
    let (after, _) = ws(after)?;
    Ok((after, value))
}

/// The message `is DEPRECATED(...)` gives on `target`, `r` being the text from
/// the parenthesis: rakudo evaluates it as it applies the trait. Empty for
/// `is DEPRECATED()`, which deprecates nothing.
// Cost: as `value_at_parse`, plus the parse of the argument.
pub(in crate::parser::stmt) fn deprecation_message(
    r: &str,
    target: TraitTarget,
) -> PResult<'_, String> {
    let (inner, _) = crate::parser::parse_result::parse_char(r, '(')?;
    let (argument, _) = ws(inner)?;
    if let Some(after) = argument.strip_prefix(')') {
        return Ok((after, String::new()));
    }
    let (inner, value) = crate::parser::stmt::assign::parse_comma_or_expr(argument)?;
    let message = match super::has_decl::constant_string(&value) {
        Some(message) => message,
        None => {
            let value = value_at_parse(argument, inner, value, target)?;
            super::has_decl::constant_string(&value).unwrap_or_else(|| "something else".to_string())
        }
    };
    let (inner, _) = ws(inner)?;
    let after = inner
        .strip_prefix(')')
        .ok_or_else(|| PError::expected("closing paren in is DEPRECATED"))?;
    Ok((after, message))
}

/// The value a parse-time run left in the place of `value`.
// Cost: O(d), d = depth of the replays.
pub(in crate::parser::stmt) fn value_left(mut value: &Expr) -> Option<crate::ast::Literal> {
    loop {
        let Expr::PhaserExpr { body, .. } = value else {
            return value.constant_literal();
        };
        let last = match body.last()? {
            Stmt::BeginRanAtParse {
                replay: Some(replay),
                ..
            } => replay.last()?,
            last => last,
        };
        let Stmt::Expr(inner) = last else {
            return None;
        };
        value = inner;
    }
}

/// Evaluates the argument of an `is DEPRECATED(...)` among `traits`, those of
/// the routine `name` written from `input` on, where it is no string yet:
/// rakudo applies the trait while it compiles the declaration.
// Cost: O(t) besides the run, t = number of `traits`.
pub(in crate::parser::stmt) fn evaluate_deprecation(
    traits: &mut [(String, Option<Expr>)],
    name: &str,
    input: &str,
) -> Result<(), PError> {
    for (written, argument) in traits {
        if written != "DEPRECATED" {
            continue;
        }
        // `heredoc_timing::check_routine` judges a heredoc in the argument.
        let Some(kept) = argument.clone() else {
            continue;
        };
        let Some(computed) = begin_argument(&kept) else {
            continue;
        };
        let target = TraitTarget::Attribute(name.to_string());
        let value = run_at_parse(input, kept, computed, target)?;
        match value_left(&value).filter(|value| value.as_str().is_some()) {
            Some(message) => {
                *written = format!("DEPRECATED:{}", message.to_string_value());
                *argument = None;
            }
            None => *argument = Some(value),
        }
    }
    Ok(())
}
