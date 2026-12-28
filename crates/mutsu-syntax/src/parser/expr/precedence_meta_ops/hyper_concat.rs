use crate::ast::Expr;
use crate::parser::expr::operators::{
    enrich_expected_error, parse_pure_concat_op, parse_replication_op,
};
use crate::parser::expr::precedence::{
    redeclared_core_infix, try_custom_infix_word, with_declared_between,
};
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult};
use crate::parser::stmt::simple::{PREC_ADDITIVE, PREC_CONCAT, PREC_REPLICATION};

use super::arith::{additive_expr, try_custom_infix_at_level};
use super::hyper_spelling::{parse_hyper_op, parse_hyper_routine_op};
use super::meta_bracket::block_newline_terminates;
use super::reverse_assoc::{
    ReverseLevel, Shifted, declared_after, is_tight_hyper_base, reversed_infix,
};

/// `TARGET »=» VALUE` as written: kept in its RakuAST shape for the conversion
/// when the target is a literal list of lvalues, lowered at once otherwise
/// (ADR-10723 Stage 2, #14966).
// Cost: O(n), n = size of the target and value.
fn written_hyper_assignment(target: Expr, value: Expr, dwim_left: bool, dwim_right: bool) -> Expr {
    if matches!(target.peel_parens(), Expr::ArrayLiteral(_)) {
        return Expr::Ast(Box::new(crate::ast::parsed::ParsedExpr::HyperAssign(
            crate::ast::parsed::HyperAssign {
                target,
                value,
                dwim_left,
                dwim_right,
            },
        )));
    }
    crate::rakuast::hyper_assign::lower_hyper_assignment(target, value, dwim_left, dwim_right)
}

/// A hyper assignment (`>>=<<`, `»=«`, ...) at `input` whose target is
/// `target` -- the variables a list declaration just declared
/// (`my ($a, $b) >>=<< $tuple`, BlkMeV, #20551) -- or `None` when no hyper
/// assignment starts there.
// Cost: O(n), n = size of the value expression.
pub fn hyper_assignment_after(input: &str, target: Expr) -> Option<PResult<'_, Expr>> {
    let (r, _) = ws(input).ok()?;
    let (op, dwim_left, dwim_right, len) = parse_hyper_op(r)?;
    if op != "=" {
        return None;
    }
    let r = &r[len..];
    Some((|| {
        let (r, _) = ws(r)?;
        let (r, value) = parse_hyper_source(r, &op, false, &replication_expr).map_err(|err| {
            enrich_expected_error(err, "expected expression after hyper operator", r.len())
        })?;
        Ok((
            r,
            written_hyper_assignment(target, value, dwim_left, dwim_right),
        ))
    })())
}

/// [`parse_hyper_op`], with the `=` of the assignment metaoperator over a whole
/// hyper operator (`@x «+»= 1`, #23182) taken in: the last value is whether it
/// was there.
// Cost: O(1).
fn parse_hyper_infix(input: &str) -> Option<(String, bool, bool, usize, bool)> {
    let (op, dwim_left, dwim_right, len) = parse_hyper_op(input)?;
    let assigns = op != "="
        && input[len..]
            .strip_prefix('=')
            .is_some_and(|after| !after.starts_with(['=', '>']));
    if assigns {
        return Some((format!("{op}="), dwim_left, dwim_right, len + 1, true));
    }
    Some((op, dwim_left, dwim_right, len, false))
}

/// Refuse a hyper operator at `r` whose markers hold only a metaoperator
/// (`»Z«`, `>>R<<`): `Z` and `X` take the infix they apply there.
// Cost: O(k + s), k = length of the operator, s = enclosing parser scopes.
fn refuse_hyper_without_infix(r: &str) -> Result<(), PError> {
    let ascii = r.starts_with(">>") || r.starts_with("<<");
    if !ascii && !r.starts_with(['\u{bb}', '\u{ab}']) {
        return Ok(());
    }
    let Some((op, _, _, len)) = parse_hyper_op(r) else {
        return Ok(());
    };
    if !matches!(op.as_str(), "R" | "S" | "X" | "Z" | "!")
        || crate::parser::stmt::simple::is_user_defined_infix(&op)
    {
        return Ok(());
    }
    // Rakudo points behind the operator, or into a closing ASCII marker, whose
    // first half it had read.
    let (missing, at) = if ascii && r.is_char_boundary(len - 1) {
        ("<< or >>", len - 1)
    } else {
        ("infix inside hyper", len)
    };
    let message = format!("X::Syntax::Missing: Missing {missing}");
    Err(PError::fatal_at(message, &r[at..]))
}

/// The right side of the hyper operator `op`. An assignment, `»=»` or the
/// metaoperator over the hyper (`«+»=`), takes what an item assignment takes
/// (`@a »=» $c = 3`, `@a »=» 1 + 2`); any other hyper operator binds as its
/// base operator does.
// Cost: O(n), n = size of the expression.
fn parse_hyper_source<'a>(
    input: &'a str,
    op: &str,
    assigns: bool,
    operand: &dyn for<'b> Fn(&'b str) -> PResult<'b, Expr>,
) -> PResult<'a, Expr> {
    if assigns || op == "=" {
        return crate::parser::expr::precedence::item_expr(
            input,
            crate::parser::expr::operators::ExprMode::Full,
        );
    }
    operand(input)
}

/// The hyper operators whose base operator is looser than `||` (`»=>»`, `»,»`,
/// `»=»`, `»+=»`), after the expression `left` that ends at `rest`. The tighter
/// ones are read by the layer of their base operator
/// ([`super::reverse_assoc`]).
// Cost: O(n), n = size of the expression read.
pub fn loose_hyper_tail<'a>(
    input: &str,
    mut rest: &'a str,
    mut left: Expr,
    operand: &dyn for<'b> Fn(&'b str) -> PResult<'b, Expr>,
) -> PResult<'a, Expr> {
    loop {
        let (r, _) = ws(rest)?;
        if crate::parser::expr::no_tight_infix_at(r)
            || block_newline_terminates(input, rest, r, &left)
        {
            break;
        }
        let Some((op, dwim_left, dwim_right, len, assigns)) =
            parse_hyper_infix(r).filter(|(op, .., assigns)| *assigns || !is_tight_hyper_base(op))
        else {
            break;
        };
        crate::parser::expr::precedence::refuse_missing_level(&op, &r[len..])?;
        let (r, _) = ws(&r[len..])?;
        let (r, right) = parse_hyper_source(r, &op, assigns, operand).map_err(|err| {
            enrich_expected_error(err, "expected expression after hyper operator", r.len())
        })?;
        left = if op == "=" {
            written_hyper_assignment(left, right, dwim_left, dwim_right)
        } else {
            Expr::HyperOp {
                op,
                left: Box::new(left),
                right: Box::new(right),
                dwim_left,
                dwim_right,
            }
        };
        rest = r;
    }
    Ok((rest, left))
}

/// The right side of `~`: a replication, or an infix declared between the two.
// Cost: O(n), n = size of the expression.
fn concat_operand(input: &str) -> PResult<'_, Expr> {
    with_declared_between(input, PREC_CONCAT, PREC_REPLICATION, &replication_expr)
}

/// The right side of `x`: a sum, or an infix declared between the two.
// Cost: O(n), n = size of the expression.
fn replication_operand(input: &str) -> PResult<'_, Expr> {
    with_declared_between(input, PREC_REPLICATION, PREC_ADDITIVE, &additive_expr)
}

/// String concatenation and function composition: ~, o, and the infixes
/// declared at their level.
// Cost: O(n), n = size of the expression.
pub fn concat_expr(input: &str) -> PResult<'_, Expr> {
    let (mut rest, mut left) = concat_operand(input)?;
    // Whether `left` is an application this loop built (#18907).
    let mut built_here = false;
    let mut shifted = Shifted::default();
    loop {
        let built_here_before = std::mem::replace(&mut built_here, true);
        let (r, _) = ws(rest)?;
        // No operator of this level, which is tighter than item assignment,
        // can start here (ADR-19807 stage 1).
        if crate::parser::expr::no_tight_infix_at(r) {
            break;
        }
        if block_newline_terminates(input, rest, r, &left) {
            break;
        }
        refuse_hyper_without_infix(r)?;
        // A hyper operator over a routine: `>>[&func]<<`, `>>[&($code)]=>>`.
        if let Some(op) = parse_hyper_routine_op(r) {
            let (r, _) = ws(&r[op.len..])?;
            let (r, right) = if op.assigns {
                parse_hyper_source(r, "[&]=", true, &replication_expr)
            } else {
                replication_expr(r)
            }
            .map_err(|err| {
                enrich_expected_error(
                    err,
                    "expected expression after hyper function operator",
                    r.len(),
                )
            })?;
            let (func_name, right) =
                crate::rakuast::function_meta::named_routine(op.callable, right);
            let (left_operand, right) = (Box::new(left), Box::new(right));
            left = if op.assigns {
                Expr::HyperOp {
                    op: format!("[&{func_name}]="),
                    left: left_operand,
                    right,
                    dwim_left: op.dwim_left,
                    dwim_right: op.dwim_right,
                }
            } else {
                Expr::HyperFuncOp {
                    func_name,
                    left: left_operand,
                    right,
                    dwim_left: op.dwim_left,
                    dwim_right: op.dwim_right,
                }
            };
            rest = r;
            continue;
        }
        // The infixes declared at this level.
        if let Some(new_rest) = declared_after(
            r,
            &mut left,
            built_here_before,
            &mut shifted,
            ReverseLevel::Concatenation,
            &concat_operand,
        )? {
            rest = new_rest;
            continue;
        }
        if let Some(new_rest) =
            try_custom_infix_at_level(r, &mut left, PREC_CONCAT - 1, PREC_CONCAT, concat_operand)?
        {
            rest = new_rest;
            continue;
        }
        if let Some(new_rest) = reversed_infix(
            r,
            &mut left,
            built_here_before,
            &mut shifted,
            ReverseLevel::Concatenation,
            &concat_operand,
        )? {
            rest = new_rest;
            continue;
        }
        if let Some((op, len)) = parse_pure_concat_op(r) {
            let form = crate::parser::expr::operators::sequential_form(r);
            let rest_before_op = r;
            let r = &r[len..];
            let (r, _) = ws(r)?;
            let (r, right) = concat_operand(r).map_err(|err| {
                enrich_expected_error(
                    err,
                    "expected expression after concatenation operator",
                    r.len(),
                )
            })?;
            // A user candidate of `~` (`multi infix:<~>`, as Red exports) makes
            // the application a call of the operator, so an `is rw` candidate
            // binds the operands' containers; it keeps this level.
            let declared =
                crate::parser::stmt::simple::match_user_declared_infix_symbol_op(rest_before_op)
                    .filter(|(_, user_len)| *user_len == len);
            left = if let Some((name, _)) = declared {
                Expr::InfixFunc {
                    name,
                    left: Box::new(left),
                    right: vec![right],
                    modifier: None,
                }
            } else {
                Expr::Binary {
                    left: Box::new(left),
                    op: op.token_kind(),
                    right: Box::new(right),
                    form,
                }
            };
            rest = r;
            continue;
        }
        break;
    }
    Ok((rest, shifted.finish(left)))
}

/// Replication: x, xx
/// These bind tighter than ~ (concatenation) but looser than + (additive).
pub(super) fn replication_expr(input: &str) -> PResult<'_, Expr> {
    let (mut rest, mut left) = replication_operand(input)?;
    // Whether `left` is an application this loop built (#18907).
    let mut built_here = false;
    let mut shifted = Shifted::default();
    loop {
        let built_here_before = std::mem::replace(&mut built_here, true);
        let (r, _) = ws(rest)?;
        // No operator of this level, which is tighter than item assignment,
        // can start here (ADR-19807 stage 1).
        if crate::parser::expr::no_tight_infix_at(r) {
            break;
        }
        if block_newline_terminates(input, rest, r, &left) {
            break;
        }
        if let Some(new_rest) = reversed_infix(
            r,
            &mut left,
            built_here_before,
            &mut shifted,
            ReverseLevel::Replication,
            &replication_operand,
        )? {
            rest = new_rest;
            continue;
        }
        if redeclared_core_infix(r, &["xx"])
            && let Some(new_rest) = try_custom_infix_word(
                r,
                &mut left,
                PREC_REPLICATION - 1,
                PREC_REPLICATION,
                &replication_operand,
            )?
        {
            rest = new_rest;
            continue;
        }
        // The infixes declared at this level.
        if let Some(new_rest) = declared_after(
            r,
            &mut left,
            built_here_before,
            &mut shifted,
            ReverseLevel::Replication,
            &replication_operand,
        )? {
            rest = new_rest;
            continue;
        }
        if let Some(new_rest) = try_custom_infix_at_level(
            r,
            &mut left,
            PREC_REPLICATION - 1,
            PREC_REPLICATION,
            replication_operand,
        )? {
            rest = new_rest;
            continue;
        }
        if let Some((op, len)) = parse_replication_op(r) {
            let form = crate::parser::expr::operators::sequential_form(r);
            let r = &r[len..];
            let (r, _) = ws(r)?;
            let (r, right) = replication_operand(r).map_err(|err| {
                enrich_expected_error(
                    err,
                    "expected expression after replication operator",
                    r.len(),
                )
            })?;
            left = Expr::Binary {
                left: Box::new(left),
                op: op.token_kind(),
                right: Box::new(right),
                form,
            };
            rest = r;
            continue;
        }
        break;
    }
    Ok((rest, shifted.finish(left)))
}
