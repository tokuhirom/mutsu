use super::list_infix::{attach_trailing_adverbs, sequence_operator_node};
use super::term_adverb::as_conditional_part;
use super::ternary::{
    assign_operator_is_tight, is_assignment_expr, spelled_assign_operator,
    ternary_missing_bang_bang_error,
};
use super::*;

/// The "item" level: Z/X's operand precedence.
///
/// operators.rakudoc places the *List infix* level (`Z`, `X`, their meta-ops,
/// the sequence operator `...`, `minmax`) LOOSER than the comma operator, and
/// hence looser than every tighter operator (comparison, `&&`, `||`, `min`,
/// item assignment `=`, the loose unary `so`/`not`, and the junctions). So both
/// operands of a list-infix operator absorb the whole tighter expression:
/// `1 == 1 Z 2 == 2` is `(1 == 1) Z (2 == 2)`.
///
/// `item_expr` parses exactly that operand: everything tighter than the comma
/// operator, but NOT the loose word-logicals (`and`/`or`/`xor`) and NOT the
/// list-infix operators themselves. It is `assign_not_expr_mode` (which owns the
/// item-assignment `=`/`:=`, the loose unary `not`/`so`, and the whole
/// comparison/junction/range descent) plus a trailing conditional (`?? !!`),
/// which is TIGHTER than item assignment and therefore appears here rather than
/// at the top-level word-logical layer.
pub fn item_expr(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    let (mut rest, mut left) = item_expr_inner(input, mode, true)?;
    // `1 R=> 2 || 3` is `(2 || 3) => 1`: `R=>` stays at the level of `=>`,
    // which is item assignment's.
    loop {
        let (r, _) = ws(rest)?;
        if !r.starts_with("R") {
            break;
        }
        let Some((meta, op, len)) = parse_meta_op(r).filter(|(_, op, _)| is_pair_infix(op)) else {
            break;
        };
        let (r, _) = ws(&r[len..])?;
        let (r, right) = item_expr_inner(r, mode, true).map_err(|err| {
            enrich_expected_error(err, "expected expression after 'R=>'", r.len())
        })?;
        // `=>` groups to the right: `1 R=> 2 => 3` is `1 R=> (2 => 3)`.
        let (r, right) = crate::parser::expr::fat_arrow_tail(r, right)?;
        left = Expr::MetaOp {
            meta,
            op,
            left: Box::new(left),
            right: Box::new(right),
        };
        rest = r;
    }
    Ok((rest, left))
}

/// Whether `op` is the pair constructor.
// Cost: O(1).
pub(super) fn is_pair_infix(op: &str) -> bool {
    matches!(op, "=>" | "\u{21d2}")
}

/// [`item_expr`], with the item-assignment layer switchable.
///
/// A conditional's ELSE branch is parsed with `allow_assign == false`. `?? !!`
/// sits at item-assignment precedence and is right-associative, so an
/// assignment written after the else branch takes the WHOLE conditional as its
/// lvalue rather than nesting inside that branch (`c ?? $a !! $b = 3` is
/// `(c ?? $a !! $b) = 3`, verified against rakudo). Parsing the branch
/// no-assign leaves the operator for
/// [`super::ternary::ternary_trailing_assignment`] below, which is where that
/// lvalue reading is built. The THEN branch keeps the
/// assignment layer: an assignment there really does sit between `??` and
/// `!!`, which is rakudo's
/// `X::Syntax::ConditionalOperator::PrecedenceTooLoose`.
fn item_expr_inner(input: &str, mode: ExprMode, allow_assign: bool) -> PResult<'_, Expr> {
    let (rest, left) = if allow_assign {
        assign_not_expr_mode(input, mode)?
    } else {
        not_expr_mode(input, mode)?
    };
    // If the item layer already consumed an assignment (`$x = ...`), the ternary
    // condition would be that assignment, which is looser than `?? !!` — so a
    // following `??` binds to the assignment's RHS, which was already parsed
    // recursively through `item_expr`. Nothing more to do here.
    if is_assignment_expr(&left) {
        return Ok((rest, left));
    }
    let (rest_ws, _) = ws(rest)?;
    let Ok((after_q, _)) = super::ternary::ternary_question(rest_ws) else {
        return Ok((rest, left));
    };
    let cond = left;
    let (after_q, _) = ws(after_q)?;
    let (after_then, then_expr) = super::ternary::as_ternary_then_branch(|| {
        as_conditional_part(after_q, || {
            item_expr(after_q, super::ternary::then_branch_mode(mode))
        })
    })
    .map_err(|err| {
        enrich_expected_error(err, "expected then-expression after '??'", after_q.len())
    })?;
    // A bare identifier in then-position is usually the head of a listop call
    // whose comma args (and possibly the `!!`) were not consumed yet — mirror the
    // top-level `ternary_mode` guard so the caller can retry/report.
    if mode == ExprMode::Full
        && let Expr::BareWord(name) = &then_expr
        && !super::ternary::is_complete_term_name(name)
    {
        // Only diagnose the typed SecondPartGobbled when the bareword ends
        // cleanly (see the matching comment on the top-level `ternary_mode`
        // guard) -- a `\` glued directly onto the bareword is the generic
        // "Bogus code" Confused instead.
        if after_then.is_empty() || after_then.starts_with(char::is_whitespace) {
            return Err(conditional_second_part_gobbled_error());
        }
        return Err(PError::expected("expected '!!' in ternary expression"));
    }
    let (after_then, _) = ws(after_then)?;
    let (after_bang, _) = super::ternary::ternary_bang(after_then)
        .map_err(|err| ternary_missing_bang_bang_error(after_then, err, after_then.len()))?;
    let (after_bang, _) = ws(after_bang)?;
    let (rest, else_expr) =
        as_conditional_part(after_bang, || item_expr_inner(after_bang, mode, false)).map_err(
            |err| {
                enrich_expected_error(err, "expected else-expression after '!!'", after_bang.len())
            },
        )?;
    let then_text = after_q.get(..crate::parser::primary::consumed_len(after_q, after_then));
    super::operator_adverb::reject_in_else(
        then_text.unwrap_or_default(),
        after_bang,
        rest,
        &else_expr,
    )?;
    // Only a LOOSE assignment is an error here; the mutating method call `.=` is
    // at method-postfix precedence and is legal inside `?? !!` (see
    // `assign_operator_is_tight`).
    if is_assignment_expr(&then_expr) && !assign_operator_is_tight(&then_expr) {
        return Err(conditional_precedence_too_loose_error(
            &spelled_assign_operator(after_q),
        ));
    }
    let ternary_expr = Expr::Ternary {
        cond: Box::new(cond),
        then_expr: Box::new(then_expr),
        else_expr: Box::new(else_expr),
    };
    if allow_assign
        && let Some((rest, assigned)) =
            super::ternary::ternary_trailing_assignment(rest, &ternary_expr, mode)?
    {
        return Ok((rest, assigned));
    }
    Ok((rest, ternary_expr))
}

/// The top-level list-infix layer: `Z`, `X`, their meta-ops, infixed functions,
/// and the sequence operator (`...`/`...^`). Sits just below
/// the loose word-logicals (`and`/`or`) and just above the item level
/// ([`item_expr`]). Each operand is parsed at the item level, so list-infix is
/// correctly looser than comparison / `&&` / `||` / `min` / item assignment.
///
/// In the call-argument modes (`ListopArg`, `NoSequenceNoFeed`) the list-infix
/// operators are handled by the dedicated call-argument machinery plus the
/// post-parse comma lift, so this layer is a straight pass-through to the item
/// level there (preserving the previous behaviour).
pub fn list_infix_top(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    if matches!(mode, ExprMode::ListopArg | ExprMode::NoSequenceNoFeed) {
        return assign_not_expr_mode(input, mode);
    }

    let (rest, left) = super::assign::list_infix_operand(input, mode)?;
    list_infix_after(input, rest, left, mode)
}

/// The list-infix operators after `left`, a complete item-level operand of the
/// expression at `input` with `rest` left to read (`1 ?? 2 !! 3 ... 5`).
// Cost: O(n), n = length of the operators and their right operands.
pub fn list_infix_after<'a>(
    input: &'a str,
    mut rest: &'a str,
    mut left: Expr,
    mode: ExprMode,
) -> PResult<'a, Expr> {
    // After a conditional or a pair, which no operand parser has read them for.
    (rest, left) = item_infixes_after(input, rest, left, &|s| {
        super::assign::item_with_pair(s, mode)
    })?;
    let operand = ListInfixOperand::Item(mode);
    let mut current_assoc_key: Option<String> = None;

    fn maybe_wrap_lhs(left: &mut Expr) {
        if contains_whatever(left) && !crate::parser::expr::is_whatever_operand(left) {
            *left = Expr::curry(left.clone());
        }
    }

    loop {
        let (r, _) = ws(rest)?;

        // Sequence operators (`...`, `...^`, `…`, `…^`) share the list-infix
        // precedence level. Only handled in `Full` mode (NoSequence excludes it).
        if mode == ExprMode::Full
            && let Some((r2, op, op_str)) = strip_sequence_op(r)
        {
            if let Some(prev) = current_assoc_key.as_deref()
                && prev != op_str
            {
                return Err(non_list_associative_error(prev, op_str));
            }
            let (r2, _) = ws(r2)?;
            let (r2, mut right) = super::assign::list_infix_operand(r2, mode).map_err(|err| {
                enrich_expected_error(
                    err,
                    format!("expected expression after '{op_str}'"),
                    r2.len(),
                )
            })?;
            if contains_whatever(&right) && !matches!(right, Expr::Whatever | Expr::HyperWhatever) {
                right = Expr::curry(right);
            }
            maybe_wrap_lhs(&mut left);
            // `* S... 2`: under the `S` metaoperator a bare `*` primes the
            // whole sequence, as for any other metaoperator.
            let curry_whole = r.starts_with('S') && super::super::whatever::is_whatever(&left);
            left = sequence_operator_node(op_str, op, left, right);
            if curry_whole {
                left = Expr::curry(left);
            }
            current_assoc_key = Some(op_str.to_string());
            rest = r2;
            continue;
        }

        // Z/X/meta/infix-func operators via the shared loop.
        let new_rest = parse_list_infix_loop_with_operand(
            rest,
            input,
            &mut left,
            &mut current_assoc_key,
            operand,
        )?;
        if new_rest.len() < rest.len() {
            rest = new_rest;
            continue;
        }
        break;
    }
    // Read from left to right so far, whatever their levels are.
    left = match super::loose_list::lift_declared_infixes(
        vec![left],
        crate::rakuast::list_infix::finalize_paren_list,
    ) {
        Ok(left) => left,
        Err(mut items) => items.pop().unwrap_or(Expr::Whatever),
    };
    rest = attach_trailing_adverbs(rest, &mut left)?;
    Ok((rest, left))
}
