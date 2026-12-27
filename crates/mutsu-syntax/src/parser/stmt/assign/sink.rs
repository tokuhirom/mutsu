use super::*;
use crate::parser::primary::sunk_spans::note_list;

pub fn parse_assign_expr_or_comma(input: &str) -> PResult<'_, Expr> {
    // Try to parse a chained assignment: $var op= ...
    //
    // `try_parse_assign_expr` short-circuits a leading parenthesized
    // assignment (`($b = 2)`), stopping right after the `)`. When something
    // other than a clean terminator follows -- e.g. `($b = 2) / 2`, where `/`
    // still needs to bind to the whole group -- fall through to
    // `parse_comma_or_expr` below instead, which reaches the same
    // recognition through `paren_expr` (wrapping it in `Expr::Grouped`) and
    // then correctly continues the infix/postfix precedence chain, exactly
    // like the plain `=` statement path already does. See #6953.
    if let Some((rest, assign_expr)) = chained_assign_expr(input, try_parse_assign_expr) {
        return Ok((rest, assign_expr));
    }
    let (rest, expr) = parse_comma_or_expr(input)?;
    Ok(with_block_argument(input, rest, expr))
}

/// The chained assignment `input` starts with, if any. A parenthesized one
/// (`($b = 2)`) is taken only when a clean terminator follows its `)`, and is
/// kept [`Expr::Grouped`] as `paren_expr` keeps it: the parentheses end the
/// assignment's list (`my @a = (@b = 1), 2` leaves `@b` `[1]`), and RakuAST
/// keeps them (`10 R+= ($a ||= 42)`). An assignment that is the left operand of
/// a list infix (`$b = 1 X 2`) is left to the expression grammar.
// Cost: O(n), n = length of the assignment.
fn chained_assign_expr(
    input: &str,
    assignment: fn(&str) -> PResult<'_, Expr>,
) -> Option<(&str, Expr)> {
    let (rest, assign_expr) = assignment(input).ok()?;
    if !input.starts_with('(') {
        return (!crate::parser::expr::starts_list_infix(rest)).then_some((rest, assign_expr));
    }
    paren_assign_rhs_is_complete(rest).then(|| (rest, Expr::Grouped(Box::new(assign_expr))))
}

/// No-word-logical twin of [`parse_assign_expr_or_comma`]: the same
/// chained-assignment recognition, then the comma handling, with every element parsed with
/// [`expression_no_word_logical`] so a top-level (unparenthesized) word-logical
/// is left in the stream for the statement-level word-logical tail. Used by the
/// assignment / declaration RHS parsers so `@a = 1, 2 and 3` is
/// `(@a = 1, 2) and 3` while `$x ||= 42, 43` keeps its item-assignment
/// (comma-tight) `||=`.
pub fn parse_assign_expr_or_comma_no_word_logical(input: &str) -> PResult<'_, Expr> {
    let (rest, expr) = assign_expr_or_comma_no_word_logical(input)?;
    Ok(with_block_argument(input, rest, expr))
}

/// `$x = Foo::bar { 1 }`: a qualified call is not known to be one until its
/// block is seen. Any other right side comes back as it is.
// Cost: O(n), n = length of the block.
pub(in crate::parser::stmt) fn with_block_argument<'a>(
    input: &'a str,
    rest: &'a str,
    expr: Expr,
) -> (&'a str, Expr) {
    if let Expr::BareWord(name) = &expr
        && crate::qualified::is_qualified_str(name)
        && let Some(call) = crate::parser::stmt::simple_expr_stmt::bareword_block_call_expr(
            input,
            &expr,
            rest.trim_start_matches([' ', '\t']),
        )
    {
        return call;
    }
    (rest, expr)
}

fn assign_expr_or_comma_no_word_logical(input: &str) -> PResult<'_, Expr> {
    // See the matching comment in `parse_assign_expr_or_comma` above (#6953):
    // only take the parenthesized-assignment shortcut when nothing but a
    // clean terminator follows the `)`.
    if let Some((rest, assign_expr)) = chained_assign_expr(input, assign_expr_before_word_logical) {
        let (r, _) = ws(rest)?;
        // Chained *list* assignment to an `@`/`%` container absorbs the comma list
        // on its right (see [`parse_assign_expr_or_comma`]).
        if starts_assigned_list(r) && list_assign_source(&assign_expr).is_some() {
            return with_assigned_list(rest, assign_expr);
        }
        if r.starts_with(',') && !r.starts_with(",,") {
            let (r, _) = parse_char(r, ',')?;
            let (r, _) = ws(r)?;
            if r.starts_with(';') || r.is_empty() || r.starts_with('}') {
                return Ok((r, Expr::ArrayLiteral(vec![assign_expr])));
            }
            let folded = |items| {
                let mut items = super::normalize_comma_list_items(items);
                match items.len() {
                    1 => items.remove(0),
                    _ => Expr::ArrayLiteral(items),
                }
            };
            let mut items = vec![assign_expr];
            let mut spans = vec![(input, rest)];
            let start = r;
            let (mut r, second) = expression_no_word_logical(r)?;
            items.push(second);
            spans.push((start, r));
            loop {
                let (r2, _) = ws(r)?;
                if !r2.starts_with(',') {
                    note_list(&spans);
                    return Ok((r2, folded(items)));
                }
                let (r2, _) = parse_char(r2, ',')?;
                let (r2, _) = ws(r2)?;
                if r2.starts_with(';') || r2.is_empty() || r2.starts_with('}') {
                    note_list(&spans);
                    return Ok((r2, folded(items)));
                }
                let start = r2;
                let (r2, next) = expression_no_word_logical(r2)?;
                items.push(next);
                spans.push((start, r2));
                r = r2;
            }
        }
        return Ok((rest, assign_expr));
    }
    parse_comma_or_expr_no_word_logical(input)
}

/// Whether a comma and one more item follow at `r`.
// Cost: O(1).
fn starts_assigned_list(r: &str) -> bool {
    r.strip_prefix(',').is_some_and(|r| {
        !r.starts_with(',')
            && ws(r).is_ok_and(|(r, _)| !r.is_empty() && !r.starts_with([';', '}', ')', ']']))
    })
}

/// `assign` with the comma list at `rest` in its source, if it is a list
/// assignment to an `@`/`%` variable (`@a = %h = 1, 2`, `f(@a = 1, 2)`); any
/// other expression comes back as it is.
// Cost: O(n), n = length of the list.
pub(in crate::parser) fn with_assigned_list(rest: &str, assign: Expr) -> PResult<'_, Expr> {
    let Some(source) = list_assign_source(&assign) else {
        return Ok((rest, assign));
    };
    let (r, source) = with_comma_list(rest, source.clone())?;
    if r.len() == rest.len() {
        return Ok((rest, assign));
    }
    Ok((r, with_list_source(assign, source)))
}

/// `source`, the source of a compound assignment to a scalar (`$x += @a[0] = 1, 2`),
/// with the comma list at `rest` if it assigns through a postfix: rakudo takes
/// the assignment behind `$x += @a` for an item assignment, for the scalar in
/// front of it, until a postfix follows.
// Cost: O(n), n = length of the list.
pub(in crate::parser) fn with_subscript_list(rest: &str, source: Expr) -> PResult<'_, Expr> {
    use crate::ast::parsed::ParsedExpr::Assign;
    let assigned = match &source {
        Expr::Ast(node) => match node.as_ref() {
            Assign(assign)
                if matches!(
                    assign.target.peel_spelled(),
                    Expr::Index { .. } | Expr::MethodCall { .. }
                ) =>
            {
                assign.source.clone()
            }
            _ => return Ok((rest, source)),
        },
        _ => return Ok((rest, source)),
    };
    let (r, list) = with_comma_list(rest, assigned)?;
    if r.len() == rest.len() {
        return Ok((rest, source));
    }
    Ok((r, with_list_source(source, list)))
}

/// The list assignment `assign` with the sequence its source seeds at `rest`
/// (`@a = 1, 2 ... 9`); `None` when no sequence operator follows.
// Cost: O(n), n = length of the list.
pub(in crate::parser) fn with_assigned_sequence(
    rest: &str,
    assign: Expr,
) -> Option<PResult<'_, Expr>> {
    let source = list_assign_source(&assign)?.clone();
    let (sequence, chained) = crate::parser::primary::sequence_from_first_seed(
        source,
        rest,
        crate::parser::primary::Operands::Argument,
    )?;
    (!chained).then(|| sequence.map(|(r, sequence)| (r, with_list_source(assign, sequence))))
}

/// `first` with the items of the comma list at `rest`, if one follows.
// Cost: O(n), n = length of the list.
pub(super) fn with_comma_list(rest: &str, first: Expr) -> PResult<'_, Expr> {
    let (mut r, _) = ws(rest)?;
    if !starts_assigned_list(r) {
        return Ok((rest, first));
    }
    // `@a = 1, 2 ... 9`: the list is the seed of one sequence.
    if let Some((sequence, _)) = crate::parser::primary::sequence_from_first_seed(
        first.clone(),
        rest,
        crate::parser::primary::Operands::Argument,
    ) {
        return sequence;
    }
    let mut items = vec![first];
    while r.starts_with(',') && !r.starts_with(",,") {
        (r, _) = ws(&r[1..])?;
        if r.is_empty() || r.starts_with([';', '}', ')', ']']) {
            break;
        }
        let (after, next) = expression_no_word_logical(r)?;
        items.push(next);
        (r, _) = ws(after)?;
    }
    Ok((r, Expr::ArrayLiteral(items)))
}

/// A list assignment to a subscript: a slice whose keys are written as a list
/// (`@a[0, 1]`, `$h<a b>`), or any subscript whose sigil does not make it an
/// item assignment (`@a[0] = 1, 2`).
// Cost: O(1).
fn is_list_subscript(assign: &crate::ast::parsed::Assign) -> bool {
    matches!(&assign.target, Expr::Index { index, .. }
        if !assign.item || matches!(**index, Expr::ArrayLiteral(_)))
}

/// The source of a list assignment to an `@`/`%` variable or a subscript, which
/// absorbs the comma list on its right (`@a = %h = 1, 2`, `f(%h<k> = 1, 2)`).
// Cost: O(1).
pub(in crate::parser) fn list_assign_source(expr: &Expr) -> Option<&Expr> {
    match expr {
        Expr::Ast(node) => match node.as_ref() {
            crate::ast::parsed::ParsedExpr::Assign(assign)
                if matches!(assign.target, Expr::ArrayVar(_) | Expr::HashVar(_))
                    || is_list_subscript(assign)
                    || crate::rakuast::is_block_answer(&assign.target) =>
            {
                Some(&assign.source)
            }
            _ => None,
        },
        _ => None,
    }
}

/// The list assignment [`list_assign_source`] read, assigning `source`.
// Cost: O(1).
fn with_list_source(assign: Expr, source: Expr) -> Expr {
    match assign {
        Expr::Ast(node) => match *node {
            crate::ast::parsed::ParsedExpr::Assign(assign) => {
                super::written_assignment(assign.target, source)
            }
            other => Expr::Ast(Box::new(other)),
        },
        other => other,
    }
}
