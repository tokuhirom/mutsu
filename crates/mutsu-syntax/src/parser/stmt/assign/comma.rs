use super::*;
use crate::parser::primary::sunk_spans::note_list;
use crate::parser::stmt::modifier::is_stmt_modifier_after_trailing_comma;

/// Whether a comma list ends here — i.e. the comma just consumed was a TRAILING
/// comma (an empty list slot). Besides the obvious terminators, a statement
/// modifier ends it: `return 1, if 0;` and `take 1, for @a;` are legal Raku, and
/// without this the element parser would try to read `if`/`for` as a term and
/// fail with a bogus "expected expression" (`UpRooted::Table` writes
/// `die sprintf(...), $a, $b,\n\tif ...;`).
pub(in crate::parser) fn comma_list_ends_here(r: &str) -> bool {
    r.starts_with(';')
        || r.is_empty()
        || r.starts_with(['}', ')', ']'])
        || is_stmt_modifier_after_trailing_comma(r)
}

/// Parse a comma expression (may produce a list).
pub(in crate::parser) fn parse_comma_or_expr(input: &str) -> PResult<'_, Expr> {
    comma_list_of(input, false, expression)
}

/// A comma list whose elements `element` parses.
// Cost: O(n), n = length of the list.
pub(in crate::parser) fn comma_list_of(
    input: &str,
    item_context: bool,
    element: fn(&str) -> PResult<'_, Expr>,
) -> PResult<'_, Expr> {
    let located = |err, start| crate::parser::expr::precedence::at_comma_list(err, input, start);
    let (rest, first) = element(input).map_err(|err| located(err, input))?;
    let (r, _) = ws(rest)?;
    if r.starts_with(',') && !r.starts_with(",,") {
        let (r, _) = parse_char(r, ',')?;
        let (r, _) = ws(r)?;
        if comma_list_ends_here(r) {
            // Single element with a trailing comma. In list context this is a
            // 1-element list (`@a = 1..5,` keeps the Range unflattened); in item
            // context it collapses to the element (`return 5,` -> `5`).
            if item_context {
                return Ok((r, first));
            }
            return Ok((r, Expr::ArrayLiteral(vec![first])));
        }
        let mut items = vec![first];
        let mut spans = vec![(input, rest)];
        let mut sigil =
            crate::ast::left_sigil::after(crate::ast::left_sigil::LeftSigil::Unset, &items[0]);
        let start = r;
        let (mut r, second) = crate::ast::left_sigil::inherit(r, sigil, || element(r))
            .map_err(|err| located(err, start))?;
        spans.push((start, r));
        sigil = crate::ast::left_sigil::after(sigil, &second);
        items.push(second);
        loop {
            let (r2, _) = ws(r)?;
            if !r2.starts_with(',') {
                note_list(&spans);
                return Ok((r2, finish_comma_list(items)));
            }
            let (r2, _) = parse_char(r2, ',')?;
            let (r2, _) = ws(r2)?;
            if comma_list_ends_here(r2) {
                note_list(&spans);
                return Ok((r2, finish_comma_list(items)));
            }
            let start = r2;
            let (r2, next) = crate::ast::left_sigil::inherit(r2, sigil, || element(r2))
                .map_err(|err| located(err, start))?;
            spans.push((start, r2));
            sigil = crate::ast::left_sigil::after(sigil, &next);
            items.push(next);
            r = r2;
        }
    }
    Ok((rest, first))
}

/// Like [`parse_comma_or_expr`], but each element is parsed with
/// [`expression_no_word_logical`] so the loose word-logicals bind looser than
/// the comma. Parsing therefore stops at a top-level `... and ...`, leaving it
/// for the statement-level word-logical tail. Used by the assignment /
/// declaration / `return` RHS parsers.
pub(in crate::parser) fn parse_comma_or_expr_no_word_logical(input: &str) -> PResult<'_, Expr> {
    parse_comma_or_expr_no_wl_impl(input, false)
}

/// Item-context variant of [`parse_comma_or_expr_no_word_logical`]: a bare
/// single element with a trailing comma (`return 5,`) yields the scalar element,
/// not a 1-element list. Rakudo distinguishes bare `5,` (scalar) from the
/// parenthesized `(5,)` (a 1-element List). Used by `return` (and `fail`).
pub(in crate::parser) fn parse_comma_or_expr_item_no_word_logical(
    input: &str,
) -> PResult<'_, Expr> {
    parse_comma_or_expr_no_wl_impl(input, true)
}

fn parse_comma_or_expr_no_wl_impl(input: &str, item_context: bool) -> PResult<'_, Expr> {
    let (rest, list) = comma_list_of(input, item_context, expression_no_word_logical)?;
    // `my @x = 1 ... 4 ... 1`: one list-associative chain, not a sequence of a
    // sequence.
    Ok((
        rest,
        crate::rakuast::list_infix::normalize_sequence_waypoints(list),
    ))
}

/// One operand of a feed operator: everything tighter than the feed, which is
/// a comma list with its word logicals.
// Cost: O(n), n = length of the operand.
pub(in crate::parser) fn parse_feed_operand(input: &str) -> PResult<'_, Expr> {
    comma_list_of(input, false, crate::parser::expr::expression_no_feed)
}

/// The expression a comma list of `items` is.
// Cost: O(n), n = number of items.
fn finish_comma_list(items: Vec<Expr>) -> Expr {
    finalize_list(normalize_comma_list_items(items))
}

/// If the list has exactly one item, return it directly instead of wrapping
/// in an ArrayLiteral.
fn finalize_list(items: Vec<Expr>) -> Expr {
    if items.len() == 1 {
        items.into_iter().next().unwrap()
    } else {
        Expr::ArrayLiteral(items)
    }
}

/// Give the operators that are *looser than the comma* their real precedence.
///
/// Every parser that splits a comma list itself has to run this, or those operators end
/// up binding tighter than the comma: the sequence `...` would take only its adjacent
/// element as a seed (`0, 1, *+* ... *`), and a list infix meta-op only its adjacent
/// element as an operand (`[0, |@p Z+ |@p, 0]`).
pub fn normalize_comma_list_items(items: Vec<Expr>) -> Vec<Expr> {
    // `lift_list_infix_in_arg_list` is the CHAIN-AWARE lift the parenthesised
    // spelling already used. This site used to carry its own one-level copy
    // (`lift_meta_ops_in_list`), which merged the preceding items with the
    // metaop's own `left` and stopped -- so a chain `1, 2 Z <a b> Z <c d>`,
    // whose outer metaop's `left` is another metaop, became
    // `(1, (2 Z <a b>)) Z <c d>` and answered `[(1, "c"), (((2, "a"),).Seq, "d")]`
    // where raku says `[(1, "a", "c"), (2, "b", "d")]`. The shared lift walks
    // the left-nested same-op chain and collects each `right` as a column, so
    // the bracket/assign spellings now agree with the parenthesised one by
    // construction. It also brings the `minmax` lift with it, which this site
    // never had (`my @m = 1, 2 minmax 3, 4` is `1..4`, not `1, 2..3, 4`).
    match crate::parser::lift_feed_in_list(items, finish_comma_list) {
        Ok(feed) => vec![feed],
        Err(items) => match crate::parser::lift_loose_infixes(items, finish_comma_list) {
            Ok(loose) => vec![loose],
            Err(items) => {
                merge_sequence_seeds(crate::parser::primary::lift_list_infix_in_arg_list(items))
            }
        },
    }
}

/// In a comma-separated list, if the last item is a sequence expression
/// (Binary { ..., DotDotDot/DotDotDotCaret, ... }), merge all preceding
/// items into the sequence LHS.
/// E.g. `[0, 1, (*+* ... *)]` → `[ArrayLiteral([0, 1, *+*]) ... *]`
fn merge_sequence_seeds(items: Vec<Expr>) -> Vec<Expr> {
    if items.len() < 2 {
        return items;
    }
    // Raku's `...` binds more loosely than the comma: the elements before the
    // first sequence are its seeds and every element after it belongs to its
    // right operand (`0 ... 2, 5` is `0 ... (2, 5)`), and two or more of them
    // form one list-associative chain (`1 ... 3, 10 ... 20`).
    let mut items = items;
    if let Some(idx) = items.iter().position(is_declared_sequence) {
        let extra_items = items.split_off(idx + 1);
        if let Some(Expr::InfixFunc {
            name, left, right, ..
        }) = items.pop()
        {
            items.push(*left);
            return vec![crate::parser::expr::precedence::declared_sequence_call(
                name,
                items,
                right,
                extra_items,
            )];
        }
        return items;
    }
    if let Some(sequence) = exclusive_sequence_list(&items) {
        return vec![sequence];
    }
    if let Some(idx) = items.iter().position(is_sequence_binary) {
        let seeds = items[..idx].to_vec();
        if let Some(call) =
            crate::rakuast::list_infix::sequence_chain_call(seeds.clone(), items[idx..].to_vec())
        {
            return vec![call];
        }
        if idx + 1 < items.len()
            && let Expr::Binary {
                left, op, right, ..
            } = &items[idx]
        {
            let mut lhs = seeds;
            lhs.push(*left.clone());
            let mut rhs = vec![*right.clone()];
            rhs.extend(items[idx + 1..].iter().cloned());
            return vec![Expr::Binary {
                left: Box::new(if lhs.len() == 1 {
                    lhs.remove(0)
                } else {
                    Expr::ArrayLiteral(lhs)
                }),
                op: op.clone(),
                right: Box::new(Expr::ArrayLiteral(rhs)),
                form: Default::default(),
            }];
        }
    }
    let seeds: Vec<Expr> = items[..items.len() - 1].to_vec();
    match merge_seeds_into_sequence(items.last().unwrap(), &seeds) {
        Some(merged) => vec![merged],
        None => items,
    }
}

/// The items of a comma list as one call of the sequence operator between
/// them, when it excludes an end: `1 ^... 3, 5 ^... 7` is `1 ^... (3, 5) ^... 7`.
/// `None` when there is no such operator or a different one follows.
// Cost: O(n), n = items.
fn exclusive_sequence_list(items: &[Expr]) -> Option<Expr> {
    use crate::parser::expr::precedence::{declared_sequence_call, sequence_operands};
    let written = items.iter().find_map(exclusive_sequence_op)?;
    let mut groups = vec![Vec::new()];
    for item in items {
        match sequence_operands(&written, item.clone()) {
            Ok((left, right)) => {
                groups.last_mut()?.push(left);
                groups.push(vec![right]);
            }
            Err(item) if is_sequence_binary(&item) => return None,
            Err(item) => groups.last_mut()?.push(*item),
        }
    }
    let ends = groups.pop()?;
    let mut groups = groups.into_iter();
    let seeds = groups.next()?;
    let mut operands: Vec<Expr> = groups
        .map(|mut group| match group.len() {
            1 => group.remove(0),
            _ => Expr::ArrayLiteral(group),
        })
        .collect();
    let mut ends = ends.into_iter();
    operands.push(ends.next()?);
    let one = operands.len() == 1;
    if one && !written.starts_with('^') {
        return None;
    }
    Some(declared_sequence_call(
        written,
        seeds,
        operands,
        ends.collect(),
    ))
}

/// The spelling of the sequence operator of `expr` when it excludes an end.
// Cost: O(1).
fn exclusive_sequence_op(expr: &Expr) -> Option<String> {
    match expr {
        Expr::Spelled(spelled) => match &spelled.spelling {
            crate::ast::spelled::Spelling::LeftExclusiveSequence(written) => {
                Some(written.to_string())
            }
            _ => None,
        },
        Expr::Binary {
            op: TokenKind::DotDotDotCaret,
            ..
        } => Some("...^".to_string()),
        _ => None,
    }
}

/// Whether `expr` calls a sequence operator the program declared.
// Cost: O(1).
fn is_declared_sequence(expr: &Expr) -> bool {
    matches!(expr, Expr::InfixFunc { name, .. }
        if matches!(name.trim_matches('^'), "..." | "…"))
}

/// Whether `expr` is a `...`/`...^` sequence term.
// Cost: O(1).
fn is_sequence_binary(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::Binary {
            op: TokenKind::DotDotDot | TokenKind::DotDotDotCaret,
            ..
        }
    )
}

/// Fold `seeds` into the LHS of the sequence at (or inside) `last`.
// Cost: O(s), s = number of seeds.
fn merge_seeds_into_sequence(last: &Expr, seeds: &[Expr]) -> Option<Expr> {
    match last {
        Expr::Binary {
            left, op, right, ..
        } if matches!(op, TokenKind::DotDotDot | TokenKind::DotDotDotCaret) => {
            let mut merged_seeds: Vec<Expr> = seeds.to_vec();
            merged_seeds.push(*left.clone());
            Some(Expr::Binary {
                left: Box::new(Expr::ArrayLiteral(merged_seeds)),
                op: op.clone(),
                right: right.clone(),
                form: Default::default(),
            })
        }
        _ => None,
    }
}
