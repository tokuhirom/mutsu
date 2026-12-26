use crate::ast::{Expr, Stmt};
use crate::parser::expr::precedence::{
    declared_sequence_call, declared_sequence_op, excludes_an_end, join_inside_loose,
    non_list_associative_error, sequence_operands, top_list_infix,
};
use crate::parser::expr::{contains_whatever, expression_no_feed, expression_no_sequence_or_feed};
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult, parse_char};
use crate::token_kind::TokenKind;

/// Try to parse a sequence operator (...) inside a paren expression.
/// If the input starts with ... or ...^, treat all collected items as seeds.
pub fn try_parse_sequence_in_paren<'a>(
    input: &'a str,
    seeds: &[Expr],
) -> Option<PResult<'a, Expr>> {
    // `is_left_excl` marks the `^...` / `^...^` left-exclusive forms, which
    // generate the same series and then drop the first element (`.skip(1)`).
    let (is_excl, is_left_excl, rest, written) = sequence_prefix(input)?;
    // Parse the endpoint expression
    let result = (|| {
        let (rest, _) = ws(rest)?;
        // Special case: bare * means infinite sequence (Whatever/Inf)
        // Only treat as bare Whatever if followed by `)` or `,` (after whitespace),
        // not when followed by an operator like `> 64` (which is WhateverCode).
        let (rest, endpoint) = if rest.starts_with('*')
            && !rest[1..].starts_with(|c: char| c.is_alphanumeric() || c == '_')
        {
            let after_star = rest[1..].trim_start();
            if after_star.starts_with(')') || after_star.starts_with(',') || after_star.is_empty() {
                (&rest[1..], Expr::Whatever)
            } else {
                sequence_endpoint(rest, written, Operands::Whole)?
            }
        } else {
            sequence_endpoint(rest, written, Operands::Whole)?
        };
        let (rest, waypoints) = sequence_waypoints(rest, written, Operands::Whole)?;
        // There may be more comma items after the endpoint
        let (rest, _) = ws(rest)?;
        let mut extra_items = Vec::new();
        let mut r = rest;
        while r.starts_with(',') {
            let (r2, _) = parse_char(r, ',')?;
            let (r2, _) = ws(r2)?;
            if r2.starts_with(')') {
                r = r2;
                break;
            }
            let (r2, item) = expression_no_feed(r2)?;
            refuse_other_sequence_op(&item, written)?;
            // A nested `a ... b` stays a sequence term: the chain is lowered
            // as a whole (`sequence_chain_call`), which needs the operator.
            extra_items.push(item);
            let (r2, _) = ws(r2)?;
            r = r2;
        }
        if let Some(chain) =
            exclusive_sequence_chain(written, seeds, &endpoint, &waypoints, &extra_items)
        {
            return feed_then_paren(r, chain);
        }
        if let Some(name) = declared_sequence_op(written) {
            let operands = std::iter::once(endpoint).chain(waypoints).collect();
            let call = declared_sequence_call(name, seeds.to_vec(), operands, extra_items);
            return feed_then_paren(r, call);
        }
        if !waypoints.is_empty() {
            let chain = waypoint_chain(seeds.to_vec(), endpoint, waypoints, extra_items);
            return feed_then_paren(r, chain);
        }

        let op = if is_excl {
            crate::token_kind::TokenKind::DotDotDotCaret
        } else {
            crate::token_kind::TokenKind::DotDotDot
        };
        let mut ends = vec![endpoint];
        ends.extend(extra_items);
        let seq = join_inside_loose(seeds.to_vec(), ends, |seeds, ends| {
            sequence_of(seeds, op, ends, is_left_excl.then_some(written))
        });
        feed_then_paren(r, seq)
    })();
    Some(result)
}

/// The sequence `seeds op ends`. `left_exclusive` is the operator as written
/// when it (`^...`, `^...^`) drops the first generated element.
// Cost: O(n), n = items.
fn sequence_of(
    seeds: Vec<Expr>,
    op: TokenKind,
    ends: Vec<Expr>,
    left_exclusive: Option<&str>,
) -> Expr {
    let operand = |mut items: Vec<Expr>| match items.len() {
        1 => items.remove(0),
        _ => Expr::ArrayLiteral(items),
    };
    let seq = crate::rakuast::list_infix::normalize_sequence_waypoints(Expr::Binary {
        left: Box::new(operand(seeds)),
        op,
        right: Box::new(operand(ends)),
        form: Default::default(),
    });
    let Some(written) = left_exclusive else {
        return seq;
    };
    // Drop the first generated element (stays lazy), keeping the written
    // operator: `.AST` renders `(1, 2 ^... 10)`, not a `.skip(1)` call the
    // program never wrote.
    Expr::spelled(
        Expr::MethodCall {
            target: Box::new(seq),
            name: crate::symbol::Symbol::intern("skip"),
            args: vec![Expr::Literal(crate::ast::Literal::int(1))],
            modifier: None,
            quoted: false,
            sugar: false,
        },
        || crate::ast::spelled::Spelling::LeftExclusiveSequence(written.into()),
    )
}

/// `sequence` with the feed operators and the closing paren after it.
// Cost: O(n), n = length of the feed's operands.
fn feed_then_paren(input: &str, sequence: Expr) -> PResult<'_, Expr> {
    let (rest, sequence) = crate::parser::expr::feed_tail(input, sequence)?;
    let (rest, _) = ws(rest)?;
    let (rest, _) = parse_char(rest, ')')?;
    Ok((rest, sequence))
}

/// How far the operands of a sequence reach.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(in crate::parser) enum Operands {
    /// Up to an `and`, `or` or another word logical, which takes the call or
    /// the assignment the sequence is an argument of.
    Argument,
    /// Over them: the sequence is all of an expression.
    Whole,
}

impl Operands {
    /// A seed or an endpoint, which holds no sequence itself.
    // Cost: O(n), n = length of the operand.
    fn read(self, input: &str) -> PResult<'_, Expr> {
        match self {
            Self::Argument => crate::parser::expr::arglist_sequence_operand(input),
            Self::Whole => expression_no_sequence_or_feed(input),
        }
    }

    /// An item after the endpoint, which may be a sequence.
    // Cost: O(n), n = length of the item.
    fn read_extra(self, input: &str) -> PResult<'_, Expr> {
        match self {
            Self::Argument => crate::parser::expr::arglist_item_expr(input),
            Self::Whole => expression_no_feed(input),
        }
    }
}

/// The endpoint after the sequence operator `op`. Another list infix there
/// (`1 ... 3 X 4`) has the same precedence and does not mix with it.
// Cost: O(n), n = length of the endpoint.
fn sequence_endpoint<'a>(input: &'a str, op: &str, operands: Operands) -> PResult<'a, Expr> {
    let (rest, endpoint) = operands.read(input)?;
    match top_list_infix(input, &endpoint) {
        Some(other) => Err(non_list_associative_error(op, &other)),
        None => Ok((rest, endpoint)),
    }
}

/// `Err` when the seed `expr`, read from `input`, is a list infix without
/// parentheses in front of the sequence operator at `at`: `1 X 3 ... 4`.
// Cost: O(n), n = length of the seed.
pub(super) fn refuse_list_infix_seed(input: &str, expr: &Expr, at: &str) -> Result<(), PError> {
    if let Some((.., written)) = sequence_prefix(at)
        && let Some(other) = top_list_infix(input, expr)
    {
        return Err(non_list_associative_error(&other, written));
    }
    Ok(())
}

/// `Err` when `item`, behind a comma after the sequence operator `written`, is
/// a sequence of another operator: `1 ... 3, 5 ...^ 7`.
// Cost: O(1).
fn refuse_other_sequence_op(item: &Expr, written: &str) -> Result<(), PError> {
    let other = match item {
        Expr::Binary {
            op: TokenKind::DotDotDot,
            ..
        } => "...",
        Expr::Binary {
            op: TokenKind::DotDotDotCaret,
            ..
        } => "...^",
        Expr::Spelled(spelled) => match &spelled.spelling {
            crate::ast::spelled::Spelling::LeftExclusiveSequence(other) => other,
            _ => return Ok(()),
        },
        _ => return Ok(()),
    };
    // The tree does not keep the spelling of `…` and `…^`.
    if other.replace('…', "...") == written.replace('…', "...") {
        return Ok(());
    }
    Err(non_list_associative_error(written, other))
}

pub fn starts_with_sequence_op(input: &str) -> bool {
    sequence_prefix(input).is_some()
}

/// The sequence operator at the start of `input`: whether it excludes the end
/// (`...^`), whether it excludes the start (`^...`), and the text after it.
/// `^...` / `^…` generate the same series and then drop the first element.
fn sequence_prefix(input: &str) -> Option<(bool, bool, &str, &str)> {
    let (rest, kind, written) = crate::parser::expr::precedence_meta_ops::strip_sequence_op(input)?;
    Some((
        kind == TokenKind::DotDotDotCaret,
        written.starts_with('^'),
        rest,
        written,
    ))
}

fn maybe_wrap_whatever(expr: Expr) -> Expr {
    if contains_whatever(&expr) && !matches!(expr, Expr::Whatever) {
        Expr::curry(expr)
    } else {
        expr
    }
}

/// Raku's list-infix precedence makes the sequence operators (`...`/`…`/`...^`/`…^`)
/// LOOSER than comma, so in an argument list `a, b ... limit` the whole comma list
/// `a, b` is the sequence's seed and the entire list collapses into ONE sequence
/// argument (exactly like `(a, b ... limit)` in parentheses — see
/// [`try_parse_sequence_in_paren`]). Call/listop sites parse each comma-separated
/// argument individually, which would otherwise split the seed and drop the
/// endpoint. This helper detects a sequence operator at the top comma level and,
/// when present, returns the single sequence `Expr` spanning the whole list.
///
/// Returns `None` for an ordinary comma list with no top-level sequence operator,
/// so the caller keeps its normal per-argument handling. Terminator-agnostic (it
/// stops at the natural argument boundary via `expression_no_sequence`), so it
/// serves parenthesized calls, unparenthesized listops, and the `meth: args`
/// colon form alike. A word logical is looser than the call, and is left to
/// the caller (`f 1, 2 ... 5 and g`).
pub fn try_parse_sequence_arg_list(input: &str) -> Option<PResult<'_, Expr>> {
    try_parse_sequence_list(input, Operands::Argument)
}

/// [`try_parse_sequence_arg_list`] for a list whose `operands` reach further.
// Cost: O(n), n = length of the comma list.
pub(in crate::parser) fn try_parse_sequence_list(
    input: &str,
    operands: Operands,
) -> Option<PResult<'_, Expr>> {
    // A leading sequence operator with no seed is the `{ ... }`-style yada stub
    // used as an argument (`f(...)`), not a sequence — leave it to the normal path.
    if starts_with_sequence_op(input) {
        return None;
    }
    let (rest, first) = operands.read(input).ok()?;
    // `f(@a = 1, 2 ... 9)`: a list assignment takes the whole sequence.
    if crate::parser::stmt::assign::list_assign_source(&first).is_some() {
        return crate::parser::stmt::assign::with_assigned_sequence(rest, first);
    }
    if let Err(refused) = ws(rest).and_then(|(at, _)| refuse_list_infix_seed(input, &first, at)) {
        return Some(Err(refused));
    }
    let (built, chained) = sequence_from_first_seed(first, rest, operands)?;
    // A chained sequence over one seed (`say 1 ... 5 ... 1`) is the sequence
    // parser's waypoint chain (#22962).
    if chained {
        return Some(
            crate::parser::expr::precedence::sequence_only_expr(input).map(|(rest, chain)| {
                (
                    rest,
                    crate::rakuast::list_infix::normalize_sequence_waypoints(chain),
                )
            }),
        );
    }
    Some(built)
}

/// The sequence whose seed list opens with `first`, `rest` being the input
/// after it, and whether another sequence operator follows a one-item seed
/// list. `None` when the comma list holds no top-level sequence operator.
// Cost: O(n), n = length of the comma list.
pub(in crate::parser) fn sequence_from_first_seed(
    first: Expr,
    mut rest: &str,
    operands: Operands,
) -> Option<(PResult<'_, Expr>, bool)> {
    let mut seeds = vec![first];
    let op_input = loop {
        let (rws, _) = ws(rest).ok()?;
        if starts_with_sequence_op(rws) {
            break rws;
        }
        if !rws.starts_with(',') || rws.starts_with(",,") {
            return None; // ordinary list — no top-level sequence operator
        }
        let after = &rws[1..];
        let (after, _) = ws(after).ok()?;
        // End of the argument list (trailing comma) before any sequence operator,
        // or a colonpair / named argument — not a positional seed list.
        if after.is_empty()
            || after.starts_with(')')
            || after.starts_with(';')
            || after.starts_with('}')
            || (after.starts_with(':') && !after.starts_with("::"))
        {
            return None;
        }
        let (r2, item) = operands.read(after).ok()?;
        // `f(0, @a = 1, 2 ... 9)`: the sequence belongs to that argument.
        if crate::parser::stmt::assign::list_assign_source(&item).is_some() {
            return None;
        }
        seeds.push(item);
        rest = r2;
    };
    let single_seed = seeds.len() == 1;
    let built = build_sequence_from_seeds(op_input, seeds, operands).map(|(rest, sequence)| {
        // `f(1 ... 5,)`: a trailing comma ends the list.
        let after_comma = rest.trim_start().strip_prefix(',').map(str::trim_start);
        match after_comma {
            Some(after) if after.starts_with([')', ']']) => (after, sequence),
            _ => (rest, sequence),
        }
    });
    let chained = single_seed
        && built
            .as_ref()
            .is_ok_and(|(rest, _)| ws(rest).is_ok_and(|(r, _)| starts_with_sequence_op(r)));
    Some((built, chained))
}

/// Build a sequence `Expr` from already-parsed `seeds`, with `input` positioned at
/// the sequence operator. Parses the endpoint and any extra endpoint items
/// (`a ... limit, extra`), stopping at the natural argument boundary. Unlike
/// [`try_parse_sequence_in_paren`] it does NOT require a closing paren.
pub(super) fn build_sequence_from_seeds(
    input: &str,
    seeds: Vec<Expr>,
    operands: Operands,
) -> PResult<'_, Expr> {
    // `is_left_excl` marks the `^...` / `^...^` forms, which produce the same
    // series as `...` / `...^` but drop the first element (wrapped in `.skip(1)`
    // below). Check the longer `^...^` prefix before `^...`, and `...^` before `...`.
    let Some((is_excl, is_left_excl, rest, written)) = sequence_prefix(input) else {
        return Err(PError::expected("expected sequence operator"));
    };
    let (rest, _) = ws(rest)?;
    // Bare `*` endpoint = infinite sequence.
    let (mut rest, endpoint) = if rest.starts_with('*')
        && !rest[1..].starts_with(|c: char| c.is_alphanumeric() || c == '_')
    {
        let after_star = rest[1..].trim_start();
        if after_star.is_empty()
            || after_star.starts_with(')')
            || after_star.starts_with(',')
            || after_star.starts_with(';')
            || after_star.starts_with('}')
        {
            (&rest[1..], Expr::Whatever)
        } else {
            sequence_endpoint(rest, written, operands)?
        }
    } else {
        sequence_endpoint(rest, written, operands)?
    };
    let (after, waypoints) = sequence_waypoints(rest, written, operands)?;
    rest = after;
    // Extra endpoint items after the first (`a ... limit, extra1, extra2`) are
    // absorbed into the sequence, since the operator owns the whole comma level.
    // Parse each with the FULL expression parser (like `try_parse_sequence_in_paren`)
    // so a chained/waypoint sequence in an extra (`1 ... 3, 5 ... 7`) is consumed.
    let mut extra_items = Vec::new();
    loop {
        let (rws, _) = ws(rest)?;
        if !rws.starts_with(',') || rws.starts_with(",,") {
            rest = rws;
            break;
        }
        let after = &rws[1..];
        let (after_ws, _) = ws(after)?;
        if after_ws.is_empty()
            || after_ws.starts_with(')')
            || after_ws.starts_with(';')
            || after_ws.starts_with('}')
            || (after_ws.starts_with(':') && !after_ws.starts_with("::"))
        {
            rest = rws; // leave the trailing comma for the caller
            break;
        }
        let (r2, item) = operands.read_extra(after_ws)?;
        refuse_other_sequence_op(&item, written)?;
        // A nested `a ... b` stays a sequence term: the chain is lowered as a
        // whole (`sequence_chain_call`), which needs to see the operator.
        extra_items.push(item);
        rest = r2;
    }
    if let Some(chain) =
        exclusive_sequence_chain(written, &seeds, &endpoint, &waypoints, &extra_items)
    {
        return Ok((rest, chain));
    }
    if let Some(name) = declared_sequence_op(written) {
        let operands = std::iter::once(endpoint).chain(waypoints).collect();
        let call = declared_sequence_call(name, seeds, operands, extra_items);
        return Ok((rest, call));
    }
    if !waypoints.is_empty() {
        return Ok((
            rest,
            waypoint_chain(seeds, endpoint, waypoints, extra_items),
        ));
    }
    let op = if is_excl {
        TokenKind::DotDotDotCaret
    } else {
        TokenKind::DotDotDot
    };
    let mut ends = vec![endpoint];
    ends.extend(extra_items);
    let seq = join_inside_loose(seeds, ends, |seeds, ends| {
        let wrap = |items: Vec<Expr>| items.into_iter().map(maybe_wrap_whatever).collect();
        sequence_of(wrap(seeds), op, wrap(ends), is_left_excl.then_some(written))
    });
    Ok((rest, seq))
}

/// The operands of the `...` operators that follow a sequence's first end
/// (`1, 2 ... 5 ... 9`), each up to its first comma. `written` is the operator
/// in front of the first end: the ones that follow have to be the same.
// Cost: O(n), n = length of the operands.
fn sequence_waypoints<'a>(
    mut input: &'a str,
    written: &str,
    operands: Operands,
) -> PResult<'a, Vec<Expr>> {
    let mut waypoints = Vec::new();
    while let (r, _) = ws(input)?
        && let Some((_, _, after, other)) = sequence_prefix(r)
    {
        if other != written {
            return Err(non_list_associative_error(written, other));
        }
        let (after, _) = ws(after)?;
        let star_end = after.strip_prefix('*').filter(|r| {
            r.trim_start().is_empty() || r.trim_start().starts_with([')', ',', ';', '}'])
        });
        let (r, operand) = match star_end {
            Some(r) => (r, Expr::Whatever),
            None => operands.read(after)?,
        };
        waypoints.push(operand);
        input = r;
    }
    Ok((input, waypoints))
}

/// `seeds ^... endpoint ^... w1, extra` as one call of the operator `written`,
/// which excludes an end. `None` when it is written once: a sequence of its own.
// Cost: O(n), n = operands.
fn exclusive_sequence_chain(
    written: &str,
    seeds: &[Expr],
    endpoint: &Expr,
    waypoints: &[Expr],
    extra_items: &[Expr],
) -> Option<Expr> {
    if !excludes_an_end(written) {
        return None;
    }
    let mut groups = vec![seeds.to_vec(), vec![endpoint.clone()]];
    groups.extend(waypoints.iter().map(|w| vec![w.clone()]));
    for item in extra_items {
        // `1 ^... 3, 5 ^... 7`: the operator is looser than the comma.
        let (first, ends) = match item {
            Expr::InfixFunc {
                name, left, right, ..
            } if name == written => (left.as_ref().clone(), right.clone()),
            _ => match sequence_operands(written, item.clone()) {
                Ok((left, right)) => (left, vec![right]),
                Err(single) => (*single, Vec::new()),
            },
        };
        groups.last_mut()?.push(first);
        groups.extend(ends.into_iter().map(|end| vec![end]));
    }
    if groups.len() < 3 {
        return None;
    }
    let mut operands = groups.into_iter().map(|group| {
        let mut items: Vec<Expr> = group.into_iter().map(maybe_wrap_whatever).collect();
        if items.len() == 1 {
            items.remove(0)
        } else {
            Expr::ArrayLiteral(items)
        }
    });
    Some(Expr::InfixFunc {
        name: written.to_string(),
        left: Box::new(operands.next()?),
        right: operands.collect(),
        modifier: None,
    })
}

/// `seeds ... endpoint ... w1 ... w2, extra`: the list-associative call over
/// the operand lists.
// Cost: O(n), n = operands.
fn waypoint_chain(
    mut seeds: Vec<Expr>,
    endpoint: Expr,
    waypoints: Vec<Expr>,
    extra_items: Vec<Expr>,
) -> Expr {
    let head = maybe_wrap_whatever(
        seeds
            .pop()
            .unwrap_or(Expr::Literal(crate::ast::Literal::NIL)),
    );
    let chain = std::iter::once(endpoint)
        .chain(waypoints)
        .fold(head, |left, right| Expr::Binary {
            left: Box::new(left),
            op: TokenKind::DotDotDot,
            right: Box::new(maybe_wrap_whatever(right)),
            form: Default::default(),
        });
    let seeds = seeds.into_iter().map(maybe_wrap_whatever).collect();
    let mut items = vec![chain.clone()];
    items.extend(extra_items.into_iter().map(maybe_wrap_whatever));
    crate::rakuast::list_infix::sequence_chain_call(seeds, items).unwrap_or(chain)
}

/// The body of a bare `{ ... }` block literal, or `None` for anything else
/// (including a pointy block `-> $x { ... }`, a `sub { ... }`, and the implicit
/// `@_` form `{ @_ }`, none of which are bare blocks).
///
/// A bare block with placeholder parameters (`{ $^a + $^b }`) is built as an
/// `AnonSubParams` by `make_anon_sub`, so it is told apart from a pointy block
/// by its parameter list being exactly the placeholders its body declares.
fn bare_block_body(expr: &Expr) -> Option<Vec<Stmt>> {
    match expr {
        Expr::AnonSub {
            body,
            is_block: true,
            ..
        } => Some(body.clone()),
        Expr::AnonSubParams {
            params,
            body,
            is_whatever_code: false,
            ..
        } if !params.is_empty() && *params == crate::ast::collect_placeholders_shallow(body) => {
            Some(body.clone())
        }
        _ => None,
    }
}

/// Try to parse an inline statement modifier inside parenthesized expression.
/// Handles: ($_ with data), (expr if cond), (expr for list), etc.
///
/// `statement` builds the modified expression, asked for only when a modifier
/// keyword is there: a list asks before every element, and a copy of the list
/// each time made a long one quadratic (#23182).
pub fn try_inline_modifier(
    input: &str,
    statement: impl FnOnce() -> Expr,
) -> Option<PResult<'_, Expr>> {
    use crate::parser::stmt::modifier::{
        is_stmt_modifier_after_trailing_comma, parse_statement_modifier,
    };
    // A keyword followed by => is a pair key, including after a list's comma.
    if !is_stmt_modifier_after_trailing_comma(input) {
        return None;
    }
    // A bare `{ ... }` block is the statement the modifier runs, on each pass
    // of a loop: `({ $_ + 1 } for 1,2,3)` is `(2 3 4)` and `({ 42 } if 1)` is
    // 42. Parenthesised content is parsed as an expression, so the block
    // arrives as a closure term; hand it over as the `Stmt::Block` statement
    // position would have produced. (Rakudo before 2026.11 answered the Block
    // itself under a modifier that is no loop.)
    let expr = statement();
    let stmt = match bare_block_body(&expr) {
        Some(body) => Stmt::Block(body),
        None => Stmt::Expr(expr),
    };
    let result = (|| {
        let (mut rest, mut modified_stmt) = parse_statement_modifier(input, stmt)?;
        // A modifier keyword the modifier parser declines (`(1 for 1 { })`:
        // a loop header, not a modifier) consumes nothing. Stop there, or the
        // loop below would ask again forever (#22962).
        if rest.len() == input.len() {
            return Err(PError::fatal_at(
                "Confused. Two terms in a row".to_string(),
                input,
            ));
        }
        loop {
            let (r, _) = ws(rest)?;
            if !is_stmt_modifier_after_trailing_comma(r) {
                rest = r;
                break;
            }
            // `(1 if 1 if 1)`: one modifier (a condition and a loop) at most.
            if let Some(error) = crate::parser::stmt::modifier::pending_extra_modifier_error(r) {
                return Err(error);
            }
            let (r2, next_stmt) = parse_statement_modifier(r, modified_stmt)?;
            if r2.len() == r.len() {
                return Err(PError::fatal_at(
                    "Confused. Two terms in a row".to_string(),
                    r,
                ));
            }
            rest = r2;
            modified_stmt = next_stmt;
        }
        // The modifier reads the statement's `;`: leave it, the caller decides
        // whether it separates the statements of a semilist.
        let consumed = input[..input.len() - rest.len()].trim_end();
        if consumed.ends_with(';') {
            rest = &input[consumed.len() - 1..];
        }
        Ok((rest, Expr::DoStmt(Box::new(modified_stmt))))
    })();
    Some(result)
}
