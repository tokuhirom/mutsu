mod op_class;
pub use op_class::{any_user_infix, no_infix_at, no_tight_infix_at, note_user_infix_symbol};
mod operators;
pub(in crate::parser) use operators::parse_word_logical_op;
pub(in crate::parser) use precedence::{feed_tail, starts_with_feed};
mod postfix;
pub mod precedence;
pub mod precedence_meta_ops;
pub use precedence_meta_ops::hyper_assignment_after;
mod whatever;
mod whatever_wrap;

/// This module's per-unit thread-locals, for [`crate::parser::unit_state::suspend`].
// Cost: O(1).
pub(in crate::parser) fn suspend_unit_state(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    unit.take(&EXPR_MEMO_TLS, HashMap::default());
    postfix::suspend_unit_state(unit);
}

#[cfg(test)]
mod tests;
#[cfg(test)]
mod tests_errors;
#[cfg(test)]
mod tests_forms;
#[cfg(test)]
mod tests_meta;
#[cfg(test)]
mod tests_postfix;

use super::memo::{MemoEntry, MemoKey, MemoStats, ParseMemo};
use super::parse_result::PResult;
use rustc_hash::FxHashMap as HashMap;
use std::cell::RefCell;

use crate::ast::{Expr, Stmt};
use crate::token_kind::TokenKind;

use super::helpers::ws;
pub(in crate::parser) use postfix::consumed_span;
pub(in crate::parser) use postfix::is_angle_subscript_key_char;
pub(in crate::parser) use postfix::is_atomic_elem_target;
pub(in crate::parser) use postfix::is_conservative_angle_key_char;
pub(in crate::parser) use postfix::is_subscript_expr;
pub(in crate::parser) use postfix::parse_superscript_exp;
pub(in crate::parser) use postfix::parse_trailing_call_adverbs;
pub(in crate::parser) use postfix::postfix_expr_continue;
pub(in crate::parser) use postfix::reject_modified_non_identifier;
pub(in crate::parser) use postfix::without_pending_prefix;
pub(in crate::parser) use postfix::{ParsedBracketIndex, parse_bracket_indices_inner};
pub(in crate::parser) use postfix::{
    QuotedMethodName, parse_called_quoted_method_name, quoted_method_call_follows,
    quoted_method_needs_arguments,
};
pub use postfix::{atomic_elem_update, parse_dot_assign};
use precedence::ternary;

// Re-exports for WhateverCode priming-scope detection (`whatever.rs`). These
// stay `pub(crate)`, not just `pub(in crate::parser)`, because
// `crate::whatever_curry::build_closure` (the closure construction that moved
// out of the parser per ADR-0033) also calls them.
use whatever::fat_arrow_curries;
pub use whatever::{
    contains_whatever, contains_xx_with_bare_whatever, is_frozen_whatever, is_whatever,
    is_whatever_operand, operator_call_operands, prime_before_non_currying,
    should_wrap_whatevercode,
};

// Re-exports for WhateverCode-adjacent AST shaping that stays in the parser
// (`whatever_wrap.rs`): composing `o`/`∘` operands and threading a curried
// CallOn target through a trailing method-call chain. Both now construct
// `Expr::WhateverCurry` markers instead of eagerly building closures.
use whatever_wrap::{
    try_wrap_whatevercode_call_chain, wrap_composition_checked, wrap_composition_operands,
};

/// Restore the same composition operand shaping after RakuAST lowering.
pub fn lower_composition(expr: Expr) -> Expr {
    wrap_composition_operands(expr)
}

thread_local! {
    static EXPR_MEMO_TLS: RefCell<HashMap<MemoKey, MemoEntry<Expr>>> = RefCell::new(HashMap::default());
    static EXPR_MEMO_STATS_TLS: RefCell<MemoStats> = RefCell::new(MemoStats::default());
}

static EXPR_MEMO: ParseMemo<Expr> = ParseMemo::new(&EXPR_MEMO_TLS, &EXPR_MEMO_STATS_TLS);

pub(super) fn reset_expression_memo() {
    EXPR_MEMO.reset();
}

pub(super) fn expression_memo_stats() -> (usize, usize, usize) {
    EXPR_MEMO.stats()
}

/// An operand at the structural (`does`/`but`) level: tighter than assignment,
/// so a trailing `= <init>` is left for the caller.
pub(super) fn structural_operand(input: &str) -> PResult<'_, Expr> {
    precedence::structural_comparison_expr_mode(input, operators::ExprMode::Full)
}

/// Whether a list infix (`X`, `Z+`, `...`, `minmax`) follows at `rest`.
// Cost: O(n), n = length of the whitespace and the operator.
pub(in crate::parser) fn starts_list_infix(rest: &str) -> bool {
    ws(rest).is_ok_and(|(rest, _)| {
        rest.starts_with("...")
            || rest.starts_with('…')
            || rest
                .strip_prefix("minmax")
                .is_some_and(|r| r.starts_with(char::is_whitespace))
            || precedence_meta_ops::meta_bracket::parse_meta_op(rest)
                .is_some_and(|(meta, ..)| meta == "X" || meta == "Z")
    })
}

/// The list infixes after `expr`: a conditional binds tighter than they do, so
/// `1 ?? 2 !! 3 ... 5` is `(1 ?? 2 !! 3) ... 5`. Any other expression has read
/// its own.
// Cost: O(n), n = length of the operators and their right operands.
fn list_infix_after_conditional<'a>(
    input: &'a str,
    rest: &'a str,
    expr: Expr,
    mode: operators::ExprMode,
) -> PResult<'a, Expr> {
    if matches!(expr, Expr::Ternary { .. }) {
        precedence::list_infix_after(input, rest, expr, mode)
    } else {
        Ok((rest, expr))
    }
}

/// One expression: a comma element, with the feed operators after it. A feed is
/// looser than the comma, so a list parser hands its items to
/// `lift_feed_in_list`.
// Cost: O(n), n = length of the expression.
pub(super) fn expression(input: &str) -> PResult<'_, Expr> {
    let (rest, expr) = expression_no_feed(input)?;
    precedence::feed_tail(rest, expr)
}

/// [`expression`] without the feed operators: one item of a feed's operand.
// Cost: O(n), n = length of the expression.
pub(super) fn expression_no_feed(input: &str) -> PResult<'_, Expr> {
    let memoize = !crate::ast::left_sigil::inherits_at(input);
    if memoize && let Some(cached) = EXPR_MEMO.get(input) {
        return cached;
    }
    let result = (|| {
        if (input.starts_with("qx") || input.starts_with("qqx"))
            && let Ok((rest, expr)) = super::primary::string::qx_string(input)
            && rest.trim_start().is_empty()
        {
            return Ok((rest, expr));
        }
        let (rest, expr) = ternary(input)?;
        let (rest, mut expr) =
            list_infix_after_conditional(input, rest, expr, operators::ExprMode::Full)?;
        // Handle => (fat arrow / pair constructor) - lower precedence than ternary
        let (r, _) = ws(rest)?;
        if r.starts_with("=>") && !r.starts_with("==>") {
            let r = &r[2..];
            let (r, _) = ws(r)?;
            let (r, value) = parse_fat_arrow_value(r)?;
            // Auto-quote bareword on LHS of => only for plain barewords.
            // Parenthesized forms like `(Mu) => 4` must preserve the original value key.
            //
            // `consumed_span` rather than an `input.len() - rest.len()` subtraction:
            // a heredoc left-hand side with trailing code on its marker line
            // (`qq:to/E/ => 1`) resumes the parse on a freshly built buffer, so
            // `rest` is not a tail slice of `input` and the subtraction lands at an
            // arbitrary offset — a mid-character one panics (#7954). Every use below
            // only inspects the START of the span, so falling back to the whole
            // `input` answers each of them identically.
            let consumed = consumed_span(input, rest).unwrap_or(input);
            // A qualified name (`Bool::True`, `Foo::Bar`) is NOT autoquoted — it is
            // evaluated to its value, so `Bool::True => "a"` has the Bool *value*
            // as its (positional) key, matching raku.
            //
            // A leading-`::` pseudo-package form (`::V`) is the same: it is a symbol
            // lookup that must be evaluated to its value (`my constant V = 'x';
            // ::V => 42` keys on 'x', not "V"). The `::` prefix is stripped during
            // term parsing, so `::V` reaches here as `BareWord("V")` — the AST alone
            // cannot distinguish it from a plain `V`. Detect it from the raw LHS
            // source text instead.
            let leading_colons = consumed.trim_start().starts_with("::");
            let is_bareword = !leading_colons
                && matches!(&expr, Expr::BareWord(name) if fat_arrow_quotable(name));
            let left = match expr {
                Expr::BareWord(ref name)
                    if !consumed.trim_start().starts_with('(')
                        && !leading_colons
                        && fat_arrow_quotable(name) =>
                {
                    Expr::Literal(crate::ast::Literal::str(name.clone()))
                }
                _ => expr,
            };
            let pair = Expr::Binary {
                left: Box::new(left),
                op: TokenKind::FatArrow,
                right: Box::new(value),
                form: Default::default(),
            };
            // Non-bareword keys (quoted strings, expressions) produce positional pairs,
            // not named arguments. Bareword keys (a => 3) are named arguments.
            let result = fat_arrow_result(is_bareword, pair);
            return precedence::word_logical_after_pair(r, result);
        }
        expr = wrap_composition_checked(input, expr)?;
        // Wrap WhateverCode expressions in a lambda, but not bare * (Whatever).
        // Smartmatch handles RHS WhateverCode in precedence parsing, and LHS should
        // remain a normal expression (e.g. `(*) ~~ HyperWhatever:D`).
        if should_wrap_whatevercode(&expr) {
            expr = match expr {
                Expr::CallOn { target, args }
                    if should_wrap_whatevercode(&target) && !args.iter().any(contains_whatever) =>
                {
                    Expr::CallOn {
                        target: Box::new(Expr::WhateverCurry(target, None)),
                        args,
                    }
                }
                ref e if try_wrap_whatevercode_call_chain(e).is_some() => {
                    try_wrap_whatevercode_call_chain(&expr).unwrap()
                }
                other => curry_sourced(other, input, rest),
            };
        }
        Ok((rest, expr))
    })()
    .and_then(|(rest, expr)| absorb_colonpair_adverbs(input, rest, expr))
    .map(|(rest, mut expr)| {
        // An `s[...] = …` term of this expression reads its sigil.
        crate::ast::left_sigil::mark_substitutions(input, &mut expr);
        (rest, expr)
    });
    if memoize {
        EXPR_MEMO.store(input, &result);
    }
    result
}

/// A colonpair term followed by more colonpairs (`:a:!b:42c`, `:a :b`) is a
/// list of all of them, as under rakudo's RakuAST frontend (the oracle):
/// `my @a = :a:!b:42c` is `[:a, :!b, :c(42)]` and `my $c = :a:b` holds
/// `$(:a, :b)`. (The legacy frontend took the later pairs as adverbs and kept
/// only the first, `[:a]`; that was mutsu's reading until #10257's follow-up.)
/// Stopping after the first pair left the rest as statements of their own
/// (#10257). A parenthesized run (`(:a :b)`) and an argument list (`f :a :b`)
/// have their own parsers and are lists too.
// Cost: O(n), n = length of the colonpair run.
fn absorb_colonpair_adverbs<'a>(input: &str, rest: &'a str, first: Expr) -> PResult<'a, Expr> {
    use crate::parser::primary::container::looks_like_colonpair_start;
    if !looks_like_colonpair_start(input)
        || !matches!(
            first,
            Expr::Binary {
                op: TokenKind::FatArrow,
                ..
            }
        )
    {
        return Ok((rest, first));
    }
    let mut pairs = vec![first];
    let mut r = rest;
    loop {
        let (r_ws, _) = ws(r)?;
        if !looks_like_colonpair_start(r_ws) {
            break;
        }
        let Ok((r_next, pair)) = crate::parser::primary::misc::colonpair_expr(r_ws) else {
            break;
        };
        pairs.push(pair);
        r = r_next;
    }
    if pairs.len() == 1 {
        return Ok((rest, pairs.pop().expect("one pair")));
    }
    Ok((
        r,
        Expr::spelled(Expr::ArrayLiteral(pairs), || {
            crate::ast::spelled::Spelling::ColonPairs
        }),
    ))
}

/// Like [`expression`] but does NOT consume a trailing simple/compound
/// assignment. Used for signature `where` constraints so that a following `=`
/// introduces the parameter default instead of being parsed as an assignment to
/// the constraint expression. Applies the same fat-arrow and WhateverCode
/// wrapping as [`expression`].
pub(in crate::parser) fn expression_no_assign(input: &str) -> PResult<'_, Expr> {
    let (rest, expr) = precedence::ternary_no_assign(input)?;
    let (r, _) = ws(rest)?;
    if r.starts_with("=>") && !r.starts_with("==>") {
        let r = &r[2..];
        let (r, _) = ws(r)?;
        let (r, value) = parse_fat_arrow_value(r)?;
        let consumed = consumed_span(input, rest).unwrap_or(input);
        // A leading-`::` pseudo-package form (`::V`) is a symbol lookup evaluated to
        // its value, not autoquoted (see the note in `expression`).
        let leading_colons = consumed.trim_start().starts_with("::");
        let is_bareword =
            !leading_colons && matches!(&expr, Expr::BareWord(name) if fat_arrow_quotable(name));
        let left = match expr {
            Expr::BareWord(ref name)
                if !consumed.trim_start().starts_with('(')
                    && !leading_colons
                    && fat_arrow_quotable(name) =>
            {
                Expr::Literal(crate::ast::Literal::str(name.clone()))
            }
            _ => expr,
        };
        let pair = Expr::Binary {
            left: Box::new(left),
            op: TokenKind::FatArrow,
            right: Box::new(value),
            form: Default::default(),
        };
        let result = fat_arrow_result(is_bareword, pair);
        return precedence::word_logical_after_pair(r, result);
    }
    no_assign_term(input, rest, expr)
}

/// An expression tighter than item assignment: rakudo's `EXPR('i=')`, as the
/// default and the `where` of a parameter take. `=>` is not tighter, but
/// `name => value` is a term.
// Cost: O(n), n = length of the expression.
pub(in crate::parser) fn tighter_than_assignment(input: &str) -> PResult<'_, Expr> {
    let (rest, expr) = precedence::conditional_no_assign(input, operators::ExprMode::Full)?;
    if matches!(&expr, Expr::BareWord(name) if fat_arrow_quotable(name))
        && !input.starts_with('(')
        && ws(rest)?.0.starts_with("=>")
    {
        return expression_no_assign(input);
    }
    let (rest, mut expr) = no_assign_term(input, rest, expr)?;
    // An `s[...] = …` term of this expression reads its sigil.
    crate::ast::left_sigil::mark_substitutions(input, &mut expr);
    Ok((rest, expr))
}

/// `expr`, read from `input` up to `rest`, with its composition and
/// WhateverCode wrapping.
// Cost: O(n), n = size of the expression.
fn no_assign_term<'a>(input: &str, rest: &'a str, mut expr: Expr) -> PResult<'a, Expr> {
    expr = wrap_composition_checked(input, expr)?;
    if should_wrap_whatevercode(&expr) {
        expr = match expr {
            Expr::CallOn { target, args }
                if should_wrap_whatevercode(&target) && !args.iter().any(contains_whatever) =>
            {
                Expr::CallOn {
                    target: Box::new(Expr::WhateverCurry(target, None)),
                    args,
                }
            }
            ref e if try_wrap_whatevercode_call_chain(e).is_some() => {
                try_wrap_whatevercode_call_chain(&expr).unwrap()
            }
            other => curry_sourced(other, input, rest),
        };
    }
    Ok((rest, expr))
}

/// Like [`expression`], but stops before the loosest word-logical operators
/// (`and`/`or`/`xor`/`andthen`/`orelse`/`notandthen`). Used by the hand-rolled
/// statement-level assignment, declaration and `return` RHS parsers so those
/// operators bind *looser* than item assignment (`=`), the comma, and
/// `return` — matching Raku's precedence table (`operators.rakudoc`: "loose and"
/// / "loose or" are the last two rows). A parenthesized word-logical
/// (`return (1 and 2)`) is a complete term consumed here; an unparenthesized one
/// (`return 1 and 2`) is left in the stream for the caller's word-logical tail.
///
/// Applies the same fat-arrow (`=>`) and WhateverCode wrapping as [`expression`].
/// The parse entry is the list-infix layer ([`list_infix_top`](crate::parser::expr::precedence::list_infix_top)), which is the
/// precedence tier just below the word-logicals. A feed operator is looser
/// still and stays in the stream too: `parse_statement_modifier` takes it for a
/// statement, [`expression`] for an expression.
pub(in crate::parser) fn expression_no_word_logical(input: &str) -> PResult<'_, Expr> {
    arglist_item_expr(input)
}

/// One
/// argument of a parenthesized argument list, rakudo's `EXPR('e=')` (#18628).
// Cost: O(n), n = length of the expression.
pub(in crate::parser) fn arglist_item_expr(input: &str) -> PResult<'_, Expr> {
    arglist_item_in_mode(input, operators::ExprMode::Full)
}

/// [`arglist_item_expr`] that stops before a sequence operator: an operand of
/// a sequence that is an argument, which `and` and its like are looser than
/// (`f 1, 2 ... 5 and g`).
// Cost: O(n), n = length of the expression.
pub(in crate::parser) fn arglist_sequence_operand(input: &str) -> PResult<'_, Expr> {
    arglist_item_in_mode(input, operators::ExprMode::NoSequence)
}

fn arglist_item_in_mode(input: &str, mode: operators::ExprMode) -> PResult<'_, Expr> {
    let (rest, mut expr) = precedence::list_infix_top(input, mode)?;
    let (r, _) = ws(rest)?;
    if r.starts_with("=>") && !r.starts_with("==>") {
        let r = &r[2..];
        let (r, _) = ws(r)?;
        let (r, value) = parse_fat_arrow_value(r)?;
        let consumed = consumed_span(input, rest).unwrap_or(input);
        let leading_colons = consumed.trim_start().starts_with("::");
        let is_bareword =
            !leading_colons && matches!(&expr, Expr::BareWord(name) if fat_arrow_quotable(name));
        let left = match expr {
            Expr::BareWord(ref name)
                if !consumed.trim_start().starts_with('(')
                    && !leading_colons
                    && fat_arrow_quotable(name) =>
            {
                Expr::Literal(crate::ast::Literal::str(name.clone()))
            }
            _ => expr,
        };
        let pair = Expr::Binary {
            left: Box::new(left),
            op: TokenKind::FatArrow,
            right: Box::new(value),
            form: Default::default(),
        };
        let result = fat_arrow_result(is_bareword, pair);
        return Ok((r, result));
    }
    expr = wrap_composition_checked(input, expr)?;
    if should_wrap_whatevercode(&expr) {
        expr = match expr {
            Expr::CallOn { target, args }
                if should_wrap_whatevercode(&target) && !args.iter().any(contains_whatever) =>
            {
                Expr::CallOn {
                    target: Box::new(Expr::WhateverCurry(target, None)),
                    args,
                }
            }
            ref e if try_wrap_whatevercode_call_chain(e).is_some() => {
                try_wrap_whatevercode_call_chain(&expr).unwrap()
            }
            other => curry_sourced(other, input, rest),
        };
    }
    let (rest, mut expr) = absorb_colonpair_adverbs(input, rest, expr)?;
    // An `s[...] = …` term of this expression reads its sigil.
    crate::ast::left_sigil::mark_substitutions(input, &mut expr);
    Ok((rest, expr))
}

/// The right side of an item assignment inside an expression, which is tighter
/// than the list infixes: `($x = 1 X 2)` is `(($x = 1) X 2)`.
// Cost: O(n), n = length of the expression.
pub(in crate::parser) fn item_assignment_value(input: &str) -> PResult<'_, Expr> {
    precedence::parse_compound_assign_rhs_mode(input, false, operators::ExprMode::NoSequence)
}

pub(in crate::parser) fn expression_no_sequence(input: &str) -> PResult<'_, Expr> {
    let (rest, expr) = expression_no_sequence_or_feed(input)?;
    precedence::feed_tail(rest, expr)
}

/// [`expression_no_sequence`] without the feed operators: an operand of a
/// sequence, which is tighter than a feed.
// Cost: O(n), n = length of the expression.
pub(in crate::parser) fn expression_no_sequence_or_feed(input: &str) -> PResult<'_, Expr> {
    // Same as expression but skip memo and don't include sequence
    let mode = operators::ExprMode::NoSequence;
    let (rest, expr) = precedence::ternary_mode(input, mode)?;
    let (rest, mut expr) = list_infix_after_conditional(input, rest, expr, mode)?;
    let (r, _) = ws(rest)?;
    if r.starts_with("=>") && !r.starts_with("==>") {
        let r = &r[2..];
        let (r, _) = ws(r)?;
        let (r, value) = parse_fat_arrow_value(r)?;
        let consumed = consumed_span(input, rest).unwrap_or(input);
        // A leading-`::` pseudo-package form (`::V`) is a symbol lookup evaluated to
        // its value, not autoquoted (see the note in `expression`).
        let leading_colons = consumed.trim_start().starts_with("::");
        let is_bareword =
            !leading_colons && matches!(&expr, Expr::BareWord(name) if fat_arrow_quotable(name));
        let left = match expr {
            Expr::BareWord(ref name)
                if !consumed.trim_start().starts_with('(')
                    && !leading_colons
                    && fat_arrow_quotable(name) =>
            {
                Expr::Literal(crate::ast::Literal::str(name.clone()))
            }
            _ => expr,
        };
        let pair = Expr::Binary {
            left: Box::new(left),
            op: TokenKind::FatArrow,
            right: Box::new(value),
            form: Default::default(),
        };
        let result = fat_arrow_result(is_bareword, pair);
        return precedence::word_logical_after_pair(r, result);
    }
    expr = wrap_composition_checked(input, expr)?;
    // Keep bare `*` as Whatever (Inf). Only wrap true WhateverCode expressions.
    if should_wrap_whatevercode(&expr) {
        expr = match expr {
            // Preserve call-on semantics for forms like *²(3):
            // wrap the callable target as WhateverCode, then invoke it.
            Expr::CallOn { target, args }
                if should_wrap_whatevercode(&target) && !args.iter().any(contains_whatever) =>
            {
                Expr::CallOn {
                    target: Box::new(Expr::WhateverCurry(target, None)),
                    args,
                }
            }
            other => curry_sourced(other, input, rest),
        };
    }
    Ok((rest, expr))
}

/// The composition/WhateverCode wrapping `expression` applies to a finished
/// expression, shared with the listop-argument path: bare `*` stays Whatever,
/// a Whatever-curried expression becomes a lambda, and an invoked curried
/// chain (`*.split("-").("a-b-c").List`) wraps only the callable part so the
/// invocation still runs (`try_wrap_whatevercode_call_chain`).
/// Parse one item-level expression: everything tighter than the comma (and
/// the list-infix operators), item assignment included.
pub(in crate::parser) fn item_level_expr(input: &str) -> PResult<'_, Expr> {
    precedence::item_expr(input, operators::ExprMode::Full)
}

/// A priming scope that remembers the source it was written as (`*.not`):
/// rakudo's `.raku` / `.gist` of the resulting WhateverCode print it back.
fn curry_sourced(body: Expr, input: &str, rest: &str) -> Expr {
    let text = consumed_span(input, rest)
        .map(str::trim)
        .filter(|t| !t.is_empty())
        .map(str::to_string);
    Expr::WhateverCurry(Box::new(body), text)
}

/// [`wrap_finished_expr`] for an expression parsed from `input` up to `rest`:
/// a priming scope it creates remembers the source it was written as.
pub fn wrap_finished_expr_at(expr: Expr, input: &str, rest: &str) -> Expr {
    match wrap_finished_expr(expr) {
        Expr::WhateverCurry(body, None) => curry_sourced(*body, input, rest),
        other => other,
    }
}

pub fn wrap_finished_expr(expr: Expr) -> Expr {
    let expr = wrap_composition_operands(expr);
    if !should_wrap_whatevercode(&expr) {
        return expr;
    }
    match expr {
        Expr::CallOn { target, args }
            if should_wrap_whatevercode(&target) && !args.iter().any(contains_whatever) =>
        {
            Expr::CallOn {
                target: Box::new(Expr::WhateverCurry(target, None)),
                args,
            }
        }
        ref e if try_wrap_whatevercode_call_chain(e).is_some() => {
            try_wrap_whatevercode_call_chain(&expr).unwrap()
        }
        other => Expr::curry(other),
    }
}

/// Parse a listop argument expression: full expression excluding sequence (...),
/// feed (==>/<==), and comma operators. This matches Raku's "list prefix" precedence
/// where `grep $_ == 1, 1, 2, 3` parses as `grep(($_ == 1), 1, 2, 3)` and
/// `@a ==> grep {...} ==> @b` keeps the feed operators outside of grep's arguments.
pub(in crate::parser) fn listop_arg_expr(input: &str) -> PResult<'_, Expr> {
    let (rest, expr) = precedence::ternary_mode(input, operators::ExprMode::ListopArg)?;
    let (r, _) = ws(rest)?;

    // `assign_not_expr_mode` deliberately leaves compound assignment for the
    // call-argument modes so their RHS cannot absorb the comma separating
    // listop arguments. Rebuild that operator here, preserving the same
    // source marker as the parenthesized call-argument path.
    if let Some((after_op, op)) = crate::parser::stmt::assign::parse_compound_assign_op(r) {
        let (after_ws, _) = ws(after_op)?;
        if let Ok((r2, rhs)) = precedence::ternary_mode(after_ws, operators::ExprMode::ListopArg)
            && let Ok(compound) = crate::parser::stmt::assign::written_compound_assignment(
                expr.clone(),
                op,
                crate::ast::parsed::CompoundMeta::Plain,
                rhs,
            )
        {
            return Ok((r2, wrap_finished_expr(compound)));
        }
    }
    if let Some((after_op, spelling)) = crate::parser::stmt::assign::parse_set_compound_assign_op(r)
    {
        let (after_ws, _) = ws(after_op)?;
        if let Ok((r2, rhs)) = precedence::ternary_mode(after_ws, operators::ExprMode::ListopArg) {
            return Ok((
                r2,
                wrap_finished_expr(crate::parser::stmt::assign::written_set_assignment(
                    expr, spelling, rhs,
                )),
            ));
        }
    }

    if r.starts_with("=>") && !r.starts_with("==>") {
        let r = &r[2..];
        let (r, _) = ws(r)?;
        let (r, value) = parse_fat_arrow_value(r)?;
        let consumed = consumed_span(input, rest).unwrap_or(input);
        // A leading-`::` pseudo-package form (`::V`) is a symbol lookup evaluated to
        // its value, not autoquoted (see the note in `expression`).
        let leading_colons = consumed.trim_start().starts_with("::");
        let is_bareword =
            !leading_colons && matches!(&expr, Expr::BareWord(name) if fat_arrow_quotable(name));
        let left = match expr {
            Expr::BareWord(ref name)
                if !consumed.trim_start().starts_with('(')
                    && !leading_colons
                    && fat_arrow_quotable(name) =>
            {
                Expr::Literal(crate::ast::Literal::str(name.clone()))
            }
            _ => expr,
        };
        let pair = Expr::Binary {
            left: Box::new(left),
            op: TokenKind::FatArrow,
            right: Box::new(value),
            form: Default::default(),
        };
        let result = fat_arrow_result(is_bareword, pair);
        return Ok((r, result));
    }
    Ok((rest, wrap_finished_expr_at(expr, input, rest)))
}

/// A list assignment as an argument takes the comma list and the sequence
/// after it (`say 0, @a = 1, 2 ... 5`); any other argument comes back as it is.
// Cost: O(n), n = length of the list.
fn with_assigned_items(rest: &str, arg: Expr) -> PResult<'_, Expr> {
    use crate::parser::stmt::assign;
    if assign::list_assign_source(&arg).is_none() {
        return Ok((rest, arg));
    }
    assign::with_assigned_sequence(rest, arg.clone())
        .unwrap_or_else(|| assign::with_assigned_list(rest, arg))
}

/// Parse one colon-method argument (`$obj.meth: HERE, ...`) at listop
/// precedence, then absorb the list-infix operators that bind tighter than the
/// comma separating the arguments — the same two-step the bare listop path
/// (`call_arg_expr` + [`extend_listop_arg_list_infix`]) performs.
///
/// Without the second step `blob32.new: $H Z+ $M` parsed as
/// `(blob32.new: $H) Z+ $M`, which silently produced a `Seq` instead of a Blob
/// (it made Digest::SHA1 return its initial hash constants unchanged).
pub(in crate::parser) fn listop_arg_expr_list_infix(input: &str) -> PResult<'_, Expr> {
    let (rest, expr) = listop_arg_expr(input)?;
    let (rest, expr) = with_assigned_items(rest, expr)?;
    let (rest, mut expr) = extend_listop_arg_list_infix(rest, input, expr)?;
    // `say 1 + 2 :adverb`: a trailing colonpair binds to the operator, not to
    // the listop it is an argument of.
    let rest = precedence::attach_trailing_adverbs(rest, &mut expr)?;
    // The list-infix loop can build a NEW Whatever-curried expression around an
    // unwrapped bare `*` (`isa-ok * quack 5, Code` — `quack` is consumed by the
    // infix-func loop, not by `listop_arg_expr`), so the finished-expression
    // wrap must run again after the extension.
    Ok((rest, wrap_finished_expr(expr)))
}

/// Extend an already-parsed listop argument with the list-infix operators
/// (Z/X/meta ops/infix funcs), which bind tighter than the comma separating
/// listop arguments. Feed operators (`==>`/`<==`) are NOT consumed — they stay
/// outside the call (`grep {...} ==> @b`).
pub(in crate::parser) fn extend_listop_arg_list_infix<'a>(
    rest: &'a str,
    orig_input: &str,
    expr: Expr,
) -> PResult<'a, Expr> {
    let mut expr = expr;
    let mut assoc_key: Option<String> = None;
    let rest = precedence::parse_list_infix_loop(rest, orig_input, &mut expr, &mut assoc_key)?;
    Ok((rest, expr))
}

/// The pair `expr => value`, when `=>` follows `expr`, which was parsed from
/// `input` up to `rest`.
// Cost: O(n), n = length of the value.
pub(in crate::parser) fn fat_arrow_pair<'a>(
    input: &str,
    rest: &'a str,
    expr: &Expr,
) -> Result<Option<(&'a str, Expr)>, super::parse_result::PError> {
    let (r, _) = ws(rest)?;
    if !r.starts_with("=>") || r.starts_with("==>") {
        return Ok(None);
    }
    let r = &r[2..];
    let (r, _) = ws(r)?;
    let (r, value) = parse_fat_arrow_value(r)?;
    let consumed = consumed_span(input, rest).unwrap_or(input);
    // A leading-`::` pseudo-package form (`::V`) is a symbol lookup evaluated to
    // its value, not autoquoted (see the note in `expression`).
    let leading_colons = consumed.trim_start().starts_with("::");
    let is_bareword =
        !leading_colons && matches!(expr, Expr::BareWord(name) if fat_arrow_quotable(name));
    let left = match expr {
        Expr::BareWord(name)
            if !consumed.trim_start().starts_with('(')
                && !leading_colons
                && fat_arrow_quotable(name) =>
        {
            Expr::Literal(crate::ast::Literal::str(name.clone()))
        }
        _ => expr.clone(),
    };
    let pair = Expr::Binary {
        left: Box::new(left),
        op: TokenKind::FatArrow,
        right: Box::new(value),
        form: Default::default(),
    };
    let result = fat_arrow_result(is_bareword, pair);
    Ok(Some((r, result)))
}

pub(in crate::parser) fn call_arg_expr(input: &str) -> PResult<'_, Expr> {
    let (rest, expr) = precedence::call_arg_expr(input)?;
    let (rest, mut expr) = with_assigned_items(rest, expr)?;
    if let Some((r, pair)) = fat_arrow_pair(input, rest, &expr)? {
        return Ok((r, pair));
    }
    expr = wrap_composition_checked(input, expr)?;
    if should_wrap_whatevercode(&expr) {
        expr = match expr {
            Expr::CallOn { target, args }
                if should_wrap_whatevercode(&target) && !args.iter().any(contains_whatever) =>
            {
                Expr::CallOn {
                    target: Box::new(Expr::WhateverCurry(target, None)),
                    args,
                }
            }
            other => curry_sourced(other, input, rest),
        };
    }
    Ok((rest, expr))
}

/// Turn a freshly-built `=>` pair into its final AST node.
///
/// A bareword key (`a => 3`) is a named-argument `Pair`. A non-bareword key is a
/// positional pair — unless it Whatever-curries (`* => *`, `"k" => *`,
/// `"x" ~ * => *`), in which case Raku makes the whole pair a `WhateverCode` that
/// yields the `Pair` when called (see [`fat_arrow_curries`]).
fn fat_arrow_result(is_bareword: bool, pair: Expr) -> Expr {
    // The normal expression parser consumes loose word-logicals before this
    // layer sees the trailing `=>`.  Re-associate the arrow into the rightmost
    // loose-logical operand so `condition or $x = $x => 1` becomes
    // `condition or ($x = ($x => 1))`, matching Raku's precedence.
    let pair = key_of_reversed_pair(reassociate_fat_arrow(pair));
    if !matches!(
        &pair,
        Expr::Binary {
            op: TokenKind::FatArrow,
            ..
        }
    ) {
        return pair;
    }
    if is_bareword {
        return pair;
    }
    if let Expr::Binary { left, right, .. } = &pair
        && fat_arrow_curries(left, right)
    {
        return Expr::curry(pair);
    }
    if declares_pair_infix() {
        return declared_pair_call(pair);
    }
    Expr::PositionalPair(Box::new(mark_quoted_key(pair)))
}

/// Whether the program declared an `infix:«=>»` of its own.
// Cost: O(1) unless some infix is declared; then O(s), s = enclosing scopes.
fn declares_pair_infix() -> bool {
    any_user_infix() && crate::parser::stmt::simple::is_user_defined_infix("=>")
}

/// `KEY => VALUE` as a call of the declared `infix:«=>»`; `@a[0] = 1 => 2`
/// assigns what the call answers.
// Cost: O(1).
fn declared_pair_call(pair: Expr) -> Expr {
    let Expr::Binary {
        left,
        op: TokenKind::FatArrow,
        right,
        ..
    } = pair
    else {
        return pair;
    };
    let call = |left: Box<Expr>| Expr::InfixFunc {
        name: "=>".to_string(),
        left,
        right: vec![*right],
        modifier: None,
    };
    match *left {
        Expr::IndexAssign {
            target,
            index,
            value,
            is_positional,
            spelling,
        } => Expr::IndexAssign {
            target,
            index,
            value: Box::new(call(value)),
            is_positional,
            spelling,
        },
        left => call(Box::new(left)),
    }
}

/// `"a" => 1`: a pair whose key is a quoted string literal is rakudo's
/// `ApplyInfix` over a `QuotedString`, not a `FatArrow`
/// ([`crate::ast::BinaryForm::QuotedKey`]).
// Cost: O(1).
fn mark_quoted_key(pair: Expr) -> Expr {
    let Expr::Binary {
        left,
        op: TokenKind::FatArrow,
        right,
        form,
    } = pair
    else {
        return pair;
    };
    // A quoted key may be wrapped to record where it was written.
    let quoted = match &*left {
        Expr::Spelled(spelled) => &spelled.expr,
        other => other,
    };
    let form = match quoted {
        Expr::Literal(key) if matches!(key.view(), crate::ast::LitView::Str(_)) => {
            crate::ast::BinaryForm::QuotedKey
        }
        _ => form,
    };
    Expr::Binary {
        left,
        op: TokenKind::FatArrow,
        right,
        form,
    }
}

fn is_loose_word_logical(op: &TokenKind) -> bool {
    matches!(
        op,
        TokenKind::AndWord
            | TokenKind::AndThen
            | TokenKind::NotAndThen
            | TokenKind::OrWord
            | TokenKind::OrElse
            | TokenKind::XorXor
    )
}

/// Move a fat arrow through the loose word-logical and assignment nodes that
/// were parsed before it. Parenthesized logical expressions are kept intact by
/// `Expr::Grouped`, so an explicit grouping still wins over this precedence
/// repair.
fn reassociate_fat_arrow(pair: Expr) -> Expr {
    let Expr::Binary {
        left,
        op: TokenKind::FatArrow,
        right,
        ..
    } = pair
    else {
        return pair;
    };

    // The caller has already classified and, for plain bareword keys, possibly
    // auto-quoted a simple pair.  Only rebuild pairs whose left side actually
    // contains the loose expression shape that needs repair; otherwise this
    // would turn an already auto-quoted `V => 1` (or the deliberately
    // positional `::V => 1`) back into a fresh, misclassified pair.
    if !matches!(&*left, Expr::AssignExpr { .. })
        && !is_kept_variable_assign(&left)
        && !is_indexed_bind(&left)
        && !matches!(&*left, Expr::Binary { op, .. } if is_loose_word_logical(op))
    {
        return Expr::Binary {
            left,
            op: TokenKind::FatArrow,
            right,
            form: Default::default(),
        };
    }

    reassociate_fat_arrow_operand(*left, *right)
}

// ast-walkers: allow -- a rewrite along the right spine of a loose-logical chain
fn reassociate_fat_arrow_operand(left: Expr, value: Expr) -> Expr {
    match left {
        Expr::Binary {
            left, op, right, ..
        } if is_loose_word_logical(&op) => Expr::Binary {
            left,
            op,
            right: Box::new(reassociate_fat_arrow_operand(*right, value)),
            form: Default::default(),
        },
        Expr::AssignExpr {
            name,
            expr,
            is_bind,
        } => Expr::AssignExpr {
            name,
            expr: Box::new(reassociate_fat_arrow_operand(*expr, value)),
            is_bind,
        },
        // The same, as a `.AST` parse keeps it.
        Expr::Ast(node) if is_kept_variable_assign_node(&node) => match *node {
            crate::ast::parsed::ParsedExpr::Assign(mut a) => {
                a.source = reassociate_fat_arrow_operand(a.source, value);
                Expr::Ast(Box::new(crate::ast::parsed::ParsedExpr::Assign(a)))
            }
            other => reassociated_fat_arrow_pair(Expr::Ast(Box::new(other)), value),
        },
        // `%h<k> := $x => 1`: `=>` and `:=` share the item-assignment tier and
        // associate right, so the pair is the bound value, not the bind's result.
        Expr::IndexAssign {
            target,
            index,
            value: bind,
            is_positional,
            spelling,
        } if matches!(*bind, Expr::IndexBindValue(_)) => {
            let Expr::IndexBindValue(rhs) = *bind else {
                unreachable!("the guard checked the shape");
            };
            Expr::IndexAssign {
                target,
                index,
                value: Box::new(Expr::IndexBindValue(Box::new(
                    reassociate_fat_arrow_operand(*rhs, value),
                ))),
                is_positional,
                // The subscript as written (`%h<p>`) (#18471).
                spelling,
            }
        }
        left => reassociated_fat_arrow_pair(left, value),
    }
}

/// Whether `expr` is an assignment to a variable a `.AST` parse kept in its
/// RakuAST shape (the `AssignExpr` of any other parse).
// Cost: O(d), d = levels of parentheses around the target.
fn is_kept_variable_assign(expr: &Expr) -> bool {
    matches!(expr, Expr::Ast(node) if is_kept_variable_assign_node(node))
}

// Cost: O(d), d = levels of parentheses around the target.
fn is_kept_variable_assign_node(node: &crate::ast::parsed::ParsedExpr) -> bool {
    let crate::ast::parsed::ParsedExpr::Assign(a) = node else {
        return false;
    };
    matches!(
        a.target.peel_parens(),
        Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::BareWord(_)
    )
}

fn is_indexed_bind(expr: &Expr) -> bool {
    matches!(expr, Expr::IndexAssign { value, .. } if matches!(**value, Expr::IndexBindValue(_)))
}

/// Whether the bareword `name` before a `=>` is quoted into a string key: only
/// a plain identifier is. A qualified name, or one that is not an identifier (a
/// slang's `my 👍`, a `term:<☃>`), is a term whose value is the key.
// Cost: O(1).
fn fat_arrow_quotable(name: &str) -> bool {
    !name.contains("::") && name.starts_with(|c: char| c.is_alphabetic() || c == '_')
}

fn reassociated_fat_arrow_pair(left: Expr, value: Expr) -> Expr {
    let is_bareword = matches!(&left, Expr::BareWord(name) if fat_arrow_quotable(name));
    let left = match left {
        Expr::BareWord(name) if fat_arrow_quotable(&name) => {
            Expr::Literal(crate::ast::Literal::str(name))
        }
        left => left,
    };
    let pair = Expr::Binary {
        left: Box::new(left),
        op: TokenKind::FatArrow,
        right: Box::new(value),
        form: Default::default(),
    };
    if is_bareword {
        pair
    } else if let Expr::Binary { left, right, .. } = &pair
        && fat_arrow_curries(left, right)
    {
        Expr::curry(pair)
    } else if declares_pair_infix() {
        declared_pair_call(pair)
    } else {
        Expr::PositionalPair(Box::new(pair))
    }
}

pub(in crate::parser) fn parse_fat_arrow_value(input: &str) -> PResult<'_, Expr> {
    // Fat arrow (=>) has lower precedence than ternary (??!!),
    // so the RHS should be parsed at ternary level, without the word-logicals,
    // which are looser than the pair (`1 => 2 and 3`).
    let (rest, value) = precedence::conditional_mode(input, operators::ExprMode::Full)?;
    fat_arrow_tail(rest, value)
}

/// `key`, or the pair it is the key of when a `=>` follows at `rest`.
// Cost: O(n), n = length of the value.
fn fat_arrow_tail(rest: &str, key: Expr) -> PResult<'_, Expr> {
    let (r, _) = ws(rest)?;
    if !r.starts_with("=>") || r.starts_with("==>") {
        return Ok((rest, key));
    }
    let (r, _) = ws(&r[2..])?;
    let (r, right) = parse_fat_arrow_value(r)?;
    if declares_pair_infix() && !matches!(key, Expr::BareWord(_)) {
        return Ok((
            r,
            declared_pair_call(Expr::Binary {
                left: Box::new(key),
                op: TokenKind::FatArrow,
                right: Box::new(right),
                form: Default::default(),
            }),
        ));
    }
    Ok((
        r,
        key_of_reversed_pair(Expr::Binary {
            left: Box::new(key),
            op: TokenKind::FatArrow,
            right: Box::new(right),
            form: Default::default(),
        }),
    ))
}

/// `R=>` groups to the left at the level of `=>`: `1 => 2 R=> 3` is
/// `(1 => 2) R=> 3`, so a pair whose value was read as `2 R=> 3` is the left
/// operand of the `R=>` instead (#23355).
// Cost: O(k), k = `R=>` operators in the value.
fn key_of_reversed_pair(pair: Expr) -> Expr {
    fn is_reversed_pair(expr: &Expr) -> bool {
        matches!(expr, Expr::MetaOp { meta, op, .. } if meta == "R" && op == "=>")
    }
    /// The first operand of a chain of `R=>`; `None` when `expr` is none.
    fn first_operand(expr: &mut Expr) -> Option<&mut Expr> {
        if !is_reversed_pair(expr) {
            return None;
        }
        let mut at = expr;
        while is_reversed_pair(at) {
            let Expr::MetaOp { left, .. } = at else {
                return None;
            };
            at = left;
        }
        Some(at)
    }
    let Expr::Binary {
        left: key,
        op: TokenKind::FatArrow,
        right: mut value,
        form,
    } = pair
    else {
        return pair;
    };
    // A pair there is one this function already moved (`1 => 2 => 3 R=> 4`).
    let moves = first_operand(&mut value).is_some_and(|first| {
        !matches!(
            first,
            Expr::Binary {
                op: TokenKind::FatArrow,
                ..
            }
        )
    });
    if moves && let Some(first) = first_operand(&mut value) {
        let inner = std::mem::replace(first, Expr::Literal(crate::ast::Literal::NIL));
        *first = Expr::Binary {
            left: key,
            op: TokenKind::FatArrow,
            right: Box::new(inner),
            form,
        };
        return *value;
    }
    Expr::Binary {
        left: key,
        op: TokenKind::FatArrow,
        right: value,
        form,
    }
}

pub(in crate::parser) fn term_expr(input: &str) -> PResult<'_, Expr> {
    postfix::prefix_expr(input)
}

/// The infix word or declared infix symbol `input` opens with, and its length.
// Cost: O(s), s = enclosing parser scopes.
pub(in crate::parser) fn parse_custom_infix_word_pub(input: &str) -> Option<(String, usize)> {
    precedence::parse_custom_infix_word(input)
}

/// Returns true when `input` begins with a loose word-logical operator
/// (`and`/`or`/`xor`/`andthen`/`orelse`/`notandthen`), not immediately followed
/// by `=` (a compound assignment). Used by the statement-level word-logical tail
/// wrapper to decide whether to attach a trailing `... and ...`.
pub(in crate::parser) fn starts_with_loose_word_logical(input: &str) -> bool {
    operators::parse_word_logical_op(input).is_some()
}

/// Continue parsing a statement-level word-logical chain from an already-parsed
/// leftmost operand (`seed`), with `input` positioned at the first word-logical
/// operator. Thin public wrapper over [`precedence::word_logical_tail`].
pub(in crate::parser) fn word_logical_tail_pub(input: &str, seed: Expr) -> PResult<'_, Expr> {
    precedence::word_logical_tail(input, seed)
}
