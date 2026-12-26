//! A substitution's source tree, and the way back from it.
//!
//! `s:g:i/a/b/` executes from a normalized form: the pattern text behind a
//! prefix of inline modifiers (`:i a`) and a handful of flags (`global`,
//! `nth`, `samecase`, ...). The RakuAST boundary shows what was *written*: the
//! pattern's tree and the adverbs in their spelling and order (`g`, `i`).
//! [`subst_expr`] builds both, and [`subst_pattern_source`] derives the
//! normalized form from the written one again by running the adverbs through
//! the parser's own adverb routine, so a substitution lowered from a tree
//! cannot read an adverb differently from a parsed one.

use super::adverbs::{
    MatchAdverbs, adverbs_need_value, apply_inline_match_adverbs, build_regex_with_adverbs,
    parse_match_adverbs,
};
use crate::ast::regex_lit::RegexLit;
use crate::ast::{Expr, SubstThunk};
use crate::parser::parse_result::PError;
use crate::regex_tree::{RegexAdverb, RegexTree};

/// The flags a substitution's adverbs set, as `Expr::Subst` carries them.
pub struct SubstFlags {
    pub samecase: bool,
    pub sigspace: bool,
    pub samemark: bool,
    pub samespace: bool,
    pub global: bool,
    pub nth: Option<Box<Expr>>,
    pub x: Option<Box<Expr>>,
    pub start: Option<Box<crate::ast::SubstStart>>,
}

/// A substitution's `:c(N)` / `:continue(N)` (a search start) or `:p(N)` /
/// `:pos(N)` (an anchor) argument, as the expression it evaluates where it
/// runs (#18892). `:c` wins when both are written.
// Cost: O(1).
fn subst_start(adverbs: &MatchAdverbs) -> Option<Box<crate::ast::SubstStart>> {
    let int = |n: usize| Expr::Literal(crate::ast::Literal::int(n as i64));
    let (expr, anchored) = if let Some(e) = &adverbs.continue_expr {
        ((**e).clone(), false)
    } else if let Some(n) = adverbs.continue_value {
        (int(n), false)
    } else if let Some(e) = &adverbs.pos_expr {
        ((**e).clone(), true)
    } else {
        (int(adverbs.pos_value?), true)
    };
    Some(Box::new(crate::ast::SubstStart { expr, anchored }))
}

/// The `:nth` / `:x` argument `raw` (as the adverb parser keeps it: `"2"` for
/// `:2nd`, `"1,3"` for `:nth(1,3)`, `"$n"` for `:nth($n)`) as the expression a
/// substitution evaluates where it runs, like any other argument.
///
/// The adverb parser has already balanced the argument's brackets, so it
/// nearly always parses; one that does not is kept as its text, which the
/// substitution then rejects as an `:nth`/`:x` value it cannot use.
// Cost: O(|raw|).
pub fn adverb_argument_expr(raw: &str) -> Box<Expr> {
    Box::new(
        parse_adverb_argument(raw)
            .unwrap_or_else(|| Expr::Literal(crate::ast::Literal::str(raw.to_string()))),
    )
}

/// The source tree of a substitution whose pattern was written `raw`
/// (without the inline adverb prefix), with `adverbs` as written. `None` when
/// the pattern has no source tree.
// Cost: O(|raw|).
fn subst_tree(
    raw: &str,
    at: &str,
    adverbs: &MatchAdverbs,
) -> Result<Option<Box<RegexTree>>, PError> {
    let Some(mut tree) = super::unit_tree::regex_tree_in_unit(
        raw,
        false,
        adverbs.sigspace,
        crate::parser::primary::fragment_attempts::unit_offset(raw),
        at,
    )?
    else {
        return Ok(None);
    };
    tree.adverbs = adverbs
        .source
        .iter()
        .map(|(name, argument)| RegexAdverb {
            name: name.clone(),
            argument: argument.clone(),
        })
        .collect();
    Ok(Some(Box::new(tree)))
}

/// `s/.../.../` (or `S`, with `destructive` false) as the parser carries it.
/// `raw` is the pattern as written with the rest of the unit from there on, and
/// `pattern` its normalized form; exactly
/// one of `replacement` (a `qq` source) and `thunk` (the right-hand side of
/// `s[...] = EXPR`) is meaningful.
// Cost: O(|raw|).
pub(super) fn subst_expr(
    destructive: bool,
    (raw, at): (&str, &str),
    pattern: String,
    replacement: String,
    adverbs: &MatchAdverbs,
    thunk: Option<Box<SubstThunk>>,
) -> Result<Expr, PError> {
    let tree = subst_tree(raw, at, adverbs)?;
    let (samecase, sigspace, samemark, samespace) = (
        adverbs.samecase,
        adverbs.sigspace,
        adverbs.samemark,
        adverbs.samespace,
    );
    let (global, nth, x) = (
        adverbs.global,
        adverbs.nth.as_deref().map(adverb_argument_expr),
        adverbs.repeat.as_deref().map(adverb_argument_expr),
    );
    let start = subst_start(adverbs);
    Ok(if destructive {
        Expr::Subst {
            pattern,
            replacement,
            samecase,
            sigspace,
            samemark,
            samespace,
            global,
            nth,
            x,
            start,
            replacement_thunk: thunk,
            tree,
        }
    } else {
        Expr::NonDestructiveSubst {
            pattern,
            replacement,
            samecase,
            sigspace,
            samemark,
            samespace,
            global,
            nth,
            x,
            start,
            replacement_thunk: thunk,
            tree,
        }
    })
}

/// `adverbs` as they are written between the construct and its delimiter.
// Cost: O(a), a = size of the adverbs.
fn written_adverbs(adverbs: &[RegexAdverb]) -> String {
    let mut written = String::new();
    for adverb in adverbs {
        written.push(':');
        written.push_str(&adverb.name);
        if let Some(argument) = &adverb.argument {
            written.push('(');
            written.push_str(argument);
            written.push(')');
        }
    }
    written
}

/// The normalized pattern text and flags of a substitution written with
/// `adverbs` over `body` (the pattern's source). `ss` is set for the `ss///`
/// construct, which is `:ss` without writing it. `None` for an adverb a
/// substitution does not take (`:ov`, `:ex`, ...) or one the parser does not
/// know.
// Cost: O(|body| + a), a = size of the adverbs.
pub fn subst_pattern_source(
    body: String,
    adverbs: &[RegexAdverb],
    ss: bool,
) -> Option<(String, SubstFlags)> {
    let written = written_adverbs(adverbs);
    let (rest, mut parsed) = parse_match_adverbs(&written, "s").ok()?;
    if !rest.is_empty() || parsed.overlap || parsed.exhaustive {
        return None;
    }
    if ss {
        parsed.samespace = true;
        parsed.sigspace = true;
    }
    let flags = SubstFlags {
        samecase: parsed.samecase,
        sigspace: parsed.sigspace,
        samemark: parsed.samemark,
        samespace: parsed.samespace,
        global: parsed.global,
        nth: parsed.nth.as_deref().map(adverb_argument_expr),
        x: parsed.repeat.as_deref().map(adverb_argument_expr),
        start: subst_start(&parsed),
    };
    Some((apply_inline_match_adverbs(body, &parsed), flags))
}

/// An adverb's argument (`:nth(2)`, `:x(1..3)`) as an expression, or `None`
/// when it does not parse as one.
// Cost: O(|source|).
pub fn parse_adverb_argument(source: &str) -> Option<Expr> {
    let source = source.trim();
    match crate::parser::stmt::assign::parse_comma_or_expr(source) {
        Ok((rest, expr)) if rest.trim().is_empty() => Some(expr),
        _ => {
            // A leading `*` is a Whatever term only in item context. Parsing
            // the same source inside parentheses supplies that context; remove
            // the synthetic grouping after verifying the whole argument.
            let grouped = format!("({source})");
            match crate::parser::stmt::assign::parse_comma_or_expr(&grouped) {
                Ok((rest, Expr::Grouped(inner))) if rest.trim().is_empty() => Some(*inner),
                _ => None,
            }
        }
    }
}

/// The execution value of a regex literal whose source is `body`, written with
/// `adverbs`: the one the parser builds for `rx:i/.../` or `m:g/.../`. `None`
/// for an adverb the parser does not take.
// Cost: O(|body| + a), a = size of the adverbs.
pub fn regex_execution_value(body: String, adverbs: &[RegexAdverb]) -> Option<RegexLit> {
    if adverbs.is_empty() {
        return Some(RegexLit::plain(body));
    }
    let written = written_adverbs(adverbs);
    let (rest, parsed) = parse_match_adverbs(&written, "m").ok()?;
    if !rest.is_empty() {
        return None;
    }
    let pattern = apply_inline_match_adverbs(body, &parsed);
    Some(if adverbs_need_value(&parsed) {
        build_regex_with_adverbs(pattern, &parsed)
    } else {
        RegexLit::plain(pattern)
    })
}

/// An `m//`'s `:nth` and `:x` argument expressions, each when written.
pub type MatchAdverbExprs = (Option<Box<Expr>>, Option<Box<Expr>>);

/// The `:nth` and `:x` arguments among a match's written `adverbs`, as the
/// expressions an `m//` evaluates where it runs (see
/// `Expr::MatchRegexDynamicAdverbs`). `None` for an adverb list the parser
/// does not take.
// Cost: O(a), a = size of the adverbs.
pub fn match_adverb_exprs(adverbs: &[RegexAdverb]) -> Option<MatchAdverbExprs> {
    let written = written_adverbs(adverbs);
    let (rest, parsed) = parse_match_adverbs(&written, "m").ok()?;
    if !rest.is_empty() {
        return None;
    }
    Some((
        parsed.nth.as_deref().map(adverb_argument_expr),
        parsed.repeat.as_deref().map(adverb_argument_expr),
    ))
}

/// The `m//` expression for `value` when `adverbs` carry an argument that is
/// evaluated where the match runs: a non-literal `:pos`/`:continue`, or any
/// `:nth`/`:x`. `None` when the value alone is the whole match. Takes the
/// dynamic expressions out of `adverbs`.
// Cost: O(|nth| + |x|).
pub(super) fn dynamic_match_expr(value: &RegexLit, adverbs: &mut MatchAdverbs) -> Option<Expr> {
    let nth_expr = adverbs.nth.as_deref().map(adverb_argument_expr);
    let x_expr = adverbs.repeat.as_deref().map(adverb_argument_expr);
    if adverbs.pos_expr.is_none()
        && adverbs.continue_expr.is_none()
        && nth_expr.is_none()
        && x_expr.is_none()
    {
        return None;
    }
    Some(Expr::MatchRegexDynamicAdverbs {
        value: value.clone(),
        pos_expr: adverbs.pos_expr.take(),
        continue_expr: adverbs.continue_expr.take(),
        nth_expr,
        x_expr,
    })
}

/// Build the source-level value of an `rx/.../` term. Even when its adverbs
/// can be folded into inline pattern modifiers, retain the RegexWithAdverbs
/// wrapper because `.gist` and `.raku` distinguish it from `/.../`.
pub fn rx_execution_value(body: String, adverbs: &[RegexAdverb]) -> Option<RegexLit> {
    if adverbs.is_empty() {
        return Some(build_regex_with_adverbs(
            body,
            &parse_match_adverbs("", "m").ok()?.1,
        ));
    }
    let written = written_adverbs(adverbs);
    let (rest, parsed) = parse_match_adverbs(&written, "m").ok()?;
    if !rest.is_empty() {
        return None;
    }
    let pattern = apply_inline_match_adverbs(body, &parsed);
    Some(build_regex_with_adverbs(pattern, &parsed))
}

#[cfg(test)]
mod adverb_argument_tests {
    use super::parse_adverb_argument;

    #[test]
    fn whatever_counted_arguments_retain_reconstructable_source() {
        for source in ["*", "*-1"] {
            let expression = parse_adverb_argument(source)
                .unwrap_or_else(|| panic!("failed to parse regex argument {source:?}"));
            assert!(
                crate::regex_tree::expression_argument_source(&expression).is_some(),
                "failed to reconstruct regex argument {source:?}: {expression:?}"
            );
        }
    }
}
