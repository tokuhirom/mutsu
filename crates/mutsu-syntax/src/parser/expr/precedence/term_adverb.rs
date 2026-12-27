//! An adverb behind a term that takes none: `$x :foo`, `1, 2 :foo`.
//!
//! An adverb belongs to the loosest operator before it that is tighter than
//! item assignment ([`super::operator_adverb`]). With no such operator it is
//! the term's own, and a term that is no call refuses it: "You can't adverb
//! $x".

use super::ws;
use crate::ast::Expr;
use crate::ast::parsed::ParsedExpr;
use crate::parser::parse_result::PError;
use crate::parser::primary::container::{adverb_not_allowed_error, looks_like_colonpair_start};
use crate::parser::primary::misc::colonpair_expr;

thread_local! {
    /// The input left where the innermost part of a conditional starts. An
    /// adverb behind a term that is the whole part concerns the conditional
    /// (`reject_in_else`, `ternary_missing_bang_bang_error`).
    static PART_START: std::cell::Cell<Option<usize>> = const { std::cell::Cell::new(None) };
}

/// Run `parse` on `input` as the second or third part of a conditional.
// Cost: O(1) besides `parse`.
pub(super) fn as_conditional_part<T>(input: &str, parse: impl FnOnce() -> T) -> T {
    struct Restore(Option<usize>);
    impl Drop for Restore {
        fn drop(&mut self) {
            PART_START.with(|start| start.set(self.0));
        }
    }
    let _restore = Restore(PART_START.with(|start| start.replace(Some(input.len()))));
    parse()
}

/// Refuses the adverb at `rest` when `expr`, read from `input` up to there, is
/// a plain term.
// Cost: O(1) without an adverb; O(n), n = length of the term and the adverb,
// with one.
pub(super) fn refuse_on_term(input: &str, rest: &str, expr: &Expr) -> Result<(), PError> {
    let (adverb, _) = ws(rest)?;
    if !looks_like_colonpair_start(adverb)
        || !is_plain_term(expr)
        || PART_START.with(|start| start.get()) == Some(input.len())
    {
        return Ok(());
    }
    let consumed = crate::parser::primary::consumed_len(input, rest);
    let Some(written) = input.get(..consumed).map(str::trim) else {
        return Ok(());
    };
    // A run of colonpairs is a list.
    if written.starts_with(':') || ends_statement(written, rest, adverb) {
        return Ok(());
    }
    let Ok((after, _)) = colonpair_expr(adverb) else {
        return Ok(());
    };
    let mut error = adverb_not_allowed_error(written);
    error.remaining_len = Some(after.len());
    Err(error)
}

/// Whether an adverb at `rest` follows the plain term `expr`.
// Cost: O(w), w = whitespace at `rest`.
pub(super) fn follows_term(rest: &str, expr: &Expr) -> Result<bool, PError> {
    let (adverb, _) = ws(rest)?;
    let ends_line = rest[..rest.len() - adverb.len()].contains('\n');
    Ok(!ends_line && looks_like_colonpair_start(adverb) && is_plain_term(expr))
}

/// Whether a block ends the statement: its `}` is the last thing on the line.
// Cost: O(w), w = whitespace between `rest` and `next`.
fn ends_statement(written: &str, rest: &str, next: &str) -> bool {
    let gap = rest.len().saturating_sub(next.len());
    written.ends_with('}') && rest.get(..gap).is_none_or(|gap| gap.contains('\n'))
}

/// Whether `expr` is a term that no adverb can be handed to: neither a call
/// nor an operator.
// Cost: O(1).
fn is_plain_term(expr: &Expr) -> bool {
    match expr.peel_spelled() {
        Expr::Literal(_)
        | Expr::LiteralSrc(..)
        | Expr::StringInterpolation(_)
        | Expr::Var(_)
        | Expr::ArrayVar(_)
        | Expr::HashVar(_)
        | Expr::CodeVar(_)
        | Expr::Whatever
        | Expr::HyperWhatever
        | Expr::Grouped(_)
        | Expr::ArrayLiteral(_)
        | Expr::BracketArray(..)
        | Expr::Hash(..)
        | Expr::RegexLiteral { .. }
        | Expr::MatchRegex(_)
        | Expr::MatchRegexTree { .. }
        | Expr::AnonSub { .. }
        | Expr::AnonSubParams { .. }
        | Expr::Lambda { .. }
        | Expr::Block(_)
        | Expr::DoBlock { .. } => true,
        Expr::BareWord(name) => super::ternary::is_complete_term_name(name),
        Expr::Ast(node) => matches!(
            node.as_ref(),
            ParsedExpr::WordList(_)
                | ParsedExpr::WordsAtom(_)
                | ParsedExpr::ObjectHash(_)
                | ParsedExpr::ImportedTerm(_)
        ),
        _ => false,
    }
}
