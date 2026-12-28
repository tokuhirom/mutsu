//! An adverb behind a term that takes none (`say $x :foo`).
//!
//! Behind a single term, an adverb belongs to the term itself. Only a
//! subscript and a call take one; behind any other term rakudo refuses the
//! program ("You can't adverb $x"). An adverb binds at item assignment's
//! precedence, so the operand of a looser infix (`,`, `Z`, `and`) stands alone
//! in front of it too.

use crate::ast::Expr;
use crate::parser::helpers::ws;
use crate::parser::parse_result::PError;
use crate::parser::primary::container::{adverb_not_allowed_error, looks_like_colonpair_start};
use crate::parser::primary::ident::predicates::balanced_paren_text;

/// Refuses the colonpair at `rest` when `expr`, read from `input` up to there,
/// is a term that takes none.
// Cost: O(w), w = white space at `rest`; O(n) for an error, n = length of the
// term and the pair.
pub(super) fn refuse_behind_term(input: &str, rest: &str, expr: &Expr) -> Result<(), PError> {
    let (pair, _) = ws(rest)?;
    refuse_signature(input, pair)?;
    refuse_number(input, rest, expr, pair)?;
    if !looks_like_colonpair_start(pair) || !takes_no_adverb(expr) {
        return Ok(());
    }
    let term = &input[..input.len() - rest.len()];
    // The `:D` of `Int(::?CLASS:D)` is a part of the name.
    if pair.len() == rest.len() && term.ends_with(|c: char| c.is_alphanumeric() || c == '_') {
        return Ok(());
    }
    // A closing brace at the end of its line ends the statement.
    if term.ends_with('}') && rest[..rest.len() - pair.len()].contains('\n') {
        return Ok(());
    }
    refuse(term, pair)
}

/// Refuses the `:3` at `pair` behind the term `expr`, which spans `input` up to
/// `rest`: rakudo reads neither an adverb nor a radix number there.
// Cost: O(d), d = the digits.
fn refuse_number(input: &str, rest: &str, expr: &Expr, pair: &str) -> Result<(), PError> {
    let after = pair
        .strip_prefix(':')
        .map(|text| text.trim_start_matches(|c: char| c.is_ascii_digit()));
    let names = |c: char| c.is_alphabetic() || matches!(c, '_' | '-' | '\'');
    if after.is_none_or(|after| after.len() + 1 == pair.len() || after.starts_with(names))
        || matches!(expr, Expr::BareWord(_))
    {
        return Ok(());
    }
    let term = &input[..input.len() - rest.len()];
    let gap = &rest[..rest.len() - pair.len()];
    let tight_name = gap.is_empty() && term.ends_with(|c: char| c.is_alphanumeric() || c == '_');
    let ends_statement = term.ends_with('}') && gap.contains('\n');
    if tight_name || ends_statement {
        return Ok(());
    }
    Err(PError::fatal_at("Confused".to_string(), rest))
}

/// Refuses the signature at `adverb` when one is written there, behind an
/// expression or a declaration that starts at `place` (`say $x:(3)`,
/// `my &f:(Int)`): nothing takes one.
// Cost: O(n), n = length of the signature.
pub(in crate::parser) fn refuse_signature(place: &str, adverb: &str) -> Result<(), PError> {
    if !adverb.starts_with(":(") {
        return Ok(());
    }
    let Some(signature) = balanced_paren_text(&adverb[1..]) else {
        return Ok(());
    };
    let mut error = adverb_not_allowed_error(&format!(":{signature}"));
    error.remaining_len = Some(place.len());
    Err(error)
}

/// `error`, met in the last part of a conditional whose middle part is written
/// `then` and whose last one starts at `last`. A refused adverb behind a lone
/// term there is the conditional's (`$c ?? 1 !! 2 :foo`).
// Cost: O(n), n = length of the term and of `then`.
pub(super) fn of_conditional(then: &str, last: &str, mut error: PError) -> PError {
    if behind_lone_term(last, &error).is_some() {
        let place = error.remaining_len;
        error = adverb_not_allowed_error(&format!("?? {} !!", then.trim()));
        error.remaining_len = place;
    }
    error
}

/// `error`, met in the middle part of a conditional, which starts at `middle`:
/// an adverb is too loose for it (`$c ?? 1 :foo !! 2`).
// Cost: O(n), n = length of the term and the pair.
pub(super) fn of_second_part(middle: &str, error: PError) -> PError {
    let pair = behind_lone_term(middle, &error).and_then(|pair| {
        let (after, _) = crate::parser::primary::misc::colonpair_expr(pair).ok()?;
        Some(&pair[..pair.len() - after.len()])
    });
    pair.map_or(error, |pair| {
        super::conditional_precedence_too_loose_error(pair).or_at(middle)
    })
}

/// The colonpair for which `error` refuses the term that starts at `text`.
// Cost: O(n), n = length of the term.
fn behind_lone_term<'a>(text: &'a str, error: &PError) -> Option<&'a str> {
    let (_, term) = error.messages.first()?.split_once("You can't adverb ")?;
    let pair = text.strip_prefix(term)?.trim_start();
    looks_like_colonpair_start(pair).then_some(pair)
}

/// The error for `spelled`, reported behind the colonpair at `pair`; none when
/// there is no colonpair after all.
// Cost: a parse of the pair.
fn refuse(spelled: &str, pair: &str) -> Result<(), PError> {
    let Ok((after, _)) = crate::parser::primary::misc::colonpair_expr(pair) else {
        return Ok(());
    };
    let mut error = adverb_not_allowed_error(spelled.trim());
    error.remaining_len = Some(after.len());
    Err(error)
}

/// Whether `expr` is a term that is neither a subscript, a call nor a pair.
// ast-walkers: allow -- looks at the outermost term only
// Cost: O(s), s = open scopes, for a bare name.
fn takes_no_adverb(expr: &Expr) -> bool {
    match expr {
        Expr::Spelled(spelled) => takes_no_adverb(&spelled.expr),
        // `$0` is a subscript of `$/`.
        Expr::Var(name) => !name.starts_with(|c: char| c.is_ascii_digit()),
        Expr::BareWord(name) => {
            crate::known_types::is_known_type_constraint(name)
                || crate::parser::binds_term_name(name)
        }
        Expr::Literal(_)
        | Expr::LiteralSrc(..)
        | Expr::Grouped(_)
        | Expr::StringInterpolation(_)
        | Expr::PositionalPair(_)
        | Expr::ArrayVar(_)
        | Expr::HashVar(_)
        | Expr::CodeVar(_)
        | Expr::ArrayLiteral(_)
        | Expr::BracketArray(..)
        | Expr::Hash(..)
        | Expr::RegexLiteral { .. }
        | Expr::Whatever
        | Expr::HyperWhatever
        | Expr::AnonSub { .. }
        | Expr::Lambda { .. } => true,
        _ => false,
    }
}

/// Whether `error` refuses an adverb.
// Cost: O(n), n = length of the message.
pub(in crate::parser) fn is_refusal(error: &PError) -> bool {
    error
        .messages
        .first()
        .is_some_and(|message| message.contains("You can't adverb "))
}
