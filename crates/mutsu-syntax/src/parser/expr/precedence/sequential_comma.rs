//! The comma under the `S` metaoperator (`1 S, 2 S, 3`, #22962).
//!
//! rakudo gives `S,` the comma's precedence and list associativity, but the
//! two are different operators, so one list cannot mix them
//! (`X::Syntax::NonListAssociative`). An `S,` list is therefore one element
//! wherever a comma list may stand: `say 1 S, 2` passes one list.

use super::custom_infix::ListInfixOperand;
use super::errors::non_list_associative_error;
use super::*;

/// The input after the `S,` at the head of `r`.
// Cost: O(1).
fn strip_operator(r: &str) -> Option<&str> {
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(r) {
        return None;
    }
    r.strip_prefix("S,")
}

/// Extend `first` with the `S, OPERAND`s that follow it at `input`. Returns
/// `first` and `input` unchanged when no `S,` follows.
// Cost: O(n), n = length of the operands parsed.
pub fn extend<'a>(input: &'a str, first: Expr, operand: ListInfixOperand) -> PResult<'a, Expr> {
    let (at, _) = ws(input)?;
    let Some(mut after) = strip_operator(at) else {
        return Ok((input, first));
    };
    let mut operands = vec![first];
    let rest = loop {
        let (r, _) = ws(after)?;
        // A trailing `S,`: `(1 S,)` is the one-element list.
        if r.is_empty() || r.starts_with([')', ']', '}', ';']) {
            break r;
        }
        let (r, next) = operand.parse_single(r)?;
        operands.push(next);
        let (at, _) = ws(r)?;
        match strip_operator(at) {
            Some(next) => after = next,
            None if at.starts_with(',') => return Err(non_list_associative_error("S,", ",")),
            None => break r,
        }
    };
    let list = crate::rakuast::sequential_comma_list(operands)
        .ok_or_else(|| PError::expected_at("operand of S,", input))?;
    Ok((rest, list))
}

/// The error for an `S,` list whose first operand, at `start`, is itself an
/// item of a comma list (`1, 2 S, 3`).
// Cost: O(p), p = length of the text before `start`.
pub fn mixed_with_comma(start: &str) -> Option<PError> {
    let (text, at) = crate::parser::primary::unit_text_at(start)?;
    let (at, _) = text.char_indices().nth(at)?;
    let before = text[..at].trim_end().strip_suffix(',')?;
    // `1 Z, 2 S, 3`: a comma under another metaoperator is a different level.
    let under_meta = before
        .strip_suffix(['Z', 'X', 'R', 'S'])
        .is_some_and(|b| !b.ends_with(|c: char| c.is_alphabetic() || "$@%&_-'\\".contains(c)));
    (!under_meta).then(|| non_list_associative_error(",", "S,"))
}
