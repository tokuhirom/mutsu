//! An infix operator behind the bare name of a routine (`sub f { }; f == 3`).
//!
//! rakudo reads such a name as a call that takes arguments, so it looks for a
//! term where the operator stands and refuses the program. The operator is
//! never applied to the result of a call without arguments.

use super::listop::parse_listop_arg;
use crate::ast::parse_failure::ParseFailure;
use crate::parser::parse_result::PError;

/// The operators no term starts with, a longer one before its own beginning.
const INFIX_ONLY: [&str; 41] = [
    "===", "=:=", "=~=", "==>", "==", ":=", "..^", "..", ".=", ">=", ">", ",=", "=", "∈", "∉", "∋",
    "∌", "⊆", "⊈", "⊇", "⊉", "⊂", "⊄", "⊃", "⊅", "≡", "≢", "∪", "∩", "⊍", "⊎", "⊖", "≤", "≥", "≠",
    "≅", "×", "÷", "∘", "≼", "≽",
];

/// The operators that start with what a term can start with too: a prefix
/// (`+= 3`), a regex (`// 3`), a list of words (`< 3`).
const MAY_START_A_TERM: [&str; 13] = [
    "+=", "-=", "~=", "!=", "^=", "|=", "?=", "⚛=", "??", "~~", "^^", "&&", "!~~",
];

/// The infix at the start of `text` that no term starts with. The `=>` of a
/// pair and the `...` of a stub are none.
// Cost: O(1).
pub(in crate::parser) fn infix_only(text: &str) -> Option<&'static str> {
    if text.starts_with("=>") || text.starts_with("...") {
        return None;
    }
    INFIX_ONLY.iter().copied().find(|op| text.starts_with(op))
}

/// [`infix_only`], a comma, or the `.` of `f . x`. The one of `f .x` starts an
/// argument.
// Cost: O(1).
fn infix_ahead(text: &str) -> Option<&'static str> {
    let spaced_dot = text
        .strip_prefix('.')
        .is_some_and(|after| after.starts_with(char::is_whitespace));
    infix_only(text)
        .or(text.starts_with(',').then_some(","))
        .or(spaced_dot.then_some("."))
}

/// The error for the operator `at` bytes into `source`, which follows a name
/// that turned out to be declared nowhere and white space. `None` when an
/// argument can start there.
// Cost: O(s), s = length of `source`, for an error.
pub fn error_behind_unknown_name(source: &str, at: usize) -> Option<ParseFailure> {
    let text = source.get(at..)?;
    let error = match infix_ahead(text) {
        Some(op) => PError::fatal_infix_in_term_position(op, &text[op.len()..]),
        None => crate::parser::dangling_prefix::before_assignment(text)?,
    };
    Some(crate::parser::render_parse_error(source, error))
}

/// Refuses `text`, which stands behind the name of a routine and white space,
/// when it starts with an operator that rakudo takes for the start of an
/// argument.
// Cost: O(1), plus a parse of the argument for an operator a term can start
// with.
pub(super) fn refuse(text: &str) -> Result<(), PError> {
    if let Some(op) = infix_ahead(text) {
        return Err(PError::fatal_infix_in_term_position(op, &text[op.len()..]));
    }
    let may_start_a_term = MAY_START_A_TERM.iter().any(|op| text.starts_with(op))
        || text.starts_with('<') && !text.starts_with("<->")
        || text.starts_with('/');
    if may_start_a_term {
        parse_listop_arg(text)?;
    }
    Ok(())
}
