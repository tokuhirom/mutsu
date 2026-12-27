//! An infix operator behind the bare name of a routine (`sub f { }; f == 3`).
//!
//! rakudo reads such a name as a call that takes arguments, so it looks for a
//! term where the operator stands and refuses the program. The operator is
//! never applied to the result of a call without arguments.

use super::listop::parse_listop_arg;
use crate::ast::parse_failure::ParseFailure;
use crate::parser::fat_arrow::FatArrow;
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

/// The operators whose assignment form writes to what the name in front of it
/// answers (`f+=3`), a longer one before its own beginning.
const ASSIGNING: [&str; 26] = [
    "**", "||", "&&", "^^", "//", "%%", "+|", "+&", "+^", "+<", "+>", "~|", "~&", "~^", "~<", "~>",
    "?|", "?&", "?^", "+", "-", "*", "/", "%", "~", "",
];

/// Whether `text`, glued to the name of a routine, assigns to the result of a
/// call without arguments (`f=3`, `f+=3`, `f++`).
// Cost: O(1).
pub(in crate::parser) fn assigns_to_result(text: &str) -> bool {
    if text.starts_with("++") || text.starts_with("--") {
        return true;
    }
    ASSIGNING
        .iter()
        .filter_map(|op| text.strip_prefix(op))
        .filter_map(|after| after.strip_prefix('='))
        .any(|after| !after.starts_with(['=', '>', ':', '~']))
}

/// The infix at the start of `text` that no term starts with. The `=>` of a
/// pair and the `...` of a stub are none.
// Cost: O(1).
pub(in crate::parser) fn infix_only(text: &str) -> Option<&'static str> {
    if text.starts_with_fat_arrow() || text.starts_with("...") {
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

/// The error for a prefix glued to an `=` at the start of `text`. rakudo reads
/// `||= 3` as the prefix `|` twice.
// Cost: O(1).
fn refused_prefix(text: &str) -> Option<PError> {
    let text = if text.starts_with("||=") {
        &text[1..]
    } else {
        text
    };
    crate::parser::dangling_prefix::before_assignment(text)
}

/// Refuses `rest`, the text behind a word that takes arguments (`last`), when
/// white space and a comma follow: `last , 3`. `last, 3` is a list.
// Cost: O(w), w = length of the white space.
pub(in crate::parser) fn refuse_spaced_comma(rest: &str) -> Result<(), PError> {
    if !rest.starts_with(char::is_whitespace) {
        return Ok(());
    }
    match crate::parser::helpers::ws(rest)?.0.strip_prefix(',') {
        Some(after) => Err(PError::fatal_infix_in_term_position(",", after)),
        None => Ok(()),
    }
}

/// The error for the operator `at` bytes into `source`, which follows a name
/// that turned out to be declared nowhere and white space. `None` when an
/// argument can start there.
// Cost: O(s), s = length of `source`, for an error.
pub fn error_behind_unknown_name(source: &str, at: usize) -> Option<ParseFailure> {
    let text = source.get(at..)?;
    let error = match infix_ahead(text) {
        Some(op) => PError::fatal_infix_in_term_position(op, &text[op.len()..]),
        None => match refused_prefix(text) {
            Some(error) => error,
            None => return second_term_behind_unknown_name(source, at),
        },
    };
    Some(crate::parser::render_parse_error(source, error))
}

/// Where the argument that starts at byte `at` of `source`, behind an undeclared
/// name, ends when a second term follows it (`f * 3`, which rakudo reads as
/// `f(*)` and a `3`); the error of an argument that cannot be read.
// Cost: a parse of the argument, plus O(s), s = length of `source`, for an error.
fn second_term_behind_unknown_name(source: &str, at: usize) -> Option<ParseFailure> {
    const TERMS: [&str; 8] = ["*", "&&", "&", "<", "~~", "??", "^^", "/"];
    let text = &source[at..];
    let word_ahead = text.starts_with("<->") || text.starts_with("<<");
    if word_ahead || !TERMS.iter().any(|start| text.starts_with(start)) {
        return None;
    }
    let rest = match parse_listop_arg(text) {
        Ok((rest, _)) => rest,
        Err(error) if error.is_fatal() => {
            return Some(crate::parser::render_parse_error(source, error));
        }
        Err(_) => return None,
    };
    let next = rest.trim_start_matches([' ', '\t']);
    let word = next
        .find(|c: char| !c.is_alphanumeric() && c != '-' && c != '_')
        .map_or(next, |end| &next[..end]);
    let starts_term = if word.is_empty() {
        next.starts_with(['$', '@', '"', '\''])
    } else {
        !super::predicates::is_infix_word_op(word)
            && !super::predicates::is_stmt_modifier_ahead(next)
    };
    let error = PError::fatal_at(crate::parser::TWO_TERMS.to_string(), rest);
    (starts_term && rest.len() < text.len())
        .then(|| crate::parser::render_parse_error(source, error))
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
    if text.starts_with("||=")
        && let Some(error) = refused_prefix(text)
    {
        return Err(error);
    }
    let may_start_a_term = MAY_START_A_TERM.iter().any(|op| text.starts_with(op))
        || text.starts_with('<') && !text.starts_with("<->")
        || text.starts_with('/');
    if may_start_a_term {
        parse_listop_arg(text)?;
    }
    Ok(())
}

/// The word operator at the start of `text`, which stands behind the name of
/// an undeclared routine: rakudo reads it as the name of a further routine
/// (`f eq 3`). `None` for one the core has a routine of (`f min 3`).
// Cost: O(w + log n), w = length of the word, n = the core's routines.
pub fn unknown_infix_word(text: &str) -> Option<&str> {
    let end = text
        .find(|c: char| !c.is_alphanumeric() && c != '-' && c != '_')
        .unwrap_or(text.len());
    let (word, after) = text.split_at(end);
    let taken = after.starts_with(['(', ':', '<', '>', '.']) || after.starts_with_fat_arrow();
    let paired = after.trim_start().starts_with_fat_arrow();
    (!taken
        && !paired
        && super::predicates::is_infix_word_op(word)
        && !crate::core_routine_names::is_core_routine(word))
    .then_some(word)
}
