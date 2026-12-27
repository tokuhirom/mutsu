//! What is wrong with a bracket that a parser could not read to its closer
//! (`[1, 2 +]`, `"$(1 + 2 3)"`): an infix without its right side, or a second
//! term. The parser of the bracket sees text it cannot go on with, so it asks
//! here before it says that the closer is missing.

use super::expr::expression;
use super::helpers::ws;
use super::parse_result::PError;

/// What is wrong at `rest`, the text behind a complete expression: an infix in
/// front of a closer or a comma, or another term.
// Cost: O(w + k), w = length of the next word, k = the infix operators.
pub(super) fn after_term(rest: &str) -> Option<PError> {
    let text = rest.trim_start();
    if let Some(end) = super::stmt::dangling_infix(text) {
        return Some(after_infix(end));
    }
    let term = |c: char| c.is_alphanumeric() || matches!(c, '$' | '@' | '\'' | '"');
    (text.starts_with(term) && !super::stmt::is_stmt_modifier_keyword(text))
        .then(|| PError::fatal_at(super::TWO_TERMS.to_string(), rest))
}

/// The error for an infix that nothing follows but `end`: a closer or a comma.
// Cost: O(w), w = leading whitespace.
fn after_infix(end: &str) -> PError {
    match end.trim_start().strip_prefix(',') {
        Some(after) => PError::fatal_infix_in_term_position(",", after),
        None => PError::fatal_at(
            "X::Comp::AdHoc: Missing required term after infix".to_string(),
            end,
        ),
    }
}

/// `error`, why no expression was read at `text`, when it says what is wrong:
/// its own compile error, or an infix without its right side. The operand
/// parsers fail softly there, behind the infix.
// Cost: O(n + m), n = length of the text read, m = length of the messages.
pub(super) fn of_failure(error: PError, text: &str) -> Option<PError> {
    if error.is_fatal() {
        return Some(error);
    }
    let at = text.len().checked_sub(error.remaining_len?)?;
    let (read, end) = text.split_at_checked(at)?;
    // `2 ~, 3`: another infix where the right side has to be.
    let found = error.messages.iter().find_map(|message| {
        message
            .strip_prefix("X::Syntax::InfixInTermPosition: ")?
            .rsplit_once("found infix ")?
            .1
            .strip_suffix(" instead.")
    });
    if let Some(infix) = found.filter(|_| !read.trim().is_empty()) {
        return Some(PError::fatal_infix_in_term_position(infix, end));
    }
    let ends = end.trim_start().starts_with([';', ')', ']', '}', ',']);
    let misses = super::source_ends_with_infix(read)
        || error
            .messages
            .iter()
            .any(|message| super::names_missing_operand_after_operator(message));
    (ends && !read.trim().is_empty() && misses).then(|| after_infix(end))
}

/// The error for a statement of a contextualizer, `consumed`, that the next one
/// follows on the same line without a `;`. `gap` is the space between the two,
/// `behind` the text from there on.
// Cost: O(1) amortized.
pub(super) fn unseparated(
    consumed: &str,
    gap: &str,
    behind: &str,
    expression: bool,
) -> Option<PError> {
    if gap.contains(super::stmt::LINE_ENDS) {
        return None;
    }
    let block = consumed.ends_with('}') && (!expression || consumed.starts_with('{'));
    Some(if block {
        super::stmt::missing_block_separator(behind)
    } else {
        PError::fatal_at(super::TWO_TERMS.to_string(), behind)
    })
}

/// What is wrong in the list `text` starts with, behind its open bracket.
/// `None` when it is something else, or nothing.
// Cost: O(n), n = length of the list.
pub(super) fn error_in(mut text: &str) -> Option<PError> {
    loop {
        let (item, _) = ws(text).ok()?;
        let (rest, _) = match expression(item) {
            Ok(read) => read,
            Err(error) => return of_failure(error, item),
        };
        let (next, _) = ws(rest).ok()?;
        match next.strip_prefix([',', ';']) {
            Some(after) => text = after,
            None => return after_term(rest),
        }
    }
}
