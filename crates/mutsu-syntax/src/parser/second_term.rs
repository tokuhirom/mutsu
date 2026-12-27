//! What rakudo says of a second term with no operator before it. The parsers
//! that notice one report "Two terms in a row"; the text around it decides the
//! rest: a block there is one in infix position, a line break in between is
//! named, and the excerpt always ends right after the first term.

use super::helpers::ws;
use super::parse_result::PError;

const ONE_LINE: &str = "Two terms in a row";
const ACROSS_LINES: &str = "Two terms in a row across lines (missing semicolon or comma?)";
const BLOCK_IN_INFIX: &str = "Unexpected block in infix position (missing statement control word before the expression? Or did you forget a semi-colon?)";

/// The report of one second term.
pub(super) struct SecondTerm {
    /// The message, in the `"X::Type: text"` convention.
    pub(super) message: String,
    /// Where the second term starts: the reported line.
    pub(super) reported: usize,
    /// The end of the first term: the excerpt.
    pub(super) excerpt: usize,
}

/// The start of the comment that ends the line `line`, if one does. A `#` with
/// an odd number of quotes before it is inside a string.
// Cost: O(n^2), n = length of the line; one count per `#` of the line.
fn trailing_comment(line: &str) -> Option<usize> {
    line.match_indices('#').map(|(at, _)| at).find(|at| {
        let before = &line[..*at];
        (before.is_empty() || before.ends_with(char::is_whitespace))
            && ['"', '\'']
                .iter()
                .all(|quote| before.matches(*quote).count() % 2 == 0)
    })
}

/// The end of the text before byte `at` of `source`, without the white space
/// and the comments that end it.
// Cost: O(g), g = the text left out, plus the last line of the text.
pub fn end_of_text_before(source: &str, at: usize) -> usize {
    let mut end = source[..at].trim_end().len();
    loop {
        let line = source[..end].rfind('\n').map_or(0, |i| i + 1);
        let Some(comment) = trailing_comment(&source[line..end]) else {
            return end;
        };
        end = source[..line + comment].trim_end().len();
    }
}

/// Whether `error` is about two terms in a row on one line.
// Cost: O(1).
pub(super) fn is_second_term(error: &PError) -> bool {
    error
        .messages
        .first()
        .is_some_and(|message| message.ends_with(ONE_LINE))
}

/// Rakudo's report for the second term `error` found at byte `at` of `source`
/// (at the term, or at the white space before it). `None` for another error.
// Cost: O(g), g = the white space and the comments between the terms.
pub(super) fn report(error: &PError, source: &str, at: usize) -> Option<SecondTerm> {
    let message = error.messages.first()?;
    let missing_block = message.ends_with("Missing block");
    if missing_block && !source[end_of_text_before(source, at)..at].contains('\n')
        || !missing_block
            && !message.ends_with(ONE_LINE)
            && !message.ends_with(ACROSS_LINES)
            && !message.contains("Unexpected block in infix position (missing")
    {
        return None;
    }
    let rest = &source[at..];
    let next = ws(rest).map_or(rest, |(next, _)| next);
    if missing_block && next.is_empty() {
        return None;
    }
    let reported = source.len() - next.len();
    let excerpt = end_of_text_before(source, at);
    let gap = &source[excerpt..reported];
    let first_line = gap.split('\n').next().unwrap_or(gap);
    let word = |word: &str| {
        next.strip_prefix(word)
            .is_some_and(|after| after.starts_with(|c: char| c.is_whitespace() || c == '{'))
    };
    let message = if missing_block {
        "X::Syntax::Missing: Missing block".to_string()
    } else if next.starts_with(['{', '\u{2192}'])
        || next.starts_with("->")
        || next.starts_with("<->")
    {
        format!("X::Comp::AdHoc: {BLOCK_IN_INFIX}")
    } else if !gap.contains('\n') {
        message
            .strip_prefix("FATAL:")
            .unwrap_or(message)
            .to_string()
    } else if first_line.contains('#') {
        "Confused. Confused".to_string()
    } else if word("loop") || word("repeat") {
        "Confused. Missing semicolon".to_string()
    } else {
        format!("Confused. {ACROSS_LINES}")
    };
    Some(SecondTerm {
        message,
        reported,
        excerpt,
    })
}

/// Where the second term of a statement that `next` runs on from starts. A
/// `for` there is a modifier to rakudo, so what is wrong is the block after its
/// list (`my $x` newline `for @a -> $b { }`).
// Cost: O(n), n = length of the list.
pub(super) fn start_of(next: &str) -> &str {
    let modifiers = ["for", "given", "without", "with"];
    let Some(list) = modifiers
        .iter()
        .find_map(|word| next.strip_prefix(word))
        .filter(|list| list.starts_with(char::is_whitespace))
    else {
        return next;
    };
    let block = ws(list)
        .and_then(|(list, _)| super::expr::expression(list))
        .and_then(|(rest, _)| ws(rest));
    match block {
        Ok((rest, _)) if rest.starts_with(['{', '-']) => rest,
        _ => next,
    }
}
