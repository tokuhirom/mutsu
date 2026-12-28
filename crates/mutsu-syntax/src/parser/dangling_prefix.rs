//! A prefix operator with nothing to apply to (`say + ;`, `(-)`, `f(!)`):
//! rakudo's "Prefix + requires an argument, but no valid term found.". The
//! operand parsers fail with the list of every kind of term there is, and at
//! the operator or behind it, so the diagnosis is read off the source around
//! the failure.

use super::parse_result::PError;

/// Every prefix rakudo names here, a longer one before its own beginning.
const SYMBOLS: [&str; 12] = [
    "++", "--", "+^", "~^", "?^", "⚛", "+", "-", "~", "?", "!", "^",
];
const WORDS: [&str; 2] = ["so", "not"];

/// The symbolic prefix at the start of `text`, `|` included.
// Cost: O(1).
fn symbol_at(text: &str) -> Option<&'static str> {
    SYMBOLS
        .iter()
        .chain(&["|"])
        .copied()
        .find(|op| text.starts_with(op))
}

/// Whether nothing at the start of `text` (after whitespace) can be an operand.
// Cost: O(w), w = whitespace at the start of `text`.
fn ends_here(text: &str) -> bool {
    // `^..5`: a range operator.
    let range = text.starts_with("..") && !text.starts_with("...");
    let text = text.trim_start();
    // `-==5`, `~=5`: no term starts with `=`.
    range || text.starts_with('=') || text.is_empty() || text.starts_with([';', ')', ']', '}', ','])
}

/// The error for the prefix without operand that a parse of `source` stopped
/// at, `at` bytes in: in front of the operator, or behind it. `None` when that
/// is not what stopped it.
// Cost: O(w + p), w = the whitespace around, p = operators in a row there.
pub(super) fn error_at(source: &str, at: usize) -> Option<PError> {
    let (before, tail) = source.split_at_checked(at)?;
    // `say // 1`: a regex, not an infix, where a term belongs.
    if let Some(after) = tail.trim_start().strip_prefix("//")
        && !super::source_ends_with_term(before)
    {
        return Some(super::stmt::class::null_regex_error().or_at(after));
    }
    let (start, operator) = operator_ahead(source, at + (tail.len() - tail.trim_start().len()))
        .or_else(|| ends_here(tail).then(|| operator_behind(before)).flatten())?;
    // `$x ++`: the infix `+` with the prefix `+` behind it.
    if ["++", "--"].contains(&operator)
        && (super::source_ends_with_term(&source[..start])
            || ends_with_word_subscript(&source[..start]))
        && source[..start].ends_with(char::is_whitespace)
    {
        return Some(refusal(&source[start + 2..], &operator[1..]));
    }
    // `1 ||`, `1 ?? 2 !!`: the end of an infix, which misses its own operand.
    if super::source_ends_with_term(&source[..start])
        || super::source_ends_with_infix(&source[..start + operator.len()])
    {
        return None;
    }
    Some(refusal(&source[start + operator.len()..], operator))
}

/// Whether `before` ends in a subscript of words: `%h<a>`.
// Cost: O(w), w = length of the last word.
fn ends_with_word_subscript(before: &str) -> bool {
    let word = before.split_whitespace().next_back().unwrap_or("");
    word.ends_with('>') && word.contains('<')
}

/// The error for a prefix glued to an `=` at the start of `text`, where a term
/// belongs (`+= 3`).
// Cost: O(1).
pub(super) fn before_assignment(text: &str) -> Option<PError> {
    let operator = symbol_at(text)?;
    let after = &text[operator.len()..];
    after.starts_with('=').then(|| refusal(after, operator))
}

/// "Prefix `operator` requires an argument" for the operator in front of
/// `after`.
// Cost: O(w), w = whitespace at `after`.
fn refusal(after: &str, operator: &str) -> PError {
    let space = &after[..after.len() - after.trim_start().len()];
    PError::fatal_at(
        format!(
            "X::Comp::AdHoc: Prefix {operator}{space} requires an argument, but no valid term found.\n\
             Did you mean {operator}{space} to be an opening bracket for a declarator block?"
        ),
        // rakudo reads the whitespace after a word as part of it.
        if WORDS.contains(&operator) {
            after.trim_start()
        } else {
            after
        },
    )
}

/// The error for a prefix directly in front of an infix that ends `at` bytes
/// into `source` (`-..5`, `!=5` where a term belongs).
// Cost: as [`error_at`].
pub(super) fn before_infix(source: &str, at: usize) -> Option<PError> {
    let infix = ["..^", "..", "==", "="]
        .into_iter()
        .find(|infix| source.get(..at).is_some_and(|read| read.ends_with(infix)))?;
    let start = at - infix.len();
    let before = &source[..start];
    let (prefix, operator) = operator_behind(before)?;
    (before.len() == prefix + operator.len()
        && !super::source_ends_with_term(&source[..prefix])
        && !super::source_ends_with_infix(before))
    .then(|| refusal(&source[start..], operator))
}

/// The last of the symbolic prefixes in a row at `at`, with its offset, when no
/// operand follows it.
// Cost: O(p), p = operators in the row.
fn operator_ahead(source: &str, mut at: usize) -> Option<(usize, &'static str)> {
    loop {
        let operator = symbol_at(source.get(at..)?)?;
        let after = &source[at + operator.len()..];
        if ends_here(after) {
            return Some((at, operator));
        }
        at = source.len() - after.trim_start().len();
    }
}

/// The prefix `before` ends with, and its offset.
// Cost: O(w), w = whitespace at the end of `before`.
fn operator_behind(before: &str) -> Option<(usize, &'static str)> {
    let before = before.trim_end();
    if let Some(operator) = SYMBOLS
        .iter()
        .chain(&["|"])
        .copied()
        .find(|op| before.ends_with(op))
    {
        return Some((before.len() - operator.len(), operator));
    }
    WORDS.iter().copied().find_map(|word| {
        let head = before.strip_suffix(word)?;
        let glued = head.ends_with(|c: char| c.is_alphanumeric() || "_-'$@%&.:!<«".contains(c));
        (!glued).then_some((head.len(), word))
    })
}
