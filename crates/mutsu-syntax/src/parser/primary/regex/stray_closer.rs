//! A closing bracket in a regex that nothing opened, `/a)/`. rakudo stops
//! reading the regex there and misses what should have closed the construct it
//! was in: the group (`/[a)]/`), the quote, or the declaration's body.

use crate::ast::parse_failure::ParseFailure;
use crate::parser::parse_result::PError;
use crate::parser::primary::container::fail_goal_error;
use crate::parser::primary::current_line_number;

/// What a regex is written in, which names the error of a bracket outside of
/// every group.
#[derive(Clone, Copy)]
pub(in crate::parser) enum RegexHome<'a> {
    /// `/.../`
    Slashes,
    /// `m/.../` and `rx{...}`, with their delimiters.
    Quote(char, char),
    /// The left side of `s/.../.../`, with its closing delimiter.
    Substitution(char),
    /// The body of a `token`, `rule` or `regex`, with that word and the text
    /// after it.
    Declaration(&'static str, &'a str),
}

/// Where the brackets of a regex stop to match.
struct Mismatch {
    at: usize,
    /// The stray closer, or `None` at the end of the regex.
    closer: Option<char>,
    /// The innermost group open there: its bracket's offset and its closer.
    group: Option<(usize, char)>,
}

/// The parse error for `failure`, the validation's complaint about the regex
/// `written`, with which `text`, the rest of the unit, starts.
// Cost: O(1); O(n) for a bracket that does not match, n = length of `written`.
pub(in crate::parser) fn regex_error(
    failure: ParseFailure,
    written: &str,
    text: &str,
    home: RegexHome<'_>,
) -> PError {
    let metachar = failure.exception.as_deref().is_some_and(|exception| {
        exception.class_name() == "X::Syntax::Regex::UnrecognizedMetachar"
    });
    // The engine's parser says that these stop somewhere, not where.
    let stops = failure.exception.as_deref().is_some_and(|exception| {
        matches!(
            exception.class_name(),
            "X::Syntax::Regex::Unterminated" | "X::Comp::Group"
        )
    });
    let error = mismatch_error(&failure, written, text, home)
        .or_else(|| metachar.then(|| super::unterminated::after_metachar(text, home))?)
        .or_else(|| stops.then(|| super::unterminated::refused(text, home))?);
    error.unwrap_or_else(|| {
        // `/ /` is taken for an empty regex before its end is looked for.
        if matches!(home, RegexHome::Slashes) && written.trim().is_empty() {
            let after = text.get(written.len() + 1..).unwrap_or_default();
            return PError::from_runtime(failure).or_at(after);
        }
        let at = super::error_place::offset(&failure, written).unwrap_or(0);
        PError::from_runtime(failure).or_at(&text[at..])
    })
}

// Cost: as `regex_error`.
fn mismatch_error(
    failure: &ParseFailure,
    written: &str,
    text: &str,
    home: RegexHome<'_>,
) -> Option<PError> {
    let exception = failure.exception.as_deref()?;
    let metachar = match exception.class_name() {
        "X::Syntax::Regex::UnrecognizedMetachar" => {
            let metachar = exception.attr_str("metachar")?;
            if !matches!(metachar, ")" | "]" | "}" | ">") {
                return None;
            }
            Some(metachar)
        }
        "X::Comp::FailGoal" => None,
        _ => return None,
    };
    let found = mismatch(written)?;
    // The scan is not the engine's parser: its answer counts where both agree.
    if found.group.is_none()
        && let Some(metachar) = metachar
        && !found
            .closer
            .is_some_and(|closer| metachar.starts_with(closer))
    {
        return None;
    }
    let at = text.get(found.at..)?;
    if let Some((opener, close)) = found.group {
        let open = written[opener..].chars().next()?;
        return Some(fail_goal_error(
            &format!("metachar:sym<{open} {close}>"),
            &format!("'{close}'"),
            current_line_number(text.get(opener..)?),
            Some(at),
        ));
    }
    metachar?;
    let message = match home {
        RegexHome::Slashes => "Unable to parse regex; couldn't find final '/'".to_string(),
        RegexHome::Quote(open, close) => format!(
            "Couldn't find terminator {close} (corresponding {open} was at line {})",
            current_line_number(text)
        ),
        RegexHome::Substitution(close) => format!("Couldn't find terminator {close}"),
        RegexHome::Declaration(word, name) => return Some(PError::malformed(word, name)),
    };
    Some(PError::fatal_at(format!("X::Comp::AdHoc: {message}"), at))
}

/// [`regex_error`] for the `{ ... }` that starts `region` and ends before
/// `rest`, the body of the `word` whose name (or body) starts at `name`.
// Cost: as `regex_error`.
pub(in crate::parser) fn declaration_error(
    failure: ParseFailure,
    region: &str,
    rest: &str,
    word: &'static str,
    name: &str,
) -> PError {
    let written = region
        .get(1..(region.len() - rest.len()).saturating_sub(1))
        .unwrap_or_default();
    let text = region.get(1..).unwrap_or_default();
    regex_error(failure, written, text, RegexHome::Declaration(word, name))
}

/// The first place in `regex` where a bracket closes what it did not open.
// Cost: O(n), n = length of `regex`; O(n * q) with q quotes left open.
fn mismatch(regex: &str) -> Option<Mismatch> {
    let mut groups: Vec<(usize, char)> = Vec::new();
    let mut at = 0;
    while let Some(ch) = regex[at..].chars().next() {
        let rest = &regex[at..];
        let after = &rest[ch.len_utf8()..];
        let skipped = match ch {
            '\\' => 1 + after.chars().next().map_or(0, char::len_utf8),
            '\'' | '"' => quoted_len(rest),
            '#' => rest.find('\n').unwrap_or(rest.len()),
            '{' => nested_len(rest, '{', '}'),
            ':' if starts_declaration(after) => rest.find(';').unwrap_or(rest.len()),
            '<' if after.starts_with(['(', '<']) => 2,
            '<' => nested_len(rest, '<', '>'),
            ')' if after.starts_with('>') => 2,
            '>' if after.starts_with('>') => 2,
            '(' | '[' => {
                groups.push((at, if ch == '(' { ')' } else { ']' }));
                1
            }
            ')' | ']' if groups.last().is_some_and(|&(_, close)| close == ch) => {
                groups.pop();
                1
            }
            ')' | ']' | '}' | '>' => {
                return Some(Mismatch {
                    at,
                    closer: Some(ch),
                    group: groups.last().copied(),
                });
            }
            _ => ch.len_utf8(),
        };
        at += skipped;
    }
    groups.last().map(|&group| Mismatch {
        at,
        closer: None,
        group: Some(group),
    })
}

/// Whether a `:` before `after` starts a declaration, `:my $x = f();`.
// Cost: O(1).
fn starts_declaration(after: &str) -> bool {
    ["my", "our", "state", "constant", "let", "temp"]
        .iter()
        .any(|word| {
            after
                .strip_prefix(word)
                .is_some_and(|rest| rest.starts_with(char::is_whitespace))
        })
}

/// The length of the string at the start of `text`, or of its quote alone when
/// the string has no end.
// Cost: O(n), n = length of `text`.
pub(super) fn quoted_len(text: &str) -> usize {
    let mut chars = text.char_indices();
    let Some((_, quote)) = chars.next() else {
        return 0;
    };
    while let Some((at, ch)) = chars.next() {
        if ch == '\\' {
            chars.next();
        } else if ch == quote {
            return at + ch.len_utf8();
        }
    }
    quote.len_utf8()
}

/// The length of the bracketed text at the start of `text`: a code block, or
/// an assertion, whose character classes hold brackets as plain characters.
// Cost: as `mismatch`.
pub(super) fn nested_len(text: &str, open: char, close: char) -> usize {
    let mut depth = 0usize;
    let mut at = 0;
    let mut before = ' ';
    while let Some(ch) = text[at..].chars().next() {
        let rest = &text[at..];
        at += match ch {
            '\\' => 1 + rest[1..].chars().next().map_or(0, char::len_utf8),
            '\'' | '"' => quoted_len(rest),
            '{' if open != '{' => nested_len(rest, '{', '}'),
            '[' if open == '<' && matches!(before, '<' | '+' | '-' | '?' | '!') => class_len(rest),
            _ => ch.len_utf8(),
        };
        if ch == open {
            depth += 1;
        } else if ch == close {
            depth -= 1;
            if depth == 0 {
                return at;
            }
        }
        if !ch.is_whitespace() {
            before = ch;
        }
    }
    text.len()
}

/// The length of the `[...]` of a character class at the start of `text`.
// Cost: O(n), n = length of `text`.
fn class_len(text: &str) -> usize {
    let mut chars = text.char_indices();
    while let Some((at, ch)) = chars.next() {
        match ch {
            '\\' => {
                chars.next();
            }
            ']' => return at + 1,
            _ => {}
        }
    }
    text.len()
}
