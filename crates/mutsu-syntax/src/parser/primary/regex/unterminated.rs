//! A regex whose closing delimiter never arrives (`/abc`, `m{abc`), or arrives
//! inside of an assertion or a quote that is left open (`/<a/`, `/a'b/`).

use super::stray_closer::RegexHome;
use crate::ast::compile_error::{CompileError, ErrAttr};
use crate::parser::parse_result::PError;
use crate::parser::primary::container::fail_goal_error;
use crate::parser::primary::current_line_number;

/// The complaint of the group; `type_name_place.rs` finds the group by it.
const SORROW: &str = "Regex not terminated.";

/// What a regex leaves open, at the byte it starts at, and the byte where its
/// end is missed.
enum Open {
    Assertion(usize, usize),
    Quote(char, usize),
}

/// rakudo's error for the regex `text` (up to the end of the source) that does
/// not end: an `X::Comp::FailGoal` for what is left open in it, else an
/// `X::Comp::Group` with `Regex not terminated.` as its sorrow and the missing
/// delimiter as its panic.
// Cost: O(n), n = length of `text`.
pub(super) fn error(text: &str, home: RegexHome) -> PError {
    let (delimiter, message) = match home {
        RegexHome::Quote(open, close) => (
            close,
            format!(
                "Couldn't find terminator {close} (corresponding {open} was at line {})",
                current_line_number(text)
            ),
        ),
        RegexHome::Substitution(close) => (close, format!("Couldn't find terminator {close}")),
        RegexHome::Slashes | RegexHome::Declaration(..) => (
            '/',
            "Unable to parse regex; couldn't find final '/'".to_string(),
        ),
    };
    match left_open(text, delimiter) {
        Some(Open::Assertion(start, at)) => {
            return fail_goal_error(
                "metachar:sym<assert>",
                "'>'",
                current_line_number(&text[start..]),
                Some(&text[at..]),
            );
        }
        Some(Open::Quote(quote, start)) => {
            let (kind, goal) = match quote {
                '"' => ("double quotes", "'\"'"),
                _ => ("single quotes", "\"'\""),
            };
            let line = current_line_number(&text[start..]);
            return fail_goal_error(kind, goal, line, Some(&text[text.len()..]));
        }
        None => {}
    }
    let of = |class: &str, message: &str| {
        CompileError::make_exception(
            class,
            &[
                ("message", ErrAttr::str_from(message)),
                ("payload", ErrAttr::str_from(message)),
                ("goal", ErrAttr::str(delimiter.to_string())),
            ],
        )
    };
    let sorrow = CompileError::make_exception(
        "X::Comp::AdHoc",
        &[
            ("message", ErrAttr::str_from(SORROW)),
            ("payload", ErrAttr::str_from(SORROW)),
        ],
    );
    let panic = of("X::Comp::FailGoal", &message);
    PError::comp_group_with_panic(sorrow, false, panic, SORROW.to_string())
}

/// The first assertion or quote of the regex `text` that its `delimiter`, or
/// the end of the text, cuts off. `None` for a regex that only misses its
/// delimiter, and for one with code in it, whose end only the code's parse
/// knows.
// Cost: O(n), n = length of `text`.
fn left_open(text: &str, delimiter: char) -> Option<Open> {
    let mut chars = text.char_indices().peekable();
    // Where the innermost open assertion starts.
    let mut assertions: Vec<usize> = Vec::new();
    while let Some((at, c)) = chars.next() {
        if c == delimiter && !(delimiter == '>' && !assertions.is_empty()) {
            return assertions.pop().map(|start| Open::Assertion(start, at));
        }
        match c {
            '\\' => {
                chars.next();
            }
            '{' | '#' => return None,
            '\'' | '"' => loop {
                match chars.next() {
                    Some((_, '\\')) => {
                        chars.next();
                    }
                    Some((_, end)) if end == c => break,
                    Some(_) => {}
                    None => return Some(Open::Quote(c, at)),
                }
            },
            '<' => match chars.peek().map(|&(_, next)| next) {
                Some('<') => {
                    chars.next();
                }
                Some(next) if next.is_alphabetic() || ".?!&$@:_-+".contains(next) => {
                    assertions.push(at);
                }
                _ => return None,
            },
            // A character class in an assertion.
            '[' if !assertions.is_empty() => loop {
                match chars.next() {
                    Some((_, '\\')) => {
                        chars.next();
                    }
                    Some((_, ']')) => break,
                    Some((_, end)) if end == delimiter => return None,
                    Some(_) => {}
                    None => return None,
                }
            },
            // The bracket around the assertion ends.
            ')' | ']' => {
                if let Some(start) = assertions.pop()
                    && !text[start..at].contains('(')
                {
                    return Some(Open::Assertion(start, at));
                }
            }
            '>' => {
                assertions.pop();
            }
            // A rule's name ends at a dot: `<a.b`.
            '.' if let Some(&start) = assertions.last()
                && text[start + 1..at].starts_with(char::is_alphabetic)
                && text[start + 1..at]
                    .chars()
                    .all(|c| c.is_alphanumeric() || matches!(c, '-' | '_')) =>
            {
                return Some(Open::Assertion(start, at));
            }
            _ => {}
        }
    }
    None
}
