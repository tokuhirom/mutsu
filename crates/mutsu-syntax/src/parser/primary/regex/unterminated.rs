//! A regex whose closing delimiter never arrives (`/abc`, `m{abc`), or arrives
//! inside of an assertion, a group or a quote that is left open (`/<a/`,
//! `/a'b/`).

use super::open_walk::{Missing, Report, Sorrow, report};
use super::stray_closer::RegexHome;
use crate::ast::compile_error::{CompileError, ErrAttr};
use crate::parser::parse_result::PError;
use crate::parser::primary::container::fail_goal_error;
use crate::parser::primary::current_line_number;

/// rakudo's error for the regex `text` (up to the end of the source) that does
/// not end: what [`report`] finds, else an `X::Comp::Group` with `Regex not
/// terminated.` as its sorrow and the missing delimiter as its panic.
// Cost: O(n), n = length of `text`.
pub(super) fn error(text: &str, home: RegexHome) -> PError {
    if let Some(error) = super::perl5_vars::error_in(text, home) {
        return error;
    }
    let report = walked(text, home).unwrap_or_else(|| Report {
        sorrows: vec![(Sorrow::Unterminated, text.len())],
        panic: Some((Missing::Delimiter, text.len())),
    });
    reported(text, home, report)
}

/// The error for the body `text` (up to the end of the source) of the `word`
/// whose name, or body, starts at `name`: its `}` never arrives.
// Cost: O(n), n = length of `text`.
pub(in crate::parser) fn unclosed_declaration(
    text: &str,
    word: &'static str,
    name: &str,
) -> PError {
    error(text, RegexHome::Declaration(word, name))
}

/// The error for the regex at the start of `text` whose parse failed at a
/// character that starts nothing; `None` when the walk does not find it.
// Cost: O(n), n = length of `text`.
pub(super) fn after_metachar(text: &str, home: RegexHome) -> Option<PError> {
    let report = walked(text, home)?;
    let (Sorrow::Metachar(_), _) = report.sorrows.first()? else {
        return None;
    };
    Some(reported(text, home, report))
}

/// The error for the regex at the start of `text` that has a shape rakudo does
/// not know (`/<>/`); `None` when the walk finds nothing wrong with it.
// Cost: O(n), n = length of `text`.
pub(super) fn refused(text: &str, home: RegexHome) -> Option<PError> {
    walked(text, home).map(|report| reported(text, home, report))
}

/// What the walk over the regex `text` of `home` reports. The blanks ahead of
/// the body of a declaration do not belong to it.
// Cost: O(n), n = length of `text`.
fn walked(text: &str, home: RegexHome) -> Option<Report> {
    let start = match home {
        RegexHome::Declaration(..) => text.len() - text.trim_start().len(),
        _ => 0,
    };
    report(text, start, delimiter(home))
}

/// The character that ends a regex of `home`.
// Cost: O(1).
pub(super) fn delimiter(home: RegexHome) -> char {
    match home {
        RegexHome::Quote(_, close) | RegexHome::Substitution(close) => close,
        RegexHome::Slashes => '/',
        RegexHome::Declaration(..) => '}',
    }
}

/// `report` as the error of the parse.
// Cost: O(n), n = length of `text`.
fn reported(text: &str, home: RegexHome, report: Report) -> PError {
    let panic = match report.panic {
        None => None,
        Some((missing, at)) => {
            let error = missing_error(text, home, missing, at);
            if report.sorrows.is_empty() {
                return error;
            }
            // The place of a malformed declaration is ahead of `text`.
            let left = error.remaining_len.unwrap_or(text.len() - at);
            error
                .exception
                .map(|exception| exception.ahead_of_end(left))
        }
    };
    let mut sorrows: Vec<CompileError> = report
        .sorrows
        .iter()
        .map(|&(sorrow, at)| placed(sorrow_error(sorrow), text, at))
        .collect();
    if panic.is_none() && sorrows.len() == 1 {
        let at = report.sorrows[0].1;
        let mut error = PError::from_typed(sorrows.remove(0));
        error.remaining_len = Some(text.len() - at);
        return error;
    }
    let message = sorrows
        .iter()
        .chain(&panic)
        .filter_map(|error| error.attr_str("message"))
        .collect::<Vec<_>>()
        .join("\n");
    let group = CompileError::make_comp_group(message.clone(), panic, sorrows, Vec::new());
    PError::fatal_with_exception(message, Box::new(group))
}

/// The error for what is `missing` at byte `at`.
// Cost: O(n), n = length of `text`.
fn missing_error(text: &str, home: RegexHome, missing: Missing, at: usize) -> PError {
    let line = |start: usize| current_line_number(&text[start..]);
    let ahead = Some(&text[at..]);
    match missing {
        Missing::Assertion(start) => {
            fail_goal_error("metachar:sym<assert>", "'>'", line(start), ahead)
        }
        Missing::Group('(', start) => {
            fail_goal_error("metachar:sym<( )>", "')'", line(start), ahead)
        }
        Missing::Group(_, start) => fail_goal_error("metachar:sym<[ ]>", "']'", line(start), ahead),
        Missing::Quote('"', start) => fail_goal_error("double quotes", "'\"'", line(start), ahead),
        Missing::Quote(_, start) => fail_goal_error("single quotes", "\"'\"", line(start), ahead),
        Missing::Block => typed(
            "X::Syntax::Missing",
            &[
                ("what", ErrAttr::str_from("block")),
                ("message", ErrAttr::str_from("Missing block")),
            ],
            &text[at..],
        ),
        Missing::Quantified => typed(
            "X::Syntax::Regex::SolitaryQuantifier",
            &[(
                "message",
                ErrAttr::str_from("Quantifier quantifies nothing"),
            )],
            &text[at..],
        ),
        Missing::Term => ad_hoc("Missing required term after infix", &text[at..]),
        Missing::Delimiter => {
            let message = match home {
                RegexHome::Quote(open, close) => format!(
                    "Couldn't find terminator {close} (corresponding {open} was at line {})",
                    line(0)
                ),
                RegexHome::Substitution(close) => format!("Couldn't find terminator {close}"),
                RegexHome::Declaration(word, name) => return PError::malformed(word, name),
                RegexHome::Slashes => "Unable to parse regex; couldn't find final '/'".to_string(),
            };
            ad_hoc(&message, &text[at..])
        }
    }
}

/// An `X::Comp::AdHoc` ahead of `rest`.
// Cost: O(m), m = length of `message`.
fn ad_hoc(message: &str, rest: &str) -> PError {
    let attrs = [
        ("message", ErrAttr::str_from(message)),
        ("payload", ErrAttr::str_from(message)),
    ];
    typed("X::Comp::AdHoc", &attrs, rest)
}

/// An exception of the class `class` ahead of `rest`.
// Cost: O(a), a = the attributes.
fn typed(class: &str, attrs: &[(&str, ErrAttr)], rest: &str) -> PError {
    let mut error = PError::from_typed(CompileError::make_exception(class, attrs));
    error.remaining_len = Some(rest.len());
    error
}

/// The exception for a sorrow of the walk.
// Cost: O(1).
fn sorrow_error(sorrow: Sorrow) -> CompileError {
    let of = |class: &str, message: &str| {
        CompileError::make_exception(class, &[("message", ErrAttr::str_from(message))])
    };
    match sorrow {
        Sorrow::Metachar(c) => CompileError::make_exception(
            "X::Syntax::Regex::UnrecognizedMetachar",
            &[
                (
                    "message",
                    ErrAttr::str(format!(
                        "Unrecognized regex metacharacter {c} (must be quoted to match literally)"
                    )),
                ),
                ("metachar", ErrAttr::str(c.to_string())),
            ],
        ),
        Sorrow::Null => of(
            "X::Syntax::Regex::NullRegex",
            "Null regex not allowed. Please use .comb if you wanted to produce a\nsequence of characters from a string.",
        ),
        Sorrow::Unterminated => of("X::Syntax::Regex::Unterminated", "Regex not terminated."),
    }
}

/// `error` with the place `at` in `text` it points at.
// Cost: O(a), a = the attributes of `error`.
fn placed(error: CompileError, text: &str, at: usize) -> CompileError {
    error.ahead_of_end(text.len() - at)
}
