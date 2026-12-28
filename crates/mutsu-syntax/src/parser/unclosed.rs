//! What a failed parse left open: `f(1, 2` ends without the `)` of its
//! argument list, which rakudo reports as `X::Comp::FailGoal` ("Unable to
//! parse expression in argument list; couldn't find final ')'").
//!
//! The parser backtracks, so no single site knows that its failure is the
//! final one. Each bracketed construct therefore notes where its closer was
//! missing, and only the error of the whole parse asks for the note that
//! belongs to the place it stopped at.

use super::parse_result::{PError, PResult, TWO_TERMS_ACROSS_LINES};
use super::primary::{bracket_before, line_break_before, source_offset, source_unit};

/// A bracket whose closer was not where the parse stopped.
#[derive(Clone, Copy)]
struct Unclosed {
    /// What the bracket holds, as rakudo names it.
    what: &'static str,
    opener: Opener,
    /// The offset the closer was expected at, after whitespace.
    stop: usize,
    /// What stands there; the bracket's own closer when what it holds failed
    /// before the bracket did, which clears the brackets around it.
    next: Option<char>,
}

/// An opening bracket in the unit's source.
#[derive(Clone, Copy)]
pub(super) struct Opener {
    pub bracket: char,
    /// Its offset in the source.
    pub at: usize,
    pub line: i64,
    /// The source it is in, as [`source_unit`] names it.
    pub unit: usize,
}

thread_local! {
    /// The note of the furthest stop, and of the innermost bracket there; the
    /// latest one of a bracket, which the outermost rule that reads it makes
    /// (`$(` is a contextualizer, not parentheses).
    static UNCLOSED: std::cell::Cell<Option<Unclosed>> = const { std::cell::Cell::new(None) };
}

/// Forgets the notes of an earlier parse.
// Cost: O(1).
pub(super) fn reset() {
    UNCLOSED.with(|u| u.set(None));
}

/// Runs `parse` on `input`, the inside of the bracket of `what`, and notes
/// the bracket when what follows is not its closer.
// Cost: O(1) besides `parse`; O(w) on a failure, w = whitespace around it.
pub(super) fn inside<'a, T>(
    what: &'static str,
    input: &'a str,
    parse: impl FnOnce() -> PResult<'a, T>,
) -> PResult<'a, T> {
    let mut result = parse();
    if what == ARGUMENT_LIST
        && let Err(error) = &result
        && error.is_fatal()
        && error
            .messages
            .first()
            .is_some_and(|message| message.ends_with("Confused"))
    {
        // `say(5 :1)`: rakudo gives up on the list, not on the program.
        let mut soft = PError::expected("argument list");
        soft.remaining_len = error.remaining_len;
        result = Err(soft);
    }
    let stop = match &result {
        // The usual case, which needs no note.
        Ok((rest, _)) if rest.starts_with(if what == SUBSCRIPT { ']' } else { ')' }) => None,
        Ok((rest, _)) => Some(*rest),
        Err(e) => stopped_at(input, e),
    };
    if let Some(rest) = stop
        && let Some(opener) = bracket_before(input)
        && (what != ARGUMENT_LIST || opener.bracket == '(')
    {
        note_bracket(what, opener, rest);
    }
    result
}

/// Runs `parse` on `input`, which starts with the bracket of `what`, and
/// notes the bracket when `parse` does not get to its closer.
// Cost: as `inside`.
pub(super) fn bracketed<'a, T>(
    what: &'static str,
    input: &'a str,
    parse: impl FnOnce() -> PResult<'a, T>,
) -> PResult<'a, T> {
    let result = parse();
    if let Err(e) = &result
        && input.starts_with(['(', '[', '{'])
        && let Some(rest) = stopped_at(input, e)
        && let Some(opener) = bracket_before(&input[1..])
    {
        note_bracket(what, opener, rest);
    }
    result
}

/// The rest of `input` at the furthest place the failed parse got to.
// Cost: O(1).
fn stopped_at<'a>(input: &'a str, e: &PError) -> Option<&'a str> {
    if e.is_fatal() {
        return None;
    }
    input.get(e.consumed_from(input.len())?..)
}

/// Notes what is wrong at `rest`, where the parse of a bracket stopped: the
/// bracket is left open at the end of the text (an argument list anywhere, as
/// rakudo reads one up to its `)`) or in front of another bracket's closer, or
/// another term follows. Everything else is a mistake of its own.
// Cost: O(w), w = whitespace at `rest`.
fn note_bracket(what: &'static str, opener: Opener, rest: &str) {
    let text = rest.trim_start();
    let next = text.chars().next();
    let what = match (what, next) {
        (_, None | Some(')' | ']' | '}')) => what,
        (MALFORMED_PARAMETER, _) => return,
        (ARGUMENT_LIST, _) => what,
        (_, Some(c)) if c.is_alphanumeric() || matches!(c, '$' | '@' | '"' | '\'' | '{') => {
            TWO_TERMS
        }
        _ => return,
    };
    if let Some(stop) = source_offset(text) {
        note(Unclosed {
            what,
            opener,
            stop,
            next,
        });
    }
}

/// Notes that the quote whose text starts at `text` runs to the end of the
/// source.
// Cost: O(h + w), as `bracket_before`.
pub(super) fn quote(what: &'static str, text: &str) {
    if let Some(stop) = source_offset(&text[text.len()..])
        && let Some(opener) = bracket_before(text)
    {
        note(Unclosed {
            what,
            opener,
            stop,
            next: None,
        });
    }
}

// Cost: O(1).
fn note(open: Unclosed) {
    let known = UNCLOSED.with(std::cell::Cell::get);
    let further = known.is_none_or(|known| {
        known.opener.unit != open.opener.unit || open.precedence() >= known.precedence()
    });
    if further {
        UNCLOSED.with(|u| u.set(Some(open)));
    }
}

/// The closer of an opening bracket or quote.
// Cost: O(1).
fn closer(bracket: char) -> Option<char> {
    match bracket {
        '\'' => Some('\''),
        _ => crate::source_comments::matching_bracket(bracket),
    }
}

impl Unclosed {
    /// The furthest stop wins, then the innermost bracket, then the rule that
    /// says more about it than "parentheses".
    // Cost: O(1).
    fn precedence(&self) -> (usize, usize, u8) {
        let rank = match self.what {
            CONTEXTUALIZER | MALFORMED_PARAMETER => 3,
            ARGUMENT_LIST => 2,
            // Also tried after a name that something else reads: `:a<b`.
            WORD_SUBSCRIPT => 0,
            _ => 1,
        };
        // All behind the bracket of a quote is its text: `q[a[b`.
        let innermost = match self.what {
            QUOTED => usize::MAX,
            _ => self.opener.at,
        };
        (self.stop, innermost, rank)
    }

    // Cost: O(m), m = length of the message.
    fn error(&self, rest: &str) -> Option<PError> {
        let Opener { bracket, line, .. } = self.opener;
        let closer = closer(bracket)?;
        // The source from offset `at`; `rest` itself when it starts after that.
        let from = |at: usize| {
            source_offset(rest)
                .and_then(|start| rest.get(at.checked_sub(start)?..))
                .unwrap_or(rest)
        };
        Some(match self.what {
            TWO_TERMS if line_break_before(rest) => PError::fatal_at(
                format!("X::Syntax::Confused: {TWO_TERMS_ACROSS_LINES}"),
                rest,
            ),
            TWO_TERMS => PError::fatal_at("Confused. Two terms in a row".to_string(), rest),
            MALFORMED_PARAMETER => PError::malformed("parameter", rest),
            QUOTED => PError::fatal_at(
                format!(
                    "X::Comp::AdHoc: Couldn't find terminator {closer} (corresponding {bracket} was at line {line})"
                ),
                from(self.stop),
            ),
            WORD_SUBSCRIPT => PError::fatal_at(
                word_subscript(bracket, closer, line),
                from(self.opener.at + bracket.len_utf8()),
            ),
            what => {
                let goal = match closer {
                    '>' if what == SHELL_WORDS => "'>>'".to_string(),
                    '\'' => "\"'\"".to_string(),
                    _ => format!("'{closer}'"),
                };
                super::primary::fail_goal_error(what, &goal, line, Some(from(self.stop)))
            }
        })
    }
}

/// The message for a `%h<...>` subscript whose closer is missing.
// Cost: O(1).
pub(super) fn word_subscript(bracket: char, closer: char, line: i64) -> String {
    let text = format!(
        "Unable to parse quote-words subscript; couldn't find '{closer}' \
         (corresponding '{bracket}' was at line {line})"
    );
    format!(
        "X::Comp::AdHoc: {}",
        crate::word_wrap::naive_word_wrap(&text, 72)
    )
}

pub(super) const ARGUMENT_LIST: &str = "argument list";
pub(super) const SUBSCRIPT: &str = "subscript";
pub(super) const SHELL_WORDS: &str = "shell-quote words";
pub(super) const CONTEXTUALIZER: &str = "contextualizer";
pub(super) const MALFORMED_PARAMETER: &str = "parameter";
const TWO_TERMS: &str = "two terms";
/// A `q{...}` form, and a `%h<...>` subscript: rakudo words these two itself.
pub(super) const QUOTED: &str = "quoted";
pub(super) const WORD_SUBSCRIPT: &str = "quote-words subscript";

/// The error for the bracket left open when the parse stopped at `rest`:
/// there, or in front of a bracket that is left open for sure. The alternatives
/// that fail with the bracket often report the place it starts at.
// Cost: O(w), w = whitespace at `rest`.
pub(super) fn error_at(rest: &str) -> Option<PError> {
    let open = UNCLOSED.with(std::cell::Cell::get)?;
    let unit = source_unit();
    let rest = rest.trim_start();
    let at = source_offset(rest)?;
    let content = open.opener.at + open.opener.bracket.len_utf8();
    let left_open = matches!(open.next, None | Some(')' | ']' | '}'));
    let belongs = open.opener.unit == unit
        && open.next != closer(open.opener.bracket)
        && (at == open.stop || left_open && at <= content);
    belongs.then(|| open.error(rest)).flatten()
}
