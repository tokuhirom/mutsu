//! Where in a regex the engine's parse failed. That parser gives no position,
//! so the place is found from the text of the regex (#24595).

use crate::ast::parse_failure::ParseFailure;

/// A longer regex is reported at its start.
const LONGEST: usize = 1000;

/// The offset in `written` rakudo points at for `failure`, the complaint about
/// the whole of it; `None` where it is not known.
// Cost: O(n²), n = length of `written`, at most `LONGEST`; error path only.
pub(super) fn offset(failure: &ParseFailure, written: &str) -> Option<usize> {
    if written.len() > LONGEST {
        return None;
    }
    let exception = failure.exception.as_deref()?;
    let class = exception.class_name();
    if class == "X::Syntax::Regex::UnrecognizedModifier" {
        let modifier = format!(":{}", exception.attr_str("modifier")?);
        return written.find(&modifier).map(|at| at + modifier.len());
    }
    let message = &failure.message;
    // `\q` alone; `\x[` and the like are reported elsewhere.
    let after_backslash = message.starts_with("Unrecognized backslash sequence");
    if !after_backslash
        && !matches!(
            class,
            "X::Syntax::Regex::SolitaryQuantifier" | "X::Syntax::Regex::NullRegex"
        )
    {
        return None;
    }
    let fails_alike = |end: usize| {
        crate::parse_hooks::validate_regex(&written[..end])
            .is_err_and(|error| error.message == *message)
    };
    // The shortest text that every longer one fails like. The separator that a
    // regex may open with is not an empty branch yet.
    let opened = written.trim_start().trim_start_matches(['|', '&']);
    let first = written.len() - opened.len();
    let ends = written.char_indices().map(|(at, _)| at).rev();
    let ends = ends.take_while(|at| *at >= first);
    let mut found = None;
    for end in std::iter::once(written.len()).chain(ends) {
        if !fails_alike(end) {
            break;
        }
        found = Some(end);
    }
    let read = &written[..found?];
    // The letter after a backslash; the bracket after an empty branch.
    let back = after_backslash || read.ends_with([')', ']']);
    let last = read.chars().next_back().filter(|_| back);
    let at = read.len() - last.map_or(0, char::len_utf8);
    // An empty branch is missed after the blanks.
    let blanks = if class == "X::Syntax::Regex::NullRegex" {
        written[at..].len() - written[at..].trim_start().len()
    } else {
        0
    };
    Some(at + blanks)
}
