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
    if failure
        .message
        .starts_with("Illegal reversed character range")
    {
        return reversed_range(written);
    }
    let exception = failure.exception.as_deref()?;
    let class = exception.class_name();
    if class == "X::Syntax::Regex::UnrecognizedModifier" {
        let modifier = format!(":{}", exception.attr_str("modifier")?);
        return written.find(&modifier).map(|at| at + modifier.len());
    }
    if class == "X::Syntax::Regex::UnrecognizedBoundary" {
        let boundary = format!("|{}", exception.attr_str("boundary")?);
        return written
            .find(&format!("{boundary}>"))
            .map(|at| at + boundary.len());
    }
    let message = &failure.message;
    if message.starts_with("Unsupported use of - as character range") {
        return dash_range(written);
    }
    // `\q` alone; `\x[` and the like are reported elsewhere.
    let after_backslash = message.starts_with("Unrecognized backslash sequence");
    let empty_range = message.starts_with("Cannot use empty Range");
    // The place is the end of what is wrong.
    let ends_there = class == "X::Obsolete"
        || [
            "Missing quantifier on",
            "Unrecognized \\c character",
            "Unrecognized character name",
            "Sorry, ~~",
        ]
        .iter()
        .any(|start| message.starts_with(start))
        || message.ends_with("is not a valid number");
    if !after_backslash
        && !empty_range
        && !ends_there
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
    let written_branch = written.trim_start();
    let opened = ["|||", "||", "|", "&&", "&"]
        .iter()
        .find_map(|opener| written_branch.strip_prefix(opener))
        .unwrap_or(written_branch);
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
    // The group read last holds the place, if it fails on its own.
    if !after_backslash
        && let Some(start) = group_start(&written[..at], last)
        && let Some(within) = offset(failure, &written[start..at])
    {
        return Some(start + within);
    }
    if empty_range {
        return read.rfind("**");
    }
    if message.starts_with("Unsupported use of {N,M}") {
        let open = read.rfind('{')?;
        return Some(open + written[open..].find('}')? + 1);
    }
    if message.starts_with("Sorry, ~~") {
        return Some(at + written[at..].find('>').unwrap_or(0));
    }
    if class == "X::Syntax::Regex::SolitaryQuantifier" {
        let mode = written[at..].starts_with(['?', '!', ':']);
        return Some(at + usize::from(mode));
    }
    // The engine misses the branch between the two characters of a `||`: rakudo
    // reads the operator, the blanks and the `|` a branch may open with.
    let bar = |at: usize| written[at..].starts_with(['|', '&']);
    if class == "X::Syntax::Regex::NullRegex" && read.ends_with('~') {
        return Some(at - 1);
    }
    let half = read.ends_with(['|', '&']) && !read.ends_with("||");
    if class == "X::Syntax::Regex::NullRegex" && half && bar(at) {
        let after = &written[at + 1..];
        let next = written.len() - after.trim_start().len();
        return Some(next + usize::from(written[next..].starts_with('|')));
    }
    // An empty branch is missed after the blanks.
    let blanks = if class == "X::Syntax::Regex::NullRegex" {
        written[at..].len() - written[at..].trim_start().len()
    } else {
        0
    };
    // `|| || a`: the second operator starts with that `|`.
    let two = read.ends_with("||") && !read.ends_with("|||");
    let opener = two && written[at + blanks..].starts_with('|');
    Some(at + blanks + usize::from(blanks > 0 && opener))
}

/// Where the body of the group that `closer` ends starts; `read` is the text up
/// to that closer.
// Cost: O(n), n = length of `read`.
fn group_start(read: &str, closer: Option<char>) -> Option<usize> {
    let closer = closer?;
    let opener = match closer {
        ')' => '(',
        ']' => '[',
        _ => return None,
    };
    let mut depth = 0usize;
    for (at, c) in read.char_indices().rev() {
        if c == closer {
            depth += 1;
        } else if c == opener {
            if depth == 0 {
                return Some(at + 1);
            }
            depth -= 1;
        }
    }
    None
}

/// Where the first range in `written` starts whose ends are the wrong way
/// round (`z..a`, `\x62..a`). `None` when an end of it is a named character.
// Cost: O(n), n = length of `written`.
fn reversed_range(written: &str) -> Option<usize> {
    let blank = |at: usize| written.len() - written[at..].trim_start().len();
    written.match_indices('[').find_map(|(open, _)| {
        if !written[..open].trim_end().ends_with(['<', '+', '-']) {
            return None;
        }
        let mut at = blank(open + 1);
        while !written[at..].starts_with(']') {
            let (first, end) = class_character(written, at)?;
            let dots = blank(end);
            if !written[dots..].starts_with("..") {
                at = blank(end);
                continue;
            }
            let (last, end) = class_character(written, blank(dots + 2))?;
            if last? < first? {
                return Some(at);
            }
            at = blank(end);
        }
        None
    })
}

/// Behind the first `-` in `written` that is meant as a range, `<[a-z]>`.
// Cost: O(n), n = length of `written`.
fn dash_range(written: &str) -> Option<usize> {
    written.match_indices('[').find_map(|(open, _)| {
        if !written[..open].trim_end().ends_with(['<', '+', '-']) {
            return None;
        }
        let mut at = open + 1;
        let mut items = 0usize;
        while !written[at..].starts_with(']') {
            let (_, end) = class_character(written, at)?;
            let ranges = written[at..].starts_with('-') && items > 0;
            if ranges && !written[end..].starts_with([']', ' ']) {
                return Some(end);
            }
            items += usize::from(!written[at..end].trim().is_empty());
            at = end;
        }
        None
    })
}

/// The character that is written at `at` in a character class, and where it
/// ends. The character is `None` for an escape that stands for something else.
// Cost: O(e), e = length of the escape.
fn class_character(written: &str, at: usize) -> Option<(Option<char>, usize)> {
    let mut chars = written[at..].chars();
    let first = chars.next()?;
    if first != '\\' {
        return Some((Some(first), at + first.len_utf8()));
    }
    let escape = chars.next()?;
    let start = at + 1 + escape.len_utf8();
    let radix = match escape {
        'x' => 16,
        'o' => 8,
        'c' => 10,
        _ if escape.is_alphanumeric() => return Some((None, start)),
        _ => return Some((Some(escape), start)),
    };
    let (body, end) = match written[start..].strip_prefix('[') {
        Some(inner) => {
            let length = inner.find(']')?;
            (&inner[..length], start + length + 2)
        }
        None => {
            let digits = |c: char| c.is_digit(radix);
            let rest = &written[start..];
            let length = rest.find(|c| !digits(c)).unwrap_or(rest.len());
            (&rest[..length], start + length)
        }
    };
    let code = u32::from_str_radix(body.trim(), radix).ok();
    let named = || crate::token_kind::lookup_unicode_char_by_name(body.trim());
    Some((code.and_then(char::from_u32).or_else(named), end))
}
