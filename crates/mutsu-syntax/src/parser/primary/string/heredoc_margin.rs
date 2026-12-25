//! The margin of an indented heredoc: the white space its terminator line
//! starts with is taken from every line of the body's text.
//!
//! A line that starts inside interpolated code (`{ ... }`, `$(...)`,
//! `@a[...]`) is code, not text. It keeps its white space, which a string in
//! the code may hold, and does not count for the shortest indent.

use crate::parser::primary::quote_adverbs::QuoteFlags;
use crate::text_indent::{TABSTOP, indent_line_negative, visual_indent_width};

/// What a heredoc's text interpolates.
#[derive(Clone, Copy)]
pub(super) struct Interpolated {
    escapes: bool,
    closures: bool,
    scalars: bool,
    arrays: bool,
    hashes: bool,
    functions: bool,
}

impl Interpolated {
    /// What a heredoc with the adverbs `flags` interpolates; `all` for `qq`.
    // Cost: O(1).
    pub(super) fn of(flags: &QuoteFlags, all: bool) -> Self {
        let all = all || flags.qq_mode;
        Self {
            escapes: all || flags.backslash || flags.q_mode,
            closures: all || flags.closure,
            scalars: all || flags.scalar,
            arrays: all || flags.array,
            hashes: all || flags.hash,
            functions: all || flags.function,
        }
    }

    // Cost: O(1).
    fn sigil(self, c: char) -> bool {
        match c {
            '$' => self.scalars,
            '@' => self.arrays,
            '%' => self.hashes,
            '&' => self.functions,
            _ => false,
        }
    }
}

/// `content` with `columns` columns of white space taken from each line of
/// text, as `.indent(-columns)` does, and a worry when a line has fewer. `at`
/// is the start of the body in the unit.
// Cost: O(n), n = length of the body.
pub(super) fn dedent(content: &str, columns: usize, at: &str, what: Interpolated) -> String {
    let code = code_ranges(content, what);
    let mut code = code.iter().peekable();
    let mut dedented = String::with_capacity(content.len());
    let mut shortest = columns;
    let mut start = 0;
    for segment in content.split_inclusive('\n') {
        while code.next_if(|(_, end)| *end <= start).is_some() {}
        let is_code = code.peek().is_some_and(|(from, _)| *from < start);
        let line = segment.trim_end_matches(['\n', '\r']);
        if is_code {
            dedented.push_str(line);
        } else if !line.is_empty() {
            shortest = shortest.min(visual_indent_width(line, TABSTOP));
            dedented.push_str(&indent_line_negative(line, columns, TABSTOP));
        }
        dedented.push_str(&segment[line.len()..]);
        start += segment.len();
    }
    if shortest < columns && !crate::parser::stmt::simple::worries_suppressed() {
        crate::parser::add_parse_warning(
            format!(
                "Asked to remove {columns} spaces, but the shortest indent is {shortest} spaces"
            ),
            crate::parser::primary::current_line_number(at),
        );
    }
    dedented
}

/// The byte ranges of `content` that are interpolated code over more than one
/// line, in order.
// Cost: O(n), n = length of `content`.
fn code_ranges(content: &str, what: Interpolated) -> Vec<(usize, usize)> {
    let mut ranges = Vec::new();
    let mut at = 0;
    while let Some(c) = content[at..].chars().next() {
        let after = at + c.len_utf8();
        let rest = &content[after..];
        let end = match c {
            '\\' if what.escapes => {
                at = after + rest.chars().next().map_or(0, char::len_utf8);
                continue;
            }
            '{' if what.closures => bracketed_len(&content[at..]).map(|len| at + len),
            c if what.sigil(c) => Some(after + variable_len(rest)),
            _ => None,
        };
        let end = end.unwrap_or(after);
        if content[at..end].contains('\n') {
            ranges.push((at, end));
        }
        at = end;
    }
    ranges
}

/// The length of the interpolated variable `rest` starts with, after its
/// sigil: `(...)`, or a name with the subscripts and method calls right after
/// it. 0 when no bracket follows, as code without one has no line break.
// Cost: O(k), k = length of the variable.
fn variable_len(rest: &str) -> usize {
    if rest.starts_with('(') {
        return bracketed_len(rest).unwrap_or(0);
    }
    let mut at = name_len(rest);
    if at == 0 {
        return 0;
    }
    let mut end = 0;
    loop {
        let tail = &rest[at..];
        if tail.starts_with(['[', '{', '<', '«', '(']) {
            let Some(len) = bracketed_len(tail) else {
                return end;
            };
            at += len;
            end = at;
            continue;
        }
        let Some(method) = tail.strip_prefix('.') else {
            return end;
        };
        let name = name_len(method.strip_prefix('^').unwrap_or(method));
        if name == 0 && !method.starts_with(['[', '{', '<', '«', '(']) {
            return end;
        }
        at = rest.len() - method.len() + (method.len() - method.trim_start_matches('^').len());
        at += name;
    }
}

/// The length of the variable or method name `text` starts with, its twigil
/// and `::` parts included.
// Cost: O(k), k = length of the name.
fn name_len(text: &str) -> usize {
    let name = text.trim_start_matches(['*', '!', '.', '?', '^', '~', '=', ':']);
    let twigil = text.len() - name.len();
    let mut len = 0;
    for (at, c) in name.char_indices() {
        let next_is_letter = || {
            name[at + c.len_utf8()..]
                .chars()
                .next()
                .is_some_and(char::is_alphabetic)
        };
        let part = c.is_alphanumeric()
            || c == '_'
            || (at > 0 && matches!(c, '-' | '\'') && next_is_letter())
            || (c == ':' && (name[at..].starts_with("::") || name[..at].ends_with(':')));
        if !part {
            break;
        }
        len = at + c.len_utf8();
    }
    if len == 0 { 0 } else { twigil + len }
}

/// The length of the bracketed code `text` starts with, through the bracket
/// that closes it. Brackets in a quote or a comment do not count. `None` when
/// it does not close.
// Cost: O(n), n = length of the bracketed code.
fn bracketed_len(text: &str) -> Option<usize> {
    if text.starts_with('{') {
        let (after, _) = super::interp_content::parse_braced_interpolation(text)?;
        return Some(text.len() - after.len());
    }
    let angle = text.starts_with(['<', '«']);
    let mut closers = Vec::new();
    let mut chars = text.char_indices();
    while let Some((at, c)) = chars.next() {
        match c {
            '\\' => {
                chars.next();
            }
            '"' | '\'' if !angle => {
                while let Some((_, quoted)) = chars.next() {
                    if quoted == '\\' {
                        chars.next();
                    } else if quoted == c {
                        break;
                    }
                }
            }
            '(' if !angle => closers.push(')'),
            '[' if !angle => closers.push(']'),
            '{' if !angle => closers.push('}'),
            '<' if angle => closers.push('>'),
            '«' if angle => closers.push('»'),
            c if closers.last() == Some(&c) => {
                closers.pop();
                if closers.is_empty() {
                    return Some(at + c.len_utf8());
                }
            }
            _ => {}
        }
    }
    None
}
