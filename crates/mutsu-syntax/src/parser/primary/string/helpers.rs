pub use super::word_result::{
    word_quote_items, word_quote_text_is_plain, word_quote_text_is_plain_mode,
};
use crate::char_escape::{CharEscapeError, EscapeHome};
use crate::parser::parse_result::{PError, PResult};
use crate::symbol::Symbol;

/// Build the structured `X::Backslash::UnrecognizedSequence` parse error for an
/// unknown backslash escape (e.g. `\u`) inside an interpolating string.
///
/// `\1` was a capture in Perl 5, so a digit names the Raku spelling (`$0`).
pub fn unrecognized_backslash_perror(seq: char) -> PError {
    let mut msg = format!("Unrecognized backslash sequence: '\\{seq}'");
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    if matches!(seq, '1'..='9') {
        msg = CharEscapeError::Capture(seq).message(EscapeHome::Quote);
        let suggestion = crate::char_escape::capture_spelling(seq);
        attrs.insert(
            "suggestion",
            crate::ast::compile_error::ErrAttr::str(suggestion),
        );
    }
    attrs.insert(
        "sequence",
        crate::ast::compile_error::ErrAttr::str(seq.to_string()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Backslash::UnrecognizedSequence"),
        attrs,
    );
    PError::fatal_with_exception(msg, Box::new(ex))
}

/// The parse error of a malformed codepoint escape (`\c[no such name]`,
/// `\x[zz]`) inside an interpolating string. `escape` starts at its letter.
// Cost: O(n), n = length of the escape.
pub fn char_escape_perror(error: &CharEscapeError, escape: &str) -> PError {
    let body = &escape[escape.chars().next().map_or(0, char::len_utf8)..];
    let behind = |text: &str| body.find(text).map_or(body, |at| &body[at + text.len()..]);
    let at = match error {
        CharEscapeError::Sequence(letter) => {
            return unrecognized_backslash_perror(*letter).or_at(escape);
        }
        CharEscapeError::UnclosedList(letter) => {
            let hexadecimal = letter.eq_ignore_ascii_case(&'x');
            let (kind, radix) = if hexadecimal {
                ("hex", 16)
            } else {
                ("octal", 10)
            };
            let at = &body[crate::char_escape::list_length(body, radix)..];
            let starter = crate::parser::primary::current_line_number(escape);
            return crate::parser::primary::container::fail_goal_error(
                &format!("{kind} character"),
                "']'",
                starter,
                Some(at),
            );
        }
        CharEscapeError::Number(digits) => behind(digits),
        CharEscapeError::Name(name) => behind(name),
        _ => body,
    };
    let msg = error.message(EscapeHome::Quote);
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern(error.type_name(EscapeHome::Quote)),
        attrs,
    );
    PError::fatal_with_exception(msg, Box::new(ex)).or_at(at)
}

/// Build the structured `X::Backslash::NonVariableDollar` parse error for a bare
/// `$` inside an interpolating string that does not introduce a variable.
pub fn non_variable_dollar_perror() -> PError {
    let msg = "Non-variable $ must be backslashed".to_string();
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(msg.clone()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Backslash::NonVariableDollar"),
        attrs,
    );
    PError::fatal_with_exception(msg, Box::new(ex))
}

/// Map a Unicode opening bracket to its closing counterpart (public for sibling modules).
pub fn unicode_bracket_close_pub(open: char) -> Option<char> {
    unicode_bracket_close(open)
}

/// Map a Unicode opening bracket to its closing counterpart: the single
/// bracket-pair table, [`crate::source_comments::matching_bracket`].
// Cost: O(1).
pub fn unicode_bracket_close(open: char) -> Option<char> {
    crate::source_comments::matching_bracket(open)
}

/// Read a bracketed string with nesting support (e.g., `{...{...}...}`).
/// When `allow_escape` is true, `\x` consumes both chars so escaped delimiters
/// do not affect nesting.
pub fn read_bracketed(
    input: &str,
    open: char,
    close: char,
    allow_escape: bool,
) -> PResult<'_, &str> {
    if !input.starts_with(open) {
        return Err(PError::expected(format!("'{}'", open)));
    }
    let mut rest = &input[open.len_utf8()..];
    let start = rest;
    let mut depth = 1u32;
    loop {
        if rest.is_empty() {
            crate::parser::unclosed::quote(crate::parser::unclosed::QUOTED, start);
            return Err(PError::expected(format!("closing '{}'", close)));
        }
        let ch = rest.chars().next().unwrap();
        if allow_escape && ch == '\\' && rest.len() > 1 {
            let next_ch = rest[1..].chars().next().unwrap();
            rest = &rest[1 + next_ch.len_utf8()..];
            continue;
        }
        if ch == open {
            depth += 1;
        } else if ch == close {
            depth -= 1;
            if depth == 0 {
                let content = &start[..start.len() - rest.len()];
                return Ok((&rest[close.len_utf8()..], content));
            }
        }
        rest = &rest[ch.len_utf8()..];
    }
}

/// Read a multi-character bracketed string (e.g. `{{ ... }}`, `[[ ... ]]`).
/// `open_str` and `close_str` are the multi-character delimiters (e.g. "{{" and "}}").
/// Nested occurrences of `open_str` and `close_str` are tracked for proper balancing.
/// When `allow_escape` is true, `\x` consumes both chars so escaped delimiters
/// do not affect nesting.
/// Read the content of a delimiter repeated `n` times (`q[[ … ]]`,
/// `qq{{ … }}`). For an *interpolating* quote (`is_qq`) the scan steps over a
/// whole interpolation atom rather than over its individual characters.
///
/// mutsu finds a quote's closing delimiter with a purely textual scan and only
/// then hands the extracted text to `interpolate_string_content`. With a
/// repeated delimiter that split gets `qq[[@a[0]]]` wrong: the text after the
/// `[[` opener is `@a[0]]]`, whose first `]]` sits immediately after the `0`, so
/// the scan stops there and yields the unterminated `@a[0`.
///
/// Rakudo has no such split — its quote grammar parses `@a[0]` as one atom,
/// subscript included, and only then looks for the close. Note this is NOT
/// single-bracket nesting: `qq[[a[b]]]` is a syntax error in rakudo too (no
/// sigil, so nothing consumes the `[b]`), which counting bare brackets would
/// wrongly accept.
///
/// The atom is measured by calling `try_interpolate_var` — the very function
/// that will later consume it — so the two cannot disagree about where the
/// interpolation ends. It is only consulted for a repeated delimiter, which is
/// where the phase split is observable.
pub fn read_multi_bracketed<'a>(
    input: &'a str,
    open_str: &str,
    close_str: &str,
    allow_escape: bool,
    is_qq: bool,
) -> PResult<'a, &'a str> {
    if !input.starts_with(open_str) {
        return Err(PError::expected(format!("'{}'", open_str)));
    }
    let mut rest = &input[open_str.len()..];
    let start = rest;
    let mut depth = 1u32;
    loop {
        if rest.is_empty() {
            return Err(PError::expected(format!("closing '{}'", close_str)));
        }
        if allow_escape && rest.starts_with('\\') && rest.len() > 1 {
            // Skip escape sequence (backslash + next char)
            let next_ch = rest[1..].chars().next().unwrap();
            rest = &rest[1 + next_ch.len_utf8()..];
            continue;
        }
        if is_qq
            && rest.starts_with(['$', '@', '%', '&'])
            && let Some(after) = interpolation_atom_end(rest)
        {
            rest = after;
            continue;
        }
        if rest.starts_with(open_str) {
            depth += 1;
            rest = &rest[open_str.len()..];
            continue;
        }
        if rest.starts_with(close_str) {
            depth -= 1;
            if depth == 0 {
                let content = &start[..start.len() - rest.len()];
                return Ok((&rest[close_str.len()..], content));
            }
            rest = &rest[close_str.len()..];
            continue;
        }
        let ch = rest.chars().next().unwrap();
        rest = &rest[ch.len_utf8()..];
    }
}

/// The input remaining after the interpolation atom at the start of `input`, or
/// `None` when there is no interpolation there (a bare `$` or `@`, a sigil
/// followed by punctuation, ...).
///
/// Delegates to the real interpolator so the answer is by construction the same
/// span `interpolate_string_content` will later consume — including its
/// subscript rules (`@a[0]` scans to the FIRST `]`, `%h<k>` to the first `>`,
/// `%h{...}` balanced) and its refusal to cross whitespace before a postfix.
fn interpolation_atom_end(input: &str) -> Option<&str> {
    let mut parts = Vec::new();
    let mut current = String::new();
    let after = super::interp_var::try_interpolate_var(input, &mut parts, &mut current)?;
    // A zero-width match would spin the scan loop forever.
    (after.len() < input.len()).then_some(after)
}

/// Count how many times the given bracket char is repeated at the start of `input`.
pub fn count_repeated_bracket(input: &str, ch: char) -> usize {
    let mut count = 0;
    for c in input.chars() {
        if c == ch {
            count += 1;
        } else {
            break;
        }
    }
    count
}

/// Read delimited content from input. Handles bracket-style and symmetric delimiters.
pub fn read_delimited_content<'a>(input: &'a str, escape_backslash: bool) -> PResult<'a, &'a str> {
    read_delimited_content_interpolating(input, escape_backslash, None)
}

/// As [`read_delimited_content`], but tells the repeated-delimiter scan whether
/// the quote interpolates — see [`read_multi_bracketed`].
pub fn read_delimited_content_interpolating<'a>(
    input: &'a str,
    escape_backslash: bool,
    interpolation: Option<&crate::parser::primary::quote_adverbs::QuoteFlags>,
) -> PResult<'a, &'a str> {
    let is_qq = interpolation.is_some();
    let rest = input.trim_start();
    let delim_char = rest
        .chars()
        .next()
        .ok_or_else(|| PError::expected("Q string delimiter"))?;
    if delim_char.is_alphanumeric()
        || delim_char.is_whitespace()
        || delim_char == '#'
        || is_closing_bracket(delim_char)
    {
        return Err(PError::expected("Q string delimiter"));
    }
    let bracket_close = match delim_char {
        '{' => Some('}'),
        '[' => Some(']'),
        '(' => Some(')'),
        '<' => Some('>'),
        _ => unicode_bracket_close(delim_char),
    };
    if let Some(close_char) = bracket_close {
        let repeat_count = count_repeated_bracket(rest, delim_char);
        if repeat_count > 1 {
            let open_str: String = std::iter::repeat_n(delim_char, repeat_count).collect();
            let close_str: String = std::iter::repeat_n(close_char, repeat_count).collect();
            return read_multi_bracketed(rest, &open_str, &close_str, escape_backslash, is_qq);
        }
        return read_bracketed(rest, delim_char, close_char, escape_backslash);
    }
    // Non-bracket delimiter
    let after_open = &rest[delim_char.len_utf8()..];
    let end = if let Some(flags) = interpolation {
        interpolating_content_end(after_open, delim_char, &|rest| {
            flags.interpolation_end(rest)
        })
    } else if escape_backslash {
        find_unescaped(after_open, delim_char)
    } else {
        after_open.find(delim_char)
    }
    .ok_or_else(|| PError::expected("closing Q delimiter"))?;
    let content = &after_open[..end];
    let after = &after_open[end + delim_char.len_utf8()..];
    Ok((after, content))
}

/// Whether `c` closes a bracket pair: never a quote's opening delimiter
/// (rakudo: "Use of a closing delimiter for an opener is reserved"), so a
/// `Q` or `q` followed by one is the bare name (`@o.push(Q)`, #20655).
// Cost: O(1).
pub fn is_closing_bracket(c: char) -> bool {
    matches!(c, ')' | ']' | '}' | '>' | '\u{00BB}')
}

pub fn quote_delimiters(input: &str) -> Option<(char, char)> {
    let rest = input.trim_start();
    let open = rest.chars().next()?;
    let close = match open {
        '{' => '}',
        '[' => ']',
        '(' => ')',
        '<' => '>',
        _ => unicode_bracket_close(open).unwrap_or(open),
    };
    Some((open, close))
}

/// Find the position of the first unescaped occurrence of `delim` in `s`.
/// A `\` before the delimiter prevents it from matching.
pub fn find_unescaped(s: &str, delim: char) -> Option<usize> {
    let mut chars = s.char_indices();
    while let Some((i, ch)) = chars.next() {
        if ch == delim {
            return Some(i);
        }
        if ch == '\\' {
            chars.next(); // skip escaped character
        }
    }
    None
}

/// The end of an interpolating quote's content: the first unescaped `delim`
/// outside an interpolation (`qq|{$_ || ''}|`, `qq/$a.b(/a/)/`, `qq/$//`), as
/// rakudo, which parses each interpolation in place, finds it. `atom` reads one
/// interpolation and answers what follows it. A text no such `delim` ends takes
/// the first unescaped one.
// Cost: O(n), n = the bytes of the content, plus one read of each interpolation
// it holds.
pub fn interpolating_content_end<'a>(
    s: &'a str,
    delim: char,
    atom: &dyn Fn(&'a str) -> Option<&'a str>,
) -> Option<usize> {
    let naive = find_unescaped(s, delim)?;
    if !s[..naive].contains(['$', '@', '%', '&', '{']) {
        return Some(naive);
    }
    let mut rest = s;
    while let Some(ch) = rest.chars().next() {
        if ch == delim {
            return Some(s.len() - rest.len());
        }
        rest = match ch {
            '\\' => {
                let escaped = &rest[1..];
                &escaped[escaped.chars().next().map_or(0, char::len_utf8)..]
            }
            '$' | '@' | '%' | '&' | '{' => atom(rest)
                .filter(|after| after.len() < rest.len())
                .unwrap_or(&rest[1..]),
            _ => &rest[ch.len_utf8()..],
        };
    }
    Some(naive)
}

/// Process escape sequences in q-string content for a given delimiter.
/// Only `\\` → `\` and `\<delim>` → `<delim>` are recognized.
pub fn process_q_escapes(content: &str, delim: char) -> String {
    let mut result = String::new();
    let mut chars = content.chars();
    while let Some(ch) = chars.next() {
        if ch == '\\' {
            if let Some(next) = chars.next() {
                if next == '\\' || next == delim {
                    result.push(next);
                } else {
                    result.push('\\');
                    result.push(next);
                }
            } else {
                result.push('\\');
            }
        } else {
            result.push(ch);
        }
    }
    result
}

/// Build a string-literal `Value` from source text, NFC-normalized.
///
/// Raku's `Str` is NFG, so a literal written in the source is normalized when
/// the program is compiled: a file containing U+2126 OHM SIGN yields a string
/// that `eq`s `"\x[03A9]"` and encodes to two UTF-8 bytes. mutsu already
/// normalized the buffer around an *escape* (`\x[2126]`, `\x[0041,0300]`) and,
/// since `news/2026-08/decoded-strings-are-nfc.md`, `.decode` output — but raw
/// non-ASCII text in the source went through untouched.
///
/// Cro's own test suite writes `'ΩΩ'` with U+2126 and compares it against a
/// percent-decoded query key, so `*.query-value('ΩΩ')` never matched.
///
/// The `is_nfc_quick` gate inside makes this free for ASCII, which every hot
/// literal is.
///
/// A literal `U+10FFFD` — written raw in the source or spelled `\x[10FFFD]`,
/// `\c[...]` — is escaped as the doubled marker here, once for every piece
/// of a literal, so it is not read as a utf8-c8 synthetic (ADR-17800). The
/// escapes therefore push the raw codepoint.
// Cost: O(n), n = bytes of `s` (no copy for ASCII or text without the marker).
pub fn literal_str(s: impl Into<String>) -> crate::ast::Literal {
    crate::ast::Literal::str(crate::grapheme_break::escape_literal_marker_owned(
        crate::ucd::normalize::nfc(s.into()),
    ))
}
