//! tr/// escape helpers and adverb parsing.

use crate::parser::parse_result::PError;
use crate::parser::primary::string::unrecognized_backslash_perror;

/// Process escape sequences in a tr/// from/to string.
/// Handles \n, \t, \r, \x.., \o.., \\, etc. A backslash before any other
/// word character (`\d`) is an error, as in a string. `source` is the text
/// from `raw` on.
// Cost: O(n), n = length of the half.
pub(super) fn process_trans_escapes(raw: &str, source: &str) -> Result<String, PError> {
    let mut result = String::new();
    let mut rest = raw;
    while !rest.is_empty() {
        if rest.starts_with('\\') && rest.len() >= 2 {
            match crate::parser::primary::string::process_escape_sequence(rest, &mut result, &[]) {
                Ok(Some((remaining, _))) => {
                    rest = remaining;
                }
                Err(error) => return Err(error),
                Ok(None) => {
                    if let Some(letter) = rest[1..].chars().next()
                        && (letter.is_alphanumeric() || letter == '_')
                    {
                        return Err(unrecognized_backslash_perror(letter)
                            .or_at(&source[raw.len() - rest.len() + 1..]));
                    }
                    // Unknown escape: keep as-is
                    result.push('\\');
                    rest = &rest[1..];
                }
            }
        } else {
            let ch = rest.chars().next().unwrap();
            result.push(ch);
            rest = &rest[ch.len_utf8()..];
        }
    }
    Ok(result)
}

/// What comes before a position in one half of a `tr`.
#[derive(Clone, Copy, PartialEq)]
enum BeforeTrans {
    /// Nothing, or a range.
    Nothing,
    Char,
    /// The `..` of a range.
    Dots,
}

/// Refuse a range that lacks an end (`tr/../x/`, `tr/a../x/`) and Perl's range
/// `tr/a-b/x-y/`. A `-` that comes last or after a range is itself, and spaces
/// do not count. `source` is the text from `raw` on.
// Cost: O(n), n = length of the half.
pub(super) fn check_ranges(raw: &str, source: &str) -> Result<(), PError> {
    let mut before = BeforeTrans::Nothing;
    let mut rest = raw;
    while let Some(c) = rest.chars().next() {
        let after = &rest[c.len_utf8()..];
        if c.is_whitespace() {
            rest = after;
            continue;
        }
        if let Some(range_end) = rest.strip_prefix("..") {
            let missing = if before != BeforeTrans::Char {
                Some("start character on the left")
            } else if matches!(range_end.trim_start(), end if end.is_empty() || end.starts_with(".."))
            {
                Some("stop character on the right")
            } else {
                None
            };
            if let Some(missing) = missing {
                let at = &source[raw.len() - range_end.len()..];
                return Err(PError::comp_adhoc_at(
                    format!("Range missing {missing}"),
                    at,
                ));
            }
            before = BeforeTrans::Dots;
            rest = range_end;
            continue;
        }
        if c == '-'
            && before != BeforeTrans::Nothing
            && let Some(last) = after.trim_start().chars().next()
        {
            let end = after.trim_start().len() - last.len_utf8();
            return Err(PError::obsolete_at(
                "- as character range",
                ".. (or \\- if you mean a literal hyphen)",
                &source[raw.len() - end..],
            ));
        }
        rest = if c == '\\' {
            match crate::parser::primary::string::process_escape_sequence(
                rest,
                &mut String::new(),
                &[],
            ) {
                Ok(Some((remaining, _))) => remaining,
                _ => &after[after.chars().next().map_or(0, char::len_utf8)..],
            }
        } else {
            after
        };
        before = match before {
            BeforeTrans::Dots => BeforeTrans::Nothing,
            _ => BeforeTrans::Char,
        };
    }
    Ok(())
}

/// The adverbs and the opening delimiter of a `tr` / `TR`.
pub(super) struct TransHead<'a> {
    /// What follows the opening delimiter.
    pub(super) rest: &'a str,
    pub(super) open: char,
    pub(super) close: char,
    pub(super) is_paired: bool,
    pub(super) delete: bool,
    pub(super) complement: bool,
    pub(super) squash: bool,
    /// The adverbs as written, in order.
    pub(super) adverbs: Vec<String>,
}

/// Parse tr/TR adverbs and the opening delimiter.
pub(super) fn parse_trans_adverbs(input: &str) -> Option<TransHead<'_>> {
    let mut rest = input;
    let mut written = Vec::new();
    let mut delete = false;
    let mut complement = false;
    let mut squash = false;

    loop {
        // Raku allows whitespace between `tr`/`TR` and its adverbs
        // (`tr :d/b//`), and between consecutive adverbs.
        let after_colon = match rest.strip_prefix(':') {
            Some(r) => r,
            None => match super::adverbs::skip_ws_before_adverb(rest) {
                Some(after_ws) => {
                    rest = after_ws;
                    &rest[1..]
                }
                None => break,
            },
        };
        let name_len = after_colon
            .find(|c: char| !(c.is_ascii_alphanumeric() || c == '_' || c == '-'))
            .unwrap_or(after_colon.len());
        if name_len == 0 {
            return None;
        }
        let name = &after_colon[..name_len];
        match name {
            "d" | "delete" => delete = true,
            "c" | "complement" => complement = true,
            "s" | "squash" => squash = true,
            _ => {}
        }
        written.push(name.to_string());
        rest = &after_colon[name_len..];
    }

    let name_end = rest;
    rest = rest.trim_start();
    let spaced = rest.len() < name_end.len();
    let open_ch = rest.chars().next()?;
    // `(` directly after `tr`/`TR` (or its adverbs) is call syntax, never a
    // delimiter — Raku requires whitespace before a paren delimiter.
    if open_ch.is_alphanumeric()
        || open_ch == '_'
        || (!spaced
            && (open_ch == '(' || crate::parser::helpers::delim_is_identifier_continuation(rest)))
        || crate::parser::primary::string::is_closing_bracket(open_ch)
    {
        return None;
    }
    let (close_ch, is_paired) = super::scan::regex_delim_close(open_ch);
    let after_open = &rest[open_ch.len_utf8()..];
    Some(TransHead {
        rest: after_open,
        open: open_ch,
        close: close_ch,
        is_paired,
        delete,
        complement,
        squash,
        adverbs: written,
    })
}

/// The byte offset of the unescaped `close` that ends one half of a
/// transliteration (`tr/FROM/TO/`), if any. A backslash escapes the next
/// character; the delimiter may be any character, a multi-byte bracket
/// (`tr«a»«b»`) included.
// Cost: O(n), n = the length of `r`.
pub(super) fn trans_half_end(r: &str, close: char) -> Option<usize> {
    let mut chars = r.char_indices();
    while let Some((i, c)) = chars.next() {
        if c == close {
            return Some(i);
        }
        if c == '\\' {
            chars.next();
        }
    }
    None
}
