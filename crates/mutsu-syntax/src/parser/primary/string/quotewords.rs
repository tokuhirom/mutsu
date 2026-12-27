use super::*;
use crate::ast::Expr;
use crate::ast::parsed::WordItem;
use crate::parser::parse_result::PError;

use super::helpers::literal_str;
pub fn parse_quotewords_items(
    content: &str,
    flags: &crate::parser::primary::quote_adverbs::QuoteFlags,
) -> Result<Vec<WordItem>, PError> {
    let mut items = Vec::new();
    let mut rest = content;
    loop {
        rest = trim_quotewords_ws_and_comments(rest)?;
        if rest.is_empty() {
            break;
        }
        if let Some((next, quoted)) = parse_quotewords_quoted_atom(rest)? {
            items.push(WordItem::Expr(if flags.val {
                crate::rakuast::quoted_word_val(quoted)
            } else {
                quoted
            }));
            rest = next;
            continue;
        }

        // A colonpair is a word of its own, also where it touches one
        // (`qww{a:b<c>:d}`).
        if (flags.val || !crate::parser::primary::container::starts_radix_word(rest))
            && let Some((len, pair)) = crate::parser::primary::container::colonpair_word(rest)?
        {
            items.extend(pair);
            rest = &rest[len..];
            continue;
        }
        let atom_len = find_quotewords_atom_end(rest, flags);
        if atom_len == 0 {
            return Err(crate::parser::primary::container::unclosed_word_quote(rest));
        }
        let (atom, next) = rest.split_at(atom_len);
        let atom_expr =
            crate::parser::primary::quote_adverbs::process_content_with_flags(atom, flags)
                .map_err(|error| error.within(content, atom))?;
        items.push(WordItem::Atom {
            string: atom_expr,
            allomorphic: flags.val,
        });
        rest = next;
    }
    Ok(items)
}

pub fn trim_quotewords_ws_and_comments(mut input: &str) -> Result<&str, PError> {
    loop {
        let trimmed = input.trim_start_matches(crate::parser::helpers::is_word_space);
        if trimmed.len() != input.len() {
            input = trimmed;
            continue;
        }
        if let Some(after) = input.strip_prefix("#`") {
            input = skip_quotewords_embedded_comment(after)
                .ok_or_else(|| PError::expected("Opening bracket required for #` comment"))?;
            continue;
        }
        if let Some(after) = input.strip_prefix('#') {
            let end = after.find('\n').unwrap_or(after.len());
            input = &after[end..];
            continue;
        }
        return Ok(input);
    }
}

pub fn skip_quotewords_embedded_comment(input: &str) -> Option<&str> {
    let mut chars = input.chars();
    let open = chars.next()?;
    let close = unicode_bracket_close(open)?;
    let mut count = 1usize;
    let mut rest = chars.as_str();
    while rest.starts_with(open) {
        count += 1;
        rest = &rest[open.len_utf8()..];
    }
    let close_seq: String = std::iter::repeat_n(close, count).collect();
    let open_seq: String = std::iter::repeat_n(open, count).collect();
    if count == 1 {
        let mut depth = 1i32;
        let mut scan = rest;
        while !scan.is_empty() {
            let ch = scan.chars().next().unwrap();
            if ch == open {
                depth += 1;
            } else if ch == close {
                depth -= 1;
                if depth == 0 {
                    return Some(&scan[ch.len_utf8()..]);
                }
            }
            scan = &scan[ch.len_utf8()..];
        }
        None
    } else {
        let mut depth = 1i32;
        let mut scan = rest;
        while !scan.is_empty() {
            if scan.starts_with(&close_seq) {
                depth -= 1;
                if depth == 0 {
                    return Some(&scan[close_seq.len()..]);
                }
                scan = &scan[close_seq.len()..];
            } else if scan.starts_with(&open_seq) {
                depth += 1;
                scan = &scan[open_seq.len()..];
            } else {
                let ch = scan.chars().next().unwrap();
                scan = &scan[ch.len_utf8()..];
            }
        }
        None
    }
}

pub fn parse_quotewords_quoted_atom(input: &str) -> Result<Option<(&str, Expr)>, PError> {
    if let Ok((rest, expr)) = single_quoted_string(input) {
        return Ok(Some((rest, expr)));
    }
    if let Some((rest, expr)) = parse_quotewords_unicode_quoted_atom(input) {
        return Ok(Some((rest, expr)));
    }
    match double_quoted_string(input) {
        Ok(read) => Ok(Some(read)),
        // `«a "\d"»`: the string is one, with a mistake in it.
        Err(error) if error.is_fatal() => Err(error),
        Err(_) => Ok(None),
    }
}

pub fn find_quotewords_atom_end(
    input: &str,
    flags: &crate::parser::primary::quote_adverbs::QuoteFlags,
) -> usize {
    let mut escaped = false;
    // An interpolation belongs to its word, blanks and quotes in it included.
    let mut interpolated = 0;
    for (idx, ch) in input.char_indices() {
        if idx < interpolated {
            continue;
        }
        // `qqww<a\"b>`: an escaped character is text of the word.
        if std::mem::take(&mut escaped) {
            continue;
        }
        if ch == '\\' {
            escaped = !input[idx + 1..].starts_with(crate::parser::helpers::is_word_space);
            continue;
        }
        if let Some(after) = flags.word_interpolation_end(&input[idx..]) {
            interpolated = input.len() - after.len();
            continue;
        }
        if idx > 0
            && ch == ':'
            && (flags.val || !crate::parser::primary::container::starts_radix_word(&input[idx..]))
            && crate::parser::primary::container::starts_colonpair_word(&input[idx..])
        {
            return idx;
        }
        if crate::parser::helpers::is_word_space(ch)
            || matches!(
                ch,
                '#' | '"' | '\'' | '“' | '”' | '„' | '‘' | '’' | '‚' | '｢'
            )
        {
            return idx;
        }
    }
    input.len()
}

pub fn parse_quotewords_unicode_quoted_atom(input: &str) -> Option<(&str, Expr)> {
    let first = input.chars().next()?;
    match first {
        '‘' | '’' | '‚' => parse_quotewords_single_quote_atom(input),
        '“' | '”' | '„' => {
            let (rest, content) = parse_quotewords_quote_span(input, &['“', '”'])?;
            Some((rest, interpolate_string_content(content).ok()?))
        }
        '｢' => corner_bracket_string(input).ok(),
        _ => None,
    }
}

pub fn parse_quotewords_single_quote_atom(input: &str) -> Option<(&str, Expr)> {
    let (rest, content) = parse_quotewords_quote_span(input, &['‘', '’'])?;
    Some((rest, Expr::Literal(literal_str(content.to_string()))))
}

pub fn parse_quotewords_quote_span<'a>(
    input: &'a str,
    closers: &[char],
) -> Option<(&'a str, &'a str)> {
    let first = input.chars().next()?;
    let body = &input[first.len_utf8()..];
    for (idx, ch) in body.char_indices() {
        if closers.contains(&ch) {
            let rest = &body[idx + ch.len_utf8()..];
            return Some((rest, &body[..idx]));
        }
    }
    None
}

/// One piece of an interpolating `quotewords` text, as RakuAST segments it.
pub enum QuoteWordsPart {
    /// An unquoted run (words and the whitespace between them), interpolated
    /// as one `qq` string.
    Text(Expr),
    /// A quoted word (`"b c"`), a `QuoteWordsAtom` over its own string.
    Atom(Expr),
    /// A nested copy of the source delimiter, without its own brackets.
    Nested(String),
}

/// Split the raw text of an interpolating `quotewords` quote into the pieces
/// rakudo makes segments of: each quoted word on its own, every run between
/// them interpolated as one string.
// Cost: O(n), n = length of `content`.
pub fn quotewords_spelled_parts(
    content: &str,
    delimiter: Option<char>,
    interpolates: bool,
) -> Option<Vec<QuoteWordsPart>> {
    let cleaned = strip_quotewords_comments(content)?;
    let content = cleaned.as_str();
    let mut parts = Vec::new();
    let mut run_start = 0;
    let mut pos = 0;
    let flags = if interpolates {
        crate::parser::primary::quote_adverbs::QuoteFlags::qq_double()
    } else {
        crate::parser::primary::quote_adverbs::QuoteFlags::q_single()
    };
    let flush = |parts: &mut Vec<QuoteWordsPart>, from: usize, to: usize| -> Option<()> {
        if from < to {
            parts.push(QuoteWordsPart::Text(if interpolates {
                crate::parser::interpolate_qq_content(&content[from..to]).ok()?
            } else {
                Expr::Literal(crate::ast::Literal::str(content[from..to].to_string()))
            }));
        }
        Some(())
    };
    while pos < content.len() {
        let rest = &content[pos..];
        let delims = match delimiter {
            Some('<') => Some(("<<", ">>")),
            Some('«') => Some(("«", "»")),
            _ => None,
        };
        if let Some((open, close)) = delims
            && rest.starts_with(open)
        {
            let body = &rest[open.len()..];
            let end = crate::parser::primary::container::find_quote_word_close(body, open, close)?;
            flush(&mut parts, run_start, pos + open.len())?;
            parts.push(QuoteWordsPart::Nested(body[..end].to_string()));
            pos += open.len() + end;
            run_start = pos;
            continue;
        }
        // A colonpair word (`<< a :b<c> d >>`) is an atom of its own, as in
        // rakudo's tree (`QuoteWordsAtom(ColonPair::Value)`).
        if rest.starts_with(':')
            && content[..pos]
                .chars()
                .next_back()
                .is_none_or(crate::parser::helpers::is_word_space)
            && let Some((len, pair)) = colonpair_atom(rest)
        {
            flush(&mut parts, run_start, pos)?;
            parts.push(QuoteWordsPart::Atom(pair));
            pos += len;
            run_start = pos;
            continue;
        }
        if let Some((next, quoted)) = parse_quotewords_quoted_atom(rest).ok()? {
            flush(&mut parts, run_start, pos)?;
            parts.push(QuoteWordsPart::Atom(quoted));
            pos = content.len() - next.len();
            run_start = pos;
            continue;
        }
        let atom_len = find_quotewords_atom_end(rest, &flags);
        // Whitespace, or a quote character that opens no quoted word.
        let step = match atom_len {
            0 => rest.chars().next().map_or(1, char::len_utf8),
            n => n,
        };
        let step = if let Some((open, _)) = delims {
            rest[..step].find(open).unwrap_or(step)
        } else {
            step
        };
        pos += step.max(1);
    }
    flush(&mut parts, run_start, content.len())?;
    Some(parts)
}

/// The length and pair of a colonpair word at the start of `text`
/// (`:b<c>`, `:!b`, `:c("x y")`), when it ends at a blank or the end of the
/// text.
// Cost: O(n), n = length of the colonpair.
fn colonpair_atom(text: &str) -> Option<(usize, Expr)> {
    let (next, pair) = crate::parser::primary::colonpair_expr(text).ok()?;
    let len = text[..text.len() - next.len()].trim_end().len();
    let after = &text[len..];
    (len > 1 && (after.is_empty() || after.starts_with(crate::parser::helpers::is_word_space)))
        .then_some((len, pair))
}

/// Remove comments between quote-words while keeping quoted atoms verbatim.
/// Whitespace on either side remains in the source segment, matching Rakudo.
// Cost: O(n), n = length of the quote text.
fn strip_quotewords_comments(content: &str) -> Option<String> {
    let mut result = String::new();
    result.try_reserve(content.len()).ok()?;
    let mut rest = content;
    while !rest.is_empty() {
        if let Some((next, _)) = parse_quotewords_quoted_atom(rest).ok()? {
            let consumed = rest.len() - next.len();
            result.push_str(&rest[..consumed]);
            rest = next;
        } else if let Some(after) = rest.strip_prefix("#`") {
            rest = skip_quotewords_embedded_comment(after)?;
        } else if let Some(after) = rest.strip_prefix('#') {
            let end = after.find('\n').unwrap_or(after.len());
            rest = &after[end..];
        } else {
            // An escaped quote or `#` opens nothing.
            let escaped = usize::from(rest.starts_with('\\'));
            let len = rest.chars().take(1 + escaped).map(char::len_utf8).sum();
            let (text, after) = rest.split_at(len);
            result.push_str(text);
            rest = after;
        }
    }
    Some(result)
}
