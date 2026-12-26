use crate::parser::parse_result::PError;

/// Process an escape sequence starting at `rest` (which begins with `\`).
/// `extra_escapes` lists additional simple single-char escapes (e.g., `'"'`, `'{'`).
/// Returns `Ok(Some((remaining_input, true)))` if a continuation-style escape was handled
/// (caller should `continue`), or `Ok(Some((remaining_input, false)))` for simple escapes
/// (caller should advance past `\c`), or `Ok(None)` if the escape char is unknown (caller
/// pushes `\` + char and advances).
/// Returns `Err` for a malformed escape sequence, which is a compile-time error.
// Cost: O(n), n = length of `current` and the escape: a combining character
// normalizes what precedes it.
pub fn process_escape_sequence<'a>(
    rest: &'a str,
    current: &mut String,
    extra_escapes: &[char],
) -> Result<Option<(&'a str, bool)>, PError> {
    let Some(after_backslash) = rest.strip_prefix('\\') else {
        return Ok(None);
    };
    let Some(c) = after_backslash.chars().next() else {
        return Ok(None);
    };
    let after_escape = &after_backslash[c.len_utf8()..];
    match c {
        'n' => current.push_str(crate::parser::stmt::simple::quoted_newline()),
        't' => current.push('\t'),
        'r' => current.push('\r'),
        'b' => current.push('\u{0008}'),
        'a' => current.push('\u{0007}'),
        'e' => current.push('\u{001B}'),
        'f' => current.push('\u{000C}'),
        '0' => current.push('\0'),
        '\\' => current.push('\\'),
        '$' => current.push('$'),
        '@' => current.push('@'),
        '%' => current.push('%'),
        '&' => current.push('&'),
        '"' => current.push('"'),
        '\'' => current.push('\''),
        ' ' => current.push(' '),
        'x' | 'o' | 'c' => {
            let escape = crate::char_escape::read(c, after_escape)
                .and_then(|escape| Ok((escape.text()?, escape.len)));
            let (text, len) = escape
                .map_err(|error| super::helpers::char_escape_perror(&error, after_backslash))?;
            current.push_str(&text);
            // A combining character composes with what precedes it
            // (`"a\c[COMBINING DIAERESIS]"` is `ä`).
            if !text.is_ascii() {
                use unicode_normalization::UnicodeNormalization;
                *current = current.nfc().collect();
            }
            return Ok(Some((&after_escape[len..], true)));
        }
        // \1 through \9 is no longer valid in Raku
        '1'..='9' => {
            return Err(super::helpers::unrecognized_backslash_perror(c).or_at(after_backslash));
        }
        _ => {
            if extra_escapes.contains(&c) {
                current.push(c);
            } else if !crate::parser::helpers::is_raku_identifier_continue(c) {
                // Non-word characters (`½` and `³` too) after \ produce themselves in Raku
                current.push(c);
            } else {
                return Ok(None);
            }
        }
    }
    Ok(Some((after_escape, false)))
}
