use crate::value::{RuntimeError, Value, ValueView};

/// `text` as its lines, each split into the line and the break it ends in.
// Cost: O(n), n = bytes of `text`.
fn lines_and_breaks(text: &str) -> Vec<(&str, &str)> {
    let mut lines = Vec::new();
    let mut start = 0;
    while let Some((at, len)) = crate::value::split_lines::next_line_break(text, start) {
        lines.push((&text[start..at], &text[at..at + len]));
        start = at + len;
    }
    if start < text.len() {
        lines.push((&text[start..], ""));
    }
    lines
}

/// `s` with each of its lines widened or narrowed by `arg` columns (`*` removes
/// the common indent), and the warning of an outdent past the shortest indent.
// Cost: O(n + L * s), n = chars of `s`, L = lines, s = |steps| (each line is
// rebuilt once; only the leading whitespace is scanned for width).
pub(crate) fn str_indent(s: &str, arg: &Value) -> Result<(String, Option<String>), RuntimeError> {
    const TABSTOP: usize = 8;

    let lines = lines_and_breaks(s);
    let shortest_indent = || {
        lines
            .iter()
            .filter(|(line, _)| !line.is_empty())
            .map(|(line, _)| visual_indent_width(line, TABSTOP))
            .min()
            .unwrap_or(0)
    };
    let steps = if matches!(arg.view(), ValueView::Whatever) {
        -(shortest_indent() as i64)
    } else {
        crate::builtins::method_table::scalars::str_numeric::int_argument(arg).unwrap_or_else(
            || {
                Err(
                    crate::runtime::methods_signature_errors::builtin_method_no_match(
                        &Value::str_from(s),
                        "indent",
                        std::slice::from_ref(arg),
                    ),
                )
            },
        )?
    };
    if steps == 0 {
        return Ok((s.to_string(), None));
    }

    let mut warning = None;
    if steps < 0 {
        let shortest = shortest_indent();
        if steps.unsigned_abs() > shortest as u64 {
            warning = Some(format!(
                "Asked to remove {} spaces, but the shortest indent is {} spaces",
                steps.unsigned_abs(),
                shortest
            ));
        }
    }

    let mut result = String::with_capacity(s.len());
    for (line, line_break) in &lines {
        if line.is_empty() {
            // An empty line stays empty.
        } else if steps > 0 {
            let blank_before_break = !line_break.is_empty();
            result.push_str(&indent_line_positive(
                line,
                steps as usize,
                TABSTOP,
                blank_before_break,
            )?);
        } else {
            result.push_str(&indent_line_negative(line, steps.saturating_neg(), TABSTOP));
        }
        result.push_str(line_break);
    }
    Ok((result, warning))
}

/// Calculate the visual width of the leading whitespace of a line.
fn visual_indent_width(line: &str, tabstop: usize) -> usize {
    let mut width = 0;
    for ch in line.chars() {
        if ch == '\t' {
            // Tab advances to next tabstop
            width = (width / tabstop + 1) * tabstop;
        } else if ch == ' ' || is_unicode_space(ch) {
            width += 1;
        } else {
            break;
        }
    }
    width
}

/// Check if a character is a Unicode space (non-ASCII whitespace used for indentation).
fn is_unicode_space(ch: char) -> bool {
    ch != ' ' && ch != '\t' && ch.is_whitespace() && ch != '\n' && ch != '\r'
}

/// `n` copies of `ch`, built by the shared repeat primitive so the grapheme
/// cap and its error come from one place.
fn pad(ch: char, n: usize) -> Result<String, RuntimeError> {
    let mut buf = [0u8; 4];
    Ok(
        crate::builtins::str_prim::repeat(&Value::str(ch.encode_utf8(&mut buf).to_string()), n)?
            .to_string_value(),
    )
}

/// Indent a line by `steps` columns. White space that is all one character is
/// continued with that character, tabs as far as whole tab stops go; after
/// anything else come spaces, as they do on a line of nothing but white space
/// that a line break follows (`before_break`).
// Cost: O(n + s), n = chars of the line, s = steps.
fn indent_line_positive(
    line: &str,
    steps: usize,
    tabstop: usize,
    before_break: bool,
) -> Result<String, RuntimeError> {
    let rest = line.trim_start_matches(|c| c == ' ' || c == '\t' || is_unicode_space(c));
    let leading = &line[..line.len() - rest.len()];
    let mut kinds = leading.chars();
    let uniform = kinds
        .next()
        .filter(|&first| kinds.all(|c| c == first) && !(rest.is_empty() && before_break));
    let added = match uniform {
        Some('\t') => pad('\t', steps / tabstop)? + &pad(' ', steps % tabstop)?,
        Some(space) => pad(space, steps)?,
        None => pad(' ', steps)?,
    };
    Ok(format!("{leading}{added}{rest}"))
}

/// Outdent a line by removing `de_indent` visual columns of whitespace from the left.
/// Follows Rakudo's algorithm: work from left, remove chars, then coalesce spaces into
/// adjacent tabs when not tabstop-aligned.
fn indent_line_negative(line: &str, de_indent: i64, tabstop: usize) -> String {
    let de_indent = de_indent as usize;

    // Collect leading whitespace chars with their visual widths
    let mut indent_chars: Vec<(char, usize)> = Vec::new();
    let mut indent_size = 0usize;
    let mut byte_offset = 0;
    for ch in line.chars() {
        if ch == '\t' {
            let width = tabstop - (indent_size % tabstop);
            indent_chars.push((ch, width));
            indent_size += width;
            byte_offset += ch.len_utf8();
        } else if ch == ' ' || is_unicode_space(ch) {
            indent_chars.push((ch, 1));
            indent_size += 1;
            byte_offset += ch.len_utf8();
        } else {
            break;
        }
    }
    let rest = &line[byte_offset..];

    // Work forwards from the left, removing chars
    let mut pos = 0usize;
    let mut idx = 0;
    while idx < indent_chars.len() && pos < de_indent {
        let (ch, _width) = indent_chars[idx];
        if ch == '\t' {
            // Tab: snap pos to previous tabstop, then advance by tabstop
            pos -= pos % tabstop;
            pos += tabstop;
        } else {
            pos += 1;
        }
        idx += 1;
    }

    // Coalesce: if pos is not tabstop-aligned, look ahead for a tab
    // within the next (tabstop - pos%tabstop) chars and absorb it
    if idx < indent_chars.len() && !pos.is_multiple_of(tabstop) {
        let check_count = tabstop - (pos % tabstop);
        let look_end = (idx + check_count).min(indent_chars.len());
        // Find the first tab in the look-ahead range
        let tab_offset = indent_chars[idx..look_end]
            .iter()
            .position(|(ch, _)| *ch == '\t');
        if let Some(offset) = tab_offset {
            // Remove everything from idx to idx+offset (inclusive)
            idx += offset + 1;
            pos -= pos % tabstop;
            pos += tabstop;
        }
    }

    // Build result: remaining indent chars + overshoot spaces + rest
    let mut result = String::new();
    for (ch, _) in indent_chars.iter().skip(idx) {
        result.push(*ch);
    }
    if pos > de_indent {
        result.push_str(&" ".repeat(pos - de_indent));
    }
    result.push_str(rest);
    result
}
