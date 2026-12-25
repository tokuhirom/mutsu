//! The width of the white space a line starts with, and taking some of it
//! away: what `.indent(-n)` and an indented heredoc both do.

/// How many columns apart the tab stops are (`$?TABSTOP`).
pub const TABSTOP: usize = 8;

/// Calculate the visual width of the leading whitespace of a line.
// Cost: O(w), w = length of the leading whitespace.
pub fn visual_indent_width(line: &str, tabstop: usize) -> usize {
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
pub fn is_unicode_space(ch: char) -> bool {
    ch != ' ' && ch != '\t' && ch.is_whitespace() && ch != '\n' && ch != '\r'
}

/// Outdent a line by removing `de_indent` visual columns of whitespace from the left.
/// Follows Rakudo's algorithm: work from left, remove chars, then coalesce spaces into
/// adjacent tabs when not tabstop-aligned.
// Cost: O(n), n = length of the line.
pub fn indent_line_negative(line: &str, de_indent: usize, tabstop: usize) -> String {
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
