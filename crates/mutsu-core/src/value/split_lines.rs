//! Splitting a string into lines (`.lines`, a Supply's `.lines`). Pure, so it
//! lives in `value` (#10779); `builtins` re-exports it.
//!
//! A line of a string ends at any Unicode line break, as in Rakudo: `\n`,
//! `\r\n`, `\r`, VT, FF, NEL, LINE SEPARATOR and PARAGRAPH SEPARATOR. The lines
//! of a *file* end at its handle's `:nl-in` instead and are not split here.

/// The byte length of the line break `text` starts with, 0 when it starts with
/// none. `\r\n` is one break.
// Cost: O(1).
fn line_break_len(bytes: &[u8]) -> usize {
    match bytes {
        [b'\r', b'\n', ..] => 2,
        [b'\n' | b'\r' | 0x0B | 0x0C, ..] => 1,
        // NEL (U+0085).
        [0xC2, 0x85, ..] => 2,
        // LINE SEPARATOR (U+2028), PARAGRAPH SEPARATOR (U+2029).
        [0xE2, 0x80, 0xA8 | 0xA9, ..] => 3,
        _ => 0,
    }
}

/// The next line break of `text` at or after byte `from`: where it starts and
/// how many bytes it takes.
// Cost: O(b), b = bytes up to the break (the rest of `text` without one).
pub fn next_line_break(text: &str, from: usize) -> Option<(usize, usize)> {
    let bytes = text.as_bytes();
    let mut at = from;
    loop {
        at += bytes[at..]
            .iter()
            .position(|b| matches!(b, 0x0A..=0x0D | 0xC2 | 0xE2))?;
        match line_break_len(&bytes[at..]) {
            0 => at += 1,
            len => return Some((at, len)),
        }
    }
}

/// `text` without the one line break it ends in, if it ends in one.
// Cost: O(1).
pub fn without_final_line_break(text: &str) -> &str {
    let bytes = text.as_bytes();
    let len = [3, 2, 1]
        .into_iter()
        .filter(|&len| len <= bytes.len())
        .find(|&len| line_break_len(&bytes[bytes.len() - len..]) == len)
        .unwrap_or(0);
    &text[..text.len() - len]
}

/// Every line of `input`, with (`chomp`) or without its separator stripped.
///
/// Cost: O(n + k), n = bytes of `input`, k = lines.
pub fn split_lines_with_chomp(input: &str, chomp: bool) -> Vec<String> {
    let mut lines = Vec::new();
    let mut start = 0usize;
    while let Some((at, len)) = next_line_break(input, start) {
        let end = if chomp { at } else { at + len };
        lines.push(input[start..end].to_string());
        start = at + len;
    }
    if start < input.len() {
        lines.push(input[start..].to_string());
    }
    lines
}

#[cfg(test)]
mod tests {
    use super::{split_lines_with_chomp, without_final_line_break};

    #[test]
    fn every_unicode_line_break_ends_a_line() {
        let text = "a\u{85}b\u{2028}c\u{2029}d\u{B}e\u{C}f\rg\r\nh\ni";
        assert_eq!(split_lines_with_chomp(text, true).concat(), "abcdefghi");
        assert_eq!(split_lines_with_chomp(text, false).concat(), text);
        // The lead bytes of a break also begin other characters.
        assert_eq!(split_lines_with_chomp("\u{A9}\u{20AC}", true).len(), 1);
    }

    #[test]
    fn only_one_final_break_is_dropped() {
        for text in ["a\n", "a\r\n", "a\r", "a\u{85}", "a\u{2028}", "a", "a\u{B}"] {
            assert_eq!(without_final_line_break(text), "a");
        }
        assert_eq!(without_final_line_break("a\n\n"), "a\n");
        assert_eq!(without_final_line_break(""), "");
        assert_eq!(without_final_line_break("\u{A9}"), "\u{A9}");
    }
}
