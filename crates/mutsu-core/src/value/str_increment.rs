//! Raku string increment/decrement (S03 "Autoincrement precedence").
//!
//! Implements the "magical" string succ/pred that operates on the last
//! contiguous segment of alphanumeric characters, treating '.' as a
//! decimal separator (only the integer part before the first '.' is
//! affected).
//!
//! The characters it steps through are Rakudo's: see `DIGIT_RANGES` and
//! `LETTER_RANGES`.

/// The ranges a carry leaves by their second character (`9` -> `10`), as Rakudo
/// lists them: the decimal digits of each script and two pictograph pairs. Each
/// range is (start, end) inclusive, in code point order.
const DIGIT_RANGES: &[(char, char)] = &[
    ('0', '9'),
    ('\u{660}', '\u{669}'),
    ('\u{6F0}', '\u{6F9}'),
    ('\u{7C0}', '\u{7C9}'),
    ('\u{966}', '\u{96F}'),
    ('\u{9E6}', '\u{9EF}'),
    ('\u{A66}', '\u{A6F}'),
    ('\u{AE6}', '\u{AEF}'),
    ('\u{B66}', '\u{B6F}'),
    ('\u{BE6}', '\u{BEF}'),
    ('\u{C66}', '\u{C6F}'),
    ('\u{CE6}', '\u{CEF}'),
    ('\u{D66}', '\u{D6F}'),
    ('\u{DE6}', '\u{DEF}'),
    ('\u{E50}', '\u{E59}'),
    ('\u{ED0}', '\u{ED9}'),
    ('\u{F20}', '\u{F29}'),
    ('\u{1040}', '\u{1049}'),
    ('\u{1090}', '\u{1099}'),
    ('\u{17E0}', '\u{17E9}'),
    ('\u{1810}', '\u{1819}'),
    ('\u{1946}', '\u{194F}'),
    ('\u{19D0}', '\u{19D9}'),
    ('\u{1A80}', '\u{1A89}'),
    ('\u{1A90}', '\u{1A99}'),
    ('\u{1B50}', '\u{1B59}'),
    ('\u{1BB0}', '\u{1BB9}'),
    ('\u{1C40}', '\u{1C49}'),
    ('\u{2080}', '\u{2089}'),
    ('\u{A620}', '\u{A629}'),
    ('\u{A900}', '\u{A909}'),
    ('\u{A9D0}', '\u{A9D9}'),
    ('\u{A9F0}', '\u{A9F9}'),
    ('\u{AA50}', '\u{AA59}'),
    ('\u{ABF0}', '\u{ABF9}'),
    ('\u{FF10}', '\u{FF19}'),
    ('\u{1F37A}', '\u{1F37B}'),
    ('\u{1F42A}', '\u{1F42B}'),
];

/// The ranges a carry leaves by their first character (`Z` -> `AA`): letters,
/// Roman and enclosed numbers, block elements and die faces.
const LETTER_RANGES: &[(char, char)] = &[
    ('A', 'Z'),
    ('a', 'z'),
    ('\u{391}', '\u{3A9}'),
    ('\u{3B1}', '\u{3C9}'),
    ('\u{410}', '\u{42F}'),
    ('\u{430}', '\u{44F}'),
    ('\u{5D0}', '\u{5EA}'),
    ('\u{1C50}', '\u{1C59}'),
    ('\u{2160}', '\u{216B}'),
    ('\u{2170}', '\u{217B}'),
    ('\u{2460}', '\u{2473}'),
    ('\u{2474}', '\u{2487}'),
    ('\u{249C}', '\u{24B5}'),
    ('\u{2581}', '\u{2588}'),
    ('\u{2680}', '\u{2685}'),
    ('\u{2776}', '\u{277F}'),
];

/// The range of `ranges`, which are in code point order, that holds `ch`.
// Cost: O(log r), r = ranges.
fn find_range(ranges: &[(char, char)], ch: char) -> Option<(char, char)> {
    let after = ranges.partition_point(|&(start, _)| start <= ch);
    let range = *ranges.get(after.checked_sub(1)?)?;
    (ch <= range.1).then_some(range)
}

/// Find which magic range a character belongs to.
fn char_magic_range(ch: char) -> Option<(char, char)> {
    if !is_valid_range_member(ch) {
        return None;
    }
    find_range(LETTER_RANGES, ch).or_else(|| find_range(DIGIT_RANGES, ch))
}

/// Check if a character is in any magic range.
pub fn is_magic_char(ch: char) -> bool {
    char_magic_range(ch).is_some()
}

/// Whether a character inside a range takes part in it: Rakudo leaves out
/// U+03A2 (unassigned) and U+03C2 (the final sigma).
// Cost: O(1).
fn is_valid_range_member(ch: char) -> bool {
    !matches!(ch, '\u{3A2}' | '\u{3C2}')
}

/// Get the next valid character in a range, skipping gaps.
fn next_char_in_range(ch: char, end: char) -> Option<char> {
    let mut code = ch as u32 + 1;
    while code <= end as u32 {
        if let Some(next) = char::from_u32(code)
            && is_valid_range_member(next)
        {
            return Some(next);
        }
        code += 1;
    }
    None
}

/// Get the previous valid character in a range, skipping gaps.
fn prev_char_in_range(ch: char, start: char) -> Option<char> {
    if ch <= start {
        return None;
    }
    let mut code = ch as u32 - 1;
    while code >= start as u32 {
        if let Some(prev) = char::from_u32(code)
            && is_valid_range_member(prev)
        {
            return Some(prev);
        }
        if code == 0 {
            break;
        }
        code -= 1;
    }
    None
}

/// Check if a range is a digit range (needs '1' prefix on carry, not '0').
fn is_digit_range(ch: char) -> bool {
    find_range(DIGIT_RANGES, ch).is_some()
}

/// Get the carry prefix character for a given range.
fn carry_prefix(ch: char) -> char {
    if let Some((start, _)) = char_magic_range(ch) {
        if is_digit_range(ch) {
            // For digit ranges, carry prefix is start + 1 (e.g. '1' not '0')
            char::from_u32(start as u32 + 1).unwrap_or(start)
        } else {
            start
        }
    } else {
        ch
    }
}

/// Increment a segment of magic characters with carry.
fn increment_segment(chars: &[char]) -> String {
    let mut result: Vec<char> = chars.to_vec();
    let mut carry = true;
    for ch in result.iter_mut().rev() {
        if !carry {
            break;
        }
        if let Some((start, end)) = char_magic_range(*ch) {
            if let Some(next) = next_char_in_range(*ch, end) {
                *ch = next;
                carry = false;
            } else {
                // Wrap around to start of range
                *ch = start;
            }
        } else {
            *ch = char::from_u32(*ch as u32 + 1).unwrap_or(*ch);
            carry = false;
        }
    }
    if carry {
        let prefix = carry_prefix(result[0]);
        result.insert(0, prefix);
    }
    result.into_iter().collect()
}

/// Decrement a segment of magic characters with borrow.
/// Returns None if decrement underflows (all chars at range minimum).
fn decrement_segment(chars: &[char]) -> Option<String> {
    let mut result: Vec<char> = chars.to_vec();
    let mut borrow = true;
    for ch in result.iter_mut().rev() {
        if !borrow {
            break;
        }
        if let Some((start, end)) = char_magic_range(*ch) {
            if let Some(prev) = prev_char_in_range(*ch, start) {
                *ch = prev;
                borrow = false;
            } else {
                // At range minimum: wrap around to end of range
                *ch = end;
                // borrow continues
            }
        } else {
            if let Some(prev) = char::from_u32((*ch as u32).wrapping_sub(1)) {
                *ch = prev;
            }
            borrow = false;
        }
    }
    if borrow {
        // All characters were at their range minimum — underflow
        None
    } else {
        Some(result.into_iter().collect())
    }
}

/// Find the run of magic characters a char slice ends with: a string that ends
/// in anything else (`"a/"`, `"a-b!"`) has nothing to increment.
/// Returns (start_index, end_index) inclusive, or None.
fn find_last_magic_segment(chars: &[char]) -> Option<(usize, usize)> {
    let run = chars
        .iter()
        .rev()
        .take_while(|c| is_magic_char(**c))
        .count();
    (run > 0).then(|| (chars.len() - run, chars.len() - 1))
}

/// Compute the successor of a string (Raku string increment).
pub fn string_succ(s: &str) -> String {
    if s.is_empty() {
        return String::new();
    }
    // Handle '.' as decimal separator
    if let Some(dot_pos) = s.find('.') {
        let integer_part = &s[..dot_pos];
        let fractional_part = &s[dot_pos..];
        let incremented = string_succ(integer_part);
        return format!("{}{}", incremented, fractional_part);
    }
    let chars: Vec<char> = s.chars().collect();
    if let Some((seg_start, seg_end)) = find_last_magic_segment(&chars) {
        let segment = &chars[seg_start..=seg_end];
        let incremented = increment_segment(segment);
        let mut result = String::new();
        for &ch in &chars[..seg_start] {
            result.push(ch);
        }
        result.push_str(&incremented);
        for &ch in &chars[seg_end + 1..] {
            result.push(ch);
        }
        result
    } else {
        // No alphanumeric characters; return string unchanged (Raku behavior)
        s.to_string()
    }
}

/// Compute the predecessor of a string (Raku string decrement).
/// Returns None if the decrement would underflow (Failure in Raku).
pub fn string_pred_checked(s: &str) -> Option<String> {
    if s.is_empty() {
        return Some(String::new());
    }
    // Handle '.' as decimal separator
    if let Some(dot_pos) = s.find('.') {
        let integer_part = &s[..dot_pos];
        let fractional_part = &s[dot_pos..];
        let decremented = string_pred_checked(integer_part)?;
        return Some(format!("{}{}", decremented, fractional_part));
    }
    let chars: Vec<char> = s.chars().collect();
    if chars.len() == 1 {
        let ch = chars[0];
        if let Some((start, _)) = char_magic_range(ch) {
            if ch == start {
                return None;
            }
            return prev_char_in_range(ch, start).map(|c| c.to_string());
        }
        // No alphanumeric character; return unchanged
        return Some(s.to_string());
    }
    if let Some((seg_start, seg_end)) = find_last_magic_segment(&chars) {
        let segment = &chars[seg_start..=seg_end];
        let decremented = decrement_segment(segment)?;
        let mut result = String::new();
        for &ch in &chars[..seg_start] {
            result.push(ch);
        }
        result.push_str(&decremented);
        for &ch in &chars[seg_end + 1..] {
            result.push(ch);
        }
        Some(result)
    } else {
        // No alphanumeric characters; return string unchanged
        Some(s.to_string())
    }
}

/// Compute the predecessor of a string.
/// Returns the original string unchanged if decrement underflows.
pub fn string_pred(s: &str) -> String {
    string_pred_checked(s).unwrap_or_else(|| s.to_string())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_basic_succ() {
        assert_eq!(string_succ("a"), "b");
        assert_eq!(string_succ("z"), "aa");
        assert_eq!(string_succ("Z"), "AA");
        assert_eq!(string_succ("9"), "10");
        assert_eq!(string_succ("zz"), "aaa");
    }

    #[test]
    fn test_dot_separator() {
        assert_eq!(string_succ("123.456"), "124.456");
        assert_eq!(string_pred("124.456"), "123.456");
    }

    #[test]
    fn test_path_increment() {
        assert_eq!(string_succ("/tmp/pix000.jpg"), "/tmp/pix001.jpg");
        assert_eq!(string_pred("/tmp/pix001.jpg"), "/tmp/pix000.jpg");
    }

    #[test]
    fn test_ebcdic_chars() {
        assert_eq!(string_succ("zi"), "zj");
        assert_eq!(string_pred("zj"), "zi");
        assert_eq!(string_succ("zr"), "zs");
        assert_eq!(string_pred("zs"), "zr");
    }

    #[test]
    fn test_decrement_failure() {
        assert!(string_pred_checked("A00").is_none());
        assert!(string_pred_checked("a0").is_none());
        assert!(string_pred_checked("aaa").is_none());
    }

    #[test]
    fn test_greek_sigma_skip() {
        // U+03A1 (Rho) should skip U+03A2 and go to U+03A3 (Sigma)
        assert_eq!(string_succ("\u{03A1}"), "\u{03A3}");
    }

    #[test]
    fn test_greek_carry() {
        // K + omega -> L + alpha (omega wraps, carry to K->L)
        assert_eq!(string_succ("K\u{03C9}"), "L\u{03B1}");
    }
}
