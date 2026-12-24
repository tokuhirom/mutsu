//! Unicode normalization of program text and decoded strings.

use crate::grapheme_break::SYNTHETIC_MARKER;

/// NFC-normalize a string. Raku's `Str` is NFG, so any string built from bytes
/// -- or read out of program source -- is normalized at creation: `Buf.new(0xE2,0x84,0xA6).decode('utf-8')`
/// composes U+2126 OHM SIGN to U+03A9 GREEK CAPITAL LETTER OMEGA, and the result
/// `eq`s a literal `"Ω"`. mutsu normalizes string *literals* at parse time
/// (`parser/primary/string/escapes.rs`) but did not normalize decode output, so
/// the two compared unequal even though `.ords` — which normalizes on read —
/// reported the same code points. Cro's percent-decoding of a query key hit
/// exactly this: `%E2%84%A6%E2%84%A6` decoded to a key no lookup could find.
pub fn nfc(s: String) -> String {
    use unicode_normalization::{IsNormalized, is_nfc_quick};
    // `is_nfc_quick` answers `Yes` without allocating for the overwhelmingly
    // common already-normalized case (all-ASCII text answers immediately).
    match is_nfc_quick(s.chars()) {
        IsNormalized::Yes => s,
        _ => nfc_joined(&s, ""),
    }
}

/// `head` followed by `tail` in NFC, leaving the marked bytes of a utf8-c8
/// string (`U+10FFFD x H H`) as they are: they are one character that nothing
/// composes with, so a mark after `U+10FFFD x F E` does not join the `E`.
// Cost: O(n), n = bytes of both.
pub fn nfc_joined(head: &str, tail: &str) -> String {
    use unicode_normalization::UnicodeNormalization;
    if head.is_ascii() && tail.is_ascii() {
        return format!("{head}{tail}");
    }
    let mut text = String::with_capacity(head.len() + tail.len());
    text.push_str(head);
    text.push_str(tail);
    if !text.contains(SYNTHETIC_MARKER) {
        return text.nfc().collect();
    }
    let mut out = String::with_capacity(text.len());
    let mut rest = text.as_str();
    while let Some(at) = rest.find(SYNTHETIC_MARKER) {
        out.extend(rest[..at].nfc());
        let len = marker_len(&rest[at..]);
        out.push_str(&rest[at..at + len]);
        rest = &rest[at + len..];
    }
    out.extend(rest.nfc());
    out
}

/// Bytes of the unit at the start of `text`, which begins with the marker: a
/// marked byte, a doubled marker, or the marker alone.
// Cost: O(1).
fn marker_len(text: &str) -> usize {
    let marker = SYNTHETIC_MARKER.len_utf8();
    match text.as_bytes()[marker..] {
        [b'x', hi, lo, ..] if hi.is_ascii_hexdigit() && lo.is_ascii_hexdigit() => marker + 3,
        _ if text[marker..].starts_with(SYNTHETIC_MARKER) => 2 * marker,
        _ => marker,
    }
}

/// Where the marked byte `U+10FFFD x H H` that ends `text` begins, if one does.
// Cost: O(m), m = markers in a row before the payload.
pub fn trailing_marked_byte(text: &str) -> Option<usize> {
    let at = text.len().checked_sub(SYNTHETIC_MARKER.len_utf8() + 3)?;
    let tail = text.get(at..)?;
    if !tail.starts_with(SYNTHETIC_MARKER) || marker_len(tail) != tail.len() {
        return None;
    }
    // An odd number of markers: the last one is not the second half of a
    // doubled (literal) marker.
    let before = text[..at]
        .chars()
        .rev()
        .take_while(|&c| c == SYNTHETIC_MARKER)
        .count();
    (before % 2 == 0).then_some(at)
}
