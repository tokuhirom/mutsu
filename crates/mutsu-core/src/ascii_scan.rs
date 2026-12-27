//! A substring test for short ASCII needles in short text (#22586).

/// The length from which a text is worth a substring searcher's setup.
const LONG_TEXT: usize = 256;

/// Whether `hay` contains the ASCII word `needle`: a first-byte scan with a
/// compare at each hit, cheaper than a substring searcher's setup for the
/// short names and literals a constant pool holds (#22586). A module's source
/// text goes to the searcher, which reads it many bytes at a time.
// Cost: O(n·m), n = `hay` bytes (at most `LONG_TEXT`), m = `needle` bytes;
// O(n) for a longer `hay`.
pub(crate) fn has_ascii(hay: &str, needle: &str) -> bool {
    if hay.len() >= LONG_TEXT {
        return hay.contains(needle);
    }
    let (hay, needle) = (hay.as_bytes(), needle.as_bytes());
    hay.len() >= needle.len()
        && hay
            .windows(needle.len())
            .any(|w| w[0] == needle[0] && w == needle)
}

#[cfg(test)]
mod tests {
    use super::has_ascii;

    #[test]
    fn finds_a_needle_after_a_partial_match() {
        assert!(has_ascii("nexnextsame", "nextsame"));
        assert!(has_ascii("%_", "%_"));
        assert!(!has_ascii("%", "%_"));
        assert!(!has_ascii("callwit", "callwith"));
        assert!(has_ascii("é%_", "%_"));
    }

    #[test]
    fn a_long_text_answers_like_a_short_one() {
        let pad = "nexcal ".repeat(100);
        assert!(!has_ascii(&pad, "callsame"));
        assert!(has_ascii(&format!("{pad}callsame"), "callsame"));
        assert!(has_ascii(&format!("callsame{pad}"), "callsame"));
    }
}
