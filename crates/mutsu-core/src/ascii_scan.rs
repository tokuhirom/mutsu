//! A substring test for short ASCII needles in short text (#22586).

/// Whether `hay` contains the ASCII word `needle`: a first-byte scan with a
/// compare at each hit, cheaper than a substring searcher's setup for the
/// short names and literals a constant pool holds (#22586).
// Cost: O(n·m), n = `hay` bytes, m = `needle` bytes.
pub(crate) fn has_ascii(hay: &str, needle: &str) -> bool {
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
}
