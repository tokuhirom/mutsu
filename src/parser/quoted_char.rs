//! The description of a single-character parse failure (`'x'`), without a
//! `String` per failure for the printable ASCII characters (#19807).

/// Every printable ASCII character between single quotes, in order: `' '`,
/// `'!'`, ... `'~'`, three bytes each.
const QUOTED_ASCII: &str = {
    const BYTES: [u8; 95 * 3] = {
        let mut out = [0u8; 95 * 3];
        let mut i = 0;
        while i < 95 {
            out[i * 3] = b'\'';
            out[i * 3 + 1] = 0x20 + i as u8;
            out[i * 3 + 2] = b'\'';
            i += 1;
        }
        out
    };
    // The bytes are ASCII; were they not, `QUOTED_ASCII` would come out
    // empty and the assertion below would stop the build.
    match std::str::from_utf8(&BYTES) {
        Ok(text) => text,
        Err(_) => "",
    }
};
const _: () = assert!(QUOTED_ASCII.len() == 95 * 3, "QUOTED_ASCII is not ASCII");

/// `c` between single quotes, the description of a `parse_char` failure.
///
/// The parser backtracks, so most of these failures are on a parse that
/// succeeds; a printable ASCII character -- nearly every one the grammar
/// asks for -- borrows its description from [`QUOTED_ASCII`] instead of
/// formatting a `String` per failure (#19807).
// Cost: O(1); a non-ASCII or control character formats one `String`.
pub(super) fn quoted_char(c: char) -> std::borrow::Cow<'static, str> {
    if (' '..='~').contains(&c) {
        let at = (c as usize - 0x20) * 3;
        std::borrow::Cow::Borrowed(&QUOTED_ASCII[at..at + 3])
    } else {
        std::borrow::Cow::Owned(format!("'{c}'"))
    }
}

#[cfg(test)]
mod quoted_char_tests {
    use super::quoted_char;

    #[test]
    fn quoted_char_matches_format() {
        for c in (0u32..0x80)
            .filter_map(char::from_u32)
            .chain(['\u{e9}', '\u{ab}', '\u{2028}'])
        {
            assert_eq!(quoted_char(c), format!("'{c}'"), "{c:?}");
        }
    }
}
