//! The tests of `mutsu_core::regex_syntax::grapheme` that run the interpreter, kept on this
//! side of the crate boundary (ADR-22524).

use crate::regex_syntax::grapheme::is_grapheme_extend;
use unicode_normalization::char::is_combining_mark;

/// The Extend test reads the lower `grapheme_break` table, where it used to
/// read `builtins::uniprop`'s Grapheme_Cluster_Break property: both must
/// agree on every codepoint the test consults it for.
#[test]
fn extend_test_agrees_with_uniprop_on_every_codepoint() {
    for c in (0..=0x10FFFFu32).filter_map(char::from_u32) {
        // The zero width joiner extends a grapheme too (UAX #29, rule GB9),
        // though its break class is its own.
        let old = c == '\u{200D}'
            || is_combining_mark(c)
            || (matches!(
                crate::ucd::gc::general_category(c),
                crate::ucd::gc::GeneralCategory::Lm
                    | crate::ucd::gc::GeneralCategory::Sk
                    | crate::ucd::gc::GeneralCategory::Cf
            ) && crate::builtins::uniprop::unicode_grapheme_cluster_break(c) == "Extend");
        assert_eq!(is_grapheme_extend(c), old, "U+{:04X}", c as u32);
    }
}
