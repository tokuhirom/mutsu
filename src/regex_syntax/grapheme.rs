//! Grapheme-cluster ends for regex atoms: the one rule the matcher and the
//! structural parser's character-class composition share. Moved below the
//! runtime with the parser (#20250); `runtime::regex::regex_helpers`
//! re-exports `grapheme_end`.

use crate::grapheme_break::UnicodeSegmentation;
use unicode_normalization::char::is_combining_mark;

/// Advance past a single grapheme cluster starting at `pos` in `chars`.
/// After matching the base character at `pos`, this skips any trailing
/// combining marks (Unicode category M) so that a single regex atom
/// consumes the full grapheme, matching Raku's grapheme-level semantics.
pub(crate) fn grapheme_end(chars: &[char], pos: usize) -> usize {
    // Fast path: no ASCII codepoint is a combining mark, so a non-control
    // ASCII base followed by ASCII (or by nothing) is a cluster of its own and
    // the general path below would walk zero marks to say so. This is the
    // whole of ordinary text, and it is on the per-character reject path of
    // every scan, so the two table lookups it skips are worth an explicit
    // branch (#8450). Controls -- `\r` above all, whose CRLF pair is handled
    // just below -- are excluded and fall through.
    if let Some(&c) = chars.get(pos)
        && c.is_ascii()
        && !c.is_ascii_control()
        && chars.get(pos + 1).is_none_or(|next| next.is_ascii())
    {
        return pos + 1;
    }
    // \r\n is a single grapheme cluster in Raku
    if pos < chars.len() && chars[pos] == '\r' && pos + 1 < chars.len() && chars[pos + 1] == '\n' {
        return pos + 2;
    }
    // UAX #29 GB4: nothing extends a control character, so its cluster is
    // itself even when a combining mark follows (`"\t\x[0300]"` is two
    // graphemes, and `/\t/` matches its first).
    if pos < chars.len() && is_grapheme_control(chars[pos]) {
        return pos + 1;
    }
    let mut end = pos + 1;
    let mut saw_linker = false;
    let mut saw_spacing_mark = false;
    while end < chars.len() && is_grapheme_extend(chars[end]) {
        saw_linker |= is_conjunct_linker(chars[end]);
        saw_spacing_mark |= is_spacing_mark(chars[end]);
        end += 1;
    }
    // A spacing mark (`Mc`) extends its cluster only when UAX #29 lists it as
    // `SpacingMark`; about thirty (U+102B, U+1038, U+1062..U+1064, ...) are
    // excluded and start a cluster of their own, so `"x\x[102B]".chars` is 2
    // and `/x>>/` matches it. Let the real segmentation decide, as `.chars`
    // does, rather than swallowing every `M*` codepoint.
    if saw_spacing_mark {
        return uax29_grapheme_end(chars, pos);
    }
    if saw_linker && end < chars.len() {
        // An Indic virama does not end its cluster: UAX #29's GB9c joins the
        // consonant that follows it, so `क` + `्` + `ष` is the single grapheme
        // `क्ष`. Only the real segmentation knows whether that rule applies
        // here (it does not for `a` + `्` + `b`, where neither side is an
        // Indic consonant), so pay for it on the rare linker-bearing cluster.
        return uax29_grapheme_end(chars, pos);
    }
    end
}

/// True for a General_Category `Mc` codepoint.
fn is_spacing_mark(c: char) -> bool {
    crate::ucd::gc::general_category(c) == crate::ucd::gc::GeneralCategory::Mc
}

/// True for an Indic virama / conjunct linker — canonical combining class 9.
fn is_conjunct_linker(c: char) -> bool {
    unicode_normalization::char::canonical_combining_class(c) == 9
}

/// True for a codepoint UAX #29 treats as `Control` (plus the line/paragraph
/// separators): a cluster boundary always follows one, whatever comes next.
pub(crate) fn is_grapheme_control(c: char) -> bool {
    c.is_control() || c == '\u{2028}' || c == '\u{2029}'
}

/// The end of the grapheme cluster at `pos` under the full UAX #29 rules.
///
/// Segmentation needs a `&str`, so it runs over a window of the remaining
/// codepoints that is grown until the first cluster ends inside it (a cluster
/// that fills the whole window may have been cut short by the window itself).
fn uax29_grapheme_end(chars: &[char], pos: usize) -> usize {
    let remaining = chars.len() - pos;
    let mut window = 16;
    loop {
        let take = window.min(remaining);
        let text: String = chars[pos..pos + take].iter().collect();
        let first = text
            .graphemes(true)
            .next()
            .map_or(1, |g| g.chars().count())
            .max(1);
        if first < take || take == remaining {
            return pos + first;
        }
        window *= 2;
    }
}

/// Whether `c` extends the preceding grapheme. Most Extend characters are
/// Unicode marks; the General_Category exceptions include U+FF9E/U+FF9F and
/// emoji modifiers, so ask the Grapheme_Cluster_Break table for those too.
pub(crate) fn is_grapheme_extend(c: char) -> bool {
    if is_combining_mark(c) {
        return true;
    }
    if matches!(
        crate::ucd::gc::general_category(c),
        crate::ucd::gc::GeneralCategory::Lm
            | crate::ucd::gc::GeneralCategory::Sk
            | crate::ucd::gc::GeneralCategory::Cf
    ) {
        return crate::grapheme_break::is_extend(c);
    }
    false
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The Extend test reads the lower `grapheme_break` table, where it used to
    /// read `builtins::uniprop`'s Grapheme_Cluster_Break property: both must
    /// agree on every codepoint the test consults it for.
    #[test]
    fn extend_test_agrees_with_uniprop_on_every_codepoint() {
        for c in (0..=0x10FFFFu32).filter_map(char::from_u32) {
            let old = is_combining_mark(c)
                || (matches!(
                    crate::ucd::gc::general_category(c),
                    crate::ucd::gc::GeneralCategory::Lm
                        | crate::ucd::gc::GeneralCategory::Sk
                        | crate::ucd::gc::GeneralCategory::Cf
                ) && crate::builtins::uniprop::unicode_grapheme_cluster_break(c) == "Extend");
            assert_eq!(is_grapheme_extend(c), old, "U+{:04X}", c as u32);
        }
    }
}
