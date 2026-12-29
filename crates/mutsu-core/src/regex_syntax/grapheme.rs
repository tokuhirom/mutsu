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
pub fn grapheme_end(chars: &[char], pos: usize) -> usize {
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
    if pos >= chars.len() {
        return pos + 1;
    }
    // UAX #29 GB4: nothing extends a control character, so its cluster is
    // itself even when a combining mark follows (`"\t\x[0300]"` is two
    // graphemes, and `/\t/` matches its first).
    if is_grapheme_control(chars[pos]) {
        return pos + 1;
    }
    let mut end = pos + 1;
    // Two regional indicators are one flag (GB12, GB13). `pos` starts a
    // cluster, so the pairs count from here.
    if pairs_as_flag(chars[pos], chars.get(end).copied()) {
        end += 1;
    }
    let mut saw_linker = false;
    let mut saw_spacing_mark = false;
    while end < chars.len() && is_grapheme_extend(chars[end]) {
        // A joiner can pull in the emoji after it, as a virama its consonant.
        saw_linker |= is_conjunct_linker(chars[end]) || chars[end] == ZERO_WIDTH_JOINER;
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

/// True for one half of a flag (`Regional_Indicator`, U+1F1E6..U+1F1FF).
// Cost: O(1).
pub fn is_regional_indicator(c: char) -> bool {
    ('\u{1F1E6}'..='\u{1F1FF}').contains(&c)
}

/// Whether `c` at the start of a cluster takes `next` in as the second half of
/// its flag.
// Cost: O(1).
pub fn pairs_as_flag(c: char, next: Option<char>) -> bool {
    is_regional_indicator(c) && next.is_some_and(is_regional_indicator)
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
pub fn is_grapheme_control(c: char) -> bool {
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
// Cost: O(1); a hit in the per-thread memo is a load and a compare.
pub fn is_grapheme_extend(c: char) -> bool {
    // Nothing below U+0300 extends a cluster (the first Extend codepoint is
    // U+0300 COMBINING GRAVE ACCENT; U+00AD and the modifier letters are
    // `Control` / `Other` in UAX #29).
    if (c as u32) < 0x300 {
        return false;
    }
    // A scan asks this for every character after a candidate position, and
    // a text uses few distinct codepoints, so remember recent answers: the
    // two table lookups below cost about forty instructions per call (Armenian
    // bench: 1.9M calls).
    let slot = (c as usize) & (EXTEND_MEMO_SLOTS - 1);
    if let Some(hit) = EXTEND_MEMO.with(|m| {
        let (code, answer) = m[slot].get();
        (code == c as u32).then_some(answer)
    }) {
        return hit;
    }
    let answer = is_grapheme_extend_uncached(c);
    EXTEND_MEMO.with(|m| m[slot].set((c as u32, answer)));
    answer
}

const ZERO_WIDTH_JOINER: char = '\u{200D}';

/// Slots of [`EXTEND_MEMO`], a power of two.
const EXTEND_MEMO_SLOTS: usize = 256;

thread_local! {
    /// Direct-mapped `codepoint -> is_grapheme_extend` memo; an empty slot
    /// holds codepoint 0, which the `< 0x300` test answers before a lookup.
    static EXTEND_MEMO: [std::cell::Cell<(u32, bool)>; EXTEND_MEMO_SLOTS] =
        const { [const { std::cell::Cell::new((0, false)) }; EXTEND_MEMO_SLOTS] };
}

/// [`is_grapheme_extend`] without the memo.
// Cost: O(log n), n = the Unicode table sizes.
fn is_grapheme_extend_uncached(c: char) -> bool {
    // A joiner extends what is before it (UAX #29 GB9), though its break class
    // is not `Extend`.
    if is_combining_mark(c) || c == ZERO_WIDTH_JOINER {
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

    #[test]
    fn nothing_below_u0300_extends_a_cluster() {
        for c in (0..0x300u32).filter_map(char::from_u32) {
            assert!(!is_grapheme_extend_uncached(c), "U+{:04X}", c as u32);
        }
    }

    #[test]
    fn memo_agrees_with_the_tables() {
        // Twice over a range wider than the memo, so slots are reused.
        for _ in 0..2 {
            for code in 0x300..0x3000u32 {
                if let Some(c) = char::from_u32(code) {
                    assert_eq!(
                        is_grapheme_extend(c),
                        is_grapheme_extend_uncached(c),
                        "U+{code:04X}"
                    );
                }
            }
        }
    }
}
