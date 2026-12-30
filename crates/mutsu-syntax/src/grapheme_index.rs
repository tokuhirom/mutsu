//! Grapheme and code-point indices of a text, for the positions the regex
//! engine (code points) and Raku (graphemes) report.

/// Texts at least this long remember whether every grapheme is one code point
/// ([`graphemes_are_chars`]): a slang host or a grammar asks positions in its
/// unit's whole text many times, and segmenting a long prefix on each ask
/// made a cold Text::CSV parse spend most of its time here (#21399).
const GRAPHEME_CACHE_MIN_LEN: usize = 4096;

thread_local! {
    /// The last long text asked about, and whether each of its graphemes is a
    /// single code point. Compared by content, so a freed text whose address
    /// is reused cannot answer for another.
    static GRAPHEMES_ARE_CHARS: std::cell::RefCell<Option<(String, bool)>> =
        const { std::cell::RefCell::new(None) };
}

/// Whether every grapheme of `text` is a single code point, so that grapheme
/// and code-point indices coincide: ASCII without `\r\n` always; a long text
/// is segmented once and the answer remembered for the next ask.
// Cost: O(n), n = text length, for the ASCII scan or the content compare
// against the remembered text (a memcmp); O(n) segmentation the first time a
// long non-ASCII text is asked.
pub fn graphemes_are_chars(text: &str) -> Option<bool> {
    use crate::grapheme_break::UnicodeSegmentation;
    if text.is_ascii() && !text.contains("\r\n") {
        return Some(true);
    }
    if text.len() < GRAPHEME_CACHE_MIN_LEN {
        return None;
    }
    if let Some(known) = GRAPHEMES_ARE_CHARS.with(|c| {
        c.borrow()
            .as_ref()
            .filter(|(seen, _)| seen.as_str() == text)
            .map(|(_, trivial)| *trivial)
    }) {
        return Some(known);
    }
    let trivial = text.graphemes(true).all(|g| g.chars().nth(1).is_none());
    GRAPHEMES_ARE_CHARS.with(|c| *c.borrow_mut() = Some((text.to_string(), trivial)));
    Some(trivial)
}

/// The visible grapheme index of an internal code-point position.
// Cost: O(n) for the [`graphemes_are_chars`] check, n = text length (a scan
// or a memcmp); plus O(p), p = code points before cp, when a grapheme spans
// several code points.
pub fn cp_to_grapheme_index(text: &str, cp: usize) -> usize {
    use crate::grapheme_break::UnicodeSegmentation;
    if graphemes_are_chars(text) == Some(true) {
        return cp;
    }
    text.chars()
        .take(cp)
        .collect::<String>()
        .graphemes(true)
        .count()
}

/// The code-point offset of grapheme index `g` in `text` (the inverse of
/// `match_visible_pos`): `:p(N)` / `:c(N)` count graphemes, the engine counts
/// code points. An index past the end maps past the end.
// Cost: O(n) for the [`graphemes_are_chars`] check, n = text length; plus
// O(p), p = chars before the `g`-th grapheme, when a grapheme spans several
// code points.
pub fn grapheme_to_cp_index(text: &str, g: usize) -> usize {
    use crate::grapheme_break::UnicodeSegmentation;
    if graphemes_are_chars(text) == Some(true) {
        return g;
    }
    let mut cp = 0usize;
    let mut graphemes = text.graphemes(true);
    for i in 0..g {
        match graphemes.next() {
            Some(gr) => cp += gr.chars().count(),
            None => return cp.saturating_add(g - i),
        }
    }
    cp
}
