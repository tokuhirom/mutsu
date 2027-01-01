//! The one implementation of each `Str` primitive (ADR-0117).
//!
//! Rakudo's `Str` methods are thin wrappers over the MoarVM string ops:
//! `.chars` is `nqp::chars`, `.substr` is `nqp::substr`, `.index(:i)` is
//! `nqp::indexic`, `.starts-with` is `nqp::eqat`, `.flip` is `nqp::flip`,
//! infix `x` is `nqp::x`, and so on. There is exactly one routine per
//! primitive, so the method and the op cannot disagree.
//!
//! mutsu used to keep three independent copies instead: the `Str` methods
//! (grapheme-indexed, on `grapheme_index`), the `nqp::` ops
//! (codepoint-indexed, on their own `Vec<char>` memo) and TRIR's typed string
//! ops (codepoint-indexed again, on a third memo). They drifted: `nqp::chars`
//! counted `\r\n` as two, `nqp::index` reported codepoint offsets,
//! `nqp::flip` reversed codepoints, and `.index(:i)` lowercased where
//! `nqp::indexic` foldcased -- every one a divergence from rakudo.
//!
//! So this module is the single home. Every position is a **grapheme** index
//! (MoarVM strings are NFG, so `nqp::chars("\r\n")` is 1), resolved through
//! the cached [`GraphemeIndex`]; the `Str` method, the `nqp::` op, the VM
//! opcode and the TRIR op all call the routine here and differ only in how
//! they report an edge case (a `Failure` vs. `-1` vs. a native int).
//! `scripts/check-prims.sh` keeps new copies from growing back.

mod build;
pub(crate) mod codepoint;
mod decimal;
mod fold;
mod strands;

pub(crate) use build::{
    Normal, concat, flip, join, join_plain_values, normalize, repeat, titlecase_each,
};
pub(crate) use decimal::IntDecimal;
pub(crate) use fold::{Fold, eq_at, find, nomark};
pub(crate) use strands::{Joiner, Piece, PlainPiece};

use crate::builtins::grapheme_index::{GraphemeIndex, Units, with_str_index};
use crate::value::{RuntimeError, Value};

/// String equality: `infix:<eq>`/`ne` and `nqp::iseq_s`/`isne_s`. The
/// operators coerce and autothread first; the nqp ops take their operands'
/// string form as is. Both then compare here.
///
/// Cost: O(1) when the lengths differ, else O(p), p = common prefix.
pub(crate) fn str_eq(a: &str, b: &str) -> bool {
    a.len() == b.len() && a == b
}

/// String order: `infix:<leg>`/`lt`/`gt`/... and `nqp::cmp_s`, by codepoint.
///
/// Cost: O(p), p = common prefix.
pub(crate) fn str_order(a: &str, b: &str) -> std::cmp::Ordering {
    a.cmp(b)
}

/// The number of graphemes in `v`'s string form (`.chars`, `nqp::chars`).
///
/// Cost: O(1) amortized for a cached `Str` (the index is built once in O(n)
/// and cached per payload, see `grapheme_index`); O(n) otherwise, which
/// includes every `Str` short enough to be counted without an index.
pub(crate) fn chars(v: &Value) -> usize {
    crate::builtins::grapheme_index::grapheme_count(v)
}

/// `text[start .. start + count]` in graphemes, both clamped to the string.
///
/// Cost: O(count) amortized once `idx` is built (see `GraphemeIndex::byte_range`).
pub(crate) fn slice<'a>(text: &'a str, idx: &GraphemeIndex, start: usize, count: usize) -> &'a str {
    let (b0, b1) = idx.byte_range(text, start, count);
    &text[b0..b1]
}

/// `nqp::substr($s, $from, $want)` with MoarVM's argument rules: a negative
/// `$from` counts from the end, a `$want` of -1 (or an absent one) means "to
/// the end" and one below -1 is an error, a range past either end is clamped,
/// and a window whose *end* lands before the start of the string is an error.
///
/// Cost: O(k) amortized, k = graphemes returned.
pub(crate) fn nqp_substr(v: &Value, from: i64, want: Option<i64>) -> Result<Value, RuntimeError> {
    with_str_index(v, |text, idx| nqp_substr_in(text, idx, from, want))
}

/// [`nqp_substr`] on a string whose grapheme index is in hand.
///
/// Cost: O(k) amortized, k = graphemes returned.
pub(crate) fn nqp_substr_in(
    text: &str,
    idx: &GraphemeIndex,
    from: i64,
    want: Option<i64>,
) -> Result<Value, RuntimeError> {
    let len = idx.len() as i64;
    let start = if from < 0 { len + from } else { from };
    let end = match want {
        Some(w) if w >= 0 => start.saturating_add(w),
        Some(w) if w < -1 => {
            return Err(RuntimeError::new(format!(
                "Substring length ({w}) cannot be negative"
            )));
        }
        _ => len,
    };
    if end < 0 {
        return Err(RuntimeError::new(format!(
            "Substring end ({end}) cannot be less than 0"
        )));
    }
    let start = start.clamp(0, len) as usize;
    let end = end.clamp(0, len) as usize;
    if end <= start {
        return Ok(Value::str(String::new()));
    }
    Ok(Value::str(slice(text, idx, start, end - start).to_string()))
}

/// The grapheme index of the first occurrence of `needle` at or after
/// grapheme `from`, compared under `fold`. A hit must start and end on
/// grapheme boundaries (`"q\x[301]".index("q")` is no hit). An empty needle
/// matches at `from`. `None` when `from` is past the end.
///
/// Cost: O((n - from) * m) worst case, n = graphemes of `text`, m = chars of
/// `needle`, plus an O(n - from) fold of the haystack under a non-exact `fold`.
pub(crate) fn index(
    text: &str,
    idx: &GraphemeIndex,
    from: usize,
    needle: &str,
    fold: Fold,
) -> Option<usize> {
    if from > idx.len() {
        return None;
    }
    if needle.is_empty() {
        return Some(from);
    }
    if fold.is_exact() {
        let at = idx.byte_at(text, from);
        return crate::builtins::grapheme_index::find_graphemes(text, idx, at, needle)
            .map(|b| idx.grapheme_at(text, b));
    }
    find(text, idx, from, needle, fold)
}

/// The grapheme index of the last occurrence of `needle` that starts at or
/// before grapheme `max_start` (both ends on grapheme boundaries). An empty
/// needle matches at `max_start` clamped to the length.
///
/// Cost: O((max_start - p) * m) worst case, p = the hit, m = chars of `needle`.
pub(crate) fn rindex(
    text: &str,
    idx: &GraphemeIndex,
    max_start: usize,
    needle: &str,
) -> Option<usize> {
    let max_start = max_start.min(idx.len());
    if needle.is_empty() {
        return Some(max_start);
    }
    let byte = idx.byte_at(text, max_start);
    crate::builtins::grapheme_index::rfind_graphemes(text, idx, byte, needle)
        .map(|b| idx.grapheme_at(text, b))
}

/// `nqp::index` / `nqp::indexic` / `nqp::indexim` / `nqp::indexicim`: the hit
/// as an int, **-1** when absent or when `$from` is outside `0..chars`.
///
/// Cost: see [`index`].
pub(crate) fn nqp_index(v: &Value, needle: &str, from: i64, fold: Fold) -> i64 {
    with_str_index(v, |text, idx| nqp_index_in(text, idx, needle, from, fold))
}

/// [`nqp_index`] on a haystack whose grapheme index is in hand.
///
/// Cost: see [`index`].
pub(crate) fn nqp_index_in(
    text: &str,
    idx: &GraphemeIndex,
    needle: &str,
    from: i64,
    fold: Fold,
) -> i64 {
    let Ok(from) = usize::try_from(from) else {
        return -1;
    };
    index(text, idx, from, needle, fold).map_or(-1, |g| g as i64)
}

/// [`nqp_index`] with the needle still a `Value`: a `Str` is read where it
/// lies, anything else is stringified (`nqp::index`'s operand coercion).
/// Shared by the `nqp::` table and TRIR's typed form.
///
/// Cost: O((n - from) * m), n = graphemes of the haystack, m = chars of the needle.
pub(crate) fn nqp_index_value(v: &Value, needle: &Value, from: i64, fold: Fold) -> i64 {
    crate::builtins::grapheme_index::with_str(needle, |needle| nqp_index(v, needle, from, fold))
}

/// `nqp::rindex($s, $needle, $from?)`: -1 when absent. A negative (or absent)
/// `$from` searches from the end; one at or past the end dies, as in MoarVM --
/// except for an empty needle, or one longer than the haystack.
///
/// Cost: see [`rindex`].
pub(crate) fn nqp_rindex(v: &Value, needle: &str, from: Option<i64>) -> Result<i64, RuntimeError> {
    let from = from.and_then(|f| usize::try_from(f).ok());
    with_str_index(v, |text, idx| {
        Ok(rindex_from(text, idx, from, needle)?.map_or(-1, |g| g as i64))
    })
}

/// [`rindex`] with MoarVM's checks on the start: `None` searches from the end,
/// a start at or past the end dies, and an empty needle or one longer than
/// the haystack is answered before the start is looked at.
///
/// Cost: see [`rindex`], plus O(m) to measure the needle for a bad start.
pub(crate) fn rindex_from(
    text: &str,
    idx: &GraphemeIndex,
    from: Option<usize>,
    needle: &str,
) -> Result<Option<usize>, RuntimeError> {
    let len = idx.len();
    let start = from.unwrap_or(len);
    if needle.is_empty() {
        return Ok((start <= len).then_some(start));
    }
    if from.is_some() && start >= len {
        if crate::builtins::string_pos::grapheme_len(needle) > len {
            return Ok(None);
        }
        return Err(RuntimeError::new(format!(
            "index start offset ({start}) out of range (0..{len})"
        )));
    }
    Ok(rindex(text, idx, start, needle))
}

/// `nqp::eqat` / `nqp::eqatic` (and the `Str` methods built on them): whether
/// `needle` occurs at exactly grapheme `pos`, under `fold`. A negative `pos`
/// counts from the end.
///
/// Cost: O(m) amortized, m = chars of `needle`.
pub(crate) fn nqp_eqat(v: &Value, needle: &str, pos: i64, fold: Fold) -> bool {
    with_str_index(v, |text, idx| nqp_eqat_in(text, idx, needle, pos, fold))
}

/// [`nqp_eqat`] on a haystack whose grapheme index is in hand.
///
/// Cost: O(m) amortized, m = chars of `needle`.
pub(crate) fn nqp_eqat_in(
    text: &str,
    idx: &GraphemeIndex,
    needle: &str,
    pos: i64,
    fold: Fold,
) -> bool {
    let len = idx.len() as i64;
    let pos = if pos < 0 { pos + len } else { pos };
    usize::try_from(pos).is_ok_and(|p| eq_at(text, idx, p, needle, fold))
}

/// `.contains($needle, $from, :i, :m)`: whether [`index`] finds `needle` at
/// or after grapheme `from`. A junction of needles answers a junction.
///
/// Cost: see [`index`], once per needle.
pub(crate) fn contains(
    text: &str,
    idx: &GraphemeIndex,
    from: usize,
    needle: &Value,
    fold: Fold,
) -> Value {
    if let crate::value::ValueView::Junction { kind, values } = needle.view() {
        let mapped = values
            .iter()
            .map(|v| contains(text, idx, from, v, fold))
            .collect::<Vec<_>>();
        return Value::junction(kind, mapped);
    }
    let needle = needle.to_string_value();
    Value::truth(index(text, idx, from, &needle, fold).is_some())
}

/// `.starts-with` / `.ends-with` (with their `:i`/`:m` adverbs): `needle`
/// at grapheme 0, or at `chars - needle.chars`, exactly as Rakudo calls
/// `nqp::eqat`/`nqp::eqatic` for them.
///
/// Cost: O(m) amortized, m = chars of `needle`.
pub(crate) fn affix_matches(v: &Value, needle: &str, is_prefix: bool, fold: Fold) -> bool {
    with_str_index(v, |text, idx| {
        if is_prefix {
            return eq_at(text, idx, 0, needle, fold);
        }
        let n = crate::builtins::string_pos::grapheme_len(needle);
        idx.len()
            .checked_sub(n)
            .is_some_and(|pos| eq_at(text, idx, pos, needle, fold))
    })
}

/// The codepoint `nqp::ordat` / `nqp::iscclass` see at grapheme `g`: the
/// grapheme's first codepoint in NFC (a synthetic grapheme answers its base,
/// `"\r\n"` answers `\r`). `None` past the end.
///
/// Cost: O(1) amortized for a flat string, O(STRIDE) otherwise.
#[inline]
pub(crate) fn char_at(text: &str, idx: &GraphemeIndex, g: usize) -> Option<char> {
    if g >= idx.len() {
        return None;
    }
    let b = idx.byte_at(text, g);
    if idx.is_flat() {
        return Some(text.as_bytes()[b] as char);
    }
    Units::from(text, b).next().map(|(_, unit)| unit_char(unit))
}

/// A grapheme's first codepoint in NFC. A single-byte unit is its own
/// answer; anything longer may recompose (`"e\x[301]"` answers U+E9).
fn unit_char(unit: &str) -> char {
    if unit.len() == 1 {
        return unit.as_bytes()[0] as char;
    }
    use unicode_normalization::UnicodeNormalization;
    unit.nfc().next().unwrap_or('\0')
}

/// `nqp::ordat($s, $pos)`: [`char_at`] as an int, -1 outside the string.
pub(crate) fn nqp_ordat(v: &Value, pos: i64) -> i64 {
    with_str_index(v, |text, idx| ordat_in(text, idx, pos))
}

/// `nqp::getcp_s($s, $pos)`: what stands for the grapheme at `$pos` -- its
/// codepoint, or a negative number of its own for a grapheme of several
/// (`"e\x[323]\x[301]"`, `"\r\n"`), the same one wherever that grapheme
/// occurs, as MoarVM numbers its synthetics. `Err` has the last position of a
/// string that `$pos` is outside of.
///
/// Cost: O(g) amortized, g = chars of that grapheme; the first use of a
/// grapheme of several codepoints interns it for good.
pub(crate) fn nqp_getcp(v: &Value, pos: i64) -> Result<i64, i64> {
    use unicode_normalization::UnicodeNormalization;
    with_str_index(v, |text, idx| {
        let at = usize::try_from(pos)
            .ok()
            .filter(|&p| p < idx.len())
            .ok_or(idx.len() as i64 - 1)?;
        let grapheme = slice(text, idx, at, 1);
        let mut composed = grapheme.nfc();
        Ok(match (composed.next(), composed.next()) {
            (Some(only), None) => only as i64,
            _ => {
                let composed: String = grapheme.nfc().collect();
                -1 - i64::from(crate::symbol::Symbol::intern(&composed).id())
            }
        })
    })
}

/// `nqp::ordbaseat($s, $pos)`: the base character of the grapheme at `$pos`
/// -- the first codepoint of its canonical decomposition (`é` is 101) --
/// or -1 outside the string.
///
/// Cost: O(g) amortized, g = chars of that grapheme.
pub(crate) fn nqp_ordbaseat(v: &Value, pos: i64) -> i64 {
    use unicode_normalization::UnicodeNormalization;
    with_str_index(v, |text, idx| {
        usize::try_from(pos)
            .ok()
            .filter(|&p| p < idx.len())
            .and_then(|p| slice(text, idx, p, 1).nfd().next())
            .map_or(-1, |c| c as i64)
    })
}

/// [`nqp_ordat`] over a string whose grapheme index the caller already holds.
///
/// Cost: as [`char_at`].
#[inline]
pub(crate) fn ordat_in(text: &str, idx: &GraphemeIndex, pos: i64) -> i64 {
    usize::try_from(pos)
        .ok()
        .and_then(|p| char_at(text, idx, p))
        .map_or(-1, |c| c as i64)
}

/// The first grapheme in `from .. from + count` whose [`char_at`] satisfies
/// `want`, or the window's end when none does -- the contract of
/// `nqp::findcclass` / `nqp::findnotcclass`, as MoarVM keeps it: the end is
/// `from + count` cut down to the string's length (and may be negative), and
/// a start outside the string, or a window that ends before it starts, scans
/// nothing and answers the end.
///
/// Cost: O(d), d = graphemes scanned.
pub(crate) fn find_char(v: &Value, from: i64, count: i64, want: impl FnMut(char) -> bool) -> i64 {
    with_str_index(v, |text, idx| find_char_in(text, idx, from, count, want))
}

/// [`find_char`] on a string whose grapheme index is in hand.
///
/// Cost: O(d), d = graphemes scanned.
pub(crate) fn find_char_in(
    text: &str,
    idx: &GraphemeIndex,
    from: i64,
    count: i64,
    mut want: impl FnMut(char) -> bool,
) -> i64 {
    let len = idx.len() as i64;
    let end = from.saturating_add(count).min(len);
    if from < 0 || from >= len || end <= from {
        return end;
    }
    let (start, stop) = (from as usize, end as usize);
    // A flat string has one ASCII byte per grapheme, so the window is a byte
    // range and each byte is its own `unit_char`. Segmenting it would build a
    // UAX #29 cursor per grapheme to learn exactly that.
    if idx.is_flat() {
        return text.as_bytes()[start..stop]
            .iter()
            .position(|&b| want(b as char))
            .map_or(end, |i| (start + i) as i64);
    }
    let b = idx.byte_at(text, start);
    for (g, (_, unit)) in (start..stop).zip(Units::from(text, b)) {
        if want(unit_char(unit)) {
            return g as i64;
        }
    }
    end
}

/// The graphemes of `text` from grapheme `g` on, each as the codepoint
/// [`char_at`] reports for it, so a scanner can walk forward from a position
/// without collecting the whole string (`nqp::radix`).
///
/// Cost: O(1) amortized for a flat string, O(STRIDE) otherwise, to start;
/// then O(1) per grapheme yielded.
pub(crate) fn chars_from<'a>(
    text: &'a str,
    idx: &GraphemeIndex,
    g: usize,
) -> impl Iterator<Item = char> + 'a {
    let b = idx.byte_at(text, g);
    let flat = idx
        .is_flat()
        .then(|| text.as_bytes()[b..].iter().map(|&c| c as char));
    let units = (!idx.is_flat()).then(|| Units::from(text, b).map(|(_, u)| unit_char(u)));
    flat.into_iter()
        .flatten()
        .chain(units.into_iter().flatten())
}

/// `v`'s graphemes as separate strings (`nqp::split("", $s)`, `.comb`).
///
/// Cost: O(n), n = chars of `v`.
pub(crate) fn graphemes(v: &Value) -> Vec<Value> {
    crate::builtins::grapheme_index::with_str(v, |s| {
        Units::from(s, 0)
            .map(|(_, u)| Value::str(u.to_string()))
            .collect()
    })
}

/// `v` split at each occurrence of the non-empty `sep` that starts and ends on
/// grapheme boundaries (`nqp::split`). MoarVM splits a grapheme array, so
/// `"a\r\n".split("\n")` is one piece: `\r\n` is a single grapheme.
///
/// Cost: O(n * m) worst case, n = chars of `v`, m = chars of `sep`; plus O(k) pieces produced.
pub(crate) fn split(v: &Value, sep: &str) -> Vec<Value> {
    with_str_index(v, |text, idx| {
        let mut parts = Vec::new();
        let mut from = 0;
        while let Some(b) = crate::builtins::grapheme_index::find_graphemes(text, idx, from, sep) {
            parts.push(Value::str(text[from..b].to_string()));
            from = b + sep.len();
        }
        parts.push(Value::str(text[from..].to_string()));
        parts
    })
}

#[cfg(test)]
#[path = "tests.rs"]
mod tests;
