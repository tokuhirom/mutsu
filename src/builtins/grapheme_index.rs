//! A cached grapheme -> byte position index for `Str` payloads (#9140).
//!
//! Raku strings are indexed by grapheme, Rust strings by byte. Converting one
//! to the other used to mean segmenting the whole string on every call
//! (`string_pos::grapheme_units`), so any "walk a string by index" loop —
//! `for ^$s.chars -> $i { $s.substr($i, 1) }` — was O(n^2). Rakudo stores a
//! string as a fixed-width grapheme array, which makes `.chars` O(1) and
//! `.substr($i, $k)` O(k).
//!
//! [`GraphemeIndex`] recovers that: it is built in one O(n) pass and then
//! answers `.chars` in O(1) and grapheme <-> byte conversions in O(STRIDE).
//!
//! * A **flat** string (ASCII with no `\r\n`) has one byte per grapheme, so
//!   the index is just the flag — nothing is stored.
//! * Otherwise it keeps the byte offset of every [`STRIDE`]-th grapheme; a
//!   conversion jumps to the nearest checkpoint and segments at most
//!   `STRIDE - 1` graphemes from there. Segmenting from a checkpoint yields the
//!   same units as segmenting the whole string, because a checkpoint is a
//!   grapheme boundary and UAX #29 never looks back across one.
//!
//! [`with_str_index`] caches the index per `Str` allocation, so repeated calls
//! on the same string pay the build once. The cache holds a [`Weak`] to the
//! payload: the allocation (and therefore its address, the cache key) cannot
//! be reused while the entry lives, and a `Str` payload is never mutated
//! behind a live `Weak` — the in-place append path (`str_appended_nfc`) uses
//! `Arc::get_mut`, which refuses when a `Weak` exists and copies instead.

use crate::grapheme_break::{GraphemeIndices, UnicodeSegmentation};
use crate::value::{StrBody, Value, ValueView};
use std::cell::RefCell;
use std::sync::{Arc, Weak};

/// Graphemes between two stored checkpoints.
const STRIDE: usize = 32;

/// Strings shorter than this are indexed on the spot rather than cached: the
/// build is cheaper than a cache probe, and not holding a `Weak` keeps short
/// accumulators on the in-place append path.
const CACHE_MIN_BYTES: usize = 256;

/// Cached indexes per thread.
const CACHE_SLOTS: usize = 8;

#[derive(Debug)]
pub(crate) struct GraphemeIndex {
    /// One byte per grapheme: byte offsets are grapheme offsets.
    flat: bool,
    /// Number of graphemes.
    len: usize,
    /// `marks[k]` is the byte offset of grapheme `k * STRIDE` (non-flat only).
    marks: Vec<usize>,
}

/// The units a positional string method indexes, from a grapheme boundary on:
/// extended grapheme clusters, in which a utf8-c8 synthetic
/// (`SYNTHETIC_MARKER x H H`) is one cluster that breaks on both sides (see
/// [`crate::grapheme_break`]). Yields `(byte offset, unit)` with offsets
/// relative to the full string the iterator was started in.
pub(crate) struct Units<'a> {
    inner: GraphemeIndices<'a>,
    base: usize,
}

impl<'a> Units<'a> {
    /// Units of `s` starting at byte `from`, which must be a unit boundary.
    pub(crate) fn from(s: &'a str, from: usize) -> Self {
        Units {
            inner: s[from..].grapheme_indices(true),
            base: from,
        }
    }
}

impl<'a> Iterator for Units<'a> {
    type Item = (usize, &'a str);

    fn next(&mut self) -> Option<Self::Item> {
        self.inner.next().map(|(i, g)| (i + self.base, g))
    }
}

/// True when `s` has one grapheme per byte. ASCII guarantees one byte per
/// codepoint; the only ASCII sequence that merges two codepoints into one
/// grapheme is `\r\n`.
// Cost: O(n), n = bytes of `s`.
#[inline]
pub(crate) fn is_flat_ascii(s: &str) -> bool {
    let b = s.as_bytes();
    if b.len() >= FLAT_ASCII_WORD_SCAN_MAX {
        // A string with no CR has no CRLF: one byte scan answers the common
        // case without building a substring searcher for the two-byte needle.
        return s.is_ascii() && (!b.contains(&b'\r') || !s.contains("\r\n"));
    }
    // A short string (`.chars` of a name, a message line) is scanned once, a
    // word at a time, for both a non-ASCII byte and a CR: `is_ascii` and the
    // `memchr` for CR each cost more in call and alignment set-up than the
    // whole scan of a few dozen bytes.
    const LO: u64 = 0x0101_0101_0101_0101;
    const HI: u64 = 0x8080_8080_8080_8080;
    const CR: u64 = 0x0d0d_0d0d_0d0d_0d0d;
    let mut any_cr = false;
    let (words, rest) = b.as_chunks::<8>();
    for word in words {
        let w = u64::from_le_bytes(*word);
        if w & HI != 0 {
            return false;
        }
        // The has-zero-byte test on `w ^ CR`: exact for ASCII bytes.
        let x = w ^ CR;
        any_cr |= x.wrapping_sub(LO) & !x & HI != 0;
    }
    for &byte in rest {
        if byte >= 0x80 {
            return false;
        }
        any_cr |= byte == b'\r';
    }
    !any_cr || !s.contains("\r\n")
}

/// Below this length `is_flat_ascii` scans a word at a time; at or above it
/// the vectorized `is_ascii` and `memchr` win.
const FLAT_ASCII_WORD_SCAN_MAX: usize = 64;

#[cfg(test)]
thread_local! {
    /// Indexes built on this thread, for tests that pin how often a caller
    /// rebuilds one (#20231).
    pub(crate) static BUILDS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

impl GraphemeIndex {
    pub(crate) fn build(s: &str) -> Self {
        #[cfg(test)]
        BUILDS.with(|builds| builds.set(builds.get() + 1));
        if is_flat_ascii(s) {
            return GraphemeIndex {
                flat: true,
                len: s.len(),
                marks: Vec::new(),
            };
        }
        let mut marks = Vec::with_capacity(s.len() / (STRIDE * 2) + 1);
        let mut len = 0;
        for (off, _) in Units::from(s, 0) {
            if len % STRIDE == 0 {
                marks.push(off);
            }
            len += 1;
        }
        GraphemeIndex {
            flat: false,
            len,
            marks,
        }
    }

    /// Number of graphemes (`.chars`).
    #[inline]
    pub(crate) fn len(&self) -> usize {
        self.len
    }

    /// True when every grapheme is one byte (ASCII with no `\r\n`), so
    /// grapheme offsets are byte offsets.
    #[inline]
    pub(crate) fn is_flat(&self) -> bool {
        self.flat
    }

    /// Byte offset at which grapheme `g` starts; `s.len()` for `g >= len`.
    // Cost: O(1) for a flat string (inlined), O(STRIDE) otherwise.
    #[inline]
    pub(crate) fn byte_at(&self, s: &str, g: usize) -> usize {
        if g >= self.len {
            return s.len();
        }
        if self.flat {
            return g;
        }
        self.byte_at_marked(s, g)
    }

    /// [`Self::byte_at`] for a string that is not flat: walk from the
    /// nearest checkpoint.
    // Cost: O(STRIDE).
    #[inline(never)]
    fn byte_at_marked(&self, s: &str, g: usize) -> usize {
        let k = g / STRIDE;
        let skip = g - k * STRIDE;
        Units::from(s, self.marks[k])
            .nth(skip)
            .map_or(s.len(), |(off, _)| off)
    }

    /// Byte range of the `count` graphemes starting at grapheme `start`
    /// (both clamped to the string).
    pub(crate) fn byte_range(&self, s: &str, start: usize, count: usize) -> (usize, usize) {
        let b0 = self.byte_at(s, start);
        let end = start.saturating_add(count);
        if self.flat || end >= self.len {
            return (b0, self.byte_at(s, end));
        }
        // Walk forward from `start` when that is shorter than from a checkpoint.
        if count <= STRIDE {
            let b1 = Units::from(s, b0)
                .nth(count)
                .map_or(s.len(), |(off, _)| off);
            return (b0, b1);
        }
        (b0, self.byte_at(s, end))
    }

    /// The grapheme index of byte offset `byte`, or `None` when `byte` does
    /// not fall on a unit boundary. `byte == s.len()` maps to `len`.
    pub(crate) fn grapheme_at_boundary(&self, s: &str, byte: usize) -> Option<usize> {
        if byte >= s.len() {
            return (byte == s.len()).then_some(self.len);
        }
        if self.flat {
            return Some(byte);
        }
        // The last checkpoint at or before `byte`.
        let k = self.marks.partition_point(|&m| m <= byte) - 1;
        for (g, (off, _)) in (k * STRIDE..).zip(Units::from(s, self.marks[k])) {
            if off == byte {
                return Some(g);
            }
            if off > byte {
                return None;
            }
        }
        None
    }

    /// The grapheme index containing byte offset `byte` (rounding down to the
    /// start of the grapheme it falls inside).
    pub(crate) fn grapheme_at(&self, s: &str, byte: usize) -> usize {
        if byte >= s.len() {
            return self.len;
        }
        if self.flat {
            return byte;
        }
        let k = self.marks.partition_point(|&m| m <= byte) - 1;
        for (g, (off, unit)) in (k * STRIDE..).zip(Units::from(s, self.marks[k])) {
            if byte < off + unit.len() {
                return g;
            }
        }
        self.len
    }
}

type Slot = (Weak<StrBody>, Arc<GraphemeIndex>);

thread_local! {
    static CACHE: RefCell<Vec<Slot>> = const { RefCell::new(Vec::new()) };
}

/// The index of an `Arc<String>` payload, from the per-thread cache.
pub(crate) fn index_of_arc(arc: &Arc<StrBody>) -> Arc<GraphemeIndex> {
    if arc.len() < CACHE_MIN_BYTES {
        return Arc::new(GraphemeIndex::build(arc));
    }
    let ptr = Arc::as_ptr(arc);
    let hit = CACHE.with(|c| {
        let mut c = c.borrow_mut();
        let pos = c
            .iter()
            .position(|(w, _)| w.as_ptr() == ptr && w.strong_count() > 0)?;
        // Move to front: the most recently used string is probed first. A
        // scanner reads one string over and over, so the hit is usually
        // already there, and shifting the whole cache to put it back in
        // place was most of a lookup's cost.
        if pos != 0 {
            let slot = c.remove(pos);
            c.insert(0, slot);
        }
        Some(c[0].1.clone())
    });
    if let Some(idx) = hit {
        return idx;
    }
    let idx = Arc::new(GraphemeIndex::build(arc));
    CACHE.with(|c| {
        let mut c = c.borrow_mut();
        // Drop entries whose string is gone, then the least recently used.
        c.retain(|(w, _)| w.strong_count() > 0);
        if c.len() >= CACHE_SLOTS {
            c.pop();
        }
        c.insert(0, (Arc::downgrade(arc), idx.clone()));
    });
    idx
}

/// Run `f` over `v`'s string form and its grapheme index. A `Str` value is
/// borrowed (no copy) and its index comes from the cache; anything else is
/// stringified and indexed on the spot.
/// The number of graphemes in `v`'s string form. A short `Str` is counted in
/// place: building (and dropping) a heap-allocated index just to read its
/// length cost more than the count itself, and a string below the cache
/// threshold never reuses one.
// Cost: O(n), n = bytes, for a string below `CACHE_MIN_BYTES`; O(1)
// amortized above it (the cached index).
pub(crate) fn grapheme_count(v: &Value) -> usize {
    if let ValueView::Str(arc) = v.view()
        && arc.len() < CACHE_MIN_BYTES
    {
        let s = arc.as_str();
        return if is_flat_ascii(s) {
            s.len()
        } else {
            Units::from(s, 0).count()
        };
    }
    with_str_index(v, |_, idx| idx.len())
}

pub(crate) fn with_str_index<R>(v: &Value, f: impl FnOnce(&str, &GraphemeIndex) -> R) -> R {
    if let ValueView::Str(arc) = v.view() {
        let idx = index_of_arc(&arc);
        return f(arc.as_str(), &idx);
    }
    let s = v.to_string_value();
    let idx = GraphemeIndex::build(&s);
    f(&s, &idx)
}

/// `v`'s string form and its grapheme index, owned — for callers that need
/// both across a call back into the interpreter.
pub(crate) fn str_and_index(v: &Value) -> (Arc<StrBody>, Arc<GraphemeIndex>) {
    if let ValueView::Str(arc) = v.view() {
        let arc: Arc<StrBody> = Arc::clone(&arc);
        let idx = index_of_arc(&arc);
        return (arc, idx);
    }
    let s = v.to_string_value();
    let idx = Arc::new(GraphemeIndex::build(&s));
    (Arc::new(s.into()), idx)
}

/// Run `f` over `v`'s string form, borrowing a `Str` payload instead of
/// copying it.
pub(crate) fn with_str<R>(v: &Value, f: impl FnOnce(&str) -> R) -> R {
    // A `Str` by its tag: `view()` decodes every kind through an out-of-line
    // match, and the needle of an `nqp::eqat`/`nqp::index` is nearly always
    // a plain `Str` (#8673).
    if let Some(text) = v.as_str() {
        return f(text);
    }
    if let ValueView::Str(arc) = v.view() {
        return f(arc.as_str());
    }
    f(&v.to_string_value())
}

/// Byte offset of the first occurrence of `needle` in `text` at or after byte
/// `from` that starts and ends on grapheme boundaries — the hit `.index`
/// reports. A byte-level hit inside a grapheme (`"q\x[301]".index("q")`) is
/// skipped, as in Rakudo, whose strings are grapheme arrays.
pub(crate) fn find_graphemes(
    text: &str,
    idx: &GraphemeIndex,
    from: usize,
    needle: &str,
) -> Option<usize> {
    let mut at = from;
    // A one-byte (ASCII) needle -- JSON::Fast's `nqp::index($text, '"', $pos)`
    // -- is searched as a `char`, which is a `memchr`; a `&str` pattern builds
    // a substring searcher on every call (#8673).
    let single = match needle.as_bytes() {
        [b] if b.is_ascii() => Some(*b),
        _ => None,
    };
    loop {
        let found = match single {
            Some(b) => text[at..].find(char::from(b)),
            None => text[at..].find(needle),
        };
        let b = at + found?;
        if idx.grapheme_at_boundary(text, b).is_some()
            && idx.grapheme_at_boundary(text, b + needle.len()).is_some()
        {
            return Some(b);
        }
        // Resume just past this hit's first char.
        at = b + text[b..].chars().next().map_or(1, char::len_utf8);
        if at > text.len() {
            return None;
        }
    }
}

/// `text` with up to `limit` (all when `None`) occurrences of the non-empty
/// `needle` replaced by `repl`, matching only hits that start and end on
/// grapheme boundaries (`"\x[FF76]\x[FF9E]".subst("\x[FF76]", "Y")` is
/// unchanged, as in Rakudo) — `str::replace` would split the grapheme.
///
/// Cost: O(n + r*m), n = bytes of `text`, r = replacements, m = bytes of `repl`.
pub(crate) fn replace_graphemes(
    text: &str,
    needle: &str,
    repl: &str,
    limit: Option<usize>,
) -> String {
    let idx = GraphemeIndex::build(text);
    let mut out = String::with_capacity(text.len());
    let mut at = 0;
    let mut done = 0;
    while limit.is_none_or(|l| done < l)
        && let Some(b) = find_graphemes(text, &idx, at, needle)
    {
        out.push_str(&text[at..b]);
        out.push_str(repl);
        at = b + needle.len();
        done += 1;
    }
    out.push_str(&text[at..]);
    out
}

/// Byte offset of the last occurrence of `needle` that starts at or before
/// byte `max_start` and starts and ends on grapheme boundaries (`.rindex`).
pub(crate) fn rfind_graphemes(
    text: &str,
    idx: &GraphemeIndex,
    max_start: usize,
    needle: &str,
) -> Option<usize> {
    let mut limit =
        text.floor_char_boundary(max_start.saturating_add(needle.len()).min(text.len()));
    loop {
        let b = text[..limit].rfind(needle)?;
        if idx.grapheme_at_boundary(text, b).is_some()
            && idx.grapheme_at_boundary(text, b + needle.len()).is_some()
        {
            return Some(b);
        }
        // Any earlier hit ends before this one does.
        let l = (b + needle.len()).checked_sub(1)?;
        limit = text.floor_char_boundary(l);
    }
}

#[cfg(test)]
#[path = "grapheme_index_tests.rs"]
mod tests;
