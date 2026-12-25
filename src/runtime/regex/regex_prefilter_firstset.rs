//! [`FirstSet`], the set of characters a match may begin with — the data half
//! of the ADR-0099 Stage 1 scan prefilter, split out from the analysis that
//! composes it ([`super::regex_prefilter_analysis`]) and the scan that consumes
//! it ([`super::regex_prefilter`]).
//!
//! The per-atom constructors at the bottom of this file are the leaves that
//! analysis composes: one atom in, the characters it can match at a start
//! position out. They are here rather than there because each is a statement
//! about what a `FirstSet` holds, and because ADR-0099 §4 constraint 1 puts
//! one rule on all of them — the class constructor *calls* the engine's own
//! evaluator over the ASCII range instead of restating its table, so `\w`,
//! `<:Lu>` and every negated or `:i` combination of them cannot drift from
//! what the engine matches.

use super::super::*;
use super::regex_eval_class::class_matches_ignorecase;
use crate::regex_syntax::case_runs::casefold_iter;
use crate::runtime::unicode::{check_unicode_property, check_unicode_property_with_args};
use crate::runtime::unicode_name_prop::is_name_regex_test;

/// A superset of the characters that can appear at the first position of a
/// match.
///
/// ASCII is exact and lives in a 128-bit bitmap — that is the whole point of
/// the structure, since rejecting a position must cost about one instruction
/// rather than the ~983 an engine entry costs (ADR-0099 §2.4). Non-ASCII is
/// deliberately coarse: either *every* non-ASCII character is admitted (the
/// conservative default, `non_ascii: None`) or an explicit short list is. That
/// asymmetry is the right trade because enumerating the reverse case-fold
/// closure, or the members of a Unicode property, over the whole of Unicode
/// would cost far more than the scan it is meant to save — and admitting a
/// character only ever costs a wasted engine entry, never a wrong answer.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct FirstSet {
    /// One bit per ASCII character; `ascii[i >> 6] & (1 << (i & 63))`.
    ascii: [u64; 2],
    /// `None` — every non-ASCII character may start a match; `Some(list)` —
    /// only these (sorted, deduplicated, and in practice at most a handful).
    non_ascii: Option<Vec<char>>,
    /// Some part of this set was derived through a *scoped* `:ignoremark`,
    /// whose sub-pattern is matched against the mark-stripped subject rather
    /// than against the subject itself. The characters are then a statement
    /// about the stripped text, which only lines up with the original text at
    /// a grapheme-cluster boundary — see [`FirstSet::admits_at`], which is
    /// what every scan must consult instead of [`FirstSet::contains`].
    mark_skewed: bool,
}

impl FirstSet {
    /// Nothing at all: no ASCII character, no non-ASCII character.
    pub(crate) fn empty() -> Self {
        FirstSet {
            ascii: [0; 2],
            non_ascii: Some(Vec::new()),
            mark_skewed: false,
        }
    }

    /// No ASCII character, but every non-ASCII one — the starting point for
    /// any set derived from a predicate this module only evaluates over ASCII.
    pub(super) fn ascii_none_rest_all() -> Self {
        FirstSet {
            ascii: [0; 2],
            non_ascii: None,
            mark_skewed: false,
        }
    }

    /// Every character.
    pub(super) fn universal() -> Self {
        FirstSet {
            ascii: [u64::MAX; 2],
            non_ascii: None,
            mark_skewed: false,
        }
    }

    pub(super) fn single(c: char) -> Self {
        let mut set = FirstSet::empty();
        set.insert(c);
        set
    }

    pub(super) fn insert(&mut self, c: char) {
        let cp = c as u32;
        if cp < 128 {
            self.ascii[(cp >> 6) as usize] |= 1u64 << (cp & 63);
        } else if let Some(list) = self.non_ascii.as_mut()
            && let Err(at) = list.binary_search(&c)
        {
            list.insert(at, c);
        }
    }

    /// Record that this set was derived against the mark-stripped subject, so
    /// every scan consulting it must allow for the stripping (see the field's
    /// doc comment and [`FirstSet::admits_at`]).
    ///
    /// Every non-ASCII character is admitted along with the flag, and that is
    /// not a precision choice but the soundness of the whole derivation: under
    /// `:ignoremark` a precomposed `é` is stripped to `e`, so the set's `'e'`
    /// is a claim about a subject character that may be spelled any number of
    /// ways. The reverse mapping is bounded only by Unicode's composition
    /// tables, which is exactly the enumeration this module does not do.
    pub(super) fn set_mark_skewed(&mut self) {
        self.mark_skewed = true;
        self.non_ascii = None;
    }

    /// Whether [`FirstSet::set_mark_skewed`] was applied: the set's answer at
    /// a position then reads the character before it too.
    // Cost: O(1).
    pub(super) fn is_mark_skewed(&self) -> bool {
        self.mark_skewed
    }

    /// Drop an ASCII character from the set, for a character a *negative*
    /// composite-class item provably rejects
    /// ([`super::regex_prefilter_composite`]).
    ///
    /// Only ASCII: the non-ASCII half is a wholesale admit-or-list policy, and
    /// narrowing it would need the enumeration this module deliberately does
    /// not do. Removing on anything less than proof is the one unsound
    /// direction, so every caller owes that proof.
    pub(super) fn remove_ascii(&mut self, c: char) {
        let cp = c as u32;
        if cp < 128 {
            self.ascii[(cp >> 6) as usize] &= !(1u64 << (cp & 63));
        }
    }

    pub(super) fn union(&mut self, other: &FirstSet) {
        // One skewed contributor skews the union: the scan cannot tell which
        // branch's characters a given position was rejected by.
        self.mark_skewed |= other.mark_skewed;
        self.ascii[0] |= other.ascii[0];
        self.ascii[1] |= other.ascii[1];
        match (self.non_ascii.as_mut(), other.non_ascii.as_ref()) {
            (None, _) => {}
            (Some(_), None) => self.non_ascii = None,
            (Some(mine), Some(theirs)) => {
                for &c in theirs {
                    if let Err(at) = mine.binary_search(&c) {
                        mine.insert(at, c);
                    }
                }
            }
        }
    }

    /// Whether `c` may begin a match. The ASCII path — the one that decides
    /// the scan — is a shift and a mask.
    #[inline]
    pub(crate) fn contains(&self, c: char) -> bool {
        let cp = c as u32;
        if cp < 128 {
            self.ascii[(cp >> 6) as usize] & (1u64 << (cp & 63)) != 0
        } else {
            match self.non_ascii.as_ref() {
                None => true,
                Some(list) => list.binary_search(&c).is_ok(),
            }
        }
    }

    /// Whether a match may begin at `chars[i]` — the question a scan actually
    /// asks, and the one every scan must ask instead of [`FirstSet::contains`].
    ///
    /// For an ordinary set the two are the same: the engine matches the
    /// pattern's leading atom against `chars[i]` itself, so a character the set
    /// rejects provably cannot start a match.
    ///
    /// A **mark-skewed** set is a statement about the *stripped* subject, and
    /// the engine enters a scoped `:ignoremark` sub-pattern at
    /// `original_to_stripped(i)` — the first stripped character whose grapheme
    /// starts at or after `i`. Two facts make the ASCII bits usable anyway:
    ///
    /// - when `i` starts a grapheme cluster whose first base is `chars[i]`, the
    ///   stripped subject there begins with exactly `chars[i]`, so the set
    ///   answers about the right character. An ASCII character is never a
    ///   combining mark, a Prepend or a Format character, so it is always its
    ///   cluster's first base;
    /// - when `i` does *not* start a cluster, stripping skips forward past it
    ///   and the set says nothing about `chars[i]` — so such a position must be
    ///   admitted unconditionally.
    ///
    /// The cheap sufficient test for the first case is that `chars[i - 1]` is
    /// ASCII and the pair is not `\r\n`: UAX #29 breaks between every other
    /// pair of ASCII characters (Prepend, Extend, ZWJ, regional indicators,
    /// Hangul and Extended_Pictographic are all non-ASCII), and a non-ASCII
    /// `chars[i]` is admitted by the set already. Anything else falls back to
    /// admitting the position, which costs one wasted engine entry near a
    /// non-ASCII character and never a wrong answer.
    ///
    /// Every set is also a statement about *single-codepoint* graphemes only:
    /// a class atom tests a multi-codepoint cluster by rules of its own (an
    /// enumerated character never equals `x` + U+0301, so `<-[a..z]>` matches
    /// that cluster although it rejects `x`; see `class_matches_cluster_base`).
    /// A position that starts such a cluster is therefore always admitted
    /// (a mark-skewed set already speaks about the stripped base, see below).
    /// When the next codepoint is ASCII (or there is none) nothing can extend
    /// `chars[i]` — no ASCII codepoint is a mark, ZWJ or other extender — so
    /// the only multi-codepoint cluster starting there is `\r\n`. That is
    /// answered inline: this is the per-position reject path of every
    /// prefiltered scan, where a call into `grapheme_end` is a measurable
    /// share of the scan (#11145). Anything else asks `grapheme_end`.
    #[inline]
    pub(crate) fn admits_at(&self, chars: &[char], i: usize) -> bool {
        let c = chars[i];
        if self.contains(c) {
            return true;
        }
        if !self.mark_skewed {
            return match chars.get(i + 1) {
                None => false,
                Some(&next) if next.is_ascii() => c == '\r' && next == '\n',
                Some(_) => super::regex_helpers::grapheme_end(chars, i) > i + 1,
            };
        }
        if i == 0 {
            return false;
        }
        let prev = chars[i - 1];
        !prev.is_ascii() || (prev == '\r' && chars[i] == '\n')
    }

    /// [`FirstSet::admits_at`] for a caller that asks several sets about the
    /// same position: whether a multi-character grapheme cluster starts at
    /// `i` (the `grapheme_end` question) is answered once and kept in
    /// `cluster` for the next set.
    // Cost: O(1) amortized; the first cluster question per position as
    // `admits_at`.
    #[inline]
    pub(crate) fn admits_at_sharing(
        &self,
        chars: &[char],
        i: usize,
        cluster: &mut Option<bool>,
    ) -> bool {
        let c = chars[i];
        if self.contains(c) {
            return true;
        }
        if !self.mark_skewed {
            return match chars.get(i + 1) {
                None => false,
                Some(&next) if next.is_ascii() => c == '\r' && next == '\n',
                Some(_) => *cluster
                    .get_or_insert_with(|| super::regex_helpers::grapheme_end(chars, i) > i + 1),
            };
        }
        if i == 0 {
            return false;
        }
        let prev = chars[i - 1];
        !prev.is_ascii() || (prev == '\r' && chars[i] == '\n')
    }

    /// The first position in `from..=last` that [`FirstSet::admits_at`]
    /// admits — the scan loop of every first-set narrowed scan, answering
    /// exactly what asking `admits_at` at each position in turn would.
    ///
    /// Asked one position at a time, `admits_at` must look one character
    /// ahead at every rejected position, because a cluster that starts there
    /// is always admitted. This loop reads each character once instead:
    ///
    /// - an ASCII character is tested against the bitmap with `\r` added, so
    ///   a `\r` the set rejects (which may start the `\r\n` cluster) goes to
    ///   the exact `admits_at` check, as does every character the set holds;
    /// - a non-ASCII character is the only thing that can extend the cluster
    ///   of the character before it, so meeting one first asks `admits_at`
    ///   about the preceding ASCII position (when it is in range), then about
    ///   its own position;
    /// - the character just past `last` can still extend `last`'s cluster,
    ///   so it gets the same look-back once the loop ends.
    ///
    /// A look-back never yields a position twice: one the loop already
    /// admitted returned it, and one it rejected is rejected again. A
    /// mark-skewed set's rule looks at the previous character rather than the
    /// next one, so it keeps the position-by-position walk.
    // Cost: O(n), n = last - from + 1; one load and a bit test per ASCII
    // position the set rejects.
    pub(crate) fn find_admitted(&self, chars: &[char], from: usize, last: usize) -> Option<usize> {
        self.find_admitted_swept(chars, from, last, None, None)
    }

    /// The characters [`Self::find_admitted_swept`] sweeps for: the ASCII
    /// characters this set holds plus `\r`, when there are at most four
    /// (padded by repeating one), and the set is not mark-skewed. Worked out
    /// once per pattern by its [`super::regex_prefilter::Prefilter`].
    // Cost: O(1).
    pub(crate) fn sweep_set(&self) -> Option<[char; 4]> {
        if self.mark_skewed {
            return None;
        }
        let mut mask = self.ascii;
        mask[0] |= 1u64 << (b'\r' & 63);
        if mask[0].count_ones() + mask[1].count_ones() > 4 {
            return None;
        }
        let mut set = ['\r'; 4];
        let mut n = 0;
        for (word, bits) in mask.iter().enumerate() {
            let mut bits = *bits;
            while bits != 0 {
                set[n] = char::from((word as u8) * 64 + bits.trailing_zeros() as u8);
                n += 1;
                bits &= bits - 1;
            }
        }
        Some(set)
    }

    /// [`Self::find_admitted`], with `sweep` ([`Self::sweep_set`]) letting it
    /// skip a run of rejected ASCII characters a block at a time: the walk
    /// below only steps past an ASCII character the mask rejects, so it may
    /// start at the first one that is not ASCII or is in `sweep`. On an
    /// all-ASCII subject, `ascii` (a byte search for the same set) finds that
    /// character instead.
    // Cost: as `find_admitted`; with `sweep`, the rejected run before the
    // first candidate is tested a block of SWEEP_BLOCK at a time, or with
    // `ascii` at vector speed.
    pub(crate) fn find_admitted_swept(
        &self,
        chars: &[char],
        from: usize,
        last: usize,
        sweep: Option<[char; 4]>,
        ascii: Option<&super::regex_prefilter_ascii::AsciiScan>,
    ) -> Option<usize> {
        if self.mark_skewed {
            return (from..=last).find(|&i| self.admits_at(chars, i));
        }
        let mut mask = self.ascii;
        mask[0] |= 1u64 << (b'\r' & 63);
        let ascii_rejected_before =
            |j: usize| j >= from && chars[j].is_ascii() && !self.contains(chars[j]);
        let start = match (ascii, sweep) {
            (Some(scan), _) => scan.first_in_set(from, last),
            (None, Some(set)) => first_not_rejected(chars, from, last, set),
            (None, None) => from,
        };
        // A slice walk: no per-step bounds check, and none of
        // `RangeInclusive`'s exhaustion bookkeeping, on what is the scan's
        // innermost loop over the whole subject.
        let window = chars.get(start..=last).unwrap_or(&[]);
        for (k, &c) in window.iter().enumerate() {
            let i = start + k;
            let cp = c as u32;
            if cp < 128 {
                if mask[(cp >> 6) as usize] & (1u64 << (cp & 63)) != 0 && self.admits_at(chars, i) {
                    return Some(i);
                }
                continue;
            }
            if i > from && ascii_rejected_before(i - 1) && self.admits_at(chars, i - 1) {
                return Some(i - 1);
            }
            if self.admits_at(chars, i) {
                return Some(i);
            }
        }
        let after = last + 1;
        if after < chars.len()
            && !chars[after].is_ascii()
            && ascii_rejected_before(last)
            && self.admits_at(chars, last)
        {
            return Some(last);
        }
        None
    }

    /// A set that admits everything constrains nothing, so applying it would
    /// be pure overhead.
    pub(crate) fn is_universal(&self) -> bool {
        self.ascii == [u64::MAX; 2] && self.non_ascii.is_none()
    }

    pub(super) fn is_empty(&self) -> bool {
        self.ascii == [0; 2] && self.non_ascii.as_ref().is_some_and(|l| l.is_empty())
    }
}

/// Block size of [`first_not_rejected`]'s sweep (as `regex_prefilter_find`'s).
const SWEEP_BLOCK: usize = 32;

/// The first index in `from..=last` whose character is not ASCII or is one of
/// `set`, or `last + 1` when every one is ASCII outside it.
// Cost: O(n), n = last - from + 1, a block of SWEEP_BLOCK characters per
// branch-free test of equalities and a shift (vectorizable, as
// `regex_prefilter_find::find_char`'s).
fn first_not_rejected(chars: &[char], from: usize, last: usize, set: [char; 4]) -> usize {
    if from > last {
        return from;
    }
    let hit = |x: char| {
        ((x as u32) >> 7 != 0) | (x == set[0]) | (x == set[1]) | (x == set[2]) | (x == set[3])
    };
    let (blocks, remainder) = chars[from..=last].as_chunks::<SWEEP_BLOCK>();
    let mut base = from;
    for block in blocks {
        if block.iter().fold(false, |found, &x| found | hit(x)) {
            return base + block.iter().position(|&x| hit(x)).unwrap_or(SWEEP_BLOCK);
        }
        base += SWEEP_BLOCK;
    }
    base + remainder
        .iter()
        .position(|&x| hit(x))
        .unwrap_or(remainder.len())
}

/// The characters a literal atom can match at a start position.
///
/// Without `:i` that is the character itself. With it, the engine compares
/// case-folded texts (`regex_match_atom_simple.rs`), so this enumerates the
/// ASCII characters whose fold begins as the literal's does —
/// the fold closure, not a folded needle: a folded needle is unsound because
/// multi-character folds (`ß`/`SS`, `ﬁ`/`fi`) make a case-folded literal
/// *variable-length* (ADR-0099 §4 constraint 2). Every non-ASCII character is
/// admitted, since the reverse closure over Unicode reaches ASCII targets from
/// far away (`K` U+212A lowercases to `k`, `ſ` U+017F to `s`).
pub(super) fn literal_first_set(ch: char, ignore_case: bool) -> FirstSet {
    if !ignore_case {
        return FirstSet::single(ch);
    }
    // `ß` starts where an `s` is.
    let want = casefold_iter(ch).next();
    let mut set = FirstSet::ascii_none_rest_all();
    for cp in 0u8..128 {
        let c = cp as char;
        if casefold_iter(c).next() == want {
            set.insert(c);
        }
    }
    set
}

/// The characters a character-class atom can match at a start position,
/// derived by asking the engine's own evaluator about each ASCII character
/// rather than by restating its table (see the module doc comment).
pub(super) fn class_first_set(class: &CharClass, ignore_case: bool) -> FirstSet {
    let mut set = if class_is_ascii_only(class, ignore_case) {
        FirstSet::empty()
    } else {
        FirstSet::ascii_none_rest_all()
    };
    for cp in 0u8..128 {
        let c = cp as char;
        if class_matches_ignorecase(class, c, ignore_case) {
            set.insert(c);
        }
    }
    // `\r\n` is one grapheme, and the class arm accepts a class containing
    // `\n` at the `\r` that starts it.
    if set.contains('\n') {
        set.insert('\r');
    }
    // A `Grapheme` item matches a whole multi-codepoint cluster, which the
    // per-character evaluator above necessarily answers `false` for — the
    // comparison happens at the atom, where the subject text is. Its leading
    // codepoint is the one a scan position would be tested at.
    for item in &class.items {
        if let ClassItem::Grapheme(g) = item
            && let Some(lead) = g.chars().next()
        {
            set.insert(lead);
        }
    }
    set
}

/// Whether `class` provably matches no non-ASCII character, which is what
/// lets its first-set be exact rather than "ASCII plus everything else".
///
/// Deliberately a short whitelist of the items whose non-ASCII behaviour is
/// obvious from the item itself: an explicit character or range below U+0080.
/// (`\d` is not one: it is `CCLASS_NUMERIC`, every script's `Nd`.) A negated class
/// matches almost every non-ASCII character by construction; under `:i` a
/// non-ASCII character can fold onto an ASCII member; and a `Grapheme` entry is
/// compared in NFC against a normalized subject cluster, so its leading
/// codepoint as stored is not quite a promise about the subject's. None of the
/// three qualifies.
pub(super) fn class_is_ascii_only(class: &CharClass, ignore_case: bool) -> bool {
    if class.negated || ignore_case {
        return false;
    }
    class.items.iter().all(|item| match item {
        ClassItem::Char(c) => c.is_ascii(),
        ClassItem::Range(a, b) => a.is_ascii() && b.is_ascii(),
        _ => false,
    })
}

/// The characters a `<:prop>` atom can match at a start position, derived by
/// asking the engine's own property predicate about each ASCII character
/// rather than by restating any property table (see the module doc comment).
///
/// The engine's arm tests `chars[pos]` directly — no case folding (`:i` does
/// not reach a property test) and no `\r\n` substitution — so the ASCII half is
/// exact. It also refuses a position that is not a grapheme boundary, which
/// only ever removes matches, so ignoring that here stays on the safe side.
/// Every non-ASCII character is admitted: enumerating a property's members over
/// the whole of Unicode would cost far more than the scan it saves.
pub(super) fn unicode_prop_first_set(name: &str, negated: bool, args: Option<&str>) -> FirstSet {
    // A `<:name(/.../)>` regex is run by the regex engine at match time (see
    // `Interpreter::unicode_property_holds`); the free predicate cannot answer
    // it, so admit everything.
    if is_name_regex_test(name, args) {
        return FirstSet::universal();
    }
    let mut set = FirstSet::ascii_none_rest_all();
    for cp in 0u8..128 {
        let c = cp as char;
        let holds = match args {
            Some(a) => check_unicode_property_with_args(name, a, c),
            None => check_unicode_property(name, c),
        };
        if holds != negated {
            set.insert(c);
        }
    }
    set
}

/// `\n` as the engine's `Newline` atom defines it.
pub(super) fn newline_first_set() -> FirstSet {
    let mut set = FirstSet::empty();
    for c in [
        '\n', '\u{0B}', '\u{0C}', '\r', '\u{85}', '\u{2028}', '\u{2029}',
    ] {
        set.insert(c);
    }
    set
}

pub(super) fn whitespace_first_set() -> FirstSet {
    let mut set = FirstSet::ascii_none_rest_all();
    for cp in 0u8..128 {
        let c = cp as char;
        if crate::builtins::cclass::is_space(c) {
            set.insert(c);
        }
    }
    set
}

#[cfg(test)]
mod admits_at_sharing_tests {
    use super::FirstSet;

    /// `admits_at_sharing` answers as `admits_at` for every set asked about
    /// one position in turn, whether the shared cluster answer is fresh or
    /// carried over from the set before.
    #[test]
    fn admits_at_sharing_agrees_with_admits_at() {
        let mut skewed = FirstSet::single('a');
        skewed.set_mark_skewed();
        let sets = [
            FirstSet::single('a'),
            FirstSet::single('\u{561}'),
            FirstSet::single('\r'),
            FirstSet::empty(),
            FirstSet::ascii_none_rest_all(),
            skewed,
        ];
        let texts = ["a\u{561}b", "\u{561}\u{301}x", "\r\nz", "e\u{301}", "\u{561}\u{562}"];
        for text in texts {
            let chars: Vec<char> = text.chars().collect();
            for i in 0..chars.len() {
                let mut cluster = None;
                for set in &sets {
                    assert_eq!(
                        set.admits_at_sharing(&chars, i, &mut cluster),
                        set.admits_at(&chars, i),
                        "{text:?} at {i}"
                    );
                }
            }
        }
    }
}
