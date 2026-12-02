//! Byte search for a scan over a long all-ASCII subject (#19793).
//!
//! On an all-ASCII subject a byte index is a char index, so the questions the
//! prefilter scan asks of the `[char]` view — where does this literal occur,
//! where is the next character of a small set — can be asked of the text's
//! bytes instead, where the `memchr` crate answers them with vector
//! instructions picked at run time for the CPU it runs on. The answers are
//! exactly those of the `[char]` searches in `regex_prefilter_find` and
//! `regex_prefilter_firstset`; only the speed differs.
//!
//! Only a subject of at least [`ASCII_SCAN_MIN`] characters takes this path:
//! building a substring searcher costs more than a short subject's whole
//! walk.

use crate::value::StrBody;
use memchr::memmem::Finder;
use std::cell::Cell;
use std::sync::Arc;

/// The shortest subject a scan searches by bytes.
pub(super) const ASCII_SCAN_MIN: usize = 256;

/// What a scan searches an all-ASCII subject for.
pub(crate) enum AsciiSearch {
    /// A literal's occurrences. `None`: the literal holds a non-ASCII
    /// character, so it occurs nowhere in an ASCII subject.
    Literal(Option<Arc<Finder<'static>>>),
    /// The next character of a set of at most [`ASCII_SET_MAX`] bytes, as
    /// one or two groups of at most three, each searched by its own
    /// `memchr`/`memchr2`/`memchr3` with its next hit remembered.
    Set {
        groups: [SetGroup; 2],
        count: usize,
    },
}

/// The largest first set a byte search handles: two `memchr3` groups.
pub(crate) const ASCII_SET_MAX: usize = 6;

/// One `memchr`-sized group of a [`AsciiSearch::Set`], and the result of its
/// last search: `(from, last, hit)`, where `hit` is the first index in
/// `from..=last` holding a byte of the group, or `usize::MAX` when none does. A scan's starts only move forward and its last
/// start is fixed, so the hit answers every later search from a position at
/// or before it, and two groups searched in turn never re-walk what one of
/// them already passed.
pub(crate) struct SetGroup {
    bytes: [u8; 3],
    len: usize,
    last_hit: Cell<(usize, usize, usize)>,
}

impl SetGroup {
    fn new(bytes: &[u8]) -> Self {
        let mut own = [0u8; 3];
        own[..bytes.len()].copy_from_slice(bytes);
        SetGroup {
            bytes: own,
            len: bytes.len(),
            last_hit: Cell::new((usize::MAX, 0, usize::MAX)),
        }
    }

    /// The first index in `from..=last` holding a byte of the group, or
    /// `usize::MAX`.
    // Cost: O(n), n = last - from + 1, at vector speed; O(1) when the last
    // search already answers it.
    fn next_hit(&self, subject: &[u8], from: usize, last: usize) -> usize {
        let (searched, searched_last, hit) = self.last_hit.get();
        if searched <= from && searched_last == last && hit >= from {
            return hit;
        }
        let window = &subject[from..=last];
        let b = &self.bytes;
        let found = match self.len {
            1 => memchr::memchr(b[0], window),
            2 => memchr::memchr2(b[0], b[1], window),
            _ => memchr::memchr3(b[0], b[1], b[2], window),
        };
        let hit = found.map_or(usize::MAX, |i| from + i);
        self.last_hit.set((from, last, hit));
        hit
    }
}

/// An all-ASCII subject's text and the search a scan runs over it.
pub(crate) struct AsciiScan {
    text: Arc<StrBody>,
    search: AsciiSearch,
}

impl AsciiScan {
    /// The searcher for `needle`'s occurrences in an ASCII subject: `None`
    /// when it holds a non-ASCII character and so occurs in none. A pattern's
    /// fixed literal builds it once (`Prefilter::ascii_finder`).
    // Cost: O(m), m = needle.len() (the searcher's setup).
    pub(super) fn finder(needle: &[char]) -> Option<Arc<Finder<'static>>> {
        needle.iter().all(char::is_ascii).then(|| {
            let bytes: Vec<u8> = needle.iter().map(|&c| c as u8).collect();
            Arc::new(Finder::new(&bytes).into_owned())
        })
    }

    /// A scan for the occurrences of the literal `finder` searches for
    /// ([`Self::finder`]).
    // Cost: O(1).
    pub(super) fn literal(text: Arc<StrBody>, finder: Option<Arc<Finder<'static>>>) -> Self {
        AsciiScan {
            text,
            search: AsciiSearch::Literal(finder),
        }
    }

    /// A scan for the next byte of `bytes` (a first set's
    /// `FirstSet::ascii_bytes`: distinct, at most [`ASCII_SET_MAX`]).
    // Cost: O(1).
    pub(super) fn set(text: Arc<StrBody>, bytes: &[u8]) -> Self {
        debug_assert!(!bytes.is_empty() && bytes.len() <= ASCII_SET_MAX);
        let (first, rest) = bytes.split_at(bytes.len().min(3));
        AsciiScan {
            text,
            search: AsciiSearch::Set {
                groups: [SetGroup::new(first), SetGroup::new(rest)],
                count: if rest.is_empty() { 1 } else { 2 },
            },
        }
    }

    fn bytes(&self) -> &[u8] {
        self.text.as_str().as_bytes()
    }

    /// The smallest `i` with `from <= i <= last` where the literal (of
    /// `needle_len` characters) occurs, as `regex_prefilter_find::find_literal`
    /// answers it. A scan built by [`Self::set`] answers `None`.
    // Cost: O(n), n = last - from + needle_len, at vector speed.
    pub(super) fn find_literal(&self, needle_len: usize, from: usize, last: usize) -> Option<usize> {
        let AsciiSearch::Literal(finder) = &self.search else {
            return None;
        };
        let bytes = self.bytes();
        let last = last.min(bytes.len().checked_sub(needle_len)?);
        if from > last {
            return None;
        }
        let finder = finder.as_ref()?;
        finder
            .find(&bytes[from..last + needle_len])
            .map(|i| from + i)
    }

    /// The first index in `from..=last` holding a character of the set, or
    /// `last + 1` when there is none — `first_not_rejected` of
    /// `regex_prefilter_firstset`, on a subject with no non-ASCII character.
    /// A scan built by [`Self::literal`] answers `from`.
    // Cost: O(n), n = last - from + 1, at vector speed, over one scan's
    // successive calls together (each group's remembered hit).
    pub(crate) fn first_in_set(&self, from: usize, last: usize) -> usize {
        let AsciiSearch::Set { groups, count } = &self.search else {
            return from;
        };
        if from > last {
            return from;
        }
        let subject = self.bytes();
        let hit = groups[..*count]
            .iter()
            .map(|g| g.next_hit(subject, from, last))
            .min()
            .unwrap_or(usize::MAX);
        hit.min(last + 1)
    }
}

#[cfg(test)]
mod tests {
    use super::AsciiScan;
    use super::super::regex_prefilter_find::find_literal;
    use crate::value::StrBody;
    use std::sync::Arc;

    fn subjects() -> Vec<String> {
        vec![
            String::new(),
            "a".repeat(300),
            format!("{}b", "a".repeat(299)),
            "abc def\r\nghi ".repeat(40),
            "xyzzy QQ x\r".repeat(33),
        ]
    }

    #[test]
    fn literal_agrees_with_char_search() {
        let needles = ["a", "ab", "b", "QQ", "\r\n", "zz", "é", "def\r\ngh", ""];
        for s in subjects() {
            let chars: Vec<char> = s.chars().collect();
            let text = Arc::new(StrBody::from(s.clone()));
            for n in needles {
                let needle: Vec<char> = n.chars().collect();
                let scan = AsciiScan::literal(Arc::clone(&text), AsciiScan::finder(&needle));
                for (from, last) in [(0, usize::MAX), (0, 5), (7, 200), (299, 300), (400, 10)] {
                    assert_eq!(
                        scan.find_literal(needle.len(), from, last),
                        find_literal(&chars, &needle, from, last),
                        "{s:?} {n:?} {from} {last}"
                    );
                }
            }
        }
    }

    #[test]
    fn set_agrees_with_char_walk() {
        let sets: [&[u8]; 4] = [b"\r", b"zZ\r", b"Qab\r", b"wxyz\r"];
        for s in subjects() {
            let chars: Vec<char> = s.chars().collect();
            let text = Arc::new(StrBody::from(s.clone()));
            let n = chars.len();
            if n == 0 {
                continue;
            }
            let last = n - 1;
            for set in sets {
                let want_from = |from: usize, last: usize| {
                    (from..=last)
                        .find(|&i| set.contains(&(chars[i] as u8)))
                        .unwrap_or(last + 1)
                };
                // One scan's successive searches, as the scan makes them:
                // `from` only moves forward and `last` stays fixed.
                let scan = AsciiScan::set(Arc::clone(&text), set);
                let mut from = 0;
                while from <= last {
                    let want = want_from(from, last);
                    assert_eq!(scan.first_in_set(from, last), want, "{s:?} {set:?} {from}");
                    from = want + 1;
                }
                // A fresh scan over a window.
                let scan = AsciiScan::set(Arc::clone(&text), set);
                let (from, last) = (3.min(last), 50.min(last));
                assert_eq!(scan.first_in_set(from, last), want_from(from, last), "{s:?} {set:?}");
            }
        }
    }
}
