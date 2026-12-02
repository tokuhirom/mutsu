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
use std::sync::Arc;

/// The shortest subject a scan searches by bytes.
pub(super) const ASCII_SCAN_MIN: usize = 256;

/// What a scan searches an all-ASCII subject for.
pub(crate) enum AsciiSearch {
    /// A literal's occurrences. `None`: the literal holds a non-ASCII
    /// character, so it occurs nowhere in an ASCII subject.
    Literal(Option<Finder<'static>>),
    /// The next character of a set of at most three bytes (padded by
    /// repeating one).
    Set { bytes: [u8; 3], len: usize },
}

/// An all-ASCII subject's text and the search a scan runs over it.
pub(crate) struct AsciiScan {
    text: Arc<StrBody>,
    search: AsciiSearch,
}

impl AsciiScan {
    /// A scan for `needle`'s occurrences.
    // Cost: O(m), m = needle.len() (the searcher's setup).
    pub(super) fn literal(text: Arc<StrBody>, needle: &[char]) -> Self {
        let finder = needle
            .iter()
            .all(char::is_ascii)
            .then(|| {
                let bytes: Vec<u8> = needle.iter().map(|&c| c as u8).collect();
                Finder::new(&bytes).into_owned()
            });
        AsciiScan {
            text,
            search: AsciiSearch::Literal(finder),
        }
    }

    /// A scan for the next character of `set` (a first-set sweep, see
    /// `FirstSet::sweep_set`), when it holds at most three distinct
    /// characters; `None` otherwise.
    // Cost: O(1).
    pub(super) fn set(text: Arc<StrBody>, set: [char; 4]) -> Option<Self> {
        let mut bytes = [0u8; 3];
        let mut len = 0;
        for c in set {
            let b = u8::try_from(c).ok().filter(u8::is_ascii)?;
            if bytes[..len].contains(&b) {
                continue;
            }
            if len == 3 {
                return None;
            }
            bytes[len] = b;
            len += 1;
        }
        Some(AsciiScan {
            text,
            search: AsciiSearch::Set { bytes, len },
        })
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
    // Cost: O(n), n = last - from + 1, at vector speed.
    pub(crate) fn first_in_set(&self, from: usize, last: usize) -> usize {
        let AsciiSearch::Set { bytes: set, len } = &self.search else {
            return from;
        };
        if from > last {
            return from;
        }
        let window = &self.bytes()[from..=last];
        let found = match len {
            1 => memchr::memchr(set[0], window),
            2 => memchr::memchr2(set[0], set[1], window),
            _ => memchr::memchr3(set[0], set[1], set[2], window),
        };
        found.map_or(last + 1, |i| from + i)
    }
}
