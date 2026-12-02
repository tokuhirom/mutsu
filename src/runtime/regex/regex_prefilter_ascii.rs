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
    Literal(Option<Arc<Finder<'static>>>),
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
        let sets = [['\r'; 4], ['z', 'Z', '\r', '\r'], ['Q', 'a', '\r', 'b']];
        for s in subjects() {
            let chars: Vec<char> = s.chars().collect();
            let text = Arc::new(StrBody::from(s.clone()));
            for set in sets {
                let scan = AsciiScan::set(Arc::clone(&text), set);
                let Some(scan) = scan else {
                    // Four distinct characters: no byte search.
                    assert_eq!(set, ['Q', 'a', '\r', 'b']);
                    continue;
                };
                let n = chars.len();
                for (from, last) in [(0, n.saturating_sub(1)), (3, 50), (20, 10)] {
                    if n == 0 {
                        continue;
                    }
                    let want = (from..=last)
                        .find(|&i| set.contains(&chars[i]))
                        .unwrap_or(if from > last { from } else { last + 1 });
                    assert_eq!(scan.first_in_set(from, last), want, "{s:?} {set:?}");
                }
            }
        }
    }
}
