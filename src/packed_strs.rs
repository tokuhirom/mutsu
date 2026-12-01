//! A static table of strings stored without one pointer per entry.
//!
//! A `static T: &[&str]` (or a table of tuples holding `&str`) stores a
//! pointer for every entry, and in a position-independent executable every
//! such pointer is a relocation the dynamic loader writes at start-up. The
//! pages it writes are copy-on-write faults in every process, whether the
//! table is ever read or not: 57k `&str` pairs were ~920 KB of
//! `.data.rel.ro` and most of mutsu's start-up page faults (#19798).
//!
//! [`PackedStrs`] keeps the table as one string and the end offset of each
//! entry, so it costs two relocations however long it is, and the bytes stay
//! in `.rodata`, which is only ever read. Generated tables build it with
//! `concat!` of one literal per entry and the matching `ends`.

/// Entry `i` is `text[ends[i - 1]..ends[i]]` (`ends[-1]` = 0).
pub(crate) struct PackedStrs {
    text: &'static str,
    ends: &'static [u32],
}

impl PackedStrs {
    /// A table over `text` whose entries end at `ends`, ascending, the last
    /// one `text.len()`; every end must fall on a `char` boundary.
    // Cost: O(1).
    pub(crate) const fn new(text: &'static str, ends: &'static [u32]) -> Self {
        PackedStrs { text, ends }
    }

    /// The number of entries.
    // Cost: O(1).
    pub(crate) const fn len(&self) -> usize {
        self.ends.len()
    }

    /// Entry `i`; panics when `i` is out of range, as slice indexing does.
    // Cost: O(1).
    #[inline]
    pub(crate) fn get(&self, i: usize) -> &'static str {
        let start = if i == 0 { 0 } else { self.ends[i - 1] as usize };
        &self.text[start..self.ends[i] as usize]
    }

    /// Every entry, in order (the generators' verifiers read it).
    // Cost: O(1) per entry.
    #[cfg(test)]
    pub(crate) fn iter(&self) -> impl Iterator<Item = &'static str> + '_ {
        (0..self.len()).map(|i| self.get(i))
    }

    /// The index of `key` in a table sorted by byte order, as
    /// `slice::binary_search` answers it.
    // Cost: O(m log n), n = entries, m = the compared lengths.
    pub(crate) fn binary_search(&self, key: &str) -> Result<usize, usize> {
        let (mut lo, mut hi) = (0, self.len());
        while lo < hi {
            let mid = lo + (hi - lo) / 2;
            match self.get(mid).cmp(key) {
                std::cmp::Ordering::Less => lo = mid + 1,
                std::cmp::Ordering::Greater => hi = mid,
                std::cmp::Ordering::Equal => return Ok(mid),
            }
        }
        Err(lo)
    }
}

/// The `concat!` arguments and the `ends` of a [`PackedStrs`] over `items`,
/// for a generator writing one (each argument a literal rendered by `lit`).
#[cfg(test)]
pub(crate) fn render_packed<'a>(
    items: impl IntoIterator<Item = &'a str>,
    lit: impl Fn(&str) -> String,
) -> (String, String) {
    use std::fmt::Write as _;
    let (mut parts, mut ends, mut end) = (String::new(), String::new(), 0usize);
    for item in items {
        end += item.len();
        let _ = writeln!(parts, "        {},", lit(item));
        let _ = write!(ends, "{end}, ");
    }
    (parts, ends)
}

#[cfg(test)]
mod tests {
    use super::PackedStrs;

    static T: PackedStrs = PackedStrs::new(concat!("ab", "", "é☃", "z"), &[2, 2, 7, 8]);

    #[test]
    fn entries_and_search() {
        assert_eq!(T.iter().collect::<Vec<_>>(), ["ab", "", "é☃", "z"]);
        assert_eq!(T.len(), 4);
        static S: PackedStrs = PackedStrs::new(concat!("a", "b", "d"), &[1, 2, 3]);
        assert_eq!(S.binary_search("b"), Ok(1));
        assert_eq!(S.binary_search("c"), Err(2));
        assert_eq!(S.binary_search(""), Err(0));
    }
}
