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
pub struct PackedStrs {
    text: &'static str,
    ends: &'static [u32],
}

impl PackedStrs {
    /// A table over `text` whose entries end at `ends`, ascending, the last
    /// one `text.len()`; every end must fall on a `char` boundary.
    // Cost: O(1).
    pub const fn new(text: &'static str, ends: &'static [u32]) -> Self {
        PackedStrs { text, ends }
    }

    /// The number of entries.
    // Cost: O(1).
    /// Whether the table has no entries.
    // Cost: O(1).
    pub const fn is_empty(&self) -> bool {
        self.len() == 0
    }

    pub const fn len(&self) -> usize {
        self.ends.len()
    }

    /// Entry `i`; panics when `i` is out of range, as slice indexing does.
    // Cost: O(1).
    #[inline]
    pub fn get(&self, i: usize) -> &'static str {
        let start = if i == 0 { 0 } else { self.ends[i - 1] as usize };
        &self.text[start..self.ends[i] as usize]
    }

    /// Every entry, in order (the generators' verifiers read it).
    // Cost: O(1) per entry.
    #[doc(hidden)]
    pub fn iter(&self) -> impl Iterator<Item = &'static str> + '_ {
        (0..self.len()).map(|i| self.get(i))
    }

    /// The index of `key` in a table sorted by byte order, as
    /// `slice::binary_search` answers it.
    // Cost: O(m log n), n = entries, m = the compared lengths.
    pub fn binary_search(&self, key: &str) -> Result<usize, usize> {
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

/// The total byte length of `src`, for [`packed_strs!`].
// Cost: O(n), n = entries; compile time only.
pub const fn total_len(src: &[&str]) -> usize {
    let (mut i, mut n) = (0, 0);
    while i < src.len() {
        n += src[i].len();
        i += 1;
    }
    n
}

/// The bytes of `src` concatenated, for [`packed_strs!`]; `T` is
/// [`total_len`] of `src`.
// Cost: O(T); compile time only.
pub const fn concat_bytes<const T: usize>(src: &[&str]) -> [u8; T] {
    let mut out = [0u8; T];
    let (mut i, mut o) = (0, 0);
    while i < src.len() {
        let b = src[i].as_bytes();
        let mut j = 0;
        while j < b.len() {
            out[o] = b[j];
            o += 1;
            j += 1;
        }
        i += 1;
    }
    assert!(o == T, "packed_strs: length mismatch");
    out
}

/// The end offset of every entry of `src`, for [`packed_strs!`]; `N` is
/// `src.len()`.
// Cost: O(N); compile time only.
pub const fn ends<const N: usize>(src: &[&str]) -> [u32; N] {
    let mut out = [0u32; N];
    let (mut i, mut end) = (0, 0usize);
    while i < N {
        end += src[i].len();
        out[i] = end as u32;
        i += 1;
    }
    out
}

/// The keys of a `(&str, T)` table, for [`packed_strs!`].
// Cost: O(N); compile time only.
pub const fn keys<T: Copy, const N: usize>(t: &[(&'static str, T); N]) -> [&'static str; N] {
    let mut out = [""; N];
    let mut i = 0;
    while i < N {
        out[i] = t[i].0;
        i += 1;
    }
    out
}

/// The values of a `(&str, T)` table, in order. `T` must hold no pointer,
/// or the point of packing the keys is lost.
// Cost: O(N); compile time only.
pub const fn values<T: Copy, const N: usize>(t: &[(&'static str, T); N]) -> [T; N] {
    assert!(N > 0);
    let mut out = [t[0].1; N];
    let mut i = 0;
    while i < N {
        out[i] = t[i].1;
        i += 1;
    }
    out
}

/// The second strings of a `(&str, &str)` table, for [`packed_strs!`].
// Cost: O(N); compile time only.
pub const fn seconds<const N: usize>(t: &[(&'static str, &'static str); N]) -> [&'static str; N] {
    let mut out = [""; N];
    let mut i = 0;
    while i < N {
        out[i] = t[i].1;
        i += 1;
    }
    out
}

/// A [`PackedStrs`] over a `&[&str]` constant expression, built at compile
/// time. The source list is only ever evaluated by the compiler, so it
/// leaves no pointer table in the binary; a hand-maintained table keeps its
/// readable `[&str; N]` form.
#[macro_export]
#[doc(hidden)]
macro_rules! packed_strs {
    ($src:expr) => {{
        const SRC: &[&str] = $src;
        const TOTAL: usize = $crate::packed_strs::total_len(SRC);
        const N: usize = SRC.len();
        const BYTES: [u8; TOTAL] = $crate::packed_strs::concat_bytes::<TOTAL>(SRC);
        const ENDS: [u32; N] = $crate::packed_strs::ends::<N>(SRC);
        // Concatenated `&str`s are UTF-8; were they not, `TEXT` would come
        // out empty and the assertion below would stop the build.
        const TEXT: &str = match ::core::str::from_utf8(&BYTES) {
            Ok(s) => s,
            Err(_) => "",
        };
        const _: () = assert!(TEXT.len() == TOTAL, "packed_strs: not UTF-8");
        $crate::packed_strs::PackedStrs::new(TEXT, &ENDS)
    }};
}
pub use crate::packed_strs;

/// The `concat!` arguments and the `ends` of a [`PackedStrs`] over `items`,
/// for a generator writing one (each argument a literal rendered by `lit`).
#[cfg(test)]
pub fn render_packed<'a>(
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

    #[test]
    fn macro_packs_a_str_list() {
        const LIST: [&str; 3] = ["x", "é☃", ""];
        static P: PackedStrs = packed_strs!(&LIST);
        assert_eq!(P.iter().collect::<Vec<_>>(), LIST);
    }
}
