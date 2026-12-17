//! Byte scans for the fixed ASCII markers the name-resolution hot paths test
//! for (`::`, `::&`, `__ANON`).
//!
//! `str::contains(&str)` builds a two-way searcher per call; on the short
//! variable/package names these paths test that setup dominates the scan,
//! and a free-variable read in a routine body asked it several times per
//! read (the package-lexical, unit-lexical and `our`-mirror resolvers each
//! probe `name` for `::` and the running package for `::&`). Callgrind on the
//! vendored `Test.rakumod`'s assertion loop put `is_contained_in` at ~14k
//! instructions per assertion, ~6k of it from `package_scope_lexical` alone
//! (vendor-real-test-module-flip, #7554). A linear byte scan for a
//! two-to-six byte needle is a handful of instructions per haystack byte and
//! needs no setup.

/// `hay` contains the ASCII `needle` (non-empty).
#[inline]
pub(crate) fn has_ascii(hay: impl AsRef<str>, needle: &[u8]) -> bool {
    let h = hay.as_ref().as_bytes();
    if h.len() < needle.len() {
        return false;
    }
    h.windows(needle.len()).any(|w| w == needle)
}

/// `name` is package-qualified: it contains `::`.
#[inline]
pub(crate) fn has_double_colon(name: impl AsRef<str>) -> bool {
    has_ascii(name, b"::")
}

/// `pkg` is a mangled routine-body scope name (`Pkg::&sub/arity`).
#[inline]
pub(crate) fn has_routine_scope_marker(pkg: impl AsRef<str>) -> bool {
    has_ascii(pkg, b"::&")
}

/// `name` is a compiler-synthesised anonymous container slot
/// (`%__ANON_HASH__` / `@__ANON_ARRAY__`).
#[inline]
pub(crate) fn has_anon_marker(name: impl AsRef<str>) -> bool {
    has_ascii(name, b"__ANON")
}

/// `name` is parameterized: it contains a `[`.
///
/// The single-byte twin of [`has_double_colon`]. `str::contains(char)` builds a
/// `CharSearcher` and drives the generic `Searcher` protocol; on the short type
/// names the type-matching paths ask this about, that setup is the whole cost.
/// It was 4.5% of a `Buf.push` loop (#7696), where `type_matches` and the
/// parametric/coercion name parsers each ask it once per type check.
#[inline]
pub(crate) fn has_bracket(name: &str) -> bool {
    name.as_bytes().contains(&b'[')
}

/// `name.split_once('[')`, without the `CharSearcher` setup.
///
/// `[` is ASCII, so its byte offset is always a char boundary and the split is
/// byte-for-byte what `split_once` returns.
#[inline]
pub(crate) fn split_once_bracket(name: &str) -> Option<(&str, &str)> {
    let at = name.as_bytes().iter().position(|&b| b == b'[')?;
    Some((&name[..at], &name[at + 1..]))
}

/// `pkg.rsplit_once("::")`, without the `StrSearcher`/`TwoWaySearcher` setup.
///
/// `lookup_in_package_chain` (the package-chain walk every free-variable read
/// that misses its own lexical bucket takes — `unit_lexical_slot` above all)
/// calls this once per candidate package per tier walked. Line-level
/// `callgrind` profiling of a `JSON::Fast.from-json` parse (#8673) found
/// `<core::str::pattern::StrSearcher>::new` and its `TwoWaySearcher`/
/// `CharSearcher` machinery costing over 15% of total instructions retired,
/// almost all of it reachable from this one `rsplit_once("::")` call —
/// General-purpose substring search builds a Two-Way searcher (critical
/// factorization, period computation, ...) for a needle whose length and
/// bytes are a compile-time constant; a package name has no more than a
/// handful of `::` separators, so a plain reverse byte scan for the pair costs
/// a handful of instructions per haystack byte and needs no setup at all —
/// same idea as [`has_double_colon`] and [`split_once_bracket`] above.
///
/// `:` is ASCII, so every match's byte offset is always a char boundary and
/// the split is byte-for-byte what `rsplit_once("::")` returns.
#[inline]
pub(crate) fn rsplit_once_double_colon(s: &str) -> Option<(&str, &str)> {
    let b = s.as_bytes();
    if b.len() < 2 {
        return None;
    }
    let mut i = b.len() - 1;
    loop {
        if b[i] == b':' && b[i - 1] == b':' {
            return Some((&s[..i - 1], &s[i + 1..]));
        }
        if i < 2 {
            return None;
        }
        i -= 1;
    }
}

/// Whether `c` ends a source line the way rakudo counts lines (`$?LINE`, error
/// positions, `RakuAST::Origin::Source.original-line`): `\n`, `\r`, VT, FF,
/// NEL (U+0085), LINE SEPARATOR (U+2028) and PARAGRAPH SEPARATOR (U+2029). A
/// `\r\n` pair is one break; see [`line_break_offsets`].
#[inline]
pub(crate) fn is_line_break(c: char) -> bool {
    matches!(
        c,
        '\n' | '\r' | '\u{0B}' | '\u{0C}' | '\u{85}' | '\u{2028}' | '\u{2029}'
    )
}

/// The byte offset of every line break of `source`, ascending: the break
/// character itself, and for `\r\n` the `\n` (the pair counts once). The one
/// definition behind the parser's `$?LINE` index and the RakuAST origin's
/// line starts (#14819).
// Cost: O(n), n = bytes of `source`.
pub(crate) fn line_break_offsets(source: &str) -> Vec<usize> {
    let bytes = source.as_bytes();
    let mut out = Vec::new();
    for (i, &b) in bytes.iter().enumerate() {
        match b {
            b'\n' | 0x0B | 0x0C => out.push(i),
            b'\r' => {
                if bytes.get(i + 1) != Some(&b'\n') {
                    out.push(i);
                }
            }
            0xC2 if bytes.get(i + 1) == Some(&0x85) => out.push(i),
            0xE2 if bytes.get(i + 1) == Some(&0x80)
                && matches!(bytes.get(i + 2), Some(0xA8 | 0xA9)) =>
            {
                out.push(i)
            }
            _ => {}
        }
    }
    out
}

/// `a == b` for a `const fn`, where `==` on `str` is not yet available.
// Cost: O(n), n = the shorter length.
pub(crate) const fn const_str_eq(a: &str, b: &str) -> bool {
    let (a, b) = (a.as_bytes(), b.as_bytes());
    if a.len() != b.len() {
        return false;
    }
    let mut i = 0;
    while i < a.len() {
        if a[i] != b[i] {
            return false;
        }
        i += 1;
    }
    true
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn scans_agree_with_str_contains() {
        for s in [
            "",
            ":",
            "::",
            "a::b",
            "P::&f/2",
            "%__ANON_HASH__",
            "@__ANON_ARRAY__",
            "__ANO",
            "x",
            "Test",
            "num_of_tests_run",
            "IO::Handle+{M::R}",
        ] {
            assert_eq!(has_double_colon(s), s.contains("::"), "{s:?}");
            assert_eq!(has_routine_scope_marker(s), s.contains("::&"), "{s:?}");
            assert_eq!(has_anon_marker(s), s.contains("__ANON"), "{s:?}");
        }
    }

    #[test]
    fn bracket_scans_agree_with_str() {
        for s in [
            "",
            "[",
            "Buf",
            "Buf[uint8]",
            "Blob[uint8]",
            "CArray[Pointer[void]]",
            "R[Int]",
            "]",
            "Numeric",
            "\u{3042}[Int]",
        ] {
            assert_eq!(has_bracket(s), s.contains('['), "{s:?}");
            assert_eq!(split_once_bracket(s), s.split_once('['), "{s:?}");
        }
    }

    #[test]
    fn rsplit_double_colon_agrees_with_str() {
        for s in [
            "",
            ":",
            "::",
            ":::",
            "a",
            "a:",
            ":a",
            "a::b",
            "a::b::c",
            "a:::b",
            "a::::b",
            "GLOBAL",
            "JSON::Fast",
            "IO::Handle+{M::R}",
            "\u{3042}::b",
            "a::\u{3042}",
        ] {
            assert_eq!(rsplit_once_double_colon(s), s.rsplit_once("::"), "{s:?}");
        }
    }
}
