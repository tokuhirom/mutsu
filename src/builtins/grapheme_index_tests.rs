use super::*;
use crate::builtins::string_pos::grapheme_units;

fn check_against_units(s: &str) {
    let idx = GraphemeIndex::build(s);
    let units = grapheme_units(s);
    assert_eq!(idx.len(), units.len(), "len of {s:?}");
    let mut off = 0;
    for (g, u) in units.iter().enumerate() {
        assert_eq!(idx.byte_at(s, g), off, "byte_at({g}) of {s:?}");
        assert_eq!(idx.grapheme_at_boundary(s, off), Some(g));
        for b in off..off + u.len() {
            assert_eq!(idx.grapheme_at(s, b), g);
            if b > off {
                assert_eq!(idx.grapheme_at_boundary(s, b), None);
            }
        }
        off += u.len();
    }
    assert_eq!(idx.byte_at(s, units.len()), s.len());
    assert_eq!(idx.grapheme_at_boundary(s, s.len()), Some(units.len()));
    for start in 0..=units.len() {
        for count in [0, 1, 2, 32, 35, usize::MAX] {
            let end = start.saturating_add(count).min(units.len());
            let want = units[start..end].concat();
            let (b0, b1) = idx.byte_range(s, start, count);
            assert_eq!(&s[b0..b1], want, "range {start}+{count} of {s:?}");
        }
    }
}

#[test]
fn flat_ascii() {
    check_against_units("");
    check_against_units("hello world");
    check_against_units(&"abc".repeat(50));
}

#[test]
fn crlf_and_combining_marks() {
    check_against_units(&"a\r\nb".repeat(40));
    check_against_units(&"q\u{301}xあ\u{1F1EF}\u{1F1F5}".repeat(30));
    check_against_units(&"👨\u{200D}👩\u{200D}👧!".repeat(25));
}

#[test]
fn utf8_c8_synthetic_is_one_unit() {
    let syn = format!("{}xFE", crate::runtime::utf8_c8::SYNTHETIC_MARKER);
    let s = format!("a{syn}b").repeat(20);
    check_against_units(&s);
    assert_eq!(GraphemeIndex::build(&s).len(), 60);
}

#[test]
fn cache_returns_same_index_while_string_lives() {
    let arc = Arc::new(StrBody::from("あ".repeat(200)));
    let a = index_of_arc(&arc);
    let b = index_of_arc(&arc);
    assert!(Arc::ptr_eq(&a, &b));
    assert_eq!(a.len(), 200);
}

/// The word-at-a-time scan of a short string against the byte-wise
/// definition: a CR or a non-ASCII byte at every position of every length on
/// either side of the word size and of the scan's length limit.
#[test]
fn flat_ascii_word_scan_matches_bytewise_definition() {
    fn reference(s: &str) -> bool {
        s.is_ascii() && !s.contains("\r\n")
    }
    for len in (0..=20).chain(60..=68) {
        let base = "x".repeat(len);
        assert_eq!(is_flat_ascii(&base), reference(&base), "{base:?}");
        for at in 0..len {
            for (bad, width) in [("\r", 1), ("\r\n", 2), ("é", 2), ("\u{7f}", 1)] {
                if at + width > len {
                    continue;
                }
                let s = format!("{}{bad}{}", &base[..at], &base[at + width..]);
                assert_eq!(is_flat_ascii(&s), reference(&s), "{s:?}");
            }
        }
    }
    assert!(is_flat_ascii("a\rb\nc"));
    assert!(!is_flat_ascii("a\r\nb"));
}

#[test]
fn wide_offsets_answer_as_narrow_ones() {
    let offs = [0u32, 1, 3, 4, 8, 9];
    let narrow = Offsets::Narrow(offs.iter().copied().collect());
    let wide = Offsets::Wide(offs.iter().map(|&o| o as usize).collect());
    for g in 0..offs.len() {
        assert_eq!(narrow.get(g), wide.get(g));
    }
    for byte in 0..12 {
        assert_eq!(
            narrow.count_at_or_before(byte),
            wide.count_at_or_before(byte),
            "byte {byte}"
        );
    }
}
