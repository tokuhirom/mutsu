//! A cheap textual test that lets the static execution lowering skip a
//! source-tree parse whose result it would only throw away (#17640).
//!
//! `RegexTree::lower_execution` declines every bare `<name>` / `<.name>`
//! subrule (the spelling is shared with builtin assertions and grammar-local
//! names, which only the established parser resolves). A grammar's rule
//! bodies nearly all contain one, and the tree parse of such a body runs each
//! subrule's argument text through the full expression parser: on a first
//! CSS::Module CSS3 parse that was ~49M instructions of work discarded before
//! the established parser ran anyway.

/// Does `source` spell a bare subrule call, `<name>` or `<.name>` (a name
/// possibly `::`-qualified), anywhere? `$<name>`, `@<name>`, `%<name>` and
/// `&<name>` are not calls. A hit inside a quoted literal or a code block is
/// a false positive, which only costs the tree lowering: the established
/// parser that then runs is the reference path.
// Cost: O(n), n = bytes of `source`.
pub(super) fn has_bare_subrule_call(source: &str) -> bool {
    let bytes = source.as_bytes();
    let is_start = |b: u8| b.is_ascii_alphabetic() || b == b'_';
    let is_inner = |b: u8| b.is_ascii_alphanumeric() || b == b'_' || b == b'-';
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] != b'<' || (i > 0 && matches!(bytes[i - 1], b'$' | b'@' | b'%' | b'&')) {
            i += 1;
            continue;
        }
        let mut j = i + 1;
        if bytes.get(j) == Some(&b'.') {
            j += 1;
        }
        loop {
            if !bytes.get(j).copied().is_some_and(is_start) {
                break;
            }
            j += 1;
            while bytes.get(j).copied().is_some_and(is_inner) {
                j += 1;
            }
            match bytes.get(j) {
                Some(b'>') => return true,
                Some(b':') if bytes.get(j + 1) == Some(&b':') => j += 2,
                _ => break,
            }
        }
        i += 1;
    }
    false
}

#[cfg(test)]
mod tests {
    use super::has_bare_subrule_call;

    #[test]
    fn finds_bare_and_dotted_subrules() {
        assert!(has_bare_subrule_call("<ws>"));
        assert!(has_bare_subrule_call("a <.ws> b"));
        assert!(has_bare_subrule_call("<prop-val-font-family>"));
        assert!(has_bare_subrule_call("x <CSS::Grammar::num> y"));
        assert!(has_bare_subrule_call("<val(/<expr> /, 1)>"));
    }

    #[test]
    fn ignores_captures_calls_with_args_and_assertions() {
        assert!(!has_bare_subrule_call("$<name>=[a]"));
        assert!(!has_bare_subrule_call("@<x>=(a) %<y>=b"));
        assert!(!has_bare_subrule_call("<foo(1)>"));
        assert!(!has_bare_subrule_call("<foo: 1>"));
        assert!(!has_bare_subrule_call("<foo=bar>"));
        assert!(!has_bare_subrule_call("<?before a> <!after b> <[a..z]> <-[x]>"));
        assert!(!has_bare_subrule_call("<?> <!> <&foo> <$rx>"));
        assert!(!has_bare_subrule_call("a+ b* 'lit'"));
        assert!(!has_bare_subrule_call("<foo::>"));
    }
}
