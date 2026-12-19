//! The `:sym<...>` adverb of a proto candidate's name.

/// The value of the `:sym<...>` (or `:sym«...»`) adverb in a candidate name
/// such as `term:sym<foo>`.
// Cost: O(n), n = name bytes.
pub(in crate::runtime) fn extract_sym_adverb(name: &str) -> Option<String> {
    // Static resolution asks this for every candidate it parses; a prebuilt
    // finder skips building a substring searcher per call.
    static SYM_ADVERB: std::sync::LazyLock<memchr::memmem::Finder<'static>> =
        std::sync::LazyLock::new(|| memchr::memmem::Finder::new(":sym"));
    // «» delimiters win wherever they are (they allow a '>' in the value);
    // otherwise the first `:sym<`.
    let mut angle = None;
    for at in SYM_ADVERB.find_iter(name.as_bytes()) {
        let rest = &name[at + ":sym".len()..];
        if let Some(value) = rest.strip_prefix('\u{ab}') {
            let end = value.find('\u{bb}')?;
            return Some(value[..end].to_string());
        }
        if angle.is_none() && rest.starts_with('<') {
            angle = Some(at + ":sym<".len());
        }
    }
    let rest = &name[angle?..];
    let end = rest.find('>')?;
    Some(rest[..end].to_string())
}

#[cfg(test)]
mod tests {
    use super::extract_sym_adverb;

    #[test]
    fn reads_either_delimiter() {
        assert_eq!(extract_sym_adverb("term:sym<foo>").as_deref(), Some("foo"));
        assert_eq!(extract_sym_adverb("infix:sym\u{ab}>\u{bb}").as_deref(), Some(">"));
        // «» wins even after a `:sym<`.
        assert_eq!(extract_sym_adverb("a:sym<x>:sym\u{ab}y\u{bb}").as_deref(), Some("y"));
        assert_eq!(extract_sym_adverb("a:sym\u{ab}y").as_deref(), None);
        assert_eq!(extract_sym_adverb("plain").as_deref(), None);
        assert_eq!(extract_sym_adverb("a:symbol<x>").as_deref(), None);
    }
}
