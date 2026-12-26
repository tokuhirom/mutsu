//! The `<sym>` of a `:sym<...>` candidate: the literal its name carries.

use crate::regex_syntax::parse::regex_parse_core::SYM_LITERAL_CAPTURE_MARK;

/// The value of the `:sym<...>` (or `:sym«...»`) adverb in a candidate name
/// such as `term:sym<foo>`.
// Cost: O(n), n = name bytes.
pub fn extract_sym_adverb(name: &str) -> Option<String> {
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

/// `pattern` with its `<sym>` assertions replaced by the literal of the
/// `:sym<...>` adverb in `name`, the name of the rule that owns it. `None` when
/// the name has no such adverb.
// Cost: O(n + p * a), n = name bytes, p = pattern bytes, a = assertions
// replaced.
pub fn instantiate_sym(name: &str, pattern: &str) -> Option<String> {
    let sym = extract_sym_adverb(name)?;
    let escaped = regex_escape_literal(&sym);
    // `<sym>` is a *named capture* of the literal in Rakudo
    // (`QAST::Regex(:rxtype<subcapture>, :name<sym>, literal)`), not a bare
    // literal splice: the match must expose `$<sym>`. Unlike a written
    // `$<sym>=[...]` alias, which ends the leading-literal region (ADR-0022
    // §4.3), rakudo 2026.11 gives an unquantified `<sym>` its literal's
    // `litlen` credit: with `token v:sym<cc> { <-[/]>+ }` declared first,
    // `token v:sym<ab> { <sym> }` wins the prefix tie, as `'ab'` does, and
    // `$<sym>=[ab]` / `<sym>+` do not (#20876). The expansion's capture name
    // carries `SYM_LITERAL_CAPTURE_MARK` so the parsed token knows it is this
    // capture. Wrapping in a group also makes `<sym>+` quantify the whole
    // symbol rather than only its last character.
    // `<.sym>` is the non-capturing form, so it keeps litlen credit too.
    Some(replace_sym_assertions(pattern, &escaped))
}

/// `text` as a regex that matches it.
// Cost: O(t), t = bytes of `text`.
pub fn regex_escape_literal(text: &str) -> String {
    let mut out = String::new();
    for ch in text.chars() {
        if ch.is_ascii_alphanumeric() || ch == '_' {
            out.push(ch);
        } else if ch.is_whitespace() {
            // `\ ` is the unspace form, not an escaped literal — see
            // `escape_regex_scalar_literal`.
            out.push_str(&format!("\\x[{:02X}]", ch as u32));
        } else {
            out.push('\\');
            out.push(ch);
        }
    }
    out
}

/// Replace the `<sym>` / `<.sym>` / `<alias=.sym>` assertions in
/// `pattern`, skipping an occurrence that is preceded by `$` — that is the
/// *name* half of a `$<sym>=[...]` named capture, not an assertion.
/// Skipping it keeps this substitution idempotent (its own `<sym>` capture
/// output survives a second pass unharmed) and lets a hand-written
/// `$<sym>=[...]` through, as Rakudo does.
///
/// `<alias=.sym>` calls the candidate's `sym` under another name
/// (`<option=.sym>`, #20763): it captures the literal as `$<alias>`. So do
/// `<alias=sym>` and `$<alias>=<sym>`.
// Cost: O(p * a), p = pattern bytes, a = assertions replaced.
fn replace_sym_assertions(pattern: &str, escaped: &str) -> String {
    let mut out = String::with_capacity(pattern.len());
    let mut rest = pattern;
    while let Some((idx, tag_len, form)) = next_sym_assertion(rest) {
        out.push_str(&rest[..idx]);
        match form {
            _ if rest[..idx].ends_with('$') => out.push_str(&rest[idx..idx + tag_len]),
            // `$<alias>=<sym>` captures under the alias alone.
            SymAssertion::Capture if rest[..idx].trim_end().ends_with('=') => {
                out.push('[');
                out.push_str(escaped);
                out.push(']');
            }
            SymAssertion::Dotted => {
                out.push('[');
                out.push_str(escaped);
                out.push(']');
            }
            SymAssertion::Capture => {
                out.push_str("$<sym");
                out.push(SYM_LITERAL_CAPTURE_MARK);
                out.push_str(">=[");
                out.push_str(escaped);
                out.push(']');
            }
            SymAssertion::Aliased(alias) => {
                out.push_str("$<");
                out.push_str(alias);
                out.push_str(">=[");
                out.push_str(escaped);
                out.push(']');
            }
        }
        rest = &rest[idx + tag_len..];
    }
    out.push_str(rest);
    out
}

/// The first `<sym>`, `<.sym>`, `<alias=.sym>` or `<alias=sym>` in `text`: its byte
/// offset, its length and which form it is.
// Cost: O(t), t = bytes of `text`.
fn next_sym_assertion(text: &str) -> Option<(usize, usize, SymAssertion<'_>)> {
    // Every form ends in `sym>`: most patterns have none, and one prebuilt
    // search says so before the three below.
    static SYM_CLOSE: std::sync::LazyLock<memchr::memmem::Finder<'static>> =
        std::sync::LazyLock::new(|| memchr::memmem::Finder::new("sym>"));
    SYM_CLOSE.find(text.as_bytes())?;
    let plain = text
        .find("<sym>")
        .map(|i| (i, "<sym>".len(), SymAssertion::Capture));
    let dotted = text
        .find("<.sym>")
        .map(|i| (i, "<.sym>".len(), SymAssertion::Dotted));
    let mut aliased = None;
    let mut from = 0;
    while let Some(rel) = text[from..].find('=') {
        let eq = from + rel;
        let Some(call) = ["=.sym>", "=sym>"]
            .into_iter()
            .find(|call| text[eq..].starts_with(call))
        else {
            from = eq + 1;
            continue;
        };
        let head = &text[..eq];
        let alias_start = head
            .rfind(|c: char| !(c.is_alphanumeric() || c == '_' || c == '-'))
            .map_or(0, |i| i + 1);
        let alias = &head[alias_start..];
        if alias_start > 0
            && head[..alias_start].ends_with('<')
            && alias.starts_with(|c: char| c.is_alphabetic() || c == '_')
        {
            let start = alias_start - 1;
            aliased = Some((start, eq + call.len() - start, SymAssertion::Aliased(alias)));
            break;
        }
        from = eq + 1;
    }
    [plain, dotted, aliased]
        .into_iter()
        .flatten()
        .min_by_key(|(i, _, _)| *i)
}

/// The spelling of a `sym` assertion in a proto candidate's body.
enum SymAssertion<'a> {
    /// `<sym>`: captures the literal as `$<sym>`.
    Capture,
    /// `<.sym>`: matches the literal without capturing it.
    Dotted,
    /// `<alias=.sym>`: captures the literal as `$<alias>`.
    Aliased(&'a str),
}

#[cfg(test)]
mod tests {
    use super::extract_sym_adverb;

    #[test]
    fn reads_either_delimiter() {
        assert_eq!(extract_sym_adverb("term:sym<foo>").as_deref(), Some("foo"));
        assert_eq!(
            extract_sym_adverb("infix:sym\u{ab}>\u{bb}").as_deref(),
            Some(">")
        );
        // «» wins even after a `:sym<`.
        assert_eq!(
            extract_sym_adverb("a:sym<x>:sym\u{ab}y\u{bb}").as_deref(),
            Some("y")
        );
        assert_eq!(extract_sym_adverb("a:sym\u{ab}y").as_deref(), None);
        assert_eq!(extract_sym_adverb("plain").as_deref(), None);
        assert_eq!(extract_sym_adverb("a:symbol<x>").as_deref(), None);
    }
}
