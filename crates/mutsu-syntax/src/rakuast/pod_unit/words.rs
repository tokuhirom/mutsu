//! The words a Pod line is made of: its directive, its type and level, the
//! `#` that numbers it and the colonpairs of its configuration.

/// The directive a line begins: its indentation, its name and the text after
/// the name.
// Cost: O(l), l = length of the line.
pub fn directive_of_line(line: &str) -> Option<(&str, &str, &str)> {
    let text = line.trim_start_matches(is_blank);
    let margin = &line[..line.len() - text.len()];
    let after = text.strip_prefix('=')?;
    let len = identifier_len(after)?;
    Some((margin, &after[..len], &after[len..]))
}

/// The directives that name no block type.
pub(super) const DIRECTIVES: &[&str] = &[
    "alias", "begin", "column", "config", "counter", "document", "end", "finish", "for", "place",
    "row",
];

/// The blocks whose body holds no directives.
pub(super) const VERBATIM: &[&str] = &["comment", "code", "data", "input", "output"];

// Cost: O(1).
pub(super) fn is_blank(c: char) -> bool {
    c.is_whitespace() && !matches!(c, '\n' | '\r' | '\u{b}' | '\u{c}')
}

/// The length of the `doc-identifier` that starts `text`.
// Cost: O(n), n = length of the identifier.
pub(super) fn identifier_len(text: &str) -> Option<usize> {
    let alpha = |c: char| c.is_alphabetic() || c == '_';
    text.starts_with(alpha).then(|| {
        text.find(|c: char| !(alpha(c) || c.is_numeric() || matches!(c, '-' | '\'')))
            .unwrap_or(text.len())
    })
}

/// `head1` is a `head` of level 1; a type without digits has level 0.
// Cost: O(n), n = length of the type.
pub(super) fn split_level(name: &str) -> (&str, i64) {
    let kind = name.trim_end_matches(|c: char| c.is_ascii_digit());
    match name[kind.len()..].parse() {
        Ok(level) => (kind, level),
        Err(_) => (kind, 0),
    }
}

/// The `# ` that numbers a block, taken off the text after its type.
// Cost: O(b), b = blanks before it.
pub(super) fn strip_numbered(rest: &str) -> Option<&str> {
    let text = rest.trim_start_matches(is_blank);
    let after = text.strip_prefix('#')?;
    (text.len() < rest.len() && (after.is_empty() || after.starts_with(char::is_whitespace)))
        .then_some(after)
}

/// The length of the colonpair that starts `text` and its key.
// Cost: O(n), n = length of the pair.
pub(super) fn colonpair(text: &str) -> Option<(&str, usize)> {
    let after = text.strip_prefix(':')?;
    let after = after
        .strip_prefix(['!', '$', '@', '%', '&'])
        .unwrap_or_else(|| after.trim_start_matches(|c: char| c.is_ascii_digit()));
    let key_len = identifier_len(after)?;
    let (key, value) = after.split_at(key_len);
    let quoted = |open: &str, close: &str| {
        let inner = value.strip_prefix(open)?;
        Some(open.len() + inner.find(close)? + close.len())
    };
    let bracketed = |open: char, close: char| {
        let inner = value.strip_prefix(open)?;
        Some(2 + crate::rakuast::regex_call_origins::bracketed_len(inner, close)?)
    };
    let value_len = quoted("<<", ">>")
        .or_else(|| quoted("<", ">"))
        .or_else(|| quoted("«", "»"))
        .or_else(|| bracketed('(', ')'))
        .or_else(|| bracketed('[', ']'))
        .or_else(|| bracketed('{', '}'))
        .unwrap_or(0);
    Some((key, text.len() - value.len() + value_len))
}
