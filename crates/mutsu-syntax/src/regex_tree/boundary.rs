//! The boundary assertions `<|w>` (word) and `<|c>` (codepoint).

use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
use crate::ast::parse_failure::ParseFailure;
use crate::symbol::Symbol;

/// The length of the boundary's name that `chars` starts with, if the `>` that
/// closes the assertion follows it.
// Cost: O(n), n = length of the name.
pub(super) fn name_at(chars: &[char]) -> Option<usize> {
    let part = |c: &char| c.is_alphanumeric() || matches!(c, '_' | '-' | '\'');
    let first = chars.first()?;
    if !first.is_alphabetic() && *first != '_' {
        return None;
    }
    let end = chars.iter().position(|c| !part(c))?;
    (chars[end] == '>').then_some(end)
}

/// From 6.e on, a boundary other than `<|w>` and `<|c>` is an error. Earlier
/// revisions let it match everywhere.
// Cost: O(n), n = length of the pattern; O(1) without a `|` after a `<`.
pub fn refuse_unrecognized(pattern: &str) -> Result<(), ParseFailure> {
    let opens = ["<|", "<?|", "<!|", "<.|"];
    if !opens.iter().any(|open| pattern.contains(open))
        || !crate::parser::current_language_version_starts_with("6.e")
    {
        return Ok(());
    }
    let Some(boundary) = first_unrecognized(pattern) else {
        return Ok(());
    };
    let message = format!(
        "Unrecognized regex boundary '<|{boundary}>'. The known boundaries are '<|w>' (word) and \
         '<|c>' (codepoint)."
    );
    let mut attrs = ErrAttrs::new();
    attrs.insert("message", ErrAttr::str(message.clone()));
    attrs.insert("boundary", ErrAttr::str(boundary));
    Err(ParseFailure {
        message: message.into(),
        exception: Some(Box::new(CompileError::make_instance(
            Symbol::intern("X::Syntax::Regex::UnrecognizedBoundary"),
            attrs,
        ))),
        detail: None,
    })
}

/// The name of the first unrecognized boundary of `pattern`. Quoted text,
/// comments, blocks of code and character classes hold none.
// Cost: O(n), n = length of the pattern.
fn first_unrecognized(pattern: &str) -> Option<String> {
    let chars: Vec<char> = pattern.chars().collect();
    let mut at = 0;
    while let Some(&c) = chars.get(at) {
        let closer = match c {
            '\\' => {
                at += 2;
                continue;
            }
            '\'' | '"' => Some(c),
            '#' => Some('\n'),
            _ => None,
        };
        at += 1;
        if let Some(closer) = closer {
            while chars.get(at).is_some_and(|c| *c != closer) {
                at += 1 + usize::from(chars[at] == '\\' && closer != '\n');
            }
            at += 1;
        } else if c == '{' || c == '[' && chars[..at - 1].ends_with(&['<']) {
            let close = if c == '{' { '}' } else { ']' };
            let mut depth = 1;
            while depth > 0 {
                match chars.get(at)? {
                    '\\' => at += 1,
                    inner if *inner == close => depth -= 1,
                    inner if *inner == c && c == '{' => depth += 1,
                    _ => {}
                }
                at += 1;
            }
        } else if c == '<' {
            let bar = at + usize::from(matches!(chars.get(at), Some('?' | '!' | '.')));
            if chars.get(bar) == Some(&'|')
                && let Some(end) = name_at(&chars[bar + 1..])
            {
                let name = &chars[bar + 1..bar + 1 + end];
                if !matches!(name, ['w' | 'c']) {
                    return Some(name.iter().collect());
                }
            }
        }
    }
    None
}
