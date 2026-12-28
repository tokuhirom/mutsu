//! Perl 5 variables among the atoms of a regex: `/a @{b}/`, `/$#a/`.

use super::stray_closer::{RegexHome, nested_len, quoted_len};
use crate::ast::compile_error::CompileError;
use crate::parser::helpers::is_raku_identifier_start;
use crate::parser::parse_result::PError;
use crate::parser::primary::var::{brace_deref_text, is_brace_contextualizer, perl5_var_error};

/// The refusal of the first Perl 5 variable in the regex that `text`, the rest
/// of the source, starts with and that ends at `delimiter`. Quoted text, code
/// blocks, assertions and comments are not looked into.
// Cost: O(n), n = length of the regex.
pub(super) fn error_in(text: &str, home: RegexHome) -> Option<PError> {
    if !text.contains(['$', '@']) {
        return None;
    }
    let delimiter = super::unterminated::delimiter(home);
    let mut at = 0;
    while let Some(c) = text[at..].chars().next() {
        if c == delimiter {
            return None;
        }
        let rest = &text[at..];
        let after = &rest[c.len_utf8()..];
        at += match c {
            '\\' => 1 + after.chars().next().map_or(0, char::len_utf8),
            '\'' | '"' => quoted_len(rest),
            '#' => rest.find('\n').unwrap_or(rest.len()),
            '{' => nested_len(rest, '{', '}'),
            '<' if after.starts_with(['(', '<']) => 2,
            '<' => nested_len(rest, '<', '>'),
            // `$$` ends a line.
            '$' if after.starts_with('$') => 2,
            '$' if after.starts_with('#') => match perl5_var_error('$', after) {
                Some(error) => return Some(error),
                None => 1,
            },
            '$' | '@' if after.starts_with('{') => {
                let inner = brace_deref_text(after);
                let behind = after.get(inner.len() + 2..)?;
                if !is_brace_contextualizer(inner) {
                    // `${$x}` is the end of the string and a code block, and the
                    // `@` of `@{[1]}` starts nothing.
                    if !inner.starts_with(is_raku_identifier_start) {
                        if c == '@' {
                            return super::unterminated::refused(text, home);
                        }
                        at += 1;
                        continue;
                    }
                    let error = CompileError::obsolete_p5_deref(c, inner, false);
                    return Some(PError::from_typed(error).or_at(behind));
                }
                1
            }
            _ => c.len_utf8(),
        };
    }
    None
}

/// [`error_in`] for the body of the declaration of `name` with `word`; `region`
/// starts at its `{`.
// Cost: as [`error_in`].
pub(in crate::parser) fn refuse_in_declaration(
    region: &str,
    word: &'static str,
    name: &str,
) -> Result<(), PError> {
    let text = region.get(1..).unwrap_or_default();
    error_in(text, RegexHome::Declaration(word, name)).map_or(Ok(()), Err)
}
