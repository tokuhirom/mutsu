//! Runtime-free regex source checks shared by parse-time validation and the
//! regex parser's syntax diagnostics.
//!
//! `${name}` in a regex is Perl 5's braced scalar, which Raku dropped: rakudo
//! rejects it at compile time with `X::Obsolete` ("Unsupported use of ${x}.
//! In Raku please use: $x."; inside a `"..."` literal the suggestion is
//! `{$x}`). Run from the parse-time structural validator, so the error
//! surfaces when the regex is compiled, not when it first matches (#18925).

pub(crate) mod arg_purity;
pub(crate) mod assertion_scan;
pub(crate) mod build;
pub(crate) mod code_block_scan;
pub(crate) mod code_interp;
pub(crate) mod derived;
pub(crate) mod grapheme;
pub(crate) mod host;
pub(crate) mod ltm_split;
pub(crate) mod parse;
pub(crate) mod parse_state;
pub(crate) mod plan_inputs;
pub(crate) mod qq_scan;
pub(crate) mod rule_params;
pub(crate) mod types;
pub(crate) mod value_keyed;

use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value};

/// Parsing mode for the shared structural regex grammar.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub(crate) enum RegexParseMode {
    /// Resolve interpolations and grammar tokens while matching.
    Match,
    /// Check syntax without reading the running interpreter.
    Validate,
}

/// Consume one opaque variable interpolation reference (`$name`, `${...}`,
/// `$(...)`, `@name`, `@{...}`, `@(...)`, digit runs) from the char stream,
/// after the leading sigil has already been consumed. Used in `Validate` mode
/// where interpolation cannot be performed; mirrors the former validator's
/// `skip_variable_ref`.
pub(crate) fn skip_opaque_var_ref(chars: &mut std::iter::Peekable<std::str::Chars>) {
    match chars.peek().copied() {
        Some('<') => {
            chars.next();
            skip_balanced(chars, '<', '>');
        }
        Some('{') => {
            chars.next();
            skip_balanced(chars, '{', '}');
        }
        Some('(') => {
            chars.next();
            skip_balanced(chars, '(', ')');
        }
        Some(c) if c.is_ascii_digit() => {
            while chars.peek().is_some_and(|ch| ch.is_ascii_digit()) {
                chars.next();
            }
        }
        Some(c) if c == '*' || c == '?' || c == '^' || c == '.' => {
            chars.next();
            while chars
                .peek()
                .is_some_and(|ch| ch.is_alphanumeric() || *ch == '_' || *ch == '-')
            {
                chars.next();
            }
        }
        Some(c) if c.is_alphabetic() || c == '_' => loop {
            while chars
                .peek()
                .is_some_and(|ch| ch.is_alphanumeric() || *ch == '_' || *ch == '-')
            {
                chars.next();
            }
            // `$Pkg::var`: a package-qualified name continues past `::`.
            let mut ahead = chars.clone();
            if ahead.next() == Some(':')
                && ahead.next() == Some(':')
                && ahead
                    .peek()
                    .is_some_and(|ch| ch.is_alphabetic() || *ch == '_')
            {
                chars.next();
                chars.next();
            } else {
                break;
            }
        },
        _ => {}
    }
    // After a variable ref, a trailing `=` is capture aliasing (e.g. `$<x>=(...)`).
    if chars.peek() == Some(&'=') {
        chars.next();
    }
}

/// Skip a balanced bracketed region (`open`..`close`) on the char stream, after
/// the opening bracket has already been consumed. Honors backslash escapes.
pub(crate) fn skip_balanced(
    chars: &mut std::iter::Peekable<std::str::Chars>,
    open: char,
    close: char,
) {
    let mut depth = 1u32;
    while let Some(ch) = chars.next() {
        if ch == '\\' {
            chars.next();
            continue;
        }
        if ch == open {
            depth += 1;
        } else if ch == close {
            depth -= 1;
            if depth == 0 {
                return;
            }
        }
    }
}

/// Reject a bare `<sym>` / `<.sym>` token outside a proto regex. This flat
/// scan also sees embedded code, whose nested regexes are not compiled yet.
// Cost: O(n), n = source length.
pub(crate) fn check_bare_sym_usage(source: &str) -> Result<(), RuntimeError> {
    let mut chars = source.chars().peekable();
    while let Some(c) = chars.next() {
        match c {
            '"' | '\'' => {
                let quote = c;
                while let Some(ch) = chars.next() {
                    if ch == '\\' {
                        chars.next();
                    } else if ch == quote {
                        break;
                    }
                }
            }
            '<' => {
                let mut name = String::new();
                let mut depth = 1usize;
                for ch in chars.by_ref() {
                    if ch == '<' {
                        depth += 1;
                        name.push(ch);
                    } else if ch == '>' {
                        depth -= 1;
                        if depth == 0 {
                            break;
                        }
                        name.push(ch);
                    } else {
                        name.push(ch);
                    }
                }
                if matches!(name.trim(), "sym" | ".sym") {
                    let msg = "Can only use \"<sym>\" token in a proto regex";
                    let mut attrs = std::collections::HashMap::new();
                    attrs.insert("message".to_string(), Value::str(msg.to_string()));
                    let ex = Value::make_instance(Symbol::intern("X::Syntax::Regex::Proto"), attrs);
                    let mut err = RuntimeError::new(msg);
                    err.exception = Some(Box::new(ex));
                    return Err(err);
                }
            }
            _ => {}
        }
    }
    Ok(())
}

/// Reject a `**` bare range with whitespace beside `..`.
// Cost: O(n), n = pattern length.
pub(crate) fn check_spaces_in_bare_range(pattern: &str) -> Result<(), RuntimeError> {
    let bytes = pattern.as_bytes();
    let mut i = 0usize;
    while i + 1 < bytes.len() {
        // Quotes and code blocks cannot hold an outer quantifier.
        match bytes[i] {
            b'\\' => {
                i += 2;
                continue;
            }
            q @ (b'\'' | b'"') => {
                i += 1;
                while i < bytes.len() && bytes[i] != q {
                    if bytes[i] == b'\\' {
                        i += 1;
                    }
                    i += 1;
                }
                i += 1;
                continue;
            }
            b'{' => {
                let mut depth = 1usize;
                i += 1;
                while i < bytes.len() && depth > 0 {
                    match bytes[i] {
                        b'{' => depth += 1,
                        b'}' => depth -= 1,
                        _ => {}
                    }
                    i += 1;
                }
                continue;
            }
            _ => {}
        }
        if bytes[i] == b'*' && bytes[i + 1] == b'*' {
            let mut j = i + 2;
            if j < bytes.len() && bytes[j] == b'?' {
                j += 1;
            }
            while j < bytes.len() && bytes[j].is_ascii_whitespace() {
                j += 1;
            }
            let digit_start = j;
            while j < bytes.len() && bytes[j].is_ascii_digit() {
                j += 1;
            }
            if j > digit_start {
                let mut k = j;
                let space_before = bytes.get(k).is_some_and(|b| b.is_ascii_whitespace());
                while k < bytes.len() && bytes[k].is_ascii_whitespace() {
                    k += 1;
                }
                let at_dotdot = bytes.get(k) == Some(&b'.') && bytes.get(k + 1) == Some(&b'.');
                let space_after =
                    at_dotdot && bytes.get(k + 2).is_some_and(|b| b.is_ascii_whitespace());
                if at_dotdot && (space_before || space_after) {
                    let eject = k + 2;
                    let pre = format!("/{}", &pattern[..eject]);
                    let post = format!("{}/", &pattern[eject..]);
                    let mut attrs = std::collections::HashMap::new();
                    attrs.insert("pre".to_string(), Value::str(pre));
                    attrs.insert("post".to_string(), Value::str(post));
                    let msg = "Spaces not allowed in bare range".to_string();
                    attrs.insert("message".to_string(), Value::str(msg.clone()));
                    let ex = Value::make_instance(
                        Symbol::intern("X::Syntax::Regex::SpacesInBareRange"),
                        attrs,
                    );
                    let mut err = RuntimeError::new(msg);
                    err.exception = Some(Box::new(ex));
                    return Err(err);
                }
            }
            i = j.max(i + 2);
        } else {
            i += 1;
        }
    }
    Ok(())
}

/// The first `${identifier}` in `pattern` that rakudo refuses, as the
/// `X::Obsolete` it raises. `$${ ... }` (the `$$` anchor before a code block),
/// a backslash-escaped `\$`, a `'...'` literal and `${ <expression> }` (not an
/// identifier) are left alone.
// Cost: O(n), n = pattern length.
pub(crate) fn check_obsolete_dollar_brace(pattern: &str) -> Result<(), RuntimeError> {
    let chars: Vec<char> = pattern.chars().collect();
    let (mut in_single, mut in_double) = (false, false);
    let mut i = 0;
    while i < chars.len() {
        match chars[i] {
            '\\' => {
                i += 2;
                continue;
            }
            '\'' if !in_double => in_single = !in_single,
            '"' if !in_single => in_double = !in_double,
            '$' if !in_single => {
                // `$$` is the end-of-line anchor; whatever follows it is not a
                // variable of its own.
                if chars.get(i + 1) == Some(&'$') {
                    i += 2;
                    continue;
                }
                if chars.get(i + 1) == Some(&'{')
                    && let Some(name) = braced_identifier(&chars, i + 2)
                    && let Some(err) = obsolete_braced_name(&name, in_double)
                {
                    return Err(err);
                }
            }
            _ => {}
        }
        i += 1;
    }
    Ok(())
}

/// The `X::Obsolete` for `${name}`, when `name` is an identifier (rakudo's
/// suggestion is `{$name}` inside a `"..."` literal, else `$name`).
// Cost: O(k), k = the name's length.
pub(crate) fn obsolete_braced_name(name: &str, in_double: bool) -> Option<RuntimeError> {
    let chars: Vec<char> = name.chars().chain(std::iter::once('}')).collect();
    braced_identifier(&chars, 0)?;
    let replacement = if in_double {
        format!("{{${name}}}")
    } else {
        format!("${name}")
    };
    Some(RuntimeError::obsolete(
        &format!("${{{name}}}"),
        &replacement,
    ))
}

/// The identifier spanning `chars[start..]` up to a closing `}`, when that is
/// all the braces hold.
fn braced_identifier(chars: &[char], start: usize) -> Option<String> {
    let first = *chars.get(start)?;
    if !(first.is_alphabetic() || first == '_') {
        return None;
    }
    let mut end = start + 1;
    while let Some(&c) = chars.get(end) {
        if c == '}' {
            return Some(chars[start..end].iter().collect());
        }
        let joiner = matches!(c, '-' | '\'')
            && chars
                .get(end + 1)
                .is_some_and(|n| n.is_alphabetic() || *n == '_');
        if !(c.is_alphanumeric() || c == '_' || joiner) {
            return None;
        }
        end += 1;
    }
    None
}

#[cfg(test)]
mod tests {
    use super::{
        check_bare_sym_usage, check_obsolete_dollar_brace as check, check_spaces_in_bare_range,
    };

    #[test]
    fn bare_sym_preserves_proto_diagnostic() {
        let err = check_bare_sym_usage("<sym>").unwrap_err();
        assert_eq!(err.message, "Can only use \"<sym>\" token in a proto regex");
        assert!(err.exception.is_some());
        assert!(check_bare_sym_usage("'<sym>'").is_ok());
        assert!(check_bare_sym_usage("{ token TOP { <.sym> } }").is_err());
    }

    #[test]
    fn bare_range_preserves_spans_and_ignores_opaque_regions() {
        let err = check_spaces_in_bare_range("a ** 1 ..2").unwrap_err();
        assert_eq!(err.message, "Spaces not allowed in bare range");
        assert!(err.exception.is_some());
        assert!(check_spaces_in_bare_range("a ** 1.. 2").is_err());
        assert!(check_spaces_in_bare_range("'a ** 1 ..2'").is_ok());
        assert!(check_spaces_in_bare_range("{ a ** 1 ..2 }").is_ok());
    }

    #[test]
    fn rejects_braced_identifiers_only() {
        assert!(check(" x ${x} ").is_err());
        assert!(check(" \"${long-name}\" ").is_err());
        assert!(check(" x $x ").is_ok());
        assert!(check(" . $${ $c = 1 } ").is_ok());
        assert!(check(" \\${x} ").is_ok());
        assert!(check(" '${x}' ").is_ok());
        assert!(check(" ${ \"a\" } ").is_ok());
    }
}
