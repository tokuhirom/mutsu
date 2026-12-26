//! Runtime-free scanning of nested regex assertions and code blocks.

/// Read the body of a `{ ... }` regex code block from `chars`, the opening
/// brace already consumed, and consume it through the `}` that closes it
/// ([`crate::regex_code_nested::code_block_body_len`] decides where that is).
/// An unclosed block takes the rest of the text.
// Cost: O(n), n = the chars left in the pattern.
pub fn read_code_block_body(chars: &mut std::iter::Peekable<std::str::Chars<'_>>) -> String {
    let rest: Vec<char> = chars.clone().collect();
    match crate::regex_code_nested::code_block_body_len(&rest) {
        Some(end) => {
            chars.nth(end);
            rest[..end].iter().collect()
        }
        None => {
            chars.by_ref().for_each(drop);
            rest.into_iter().collect()
        }
    }
}

/// Scan the body of a `{ ... }` code assertion, having already consumed the
/// opening brace: the body and the chars consumed through the closing `}`.
// Cost: O(n), n = chars scanned.
pub fn scan_code_assertion_body(rest: &[char]) -> Option<(String, usize)> {
    let end = crate::regex_code_nested::code_block_body_len(rest)?;
    Some((rest[..end].iter().collect(), end + 1))
}

/// Result of scanning the body of a `< ... >` regex assertion (the opening `<`
/// is already consumed).
pub struct AngleBodyScan {
    /// The text between the angle brackets, exclusive of the closing `>`.
    pub name: String,
    /// How many characters of the input the scan consumed, *including* the
    /// closing `>` when one was found.
    pub consumed: usize,
    /// Whether the body terminated properly: the matching `>` was reached with
    /// no quote left open.
    pub closed: bool,
}

/// Scan the body of a `< ... >` assertion, balancing nested angles, parens,
/// brackets and braces so that an inner `>` (`<.foo(a => 1)>`) does not
/// terminate it.
///
/// `honor_quotes` controls whether `'`/`"` open a quoted span. Callers scan once
/// with it on and, if the result is not `closed` (a quote ran off the end of the
/// input), scan again with it off — an unterminated quote means the character
/// was a literal word of a `< a b ' c >` alternation rather than a quote opener.
pub fn scan_angle_assertion_body(rest: &[char], honor_quotes: bool) -> AngleBodyScan {
    let mut name = String::new();
    let mut angle_depth = 1usize;
    let mut paren_depth: usize = 0;
    let mut bracket_depth: usize = 0;
    let mut brace_depth: usize = 0;
    let mut quote: Option<char> = None;
    let mut escaped = false;
    let mut idx = 0usize;
    while idx < rest.len() {
        let ch = rest[idx];
        idx += 1;
        if let Some(q) = quote {
            name.push(ch);
            if escaped {
                escaped = false;
            } else if ch == '\\' {
                escaped = true;
            } else if ch == q {
                quote = None;
            }
            continue;
        }
        // Handle backslash escapes: \< and \> should not affect angle_depth,
        // \[ and \] should not affect bracket_depth, etc.
        if escaped {
            escaped = false;
            name.push(ch);
            continue;
        }
        if ch == '\\' {
            escaped = true;
            name.push(ch);
            continue;
        }
        // An apostrophe that sits between two identifier characters is part of a
        // Raku long identifier (e.g. `with'hyphen`), not the start of a quoted
        // literal. Only treat `'` as a quote opener when it is not flanked by
        // word characters.
        let apostrophe_in_ident = ch == '\''
            && name
                .chars()
                .last()
                .is_some_and(|p| p.is_alphanumeric() || p == '_')
            && rest
                .get(idx)
                .is_some_and(|n| n.is_alphanumeric() || *n == '_');
        // The quoted value of a colon pair in the rule's name (`x:sym«>»`,
        // `x:sym<(>`) has no nesting.
        if matches!(ch, '<' | '\u{ab}')
            && let Some(len) = name_colonpair_value_len(&name, &rest[idx - 1..])
        {
            name.extend(&rest[idx - 1..idx - 1 + len]);
            idx += len - 1;
            continue;
        }
        match ch {
            '\'' if apostrophe_in_ident => {
                name.push(ch);
            }
            opener
                if honor_quotes
                    && bracket_depth == 0
                    && crate::regex_qq_atoms::quote_closer(opener).is_some() =>
            {
                quote = crate::regex_qq_atoms::quote_closer(opener);
                name.push(ch);
            }
            // `(`/`)`/`{`/`}` only nest outside an enumerated char class
            // (`<[...]>`): inside one they are ordinary literals (`<-[{]>`,
            // `<-[(]>`), so they must not affect the depth used to find this
            // assertion's closing `>`.
            '(' if bracket_depth == 0 => {
                paren_depth += 1;
                name.push(ch);
            }
            ')' if bracket_depth == 0 => {
                paren_depth = paren_depth.saturating_sub(1);
                name.push(ch);
            }
            '[' => {
                // A `[` normally opens/nests the enumerated class. But once
                // already inside one (bracket_depth >= 1), a `[` is only
                // *structural* nesting when it is the bracketed argument of
                // a `\c`/`\C`/`\x`/`\X` escape (`\c[LATIN SMALL LETTER A]`,
                // `\x[263A]`) — otherwise it is a literal char-class member
                // (`<-[[]>`) and must not bump the depth, or the matching
                // closing `]` prematurely closes the class scan.
                if bracket_depth == 0
                    || name.ends_with("\\c")
                    || name.ends_with("\\C")
                    || name.ends_with("\\x")
                    || name.ends_with("\\X")
                {
                    bracket_depth += 1;
                }
                name.push(ch);
            }
            ']' => {
                bracket_depth = bracket_depth.saturating_sub(1);
                name.push(ch);
            }
            '{' if bracket_depth == 0 => {
                brace_depth += 1;
                name.push(ch);
            }
            '}' if bracket_depth == 0 => {
                brace_depth = brace_depth.saturating_sub(1);
                name.push(ch);
            }
            '<' if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 => {
                angle_depth += 1;
                name.push(ch);
            }
            '>' if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 => {
                angle_depth -= 1;
                if angle_depth == 0 {
                    return AngleBodyScan {
                        name,
                        consumed: idx,
                        closed: true,
                    };
                }
                name.push(ch);
            }
            _ => name.push(ch),
        }
    }
    AngleBodyScan {
        name,
        consumed: idx,
        closed: false,
    }
}

/// The length of the quoted value at the start of `rest`, quotes included, when
/// `name` before it is a rule's name that ends in `:key`.
// Cost: O(n), n = length of the name and of the value.
fn name_colonpair_value_len(name: &str, rest: &[char]) -> Option<usize> {
    let (head, key) = name.rsplit_once(':')?;
    let named = key.starts_with(|c: char| c.is_alphabetic() || c == '_')
        && head.ends_with(|c: char| c.is_alphanumeric() || matches!(c, '_' | '>' | '\u{bb}'))
        && !name.contains(|c: char| c.is_whitespace() || "()[]{}+\"$@".contains(c))
        && key
            .chars()
            .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''));
    if !named {
        return None;
    }
    let close: &[char] = match rest {
        ['<', '<', ..] => &['>', '>'],
        ['<', ..] => &['>'],
        _ => &['\u{bb}'],
    };
    let from = close.len();
    let at = rest[from..].windows(from).position(|text| text == close)?;
    Some(from + at + from)
}

/// Return the number of characters consumed after an opening `<` while
/// scanning an assertion. Runtime interpolation uses this before the parser
/// sees the assertion, so it must agree with the parser about `>` characters
/// inside argument lists and hash-composer bodies.
pub fn scan_angle_assertion_consumed(rest: &[char]) -> usize {
    match scan_angle_assertion_body(rest, true) {
        AngleBodyScan {
            closed: true,
            consumed,
            ..
        } => consumed,
        _ => scan_angle_assertion_body(rest, false).consumed,
    }
}

#[cfg(test)]
mod tests {
    use super::{
        scan_angle_assertion_body, scan_angle_assertion_consumed, scan_code_assertion_body,
    };

    #[test]
    fn angle_assertion_balances_nested_syntax_and_quotes() {
        let cases = [
            (".foo(a => 1)>tail", ".foo(a => 1)"),
            (".foo({a => 1})>tail", ".foo({a => 1})"),
            (".foo('a>b')>tail", ".foo('a>b')"),
            (r".foo(a \> b)>tail", r".foo(a \> b)"),
            (r"[\x[263A]>]>tail", r"[\x[263A]>]"),
        ];
        for (source, expected) in cases {
            let chars: Vec<_> = source.chars().collect();
            let scanned = scan_angle_assertion_body(&chars, true);
            assert!(scanned.closed, "{source}");
            assert_eq!(scanned.name, expected, "{source}");
            assert_eq!(
                scan_angle_assertion_consumed(&chars),
                expected.chars().count() + 1
            );
        }
    }

    #[test]
    fn code_assertion_balances_braces_in_quotes() {
        let chars: Vec<_> = r#"say "}"; { say "nested" } }tail"#.chars().collect();
        let (body, consumed) = scan_code_assertion_body(&chars).expect("closed code assertion");
        assert_eq!(body, r#"say "}"; { say "nested" } "#);
        assert_eq!(chars[consumed], 't');
    }
}
