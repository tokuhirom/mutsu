//! Finding the code of a `$( code )` / `@( code )` contextualizer
//! interpolation in regex text, shared by the interpolation pre-pass and the
//! structural parser (#20250); `runtime::regex::regex_code_interp` re-exports
//! it.

use super::types::{RegexAtom, RegexPattern, RegexPatternSyntax, RegexQuant, RegexToken};

/// The index of the `)` closing the contextualizer paren at `chars[open]`
/// (`$(` / `@(`), or `None` when it is unterminated. Parens nest; a paren
/// inside a quoted string of the code (`$(")")`) is text. The pre-pass and
/// the structural parser both find the code's end here, so they agree on it.
// Cost: O(n), n = the code's length.
pub fn code_interp_close(chars: &[char], open: usize) -> Option<usize> {
    let mut depth = 0usize;
    let mut quote: Option<char> = None;
    // The last non-whitespace code character outside a string. This lets the
    // scanner distinguish a nested `rx/ ... /` term from a division slash.
    let mut prev_sig = '(';
    let mut i = open;
    while i < chars.len() {
        let c = chars[i];
        if quote.is_none()
            && c == 'r'
            && crate::regex_code_nested::slash_opens_regex_after(prev_sig)
            && chars.get(i + 1) == Some(&'x')
            && chars.get(i + 2) == Some(&'/')
            && let Some(len) = crate::regex_code_nested::nested_regex_literal_len(&chars[i + 3..])
        {
            i += 3 + len;
            prev_sig = '/';
            continue;
        }
        match quote {
            Some(q) => {
                if c == '\\' {
                    i += 1;
                } else if c == q {
                    quote = None;
                    prev_sig = q;
                }
            }
            None => match c {
                '\'' | '"' => quote = Some(c),
                '(' => depth += 1,
                ')' => {
                    depth -= 1;
                    if depth == 0 {
                        return Some(i);
                    }
                }
                _ => {}
            },
        }
        if quote.is_none() && !c.is_whitespace() && !matches!(c, '\'' | '"') {
            prev_sig = c;
        }
        i += 1;
    }
    None
}

/// The code and list-ness of an assertion `<$( code )>` / `<@( code )>`
/// whose whole body `trimmed` is that interpolation, or `None`.
// Cost: O(n), n = the assertion body's length.
pub fn assertion_code_interp(trimmed: &str) -> Option<(String, bool)> {
    let list = match trimmed.as_bytes() {
        [b'@', b'(', ..] => true,
        [b'$', b'(', ..] => false,
        _ => return None,
    };
    let chars: Vec<char> = trimmed.chars().collect();
    (code_interp_close(&chars, 1)? == chars.len() - 1)
        .then(|| (chars[2..chars.len() - 1].iter().collect(), list))
}

/// The atom for a double-quoted regex literal whose text embeds `$( code )`
/// interpolations: `segments` holds each literal run with the code that
/// follows it, `tail` the literal text after the last one. One `Group`, so a
/// quantifier after the closing quote binds to the whole literal.
// Cost: O(s + t), s = the segments' total length, t = the tail's.
pub fn dq_code_interp_atom(
    segments: Vec<(String, String)>,
    tail: String,
    ignore_case: bool,
) -> RegexAtom {
    let token = |atom: RegexAtom, from_runtime_interpolation: bool| RegexToken {
        atom,
        quant: RegexQuant::One,
        named_capture: None,
        hash_capture: None,
        secondary_named_capture: None,
        force_list_capture: false,
        ratchet: false,
        frugal: false,
        separator: None,
        from_runtime_interpolation,
        subrule_call_capture: false,
        sym_literal_capture: false,
        keeps_backtracking: false,
    };
    let mut tokens = Vec::new();
    let push_literal = |tokens: &mut Vec<RegexToken>, text: String| {
        if !text.is_empty() {
            let atom = super::parse::regex_parse::regex_single_quote_atom(text, ignore_case);
            tokens.push(token(atom, false));
        }
    };
    for (literal, code) in segments {
        push_literal(&mut tokens, literal);
        tokens.push(token(
            RegexAtom::CodeInterp {
                code: code.into(),
                list: false,
                as_regex: false,
                markless: false,
            },
            true,
        ));
    }
    push_literal(&mut tokens, tail);
    RegexAtom::Group(RegexPattern::from_syntax(RegexPatternSyntax {
        tokens,
        anchor_start: false,
        anchor_end: false,
        ignore_case,
        ignore_mark: false,
        exact_mark: false,
    }))
}
