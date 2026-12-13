//! Finding the code of a `$( code )` / `@( code )` contextualizer
//! interpolation in regex text, shared by the interpolation pre-pass and the
//! structural parser (#20250); `runtime::regex::regex_code_interp` re-exports
//! it.

/// The index of the `)` closing the contextualizer paren at `chars[open]`
/// (`$(` / `@(`), or `None` when it is unterminated. Parens nest; a paren
/// inside a quoted string of the code (`$(")")`) is text. The pre-pass and
/// the structural parser both find the code's end here, so they agree on it.
// Cost: O(n), n = the code's length.
pub(crate) fn code_interp_close(chars: &[char], open: usize) -> Option<usize> {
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
pub(crate) fn assertion_code_interp(trimmed: &str) -> Option<(String, bool)> {
    let list = match trimmed.as_bytes() {
        [b'@', b'(', ..] => true,
        [b'$', b'(', ..] => false,
        _ => return None,
    };
    let chars: Vec<char> = trimmed.chars().collect();
    (code_interp_close(&chars, 1)? == chars.len() - 1)
        .then(|| (chars[2..chars.len() - 1].iter().collect(), list))
}
