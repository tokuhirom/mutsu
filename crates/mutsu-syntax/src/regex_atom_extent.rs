//! Where one atom of a regex source ends: the separator of a `%` / `%%`
//! quantifier is a single atom, with the capture alias in front of it, if any.

/// The index after the separator that starts at `start`: one regex atom, with
/// the capture alias in front of it, if any (`$<op>=(\W)`).
// Cost: O(n), n = length of the separator.
pub fn separator_end(chars: &[char], start: usize) -> usize {
    atom_end(chars, alias_end(chars, start).unwrap_or(start)).min(chars.len())
}

/// The index of the atom an alias at `start` names: `$<x>=`, `@<x>=`, `%<x>=`,
/// `$name=` or `$0=`, with blanks around the `=`. `None` when none is there.
// Cost: O(n), n = length of the alias.
pub fn alias_end(chars: &[char], start: usize) -> Option<usize> {
    if !matches!(chars.get(start)?, '$' | '@' | '%') {
        return None;
    }
    let mut i = start + 1;
    if chars.get(i) == Some(&'<') {
        i = group_end(chars, i, '>');
    } else {
        let name = chars[i..]
            .iter()
            .take_while(|c| c.is_alphanumeric() || **c == '_')
            .count();
        if name == 0 {
            return None;
        }
        i += name;
    }
    i = skip_blanks(chars, i);
    (chars.get(i) == Some(&'=')).then(|| skip_blanks(chars, i + 1))
}

// Cost: O(b), b = blanks.
fn skip_blanks(chars: &[char], start: usize) -> usize {
    let blanks = chars[start.min(chars.len())..]
        .iter()
        .take_while(|c| c.is_whitespace())
        .count();
    start + blanks
}

/// The index after the regex atom at `start`.
// Cost: O(n), n = length of the atom.
pub fn atom_end(chars: &[char], start: usize) -> usize {
    let Some(first) = chars.get(start) else {
        return start;
    };
    if let Some(close) = crate::regex_qq_atoms::quote_closer(*first) {
        return quote_end(chars, start, close);
    }
    match first {
        '[' => group_end(chars, start, ']'),
        '(' => group_end(chars, start, ')'),
        '<' => group_end(chars, start, '>'),
        // `\x[2C]`, `\c[COMMA]`; an escape of one character.
        '\\' => match (chars.get(start + 1), chars.get(start + 2)) {
            (Some('x' | 'X' | 'o' | 'O' | 'c' | 'C'), Some('[')) => {
                group_end(chars, start + 2, ']')
            }
            // `\x2C`, `\o54`.
            (Some(base @ ('x' | 'X' | 'o' | 'O')), _) => {
                let radix = if matches!(base, 'x' | 'X') { 16 } else { 8 };
                let digits = chars[start + 2..].iter().take_while(|c| c.is_digit(radix));
                start + 2 + digits.count()
            }
            _ => start + 2,
        },
        // An interpolation (`$sep`, `@seps`, `$(…)`) or a back-reference, not
        // the `$` end anchor followed by a name.
        '$' | '@' => start + interpolation_len(&chars[start..]).unwrap_or(1),
        _ => start + 1,
    }
}

/// The characters of the interpolation or back-reference that `chars`
/// starts with: `$sep`, `$*sep`, `$!sep`, `$kebab-name`, `@seps`, `@$ref`,
/// `$(…)`, `@(…)`, `$<name>`, `$0`. `None` for a `$` that is an anchor.
// Cost: O(n), n = its length.
pub fn interpolation_len(chars: &[char]) -> Option<usize> {
    let starts_name = |c: &char| c.is_alphabetic() || *c == '_';
    let name_end = |mut j: usize| {
        while let Some(c) = chars.get(j) {
            let kebab = matches!(c, '-' | '\'') && chars.get(j + 1).is_some_and(starts_name);
            if !(c.is_alphanumeric() || *c == '_' || kebab) {
                break;
            }
            j += 1;
        }
        j
    };
    match *chars.get(1)? {
        '(' => {
            let mut depth = 0usize;
            let mut quote = None;
            chars.iter().skip(1).enumerate().find_map(|(at, &c)| {
                match (quote, c) {
                    (Some(open), _) if open == c => quote = None,
                    (Some(_), _) => {}
                    (None, '\'' | '"') => quote = Some(c),
                    (None, '(') => depth += 1,
                    (None, ')') => depth -= 1,
                    _ => {}
                }
                (depth == 0 && quote.is_none()).then_some(at + 2)
            })
        }
        '<' => chars.iter().position(|&c| c == '>').map(|at| at + 1),
        c if starts_name(&c) || c.is_ascii_digit() => Some(name_end(2)),
        '$' if chars[0] == '@' => interpolation_len(&chars[1..]).map(|len| len + 1),
        '*' | '?' | '!' | '.' if chars.get(2).is_some_and(starts_name) => Some(name_end(3)),
        _ => None,
    }
}

/// The index after the group opened at `start` and closed by `close`. A
/// bracket in quotes (outside `<...>`, where a quote is a character) or behind
/// a backslash does not count.
// Cost: O(n), n = length of the group.
fn group_end(chars: &[char], start: usize, close: char) -> usize {
    let open = chars[start];
    let mut depth = 0usize;
    let mut i = start;
    while let Some(&c) = chars.get(i) {
        match c {
            '\\' => i += 1,
            _ if open != '<'
                && let Some(quote) = crate::regex_qq_atoms::quote_closer(c) =>
            {
                i = quote_end(chars, i, quote);
                continue;
            }
            '<' if open != '<' => {
                i = group_end(chars, i, '>');
                continue;
            }
            _ if c == open => depth += 1,
            _ if c == close => {
                depth -= 1;
                if depth == 0 {
                    return i + 1;
                }
            }
            _ => {}
        }
        i += 1;
    }
    chars.len()
}

/// The index after the code block opened at `start`.
// Cost: O(n), n = length of the block.
pub fn brace_end(chars: &[char], start: usize) -> usize {
    group_end(chars, start, '}')
}

/// Where the pattern of the lookaround at `start` begins: after `<?before `,
/// `<!after `, `<.before `, `<before `. `None` for another assertion.
// Cost: O(b), b = blanks before the pattern.
pub fn lookaround_body_start(chars: &[char], start: usize) -> Option<usize> {
    let mut i = start + 1;
    while matches!(chars.get(i), Some('?' | '!' | '.')) {
        i += 1;
    }
    let rest = chars.get(i..)?;
    i += ["before", "after"]
        .iter()
        .find(|name| rest.iter().take(name.len()).copied().eq(name.chars()))?
        .len();
    let body = skip_blanks(chars, i);
    (body > i).then_some(body)
}

/// The index of the `>` that closes the lookaround whose pattern starts at
/// `start`. `None` when it is not closed.
// Cost: O(n), n = length of the pattern.
pub fn lookaround_end(chars: &[char], start: usize) -> Option<usize> {
    let mut i = start;
    let mut open_parens = 0;
    while let Some(&c) = chars.get(i) {
        let rest = chars[i + 1..].iter().copied();
        if let Some(len) =
            crate::regex_code_nested::angle_metachar_len(c, rest, 1, &mut open_parens)
        {
            i += len;
            continue;
        }
        i = match c {
            '>' => return Some(i),
            '#' => i + chars[i..].iter().take_while(|c| **c != '\n').count(),
            _ => atom_end(chars, i),
        };
    }
    None
}

/// The index after the quoted string opened at `start` and closed by `close`.
// Cost: O(n), n = length of the string.
fn quote_end(chars: &[char], start: usize, close: char) -> usize {
    let mut i = start + 1;
    while let Some(&c) = chars.get(i) {
        if c == close {
            return i + 1;
        }
        i += if c == '\\' { 2 } else { 1 };
    }
    chars.len()
}

#[cfg(test)]
mod tests {
    use super::separator_end;

    #[test]
    fn a_separator_is_one_atom_with_its_alias() {
        for (source, separator) in [
            ("',' x", "','"),
            ("\\, x", "\\,"),
            ("\\x[2C] x", "\\x[2C]"),
            ("\\x2C x", "\\x2C"),
            (", x", ","),
            ("<sep> x", "<sep>"),
            ("[ ',' | ']' ] x", "[ ',' | ']' ]"),
            ("(<[+)]>) x", "(<[+)]>)"),
            ("$<op>=(\\W) x", "$<op>=(\\W)"),
            ("@<op> = '+' x", "@<op> = '+'"),
            ("$0=<x> x", "$0=<x>"),
            ("$sep x", "$sep"),
            ("$name=\\d x", "$name=\\d"),
            ("$ x", "$"),
            ("'open", "'open"),
        ] {
            let chars: Vec<char> = source.chars().collect();
            let end = separator_end(&chars, 0);
            assert_eq!(chars[..end].iter().collect::<String>(), separator);
        }
    }
}
