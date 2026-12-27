//! A regex's embedded code block (`{ … }`, `<{ … }>`, `<?{ … }>`): where it
//! ends, and a regex literal nested inside it.

/// The index of the `}` closing a code block whose body `rest` starts right
/// after the opening `{`, or `None` when the block never closes. Every regex
/// scanner that has to find the end of a code block asks this one, so they
/// cannot disagree about where it ends.
///
/// Inside the body a brace counts only as code: braces inside a quoted
/// string (`{ say "a}b" }`), a `#` line comment, or a nested regex literal
/// (`{ $s ~~ / '}' / }`) do not. An apostrophe opens no string inside a
/// comment (`# Don't …`) or an identifier (`don't`, which Raku allows
/// between two letters) (#13928). Embedded comments use the same delimiter
/// scanner as main-slang whitespace, including repeated and Unicode brackets.
// Cost: O(n), n = chars scanned.
pub fn code_block_body_len(rest: &[char]) -> Option<usize> {
    code_end(rest, false)
}

/// The number of chars of the declaration clause `:my $x = …;` in a regex,
/// where `rest` starts right after its `:`: up to and including the `;` that
/// ends it, or through the `}` of a block that ends its line, which ends the
/// statement as it does in code. `None` when the clause never ends. A `;` in
/// a block, brackets, a string, `< … >` words or a comment ends nothing.
// Cost: O(n), n = chars scanned.
pub fn decl_clause_len(rest: &[char]) -> Option<usize> {
    let end = code_end(rest, true)?;
    Some(end + 1)
}

/// The index just past the declaration clause whose `:` is `source[colon]`.
/// One that never ends as code runs to the next `;`, or to the end.
// Cost: O(n), n = chars scanned.
pub fn decl_clause_end(source: &[char], colon: usize) -> usize {
    let rest = &source[colon + 1..];
    let len = decl_clause_len(rest)
        .or_else(|| rest.iter().position(|&c| c == ';').map(|at| at + 1))
        .unwrap_or(rest.len());
    colon + 1 + len
}

/// The index of the char that ends the code `rest` starts in: the `}` closing
/// the block around it or, for a `clause`, the last char of the statement.
// Cost: O(n), n = chars scanned.
fn code_end(rest: &[char], clause: bool) -> Option<usize> {
    let mut depth = usize::from(!clause);
    // The last non-whitespace code character, to tell a nested regex
    // literal's opening `/` from a division.
    let mut prev_sig = '{';
    let mut i = 0usize;
    while i < rest.len() {
        let ch = rest[i];
        match ch {
            '\\' => {
                prev_sig = ch;
                i += 2;
                continue;
            }
            '#' => {
                i = comment_end(rest, i)?;
                continue;
            }
            '/' if slash_opens_regex_after(prev_sig)
                || follows_term_listop(rest, i)
                || follows_regex_quote_word(rest, i) =>
            {
                let len = nested_regex_literal_len(&rest[i + 1..])?;
                prev_sig = '/';
                i += 1 + len;
                continue;
            }
            '<' if starts_enumerated_class(rest, i) => {
                i = enumerated_class_end(rest, i)?;
                prev_sig = '>';
                continue;
            }
            '\'' if i > 0
                && rest[i - 1].is_alphanumeric()
                && rest.get(i + 1).is_some_and(|next| next.is_alphabetic()) => {}
            'q' | 'Q' if let Some(end) = q_construct_end(rest, i) => {
                prev_sig = rest[end - 1];
                i = end;
                continue;
            }
            '<' if clause && slash_opens_regex_after(prev_sig) => {
                i += rest[i..].iter().position(|&c| c == '>')? + 1;
                prev_sig = '>';
                continue;
            }
            ';' if clause && depth == 0 => return Some(i),
            '(' | '[' if clause => depth += 1,
            ')' | ']' if clause => depth = depth.checked_sub(1)?,
            '{' => depth += 1,
            '}' => {
                depth = depth.checked_sub(1)?;
                if depth == 0
                    && (!clause
                        || rest[i + 1..]
                            .iter()
                            .find(|c| !matches!(c, ' ' | '\t'))
                            .is_some_and(|&c| c == '\n'))
                {
                    return Some(i);
                }
            }
            _ => {
                if let Some(closer) = crate::regex_qq_atoms::quote_closer(ch) {
                    i = quoted_end(rest, i)? + 1;
                    prev_sig = closer;
                    continue;
                }
            }
        }
        if !ch.is_whitespace() {
            prev_sig = ch;
        }
        i += 1;
    }
    None
}

// Cost: O(n), n = comment length; O(1) auxiliary space.
pub fn comment_end(source: &[char], start: usize) -> Option<usize> {
    let marker = source.get(start + 1);
    let bracketed = marker == Some(&'\x60')
        || matches!(marker, Some('|' | '='))
            && source
                .get(start + 2)
                .copied()
                .and_then(crate::source_comments::matching_bracket)
                .is_some();
    if bracketed {
        let span = crate::source_comments::bracketed_comment_len(source[start..].iter().copied())?;
        return Some(start + span.chars);
    }
    let mut end = start;
    while end < source.len() && source[end] != '\n' {
        end += 1;
    }
    Some(end)
}

// Cost: O(n), n = quoted source length; O(1) auxiliary space.
fn quoted_end(source: &[char], start: usize) -> Option<usize> {
    let open = source[start];
    let mut end = start + 1;
    while let Some(&ch) = source.get(end) {
        if crate::regex_qq_atoms::quote_closes(open, ch) {
            return Some(end);
        }
        end += if ch == '\\' && open != '\u{FF62}' {
            2
        } else {
            1
        };
    }
    None
}

// Cost: O(1).
fn starts_enumerated_class(source: &[char], start: usize) -> bool {
    source.get(start + 1) == Some(&'[')
        || matches!(source.get(start + 1), Some('-' | '+' | '!' | '?'))
            && source.get(start + 2) == Some(&'[')
}

/// Can `c` continue an identifier or a sigiled name, so that a `q` after it
/// is part of a name rather than a quote (`seq`, `$q`, `.q`)?
// Cost: O(1).
pub fn continues_name(c: char) -> bool {
    c.is_alphanumeric()
        || matches!(
            c,
            '_' | '-' | ':' | '$' | '@' | '%' | '&' | '.' | '!' | '^' | '*' | '\''
        )
}

/// When `source[start..]` (a `q` or `Q`) begins a `q`/`qq`/`Q`/`qw`/`qqw`
/// quote prefix, adverbs included, followed by a bracketing delimiter, the
/// index of that opening bracket; `None` otherwise.
// Cost: O(k), k = prefix length.
pub fn q_construct_open(source: &[char], start: usize) -> Option<usize> {
    let mut i = start;
    match source.get(i) {
        Some('Q') => i += 1,
        Some('q') => {
            i += 1;
            if source.get(i) == Some(&'q') {
                i += 1;
            }
            if source.get(i) == Some(&'w') {
                i += 1;
            }
        }
        _ => return None,
    }
    // Adverbs: `:x`, `:to`, `:!s`.
    while source.get(i) == Some(&':') {
        i += 1;
        if source.get(i) == Some(&'!') {
            i += 1;
        }
        let name_start = i;
        while source.get(i).is_some_and(|c| c.is_alphanumeric()) {
            i += 1;
        }
        if i == name_start {
            return None;
        }
    }
    // `q(…)` is a call to a routine named `q`, not a quote.
    matches!(source.get(i), Some('[' | '{' | '<')).then_some(i)
}

/// When `source[start..]` opens a `q`/`qq`/`Q`/`qw`/`qqw` quote with a
/// bracketing delimiter (`q["]`, `qq{…}`, `Q:b<…>`), the index just past its
/// closing bracket; `None` otherwise. The quote's text is literal, so a `"`
/// or a brace in it is not code (#21791). Only bracketing delimiters are
/// recognized: `q` followed by another character is too easily a name, and
/// `q(…)` is a call.
// Cost: O(n), n = quoted source length; O(1) auxiliary space.
pub fn q_construct_end(source: &[char], start: usize) -> Option<usize> {
    if start > 0 && source.get(start - 1).copied().is_some_and(continues_name) {
        return None;
    }
    let mut i = q_construct_open(source, start)?;
    let open = *source.get(i)?;
    let close = match open {
        '[' => ']',
        '{' => '}',
        '<' => '>',
        _ => return None,
    };
    let mut depth = 0usize;
    while let Some(&ch) = source.get(i) {
        if ch == '\\' {
            i += 2;
            continue;
        }
        if ch == open {
            depth += 1;
        } else if ch == close {
            depth -= 1;
            if depth == 0 {
                return Some(i + 1);
            }
        }
        i += 1;
    }
    None
}

// Cost: O(n), n = enumerated class length; O(1) auxiliary space.
fn enumerated_class_end(source: &[char], start: usize) -> Option<usize> {
    let mut end = start + 2;
    while end < source.len() {
        if source[end] == '\\' {
            end += 2;
        } else if source[end] == ']' && source.get(end + 1) == Some(&'>') {
            return Some(end + 2);
        } else {
            end += 1;
        }
    }
    None
}

/// Is the `/` at `rest[slash]` preceded by whitespace and a word that takes a
/// term next (`make /x/`, `return /x/`)? `prev_sig` only sees the word's last
/// letter, which reads as a division (`$x / 2`), so the word itself is checked.
// Cost: O(w), w = the preceding word and whitespace length.
pub fn follows_term_listop(rest: &[char], slash: usize) -> bool {
    let mut end = slash;
    while end > 0 && rest[end - 1].is_whitespace() {
        end -= 1;
    }
    if end == slash {
        return false;
    }
    let mut start = end;
    while start > 0 && (rest[start - 1].is_alphanumeric() || matches!(rest[start - 1], '-' | '_')) {
        start -= 1;
    }
    // `$make / 2`, `@list / 2`, `.make / 2`: a sigil or method dot makes it a value.
    if start > 0 && matches!(rest[start - 1], '$' | '@' | '%' | '&' | '.' | ':' | '\\') {
        return false;
    }
    let word: String = rest[start..end].iter().collect();
    matches!(
        word.as_str(),
        "make"
            | "return"
            | "say"
            | "print"
            | "put"
            | "note"
            | "push"
            | "unshift"
            | "take"
            | "die"
            | "warn"
            | "if"
            | "unless"
            | "and"
            | "or"
            | "xor"
            | "not"
            | "so"
            | "given"
            | "when"
            | "while"
            | "until"
            | "for"
            | "with"
            | "without"
            | "else"
            | "elsif"
            | "then"
    )
}

/// Is the `/` at `rest[slash]` the opening delimiter of an `rx/…/` or `m/…/`
/// quote-like regex, written with no space after the quote word? `prev_sig`
/// only sees the word's last letter, which reads as a division (`$x / 2`), so
/// the word itself is checked: without this the body's own closing `/` after
/// an operator character (`rx/a?/`, `m/.*?/`) is taken for an opener and the
/// scan never finds the end of the code block.
// Cost: O(w), w = the preceding word length.
pub fn follows_regex_quote_word(rest: &[char], slash: usize) -> bool {
    let mut start = slash;
    while start > 0 && rest[start - 1].is_alphabetic() {
        start -= 1;
    }
    if start == slash {
        return false;
    }
    // `$rx/2`, `@m/2`, `.m/2`, `a-rx/2`: part of a longer name or a value.
    if start > 0
        && (rest[start - 1].is_alphanumeric()
            || matches!(
                rest[start - 1],
                '$' | '@' | '%' | '&' | '.' | ':' | '\\' | '-' | '_'
            ))
    {
        return false;
    }
    let word: String = rest[start..slash].iter().collect();
    matches!(word.as_str(), "rx" | "m" | "ms" | "mm")
}

/// Does a `/` right after code character `prev` open a regex literal rather
/// than divide? It does in term position: after an infix or prefix operator
/// character or an opening bracket or separator. (`$/` is not reached: its
/// `$` is not in the set.)
// Cost: O(1).
pub fn slash_opens_regex_after(prev: char) -> bool {
    matches!(
        prev,
        '~' | '=' | '(' | ',' | '{' | '[' | '|' | '&' | '!' | '?' | ':' | ';'
    )
}

/// The length, in chars, of a nested `/ … /` regex literal's body plus its
/// closing `/`, where `rest` starts right after the opening `/`. A character
/// class (`<[ … ]>`) is literal text, so a quote in it (`<["']>`) does not open
/// a string; outside a class a quoted string is skipped whole, and `\` escapes
/// the next character. `None` when the literal never closes.
// Cost: O(n), n = chars scanned.
pub fn nested_regex_literal_len(rest: &[char]) -> Option<usize> {
    let mut i = 0usize;
    while i < rest.len() {
        match rest[i] {
            '\\' => i += 2,
            '/' => return Some(i + 1),
            '#' => i = comment_end(rest, i)?,
            '<' if starts_enumerated_class(rest, i) => i = enumerated_class_end(rest, i)?,
            ch if crate::regex_qq_atoms::quote_closer(ch).is_some() => i = quoted_end(rest, i)? + 1,
            _ => i += 1,
        }
    }
    None
}

/// The length of what starts with `ch` in the body of a `<?before …>` when it
/// has an angle bracket that neither opens nor closes an assertion: `<<`, `>>`,
/// `<(`, `)>`, a block of code or a `$(…)`. `rest` is the text after `ch`;
/// `depth` counts the assertions around it, the lookaround included.
// Cost: O(b), b = the length of the code; O(1) otherwise.
pub fn angle_metachar_len(
    ch: char,
    rest: impl Iterator<Item = char> + Clone,
    depth: usize,
    open_parens: &mut usize,
) -> Option<usize> {
    let next = rest.clone().next();
    match ch {
        '<' if matches!(next, Some('<' | '(')) => Some(2),
        // Deeper, the second `>` closes the assertion around the first:
        // `<?before <!before <a>>>`.
        '>' if depth == 1 && next == Some('>') => Some(2),
        '(' => {
            *open_parens += 1;
            None
        }
        ')' if *open_parens > 0 => {
            *open_parens -= 1;
            None
        }
        ')' if next == Some('>') => Some(2),
        '{' => code_len(rest, '{', '}').map(|len| len + 1),
        '$' | '@' if next == Some('(') => code_len(rest.skip(1), '(', ')').map(|len| len + 2),
        _ => None,
    }
}

/// The length of the code in `text` up to and with the `close` that ends it,
/// its `open` already read. `None` when it has no end.
// Cost: O(n), n = the length of the code.
fn code_len(mut text: impl Iterator<Item = char>, open: char, close: char) -> Option<usize> {
    let (mut depth, mut len, mut quote) = (1usize, 0, None);
    while let Some(c) = text.next() {
        len += 1;
        match c {
            '\\' => len += usize::from(text.next().is_some()),
            _ if quote == Some(c) => quote = None,
            _ if quote.is_some() => {}
            '\'' | '"' => quote = Some(c),
            _ if c == open => depth += 1,
            _ if c == close => {
                depth -= 1;
                if depth == 0 {
                    return Some(len);
                }
            }
            _ => {}
        }
    }
    None
}

#[cfg(test)]
mod tests {
    use super::*;

    fn check_body(source: &str) {
        let chars: Vec<_> = source.chars().collect();
        let end = code_block_body_len(&chars).expect("the code block closes");
        assert_eq!(chars[end], '}');
        assert_eq!(
            chars[..end].iter().collect::<String>(),
            source.strip_suffix("}tail").unwrap()
        );
    }

    #[test]
    fn braces_in_comments_and_quotes_are_not_code() {
        for source in [
            " #\x60( } don't \" ) 7 }tail",
            " #|{ text { nested } } 7 }tail",
            " #\x60{{ text {{ nested }} }} 7 }tail",
            " \u{201c}}\u{201d} }tail",
            " \u{ff62}\\\u{ff63} }tail",
            " don't(); 7 }tail",
            // A `q`/`qq`/`Q` quote's text is literal (#21791).
            " q[\"] }tail",
            " qq{ {\"} } Q:b<\"> }tail",
            // Not quotes: a name ending in `q`, and a call `q(…)`.
            " seq[0]; q(1) }tail",
        ] {
            check_body(source);
        }
    }

    #[test]
    fn an_enumerated_assertion_class_is_literal() {
        // `<?[ … ]>` in a nested regex: its `"` opens no string (#21791).
        check_body(" .match(/^<?[\\$\"`]>/) }tail");
    }

    #[test]
    fn nested_regexes_keep_their_own_literals_and_comments() {
        for source in [
            " my $x = <[ } ]>; 7 }tail",
            " my $m = / <[{]> /; 7 }tail",
            " my $m = / a # } don't / ignored\n b /; 7 }tail",
            " my $m = / \u{201c}/\u{201d} /; 7 }tail",
            " make rx/.*?/ }tail",
            " my $r = rx/a?/; 7 }tail",
            " my $r = m/a|b?/; 7 }tail",
            " my $d = $x / 2; my $e = $m / 3; 7 }tail",
        ] {
            check_body(source);
        }
    }

    #[test]
    fn missing_delimiters_fail_without_rescanning_suffixes() {
        for source in [" #\x60(unclosed }", " my $r = /unclosed", " \"unclosed }"] {
            let chars: Vec<_> = source.chars().collect();
            assert!(code_block_body_len(&chars).is_none());
        }
    }
}
