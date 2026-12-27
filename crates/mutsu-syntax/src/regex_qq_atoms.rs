//! Double-quoted atoms of a regex literal (`/"x @a[0]"/`), shared by the
//! compiler and the regex interpolation pre-pass (#9628).
//!
//! A `"..."` atom follows qq-string rules: `@a[0]`, `%h<k>`, `$x.uc()`,
//! `@a.join(",")` and `{ code }` all interpolate. The match-time text
//! pre-pass (`Interpreter::interpolate_regex_scalars`) can resolve a bare
//! `$name` from `env`, but it cannot evaluate a subscript, a method call or
//! a block without re-parsing source at run time. So the compiler lowers each
//! interpolating atom through the ordinary qq-string compiler instead: the
//! atom's body becomes a compiled closure ("thunk") captured on the regex
//! value under the `MetaNs::RegexQq` env key for the body text. Installing
//! the regex's scope for a match runs the thunk, and the pre-pass splices its
//! string result in as a literal. Both sides find the atom's body with
//! [`dq_atom_close`], so they agree on the key.
//!
//! The same thunks ride on `s///`/`S///` (`OpCode::Subst::qq_thunks`) and on
//! `token`/`rule` declarations (`CompiledTokenDeclPlan`, run for a grammar in
//! the rule's resolve-and-match window by `regex_qq_token_scope`). An atom
//! whose result is not installed when its pattern is parsed — a `<$re>`
//! interpolation, or a rule body parsed for a static analysis — becomes a
//! `RegexAtom::QqInterp`, which reads the result when it is matched (#9673).

/// The canonical closing delimiter of a regex quote.
// Cost: O(1).
pub fn quote_closer(open: char) -> Option<char> {
    match open {
        '\'' | '"' => Some(open),
        // `’a’` and `”a”` open with the closing quote too (#22962).
        '\u{2018}' | '\u{201A}' | '\u{2019}' => Some('\u{2019}'),
        '\u{201C}' | '\u{201E}' | '\u{201D}' => Some('\u{201D}'),
        '\u{FF62}' => Some('\u{FF63}'),
        _ => None,
    }
}

/// Low single quotes accept either directional single closing quote.
// Cost: O(1).
pub fn quote_closes(open: char, ch: char) -> bool {
    quote_closer(open) == Some(ch)
        || (open == '\u{201A}' && ch == '\u{2018}')
        || (open == '\u{201E}' && ch == '\u{201C}')
}

/// Find the complete quoted atom without parsing or executing its contents.
// Cost: O(n), n = the atom's length.
pub fn quote_end(chars: &[char], open: usize) -> Option<usize> {
    let quote = *chars.get(open)?;
    quote_closer(quote)?;
    if is_dq_opener(quote) {
        return dq_atom_close(chars, open);
    }
    let mut end = open + 1;
    while let Some(&ch) = chars.get(end) {
        if quote_closes(quote, ch) {
            return Some(end);
        }
        end += if ch == '\\' && quote != '\u{FF62}' {
            2
        } else {
            1
        };
    }
    None
}

/// Whether `ch` opens a double-quoted regex literal.
pub fn is_dq_opener(ch: char) -> bool {
    matches!(ch, '"' | '\u{201C}' | '\u{201E}' | '\u{201D}')
}

/// The index of the quote closing the double-quoted atom opened at
/// `chars[open]`, honoring backslash escapes. A quote inside an embedded
/// `{ ... }` block or a method call's argument list (`@a.join(",")`) is
/// code, not the closer. `None` when it is unterminated.
// Cost: O(n), n = the atom's length.
pub fn dq_atom_close(chars: &[char], open: usize) -> Option<usize> {
    let mut i = open + 1;
    let mut brace_depth = 0usize;
    let mut call_depth = 0usize;
    while i < chars.len() {
        match chars[i] {
            '\\' => {
                i += 2;
                continue;
            }
            // A block's own quotes may hold a brace (`"{ '}' }"`).
            '{' if brace_depth == 0
                && let Some(len) =
                    crate::regex_code_nested::code_block_body_len(&chars[i + 1..]) =>
            {
                i += len + 2;
                continue;
            }
            '{' => brace_depth += 1,
            '}' if brace_depth > 0 => brace_depth -= 1,
            '(' if call_depth > 0 || is_method_call_paren(chars, open, i) => call_depth += 1,
            ')' if call_depth > 0 => call_depth -= 1,
            ch if brace_depth == 0 && call_depth == 0 && quote_closes(chars[open], ch) => {
                return Some(i);
            }
            _ => {}
        }
        i += 1;
    }
    None
}

/// Whether the `(` at `chars[at]` opens the argument list of a `.method(`
/// call (the only place a qq string's text reads an expression list). A `.name(`
/// of plain text (`"d.add("`) is not one: the call needs an interpolated
/// variable (or a postcircumfix chain) to hang off.
// Cost: O(n), n = the length of the `.method` chain before `at`.
fn is_method_call_paren(chars: &[char], open: usize, at: usize) -> bool {
    let mut j = at;
    while j > open + 1 && (chars[j - 1].is_alphanumeric() || matches!(chars[j - 1], '_' | '-')) {
        j -= 1;
    }
    j < at && j > open + 1 && chars[j - 1] == '.' && dot_continues_interpolation(chars, open, j - 1)
}

/// Whether the `.` at `chars[dot]` continues an interpolated expression:
/// the text before it is a sigiled variable (`$x`, `@a`, `$*x`, ...), a
/// postcircumfix (`$x[0]`, `$h<k>`, `$x.a()`), or another such `.method` hop.
// Cost: O(n), n = the length of the chain before `dot`.
fn dot_continues_interpolation(chars: &[char], open: usize, dot: usize) -> bool {
    let mut k = dot;
    loop {
        if k <= open + 1 {
            return false;
        }
        match chars[k - 1] {
            ')' | ']' | '}' | '>' => return true,
            _ => {}
        }
        let mut j = k;
        while j > open + 1 && (chars[j - 1].is_alphanumeric() || matches!(chars[j - 1], '_' | '-'))
        {
            j -= 1;
        }
        if j == k {
            return false;
        }
        // An optional twigil, then the sigil.
        let mut before = j;
        if before > open + 1 && matches!(chars[before - 1], '*' | '!' | '?' | '^' | '.' | ':') {
            before -= 1;
        }
        if before > open + 1 && matches!(chars[before - 1], '$' | '@' | '%' | '&') {
            return true;
        }
        // Another `.name` hop: keep walking back along the chain.
        if j > open + 1 && chars[j - 1] == '.' {
            k = j - 1;
            continue;
        }
        return false;
    }
}

/// Whether a double-quoted atom's body reads the match in progress through
/// a named or positional capture -- and nothing else
/// [`body_wants_thunk`] would refuse. Such a body gets a thunk only when a code
/// block precedes it in the pattern ([`thunk_bodies`]); the thunk then runs
/// at the atom with the captures made so far (`match_qq_interp_result`).
// Cost: O(n), n = the body's length.
pub fn body_reads_match_state(body: &str) -> bool {
    let chars: Vec<char> = body.chars().collect();
    let mut reads = false;
    let mut i = 0;
    while i < chars.len() {
        match chars[i] {
            '\\' => {
                i += 2;
                continue;
            }
            '$' => match chars.get(i + 1) {
                Some('<') => reads = true,
                Some('/' | '\u{00A2}') => return false,
                Some(d) if d.is_ascii_digit() => reads = true,
                _ => {}
            },
            '@' | '%' if matches!(chars.get(i + 1), Some('/' | '<' | '\u{00A2}')) => {
                return false;
            }
            _ => {}
        }
        i += 1;
    }
    reads
}

/// Whether a double-quoted atom's body can interpolate anything a compiled
/// thunk should evaluate. A body that reads match state (`$/`, `$0`, `$<x>`,
/// `$¢`, the topic `$_`) is excluded: that state belongs to the match in
/// progress, which a thunk run before the match cannot see.
// Cost: O(n), n = the body's length.
pub fn body_wants_thunk(body: &str) -> bool {
    let chars: Vec<char> = body.chars().collect();
    let mut interpolates = false;
    let mut i = 0;
    while i < chars.len() {
        let c = chars[i];
        if c == '\\' {
            i += 2;
            continue;
        }
        // A sigil interpolates only when something that can start a
        // variable follows it: a name, a twigil, or a `$(...)` / `@(...)` /
        // `${...}` contextualizer. A bare sigil (`"@"`, `"$"`, `"%"`, `"&"`)
        // is literal text, and treating it as interpolation kept every
        // pattern containing one (Cro::Uri's `authority` token: `"@"`) out of
        // the parse cache, so its LTM automaton was rebuilt on every match.
        let starts_variable = |next: Option<&char>| {
            next.is_some_and(|n| {
                n.is_alphabetic()
                    || matches!(
                        n,
                        '_' | '('
                            | '{'
                            | '['
                            | '*'
                            | '!'
                            | '?'
                            | '^'
                            | '.'
                            | ':'
                            | '$'
                            | '@'
                            | '%'
                            | '&'
                            | '/'
                            | '<'
                            | '\u{00A2}'
                    )
                    || n.is_ascii_digit()
            })
        };
        if c == '{' || (matches!(c, '$' | '@' | '%' | '&') && starts_variable(chars.get(i + 1))) {
            interpolates = true;
        }
        if matches!(c, '$' | '@' | '%') {
            match chars.get(i + 1) {
                Some('/' | '<' | '\u{00A2}') => return false,
                Some(d) if d.is_ascii_digit() => return false,
                // `@_` / `%_` are a block's own arguments, which the thunk
                // (a block) would bind; `$_` is the topic the regex runs under,
                // which the thunk is called with (`match_qq_interp_result`).
                Some('_') if c != '$' => {
                    let next = chars.get(i + 2);
                    if !next.is_some_and(|n| n.is_alphanumeric() || matches!(n, '_' | '-')) {
                        return false;
                    }
                }
                _ => {}
            }
        }
        i += 1;
    }
    interpolates
}

/// The bodies of a regex pattern's double-quoted atoms that want a compiled
/// thunk (see [`body_wants_thunk`]), deduplicated. Skips single-quoted
/// literals, character classes, embedded code blocks and comments, where a
/// `"` is not an atom opener, and the code of a `:my ...;` clause.
// Cost: O(n), n = the pattern's length.
pub fn thunk_bodies(pattern: &str) -> Vec<String> {
    pattern_strings_and_clauses(pattern).bodies
}

/// The `:my ...;` clauses of a pattern, each as the statement it is.
// Cost: O(n), n = the pattern's length.
pub fn declaration_clauses(pattern: &str) -> Vec<String> {
    if !crate::regex_source_scan::mentions_regex_declaration(pattern) {
        return Vec::new();
    }
    pattern_strings_and_clauses(pattern).clauses
}

/// `pattern` with each double-quoted atom whose body `text_of` answers for
/// replaced by that text.
// Cost: O(n), n = the pattern's length, plus the calls.
pub fn replace_atoms(pattern: &str, text_of: impl Fn(&str) -> Option<String>) -> String {
    let chars: Vec<char> = pattern.chars().collect();
    let mut out = String::with_capacity(pattern.len());
    let mut copied = 0;
    for (open, close) in pattern_strings_and_clauses(pattern).atoms {
        let body: String = chars[open + 1..close].iter().collect();
        if let Some(text) = text_of(&body) {
            out.extend(&chars[copied..open]);
            out.push_str(&text);
            copied = close + 1;
        }
    }
    out.extend(&chars[copied..]);
    out
}

/// The places in `pattern`, in bytes, of the bodies of its double-quoted atoms.
// Cost: O(n), n = the pattern's length.
pub fn atom_bodies(pattern: &str) -> Vec<std::ops::Range<usize>> {
    let bytes: Vec<usize> = pattern.char_indices().map(|(at, _)| at).collect();
    pattern_strings_and_clauses(pattern)
        .atoms
        .into_iter()
        .map(|(open, close)| bytes[open + 1]..bytes[close])
        .collect()
}

/// What [`pattern_strings_and_clauses`] finds in a pattern.
struct PatternParts {
    /// The distinct bodies that want a thunk.
    bodies: Vec<String>,
    /// The `:my ...;` clauses.
    clauses: Vec<String>,
    /// The quotes of every double-quoted atom.
    atoms: Vec<(usize, usize)>,
}

/// [`thunk_bodies`] and [`declaration_clauses`].
// Cost: O(n), n = the pattern's length.
fn pattern_strings_and_clauses(pattern: &str) -> PatternParts {
    let mut atoms = Vec::new();
    let mut clauses: Vec<String> = Vec::new();
    let chars: Vec<char> = pattern.chars().collect();
    let mut bodies: Vec<String> = Vec::new();
    // A body that reads the match in progress (`"$<start>"`) is thunked only
    // after a code block: rakudo's `$/` inside a regex is the match as of the
    // last code block, and Nil before any (#20435).
    let mut seen_code_block = false;
    let mut i = 0;
    while i < chars.len() {
        let c = chars[i];
        match c {
            '\\' => i += 2,
            '#' => {
                while i < chars.len() && chars[i] != '\n' {
                    i += 1;
                }
            }
            ':' if crate::regex_source_scan::declares_at(&chars, i) => {
                let end = crate::regex_code_nested::decl_clause_end(&chars, i).max(i + 1);
                clauses.push(chars[i + 1..end.min(chars.len())].iter().collect());
                i = end;
            }
            '{' => {
                seen_code_block = true;
                i = skip_balanced(&chars, i, '{', '}');
            }
            '<' if matches!(chars.get(i + 1), Some('['))
                || (matches!(chars.get(i + 1), Some('-' | '+' | '?' | '!'))
                    && matches!(chars.get(i + 2), Some('['))) =>
            {
                let open = if chars[i + 1] == '[' { i + 1 } else { i + 2 };
                i = skip_balanced(&chars, open, '[', ']');
            }
            c if quote_closer(c).is_some() && !is_dq_opener(c) => {
                i = quote_end(&chars, i).map_or(chars.len(), |end| end + 1);
            }
            c if is_dq_opener(c) => {
                let Some(close) = dq_atom_close(&chars, i) else {
                    break;
                };
                atoms.push((i, close));
                let body: String = chars[i + 1..close].iter().collect();
                if (body_wants_thunk(&body) || (seen_code_block && body_reads_match_state(&body)))
                    && !bodies.contains(&body)
                {
                    bodies.push(body);
                }
                i = close + 1;
            }
            _ => i += 1,
        }
    }
    PatternParts {
        bodies,
        clauses,
        atoms,
    }
}

/// The index just past the `close` matching the `open` at `chars[at]`,
/// honoring backslash escapes and nesting.
fn skip_balanced(chars: &[char], at: usize, open: char, close: char) -> usize {
    let mut depth = 0usize;
    let mut i = at;
    while i < chars.len() {
        let c = chars[i];
        if c == '\\' {
            i += 2;
            continue;
        }
        // A quoted string inside the block (`{ “}”.chars }`) holds no
        // delimiter; an apostrophe inside an identifier (`don't`) opens none.
        if open == '{'
            && quote_closer(c).is_some()
            && !(c == '\''
                && i > 0
                && chars[i - 1].is_alphanumeric()
                && chars.get(i + 1).is_some_and(|next| next.is_alphabetic()))
            && let Some(end) = quote_end(chars, i)
        {
            i = end + 1;
            continue;
        }
        if c == open {
            depth += 1;
        } else if c == close {
            depth -= 1;
            if depth == 0 {
                return i + 1;
            }
        }
        i += 1;
    }
    chars.len()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn finds_interpolating_dq_bodies_only() {
        assert_eq!(
            thunk_bodies(r#" "x @a[0]" 'y $z' "plain" <-["]> { "$q" } "w %h<a>" "x @a[0]" "#),
            vec!["x @a[0]".to_string(), "w %h<a>".to_string()]
        );
    }

    #[test]
    fn match_state_bodies_are_left_to_the_match() {
        assert!(!body_wants_thunk("$0"));
        assert!(body_reads_match_state("$0"));
        assert!(body_reads_match_state("</$<start>>"));
        assert!(!body_reads_match_state("x $_"));
        assert!(!body_reads_match_state("@<a>"));
        assert!(!body_wants_thunk("x $<a>"));
        assert!(!body_wants_thunk("x $/"));
        // `$_` is the topic the regex runs under, which the thunk is called
        // with; `@_` would name the block's own arguments.
        assert!(body_wants_thunk("x $_"));
        assert!(body_wants_thunk("x { $_ }"));
        assert!(!body_wants_thunk("x @_"));
        assert!(body_wants_thunk("x $_foo"));
        assert!(body_wants_thunk("x @a.join(\",\")"));
        assert!(!body_wants_thunk("plain \\$x"));
    }

    #[test]
    fn declarations_are_clauses_of_their_own() {
        let pattern = r#":my $v = "a $b"; "x $v" :my sub f { 1 }; b"#;
        assert_eq!(thunk_bodies(pattern), vec!["x $v".to_string()]);
        assert_eq!(
            declaration_clauses(pattern),
            vec![
                r#"my $v = "a $b";"#.to_string(),
                "my sub f { 1 };".to_string()
            ]
        );
        assert!(declaration_clauses(r#""x $v""#).is_empty());
    }

    #[test]
    fn close_honors_escapes() {
        let chars: Vec<char> = r#""a\"b" c"#.chars().collect();
        assert_eq!(dq_atom_close(&chars, 0), Some(5));
        let chars: Vec<char> = r#""x @a.join(",")" y"#.chars().collect();
        assert_eq!(dq_atom_close(&chars, 0), Some(15));
        let chars: Vec<char> = r#""x {"a"}" y"#.chars().collect();
        assert_eq!(dq_atom_close(&chars, 0), Some(8));
        let chars: Vec<char> = r#""a (b" y"#.chars().collect();
        assert_eq!(dq_atom_close(&chars, 0), Some(5));
    }
}
