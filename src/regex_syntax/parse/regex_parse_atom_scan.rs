//! The regex parser's textual atom predicates: whether an atom's text holds a
//! capture or a block quantifier, or is a single atom.
//!
//! Pure functions of the text, kept on [`RegexParser`] rather than on
//! `Interpreter` so the parser names no runtime (#20250).

use super::regex_parser::RegexParser;

impl RegexParser<'_> {
    /// Check whether an atom string contains a positional capture group `(...)`.
    /// Used to guard LTM string-expansion of `**N..M`, which duplicates the atom
    /// text and would otherwise renumber captures.
    pub(crate) fn atom_contains_capture(atom: &str) -> bool {
        let mut escaped = false;
        let mut in_single = false;
        let mut in_double = false;
        for ch in atom.chars() {
            if escaped {
                escaped = false;
                continue;
            }
            match ch {
                '\\' => escaped = true,
                '\'' if !in_double => in_single = !in_single,
                '"' if !in_single => in_double = !in_double,
                '(' if !in_single && !in_double => return true,
                _ => {}
            }
        }
        false
    }

    /// Return whether `pattern` contains a `** { ... }` block quantifier,
    /// including the frugal/explicit-greedy spellings `**? { ... }` and
    /// `**! { ... }`. The input has already had insignificant whitespace
    /// removed, so the check is deliberately small and only needs to avoid the
    /// LTM string rewrite; the structural parser remains authoritative.
    pub(crate) fn contains_block_quantifier(pattern: &str) -> bool {
        let chars: Vec<char> = pattern.chars().collect();
        let mut i = 0;
        let mut escaped = false;
        let mut quote: Option<char> = None;
        while i < chars.len() {
            let c = chars[i];
            if escaped {
                escaped = false;
                i += 1;
                continue;
            }
            if let Some(q) = quote {
                if c == '\\' {
                    escaped = true;
                } else if c == q {
                    quote = None;
                }
                i += 1;
                continue;
            }
            if matches!(c, '\'' | '"') {
                quote = Some(c);
                i += 1;
                continue;
            }
            if c == '*' && chars.get(i + 1) == Some(&'*') {
                let mut j = i + 2;
                if matches!(chars.get(j), Some('?') | Some('!')) {
                    j += 1;
                }
                if chars.get(j) == Some(&'{') {
                    return true;
                }
            }
            i += 1;
        }
        false
    }

    /// Check whether an atom string contains a named subrule capture `<name>`
    /// that would contribute a named entry to the Match (i.e. not a `<.foo>`,
    /// `<?...>`, `<!...>`, character class `<[...]>`/`<+...>`/`<-...>`, or
    /// modifier `<:...>`). Used alongside `atom_contains_capture` to guard
    /// LTM string-expansion of `**N..M`.
    pub(crate) fn atom_contains_named_capture(atom: &str) -> bool {
        let bytes: Vec<char> = atom.chars().collect();
        let mut i = 0;
        let mut escaped = false;
        let mut in_single = false;
        let mut in_double = false;
        while i < bytes.len() {
            let ch = bytes[i];
            if escaped {
                escaped = false;
                i += 1;
                continue;
            }
            match ch {
                '\\' => escaped = true,
                '\'' if !in_double => in_single = !in_single,
                '"' if !in_single => in_double = !in_double,
                '<' if !in_single && !in_double => {
                    if let Some(&next) = bytes.get(i + 1) {
                        // Capturing named subrules begin with a letter, digit,
                        // underscore, or `&` (e.g. `<&rule>`, `<name=...>`).
                        if next.is_alphanumeric() || next == '_' || next == '&' {
                            return true;
                        }
                    }
                }
                _ => {}
            }
            i += 1;
        }
        false
    }

    /// Check if a string represents a single regex atom (used to guard LTM expansion).
    /// Returns true for single characters, bracket groups, angle-bracket assertions,
    /// quoted strings, backslash escapes, and dot (any).
    ///
    /// Delegates to [`Self::split_first_atom`] — the same balanced-delimiter atom
    /// scanner the separator-splitting code uses — and checks that consuming one
    /// atom exhausts the whole string. A naive first-char/last-char check (the
    /// previous implementation) is fooled by a multi-atom sequence that merely
    /// happens to start and end with matching delimiters: `'x'?\d**2..'b'` (the
    /// `**`-preceding text of `'x'? \d ** 2 . . 'b' ** 1..3`, captured whole by
    /// the greedy count-spec regex because it itself contains a nested `**`)
    /// starts with `'` and ends with `'`, so the old check misclassified the
    /// entire multi-token prefix as one bare string literal and string-expanded
    /// it as if `'b' ** 1..3` alone were being repeated — corrupting the
    /// `\d ** 2` quantifier and dropping the two `.` atoms in the process
    /// (issue #8453).
    pub(crate) fn is_single_regex_atom(s: &str) -> bool {
        if s.is_empty() {
            return false;
        }
        let (first, rest) = Self::split_first_atom(s);
        !first.is_empty() && rest.is_empty()
    }
}
