//! The regex parser's atom-level text splitting: quantifier ranges, separator
//! atoms and the first atom of a run.
//!
//! Pure functions of the text, kept on [`RegexParser`] rather than on
//! `Interpreter` so the parser names no runtime (#20250).

use super::regex_parser::RegexParser;

impl RegexParser<'_> {
    /// Parse a quantifier range string like "3", "2..4", "2..*", "2..^5",
    /// "1^..4", "1^..^5", "^5", "1_0", handling exclusive markers (^) and
    /// underscore separators in numeric literals.
    pub fn parse_quantifier_range(count_str: &str) -> (usize, Option<usize>) {
        fn parse_num(s: &str) -> usize {
            let cleaned: String = s.chars().filter(|c| *c != '_').collect();
            cleaned.parse::<usize>().unwrap_or(0)
        }

        // Handle ^N (shorthand for 0..^N, i.e. 0..N-1)
        if let Some(rest) = count_str.strip_prefix('^') {
            let n = parse_num(rest);
            return (0, Some(if n > 0 { n - 1 } else { 0 }));
        }

        if let Some((min_str, max_str)) = count_str.split_once("..") {
            // Handle exclusive min: N^..M -> (N+1)..M
            let min_val = if let Some(stripped) = min_str.strip_suffix('^') {
                parse_num(stripped) + 1
            } else {
                parse_num(min_str)
            };
            if max_str == "*" {
                (min_val, None)
            } else if let Some(stripped) = max_str.strip_prefix('^') {
                // Exclusive max: N..^M -> N..(M-1)
                let m = parse_num(stripped);
                (min_val, Some(if m > 0 { m - 1 } else { 0 }))
            } else {
                (min_val, Some(parse_num(max_str)))
            }
        } else {
            // `** 0` is a valid "exactly zero times" quantifier (RFC 3986's
            // `token path-empty { <.pchar> ** 0 }`); only an unparsable count
            // falls back to 1.
            let cleaned: String = count_str.chars().filter(|c| *c != '_').collect();
            match cleaned.parse::<usize>() {
                Ok(exact) => (exact, Some(exact)),
                Err(_) => (1, Some(1)),
            }
        }
    }

    /// Extract a full separator atom from the start of `s`, including an optional
    /// `$<name>=` / `$name=` / `%<name>=` / `@<name>=` capture-alias prefix and a
    /// trailing quantifier. Returns the matched prefix (the part to consume).
    pub fn split_separator_atom(s: &str) -> String {
        let chars: Vec<char> = s.chars().collect();
        let mut prefix_len = 0usize;
        // Optional sigil-alias prefix: `$<name>=`, `$name=`, `%<name>=`, `@<name>=`.
        if let Some(&first) = chars.first()
            && matches!(first, '$' | '%' | '@')
        {
            let mut j = 1;
            if chars.get(j) == Some(&'<') {
                // `<name>` — scan to closing '>'
                while j < chars.len() && chars[j] != '>' {
                    j += 1;
                }
                if j < chars.len() {
                    j += 1; // consume '>'
                }
            } else {
                // bare `name`
                while j < chars.len() && (chars[j].is_alphanumeric() || chars[j] == '_') {
                    j += 1;
                }
            }
            let name_end = j;
            while chars.get(j).is_some_and(|c| c.is_whitespace()) {
                j += 1;
            }
            // Require a trailing `=` to treat this as an alias prefix.
            // Retain whitespace around it in the consumed separator source.
            if name_end > 1 && chars.get(j) == Some(&'=') {
                j += 1;
                while chars.get(j).is_some_and(|c| c.is_whitespace()) {
                    j += 1;
                }
                prefix_len = j;
            }
        }
        let rest: String = chars[prefix_len..].iter().collect();
        let (atom, after) = Self::split_first_atom(&rest);
        let prefix: String = chars[..prefix_len].iter().collect();
        let quantifier = &after[..Self::spaced_quantifier_len(&after)];
        format!("{prefix}{atom}{quantifier}")
    }

    /// The length of the `*`, `+` or `?` quantifier, its modifier included,
    /// that whitespace separates from the atom before `s` (`% ',' *`); 0 when
    /// none does.
    // Cost: O(w), w = leading whitespace.
    fn spaced_quantifier_len(s: &str) -> usize {
        let trimmed = s.trim_start();
        if trimmed.len() == s.len()
            || !trimmed.starts_with(['*', '+', '?'])
            || trimmed.starts_with("**")
        {
            return 0;
        }
        let modifier = usize::from(trimmed[1..].starts_with(['?', '!', ':']));
        s.len() - trimmed.len() + 1 + modifier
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
            '$' if chars[0] == '@' => Self::interpolation_len(&chars[1..]).map(|len| len + 1),
            '*' | '?' | '!' | '.' if chars.get(2).is_some_and(starts_name) => Some(name_end(3)),
            _ => None,
        }
    }

    /// Split a regex source into its first atom, quantifier included, and the
    /// rest: the separator of `%` / `%%` is a single atom.
    // Cost: O(n), n = length of `s`.
    pub fn split_first_atom(s: &str) -> (String, String) {
        if s.is_empty() {
            return (String::new(), String::new());
        }
        let chars: Vec<char> = s.chars().collect();
        let end = match chars[0] {
            // Balanced bracket groups
            '[' | '(' | '<' => {
                let (open, close) = match chars[0] {
                    '[' => ('[', ']'),
                    '(' => ('(', ')'),
                    _ => ('<', '>'),
                };
                let mut depth = 1u32;
                let mut j = 1;
                while j < chars.len() {
                    if chars[j] == open {
                        depth += 1;
                    } else if chars[j] == close {
                        depth -= 1;
                        if depth == 0 {
                            j += 1;
                            break;
                        }
                    }
                    j += 1;
                }
                j
            }
            // Quoted strings: '...' / "..." and the unicode quote pairs.
            c if super::regex_parse::regex_quote_closer(c).is_some() => {
                let close = super::regex_parse::regex_quote_closer(chars[0]).unwrap_or(chars[0]);
                let mut j = 1;
                while j < chars.len() {
                    if chars[j] == '\\' {
                        j += 2;
                        continue;
                    }
                    if chars[j] == close {
                        j += 1;
                        break;
                    }
                    j += 1;
                }
                j
            }
            // Backslash escape: \x
            '\\' if chars.len() > 1 => 2,
            // A value the interpolation pre-pass spliced in (`$*sep`): the
            // whole span between its marks is the one atom it replaced.
            c if c == Self::NON_DECLARATIVE_INTERP_MARK => chars[1..]
                .iter()
                .position(|&m| m == Self::NON_DECLARATIVE_INTERP_MARK)
                .map_or(chars.len(), |close| close + 2),
            // An interpolation (`$sep`, `@seps`, `$(…)`) or a back-reference:
            // one atom, not the `$` end anchor followed by a name.
            '$' | '@' => Self::interpolation_len(&chars).unwrap_or(1),
            // Single character atom
            _ => 1,
        };
        // Also consume a trailing quantifier (+, *, ?) if present,
        // since it's part of the atom (e.g., \s+ is one quantified atom).
        let mut atom_end = end;
        if atom_end < chars.len() && matches!(chars[atom_end], '+' | '*' | '?') {
            atom_end += 1;
        }
        let first: String = chars[..atom_end].iter().collect();
        let rest: String = chars[atom_end..].iter().collect();
        (first, rest)
    }
}
