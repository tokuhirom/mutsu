//! The regex parser's atom-level text splitting: quantifier ranges, a
//! quantified atom's parts, separator atoms, the first atom of a run and
//! whitespace compaction.
//!
//! Pure functions of the text, kept on [`RegexParser`] rather than on
//! `Interpreter` so the parser names no runtime (#20250).

use super::regex_parser::RegexParser;

impl RegexParser<'_> {
    /// Strip a quantifier from a bracket-delimited atom like `<value>*`.
    pub fn strip_bracket_quantifier(atom: &str) -> Option<(String, String)> {
        let quant = atom.chars().last()?;
        if !matches!(quant, '?' | '+' | '*') {
            return None;
        }
        let body = &atom[..atom.len() - quant.len_utf8()];
        if body.is_empty() {
            return None;
        }
        let last_body = body.chars().last()?;
        // Only handle angle-bracket subrule atoms like `<value>*`.
        // Do NOT strip quantifiers from bracket groups like `[\w+]+`.
        if last_body != '>' {
            return None;
        }
        let count_spec = match quant {
            '*' => "0..*",
            '+' => "1..*",
            '?' => "0..1",
            _ => return None,
        };
        Some((body.to_string(), count_spec.to_string()))
    }

    /// Strip a trailing simple quantifier from a whole-atom `[...]` group, e.g.
    /// `[.]+` -> `("[.]", "1..*")`, `[[.]+?]*` -> `("[[.]+?]", "0..*")`. Returns
    /// `None` unless the atom is exactly one balanced `[...]` group followed by a
    /// single `?`/`+`/`*`. Used by the separator (`%`/`%%`) LTM expansion so a
    /// bracket-group atom is quantified once per separated item (`[.]+ %% X` ->
    /// `[.] (X [.])*`), not double-quantified (`[.]+ (X [.]+)*`).
    pub fn strip_group_quantifier(atom: &str) -> Option<(String, String)> {
        let quant = atom.chars().last()?;
        if !matches!(quant, '?' | '+' | '*') {
            return None;
        }
        let body = &atom[..atom.len() - quant.len_utf8()];
        if !body.starts_with('[') || !body.ends_with(']') {
            return None;
        }
        // The `[...]` group must be balanced and span the entire body (it closes
        // only at the final `]`), tracking backslash escapes and quotes so a `]`
        // inside `[ '\]' ]` / `[ \] ]` doesn't end it early.
        let mut depth = 0i32;
        let mut escaped = false;
        let mut quote: Option<char> = None;
        let cs: Vec<char> = body.chars().collect();
        for (i, &ch) in cs.iter().enumerate() {
            if escaped {
                escaped = false;
                continue;
            }
            match ch {
                '\\' => escaped = true,
                '\'' | '"' if quote.is_none() => quote = Some(ch),
                c if quote == Some(c) => quote = None,
                '[' if quote.is_none() => depth += 1,
                ']' if quote.is_none() => {
                    depth -= 1;
                    if depth == 0 && i != cs.len() - 1 {
                        return None; // group closes before the end
                    }
                }
                _ => {}
            }
        }
        if depth != 0 {
            return None;
        }
        let count_spec = match quant {
            '*' => "0..*",
            '+' => "1..*",
            '?' => "0..1",
            _ => return None,
        };
        Some((body.to_string(), count_spec.to_string()))
    }

    /// Split `'u'<cp>+` into `("'u'", "<cp>", "1..*")`.
    /// Returns `(prefix, bracket_atom, count_spec)` when the atom ends with a
    /// bracket-delimited sub-rule + simple quantifier, and there is a non-empty
    /// prefix before the opening `<`.  Used by `expand_ltm_pattern` so that a
    /// pattern like `'u' <utf16_codepoint>+ % '\u'` expands to
    /// `'u'<utf16_codepoint>('\u'<utf16_codepoint>)*` rather than incorrectly
    /// repeating the prefix with every separator element.
    pub fn split_prefix_and_quantified_bracket(atom: &str) -> Option<(String, String, String)> {
        let quant = atom.chars().last()?;
        if !matches!(quant, '?' | '+' | '*') {
            return None;
        }
        let body = &atom[..atom.len() - quant.len_utf8()];
        if body.is_empty() || !body.ends_with('>') {
            return None;
        }
        let char_indices: Vec<(usize, char)> = body.char_indices().collect();
        let len = char_indices.len();
        let mut depth = 0usize;
        let mut open_byte: Option<usize> = None;
        let mut i = len;
        while i > 0 {
            i -= 1;
            let (byte_pos, ch) = char_indices[i];
            match ch {
                '>' => depth += 1,
                '<' => {
                    if depth == 1 {
                        open_byte = Some(byte_pos);
                        break;
                    }
                    depth = depth.saturating_sub(1);
                }
                _ => {}
            }
        }
        let open = open_byte?;
        if open == 0 {
            return None; // no prefix before the bracket atom
        }
        let prefix = body[..open].to_string();
        let bracket_atom = body[open..].to_string();
        let count_spec = match quant {
            '*' => "0..*",
            '+' => "1..*",
            '?' => "0..1",
            _ => return None,
        };
        Some((prefix, bracket_atom, count_spec.to_string()))
    }

    pub fn split_simple_quantified_atom(atom: &str) -> Option<(String, String)> {
        let quant = atom.chars().last()?;
        if !matches!(quant, '?' | '+' | '*') {
            return None;
        }
        let body = &atom[..atom.len() - quant.len_utf8()];
        if body.is_empty() {
            return None;
        }
        let base = body.chars().last()?;
        // Do not split when the quantified part is likely a grouped/paired atom,
        // a quoted atom, or an escaped atom like \w.
        if matches!(
            base,
            ']' | ')' | '}' | '>' | '\'' | '"' | '\u{2019}' | '\u{201D}' | '\u{00BB}' | '\u{FF63}'
        ) {
            return None;
        }
        let prefix = &body[..body.len() - base.len_utf8()];
        if let Some(esc_prefix) = prefix.strip_suffix('\\') {
            // The base char is part of a backslash escape: `\d`, `\w`, etc.
            // Treat `\X` as the atom and everything before `\` as the prefix.
            return Some((esc_prefix.to_string(), format!("\\{base}{quant}")));
        }
        Some((prefix.to_string(), format!("{base}{quant}")))
    }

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

    /// Split a compact regex string into the first atom and the remainder.
    /// Returns (first_atom, rest). Used to extract the single-atom separator
    /// for `%` / `%%` operators (Raku's `%` only takes a single atom).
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

    /// Strip insignificant whitespace from a regex pattern for the LTM
    /// separator-detection regexes, but PRESERVE whitespace that is semantically
    /// significant: inside quotes (`'a b'`, `"a b"`) and inside angle-bracket
    /// assertions/subrules (`<!before X>`, where the space separates the keyword
    /// from its pattern). Blindly stripping all whitespace corrupted such atoms
    /// (`<!before X>` -> `<!beforeX>`, a wrong subrule call), which made any
    /// `%%`/`%`-separated quantifier whose atom contained a lookahead fail to
    /// match (e.g. Zef::Identity's `value` grammar rule). Whitespace inside
    /// `[...]` / `(...)` groups and at the top level stays insignificant and is
    /// stripped as before.
    pub fn compact_regex_whitespace(pattern: &str) -> String {
        let mut out = String::with_capacity(pattern.len());
        let mut escaped = false;
        let mut quote: Option<char> = None;
        let mut angle_depth: i32 = 0;
        for ch in pattern.chars() {
            if escaped {
                out.push(ch);
                escaped = false;
                continue;
            }
            match ch {
                '\\' => {
                    out.push(ch);
                    escaped = true;
                }
                '\'' | '"' if quote.is_none() => {
                    quote = Some(ch);
                    out.push(ch);
                }
                c if quote == Some(c) => {
                    quote = None;
                    out.push(ch);
                }
                '<' if quote.is_none() => {
                    angle_depth += 1;
                    out.push(ch);
                }
                '>' if quote.is_none() => {
                    angle_depth = (angle_depth - 1).max(0);
                    out.push(ch);
                }
                c if c.is_whitespace() => {
                    // Preserve whitespace only where it carries meaning.
                    if quote.is_some() || angle_depth > 0 {
                        out.push(ch);
                    }
                }
                _ => out.push(ch),
            }
        }
        out
    }

    /// If `pattern` (already left-trimmed) begins with an embedded declaration
    /// `:my … ;` / `:our …` / `:constant …` / `:let …` / `:temp …`, return the
    /// byte length of that declaration up to and including its terminating `;`
    /// (searching at bracket/quote depth 0). Used to hold the declaration aside
    /// during separator (`%`) expansion so a `%*var` in it is not mistaken for a
    /// separator.
    pub fn leading_regex_decl_end(trimmed: &str) -> Option<usize> {
        let is_decl = trimmed
            .strip_prefix(':')
            .and_then(mutsu_syntax::regex_source_scan::regex_declarator)
            .is_some();
        if !is_decl {
            return None;
        }
        let mut paren = 0i32;
        let mut bracket = 0i32;
        let mut brace = 0i32;
        let mut quote: Option<char> = None;
        let mut escaped = false;
        for (idx, c) in trimmed.char_indices() {
            if escaped {
                escaped = false;
                continue;
            }
            match quote {
                Some(q) => match c {
                    '\\' => escaped = true,
                    _ if c == q => quote = None,
                    _ => {}
                },
                None => match c {
                    '\\' => escaped = true,
                    '\'' | '"' => quote = Some(c),
                    '(' => paren += 1,
                    ')' => paren -= 1,
                    '[' => bracket += 1,
                    ']' => bracket -= 1,
                    '{' => brace += 1,
                    '}' => brace -= 1,
                    ';' if paren == 0 && bracket == 0 && brace == 0 => {
                        return Some(idx + c.len_utf8());
                    }
                    _ => {}
                },
            }
        }
        None
    }
}
