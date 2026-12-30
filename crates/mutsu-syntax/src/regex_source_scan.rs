//! Pure scans of regex source text, below the runtime and the VM (#10779).
//!
//! The bytecode decides at finalize time whether a chunk's regex literals are
//! static (`regex_pattern_is_static`, the match cache's gate) and whether
//! their embedded code looks names up indirectly
//! (`regex_source_has_indirect_lookup`), so the scans live here, where
//! `opcode.rs` may call them. The regex engine (`runtime::regex_parse*`) and
//! the `~~` publish analysis (`vm::vm_smartmatch_sync`) re-export them.

/// The declarators a regex may embed as `:my $x = …;`.
const REGEX_DECLARATORS: [&str; 6] = ["my", "our", "state", "constant", "temp", "let"];

/// The declarator that opens an embedded declaration, `rest` being the text
/// right after its `:`: a blank follows it, or at once the variable
/// (`:my$x;`).
// Cost: O(1).
pub fn regex_declarator(rest: &str) -> Option<&'static str> {
    REGEX_DECLARATORS.into_iter().find(|declarator| {
        rest.strip_prefix(declarator).is_some_and(|after| {
            after.starts_with(|c: char| c.is_whitespace() || matches!(c, '$' | '@' | '%' | '&'))
        })
    })
}

/// Whether the `:` at `colon` opens an embedded declaration
/// ([`regex_declarator`]).
// Cost: O(1).
pub fn declares_at(chars: &[char], colon: usize) -> bool {
    // One char more than the longest declarator.
    let head: String = chars[colon + 1..].iter().take(9).collect();
    regex_declarator(&head).is_some()
}

/// Whether `pattern` embeds a declaration ([`regex_declarator`]) anywhere,
/// quoted text included.
// Cost: O(n), n = the pattern's length.
pub fn mentions_regex_declaration(pattern: &str) -> bool {
    pattern
        .match_indices(':')
        .any(|(colon, _)| regex_declarator(&pattern[colon + 1..]).is_some())
}

/// Read an attribute variable at `start` in a regex source character stream.
/// The returned symbol includes its sigil and twigil.
// Cost: O(n), n = the attribute name's length.
pub fn regex_attribute_symbol(chars: &[char], start: usize) -> Option<String> {
    let sigil = *chars.get(start)?;
    if !matches!(sigil, '$' | '@' | '%' | '&') || chars.get(start + 1) != Some(&'!') {
        return None;
    }
    let mut end = start + 2;
    while chars
        .get(end)
        .is_some_and(|ch| ch.is_alphanumeric() || *ch == '_' || *ch == '-')
    {
        end += 1;
    }
    (end > start + 2).then(|| chars[start..end].iter().collect())
}

/// The diagnostic shared by parse-time declaration checks and regex literals.
// Cost: O(n), n = the attribute symbol's length.
pub fn regex_attribute_error_message(symbol: &str) -> String {
    format!(
        "Attribute '{symbol}' not available inside of a regex, since regexes are methods on the Cursor class. Consider storing the attribute in a lexical, and using that in the regex."
    )
}

/// The first bare attribute statement of a regex code block. An attribute
/// inside a larger expression remains available to code running on the cursor.
// Cost: O(n), n = the code block's length.
pub fn bare_regex_code_attribute(code: &str) -> Option<String> {
    code.split(';').map(str::trim).find_map(|stmt| {
        let chars: Vec<char> = stmt.chars().collect();
        let symbol = regex_attribute_symbol(&chars, 0)?;
        (symbol.chars().count() == chars.len()
            && chars
                .get(2)
                .is_some_and(|ch| ch.is_alphabetic() || *ch == '_'))
        .then_some(symbol)
    })
}

/// Find an attribute interpolation in a regex declaration without entering the
/// runtime parser. Quoted atoms, enumerated classes and code blocks have their
/// own syntax; a code block rejects only a bare attribute statement, and a
/// `:my $x = $!n;` clause is code whose statement is the declaration.
// Cost: O(n), n = the pattern's length.
pub fn regex_declaration_attribute(pattern: &str) -> Option<String> {
    let chars: Vec<char> = pattern.chars().collect();
    let mut i = 0;
    while i < chars.len() {
        match chars[i] {
            '\\' => i += 2,
            ch if crate::regex_qq_atoms::quote_closer(ch).is_some() => {
                i = crate::regex_qq_atoms::quote_end(&chars, i)? + 1;
            }
            '<' if chars.get(i + 1) == Some(&'{')
                || matches!(chars.get(i + 1), Some('?' | '!'))
                    && chars.get(i + 2) == Some(&'{') =>
            {
                // `<{ ... }>`, `<?{ ... }>`, and `<!{ ... }>` are code
                // assertions. Their bodies run on a cursor and may read its
                // attributes even when the whole expression is `$!name`.
                let open = if chars[i + 1] == '{' { i + 1 } else { i + 2 };
                let end = crate::regex_code_nested::code_block_body_len(&chars[open + 1..])?;
                i = open + end + 2;
            }
            '<' if chars.get(i + 1) == Some(&'[')
                || matches!(chars.get(i + 1), Some('+' | '-' | '?' | '!'))
                    && chars.get(i + 2) == Some(&'[') =>
            {
                let open = if chars[i + 1] == '[' { i + 1 } else { i + 2 };
                let mut end = open + 1;
                while end < chars.len() {
                    if chars[end] == '\\' {
                        end += 2;
                    } else if chars[end] == ']' {
                        break;
                    } else {
                        end += 1;
                    }
                }
                i = end.saturating_add(1);
            }
            '{' => {
                let body = &chars[i + 1..];
                let end = crate::regex_code_nested::code_block_body_len(body)?;
                let code: String = body[..end].iter().collect();
                if let Some(symbol) = bare_regex_code_attribute(&code) {
                    return Some(symbol);
                }
                i += end + 2;
            }
            ':' if declares_at(&chars, i) => {
                i = crate::regex_code_nested::decl_clause_end(&chars, i);
            }
            '#' => {
                i = crate::regex_code_nested::comment_end(&chars, i)?;
            }
            '$' | '@' if chars.get(i + 1) == Some(&'!') => {
                if let Some(symbol) = regex_attribute_symbol(&chars, i) {
                    return Some(symbol);
                }
                i += 1;
            }
            _ => i += 1,
        }
    }
    None
}

/// A pattern is cacheable iff parsing it does not depend on runtime variable
/// state, i.e. it contains no `$`/`@`/`%` variable interpolation.
///
/// Structural uses of the sigil characters must NOT mark a pattern dynamic:
/// the end anchors `$` / `$$`, the separated-quantifier operators `%` / `%%`,
/// and backslash-escaped literals. A bare `pattern.contains(['$','@','%'])`
/// check misclassified every `rule list { <item> * % ',' }` as dynamic, so the
/// workhorse rules of a grammar were re-resolved AND re-parsed on every subrule
/// invocation (both `PARSED_TOKEN_CANDIDATES` and `REGEX_PARSE_CACHE` gate on
/// this predicate) — ~15% of a JSON-grammar parse profile.
///
/// A sigil counts as interpolation only when what follows can actually start a
/// variable form (see `interpolate_regex_scalars` / the `<...>` tokenizer
/// forms): an identifier start, a digit (`$0` backrefs stay conservative), a
/// twigil (`$*x`, `$?FILE`, `$^a`, `$!x`, `$.x`), or `{`/`(` contextualizers.
/// This stays a conservative superset of what the parser substitutes; false
/// "dynamic" only costs cache misses, never correctness.
///
/// `<` is deliberately NOT one of these forms (#8265): `$<name>` is a named
/// backreference and `$<name>=`/`@<name>=`/`%<name>=` are named-capture
/// bindings, all resolved purely by the structural regex parser from the
/// literal name text -- none of them is runtime variable interpolation, and
/// `interpolate_regex_scalars` (the actual substitution pass this predicate
/// exists to gate) has no `$</@</%<` branch at all; a `$<...>` occurrence
/// reaches its final "copy verbatim" fallback untouched. Misclassifying it as
/// dynamic declined the cache for every candidate that used the common
/// `token value:sym<x> { <sym> }` shape (lowered to `:ratchet
/// $<sym>=[x]`), which cost the whole proto's memo, not just this one
/// candidate.
///
/// A character class body (`<[ ... ]>`, `<-[ ... ]>`, `<+[ ... ]>`, and the
/// `<?[ ... ]>` / `<![ ... ]>` lookarounds) is skipped:
/// every character in it is a literal member, so the `@!` of
/// `<[A..Za..z:@!$&'()*+,;=-]>` (Cro::Uri's `pchars`) is not an `@!attr`
/// interpolation. Reading it as one kept every such token off the parse cache
/// and re-ran the interpolation pass on every match. The skip starts only
/// outside quotes and outside `{ ... }` code blocks, where `<[` cannot be
/// anything but a class opener; it ends at the first unescaped `]`, the end
/// of the class body.
// Cost: O(n), n = the pattern's length.
pub fn regex_pattern_is_static(pattern: &str) -> bool {
    fn starts_variable_form(c: char) -> bool {
        c.is_alphanumeric() || matches!(c, '_' | '{' | '(' | '*' | '?' | '^' | '.' | '!')
    }
    let mut chars = pattern.char_indices().peekable();
    // The closer of the quoted span being scanned, and the code-block depth:
    // a class opener counts only when neither is open.
    let mut quote: Option<char> = None;
    let mut brace_depth = 0usize;
    while let Some((at, c)) = chars.next() {
        if c == '\\' {
            chars.next();
            continue;
        }
        if let Some(closer) = quote {
            if c == closer {
                quote = None;
            }
        } else if brace_depth == 0
            && let Some(closer) = crate::regex_qq_atoms::quote_closer(c)
        {
            quote = Some(closer);
        } else if c == '{' {
            brace_depth += 1;
        } else if c == '}' {
            brace_depth = brace_depth.saturating_sub(1);
        } else if c == '<' && brace_depth == 0 {
            let rest = &pattern[at + 1..];
            let rest = rest.strip_prefix(['-', '+', '?', '!']).unwrap_or(rest);
            if let Some(body) = rest.strip_prefix('[') {
                // Skip to the class body's closing `]`, honouring escapes.
                let skip_to = body.len();
                let mut escaped = false;
                let mut end = None;
                for (i, b) in body.char_indices() {
                    if escaped {
                        escaped = false;
                    } else if b == '\\' {
                        escaped = true;
                    } else if b == ']' {
                        end = Some(i);
                        break;
                    }
                }
                let Some(end) = end else {
                    // An unterminated class: nothing after it is safe to skip.
                    return false;
                };
                let resume = pattern.len() - skip_to + end + 1;
                while chars.peek().is_some_and(|&(i, _)| i < resume) {
                    chars.next();
                }
                continue;
            }
        }
        // `&b` reads a variable, `a & b` does not.
        if c == '&'
            && chars
                .peek()
                .is_some_and(|&(_, next)| starts_variable_form(next))
        {
            return false;
        }
        if matches!(c, '$' | '@' | '%') {
            let mut next = chars.peek().map(|(_, next)| *next);
            // A doubled sigil is structural (`$$` line-end anchor, `%%`
            // separator op) — but if a variable form follows the pair, stay
            // conservative and treat the whole thing as dynamic.
            if next == Some(c) {
                chars.next();
                next = chars.peek().map(|(_, next)| *next);
            }
            // `@$var` scalar-deref interpolation.
            if c == '@' && next == Some('$') {
                return false;
            }
            if next.is_some_and(starts_variable_form) {
                return false;
            }
        }
    }
    // A `"..."` atom lowered to a qq thunk (`"x {1+2}"`, `"x &f()"`) splices
    // a per-match result even when it names no `$`/`@`/`%` variable.
    !pattern.contains(crate::regex_qq_atoms::is_dq_opener)
        || crate::regex_qq_atoms::thunk_bodies(pattern).is_empty()
}

/// Recognise the lookaround assertions — `<before …>`, `<?before …>`,
/// `<!after …>`, `<.before …>` — from the text that follows the opening `<`.
/// Returns `(negated, is_behind, head_len)`, where `head_len` spans the optional
/// `?`/`!`/`.` prefix, the keyword and the whitespace separating it from the
/// body. That separator may be a newline, not just a space: YAMLish's
/// `block-string` writes its lookahead across several source lines.
// Cost: O(1).
pub fn lookaround_keyword(inner: &str) -> Option<(bool, bool, usize)> {
    // `<?!before …>` is the negative form spelled with both prefixes.
    let (negated, prefix_len) = match inner.as_bytes() {
        [b'?', b'!', ..] => (true, 2),
        [b'?' | b'.', ..] => (false, 1),
        [b'!', ..] => (true, 1),
        _ => (false, 0),
    };
    let rest = &inner[prefix_len..];
    for (keyword, is_behind) in [("before", false), ("after", true)] {
        let Some(after) = rest.strip_prefix(keyword) else {
            continue;
        };
        let ws: usize = after
            .chars()
            .take_while(|c| c.is_whitespace())
            .map(char::len_utf8)
            .sum();
        if ws > 0 {
            return Some((negated, is_behind, prefix_len + keyword.len() + ws));
        }
    }
    None
}

/// Whether a regex pattern embeds code (`{ }`, `<{ }>`, `<?{ }>`, `:my`),
/// which the scan then reads as code.
// Cost: O(p), p = pattern length.
pub fn pattern_has_code(pattern: &str) -> bool {
    pattern.contains('{')
        || pattern.contains(":my")
        || pattern.contains(":our")
        || pattern.contains(":let")
        || pattern.contains(":temp")
}

/// Whether a regex pattern (`replacement` false) or a substitution's
/// replacement (`replacement` true) embeds code that looks a name up
/// *indirectly* -- an [`INDIRECT_LOOKUP_NAMES`] word, `::(...)` or `::<...>`.
/// No scan of the text can bound what such code reads, so the chunk holding
/// it is treated like one that calls `EVAL` directly (see
/// `CompiledCode::scan_reflective_name_access`).
// Cost: O(p), p = source length; O(1)-ish for text that embeds no code.
pub fn regex_source_has_indirect_lookup(src: &str, replacement: bool) -> bool {
    let code = if replacement {
        src.contains('{')
    } else {
        pattern_has_code(src)
    };
    code && scan_source_names(src, true).1
}

/// Names that make embedded code look another name up *indirectly*, which no
/// scan of the source text can bound: string evaluation, the call-frame
/// introspection API, and the pseudo-packages that expose a whole lexical
/// scope (`MY::<$x>`, `OUTER::`, `CALLER::`, ...).
const INDIRECT_LOOKUP_NAMES: &[&str] = &[
    "EVAL",
    "EVALFILE",
    "callframe",
    "MY",
    "OUR",
    "OUTER",
    "OUTERS",
    "CALLER",
    "CALLERS",
    "DYNAMIC",
    "LEXICAL",
    "UNIT",
    "SETTING",
    "CORE",
    "CLIENT",
];

/// Every env key the source text `src` (a regex pattern, or a `qq`
/// replacement) can read by name.
///
/// Deliberately a **superset**: an identifier after a sigil (`$`, `@`, `%`,
/// `&`, with an optional twigil) contributes every prefix that ends at a `-` /
/// `'` / `::` boundary as well as its full spelling (the evaluator decides
/// where `$a-b` ends, not this scan), and an `<ident` / `<.ident` / `<&ident`
/// subrule contributes `&ident` (a look-around's `before`/`after` keyword is
/// not a subrule). With `code` set (the text embeds code) every
/// bare identifier contributes both its plain spelling (a sigilless variable,
/// `self`) and `&ident` (a lexical routine), and the second result reports an
/// indirect lookup -- an [`INDIRECT_LOOKUP_NAMES`] word, `::(...)` or
/// `::<...>` -- whose target no scan can know. Publishing a name nobody
/// reads is harmless; missing one would let a by-name reader see a stale env
/// value.
// Cost: O(p), p = source length.
pub fn scan_source_names(src: &str, code: bool) -> (Vec<String>, bool) {
    let mut indirect = code && (src.contains("::(") || src.contains("::<"));
    let chars: Vec<(usize, char)> = src.char_indices().collect();
    let is_ident = |c: char| c.is_alphanumeric() || c == '_';
    let is_ident_start = |c: char| c.is_alphabetic() || c == '_';
    let at = |k: usize| chars.get(k).map(|&(_, c)| c);
    let byte_at = |k: usize| chars.get(k).map_or(src.len(), |&(b, _)| b);
    let mut names: Vec<String> = Vec::new();
    let mut push = |name: String| {
        if !names.contains(&name) {
            names.push(name);
        }
    };
    let mut i = 0;
    while i < chars.len() {
        let c = chars[i].1;
        let (sigil, start) = match c {
            '$' | '@' | '%' | '&' => (Some(c), i + 1),
            // A look-around (`<?before …>`, `<!after …>`, `<before …>`) is
            // parsed into a look-around atom whatever is in scope, so its
            // keyword names no routine: skip it and scan the body. Not in
            // code, where `<before` may be a `<` before a call.
            '<' if !code
                && let Some(head) =
                    lookaround_keyword(&src[byte_at(i + 1)..]).map(|(_, _, head)| head) =>
            {
                let body = byte_at(i + 1) + head;
                while byte_at(i) < body {
                    i += 1;
                }
                continue;
            }
            '<' => (None, i + 1),
            // A bare identifier, in code: a word start not glued onto an
            // identifier to its left.
            _ if code && is_ident_start(c) && !(i > 0 && is_ident(chars[i - 1].1)) => (None, i),
            _ => {
                i += 1;
                continue;
            }
        };
        // An optional twigil (`$*x`, `$!x`, `$.x`, `$?x`, `$^x`, `$:x`) or,
        // after `<`, a subrule prefix (`<.x>`, `<&x>`, `<?x>`, `<!x>`).
        let mut name_start = start;
        let mut twigil = String::new();
        if name_start != i
            && let Some(t) = at(name_start)
            && matches!(t, '*' | '!' | '.' | '?' | '^' | ':' | '&')
            && at(name_start + 1).is_some_and(is_ident_start)
        {
            twigil.push(t);
            name_start += 1;
        }
        if !at(name_start).is_some_and(is_ident_start) {
            i += 1;
            continue;
        }
        let mut j = name_start;
        let mut ends: Vec<usize> = Vec::new();
        while let Some(ch) = at(j) {
            if is_ident(ch) {
                j += 1;
                continue;
            }
            // `-`/`'` continue an identifier only when a letter follows.
            if matches!(ch, '-' | '\'') && at(j + 1).is_some_and(char::is_alphabetic) {
                ends.push(j);
                j += 1;
                continue;
            }
            // `A::B`: a package-qualified name.
            if ch == ':' && at(j + 1) == Some(':') && at(j + 2).is_some_and(is_ident_start) {
                ends.push(j);
                j += 2;
                continue;
            }
            break;
        }
        ends.push(j);
        for end in ends {
            let ident = &src[byte_at(name_start)..byte_at(end)];
            if code && sigil.is_none() && INDIRECT_LOOKUP_NAMES.contains(&ident) {
                indirect = true;
            }
            match sigil {
                // A scalar's env key carries no sigil; a twigil stays.
                Some('$') => push(format!("{twigil}{ident}")),
                Some(s) => push(format!("{s}{twigil}{ident}")),
                // A word in code: a sigilless variable or a routine.
                None if code => {
                    push(ident.to_string());
                    push(format!("&{ident}"));
                }
                // A subrule (`<ident>`) may be a lexical regex/routine.
                None => push(format!("&{ident}")),
            }
        }
        i = j;
    }
    (names, indirect)
}

/// Stands between the adverbs [`behind_adverbs`] writes in front of a regex and
/// a body that opens with an operator. An adverb written in the body makes a
/// first branch of its own (`/:i || b/` matches the empty string), one from
/// outside does not (`m:i/|| b/` matches `b`).
pub const OPERATOR_BODY_MARK: char = '\u{E001}';

/// The regex `body` behind the `adverbs` in force around it, each spelled
/// `:name ` with its blank.
// Cost: O(n), n = length of the body and the adverbs.
pub fn behind_adverbs(adverbs: &str, body: &str) -> String {
    let mut source = String::with_capacity(adverbs.len() + body.len() + 4);
    source.push_str(adverbs);
    let start = body.trim_start();
    if !adverbs.is_empty()
        && (start.starts_with(['|', '&'])
            || start.starts_with('#')
                && crate::regex_comments::blank_comments(start)
                    .trim_start()
                    .starts_with(['|', '&']))
    {
        source.push(OPERATOR_BODY_MARK);
    }
    source.push_str(body);
    source
}

/// The end of the code variable (`&b`, `&b-c`, `&*b`, `&.b`, `&Pkg::b`,
/// `&infix:<+>`) written at `chars[at]`, which rakudo interpolates into a regex.
/// `None` for the `&` of a conjunction, which no name follows, and for the
/// `&` that opens a branch (`/a |&b/`, `/&b/`), which rakudo drops.
/// `a &&b` has the variable too, behind a contextualizing `&`: the end counts
/// from the first `&`.
// Cost: O(n), n = length of the name, plus the blanks in front of it.
pub fn code_variable_end(chars: &[char], at: usize) -> Option<usize> {
    let name_at = |i: usize| chars.get(i).is_some_and(|c| c.is_alphabetic() || *c == '_');
    if chars.get(at) != Some(&'&') {
        return None;
    }
    let mut end = at + 1;
    if chars.get(end) == Some(&'&') && (at == 0 || chars[at - 1] != '&') {
        // `a &&.b`, `a &&*b`: the operator.
        end += 1;
    } else if matches!(chars.get(end), Some('*' | '.' | '?')) {
        end += 1;
    }
    if !name_at(end) || opens_branch(chars, at) {
        return None;
    }
    let start = end;
    loop {
        while chars
            .get(end)
            .is_some_and(|c| c.is_alphanumeric() || *c == '_')
        {
            end += 1;
        }
        match chars.get(end) {
            Some('-' | '\'') if name_at(end + 1) => end += 1,
            Some(':') if chars.get(end + 1) == Some(&':') && name_at(end + 2) => end += 2,
            _ => break,
        }
    }
    let name: String = chars[start..end].iter().collect();
    let category = matches!(
        name.as_str(),
        "infix" | "prefix" | "postfix" | "circumfix" | "postcircumfix" | "term"
    );
    if category && chars.get(end) == Some(&':') {
        let closer = match chars.get(end + 1) {
            Some('<') => '>',
            Some('«') => '»',
            _ => return Some(end),
        };
        if let Some(len) = chars[end + 2..].iter().position(|c| *c == closer) {
            return Some(end + 3 + len);
        }
    }
    Some(end)
}

/// Whether nothing but blanks stands between the opening of a branch and
/// `chars[at]`. One operator at the start of a regex or a group opens it too.
// Cost: O(w), w = the blanks.
fn opens_branch(chars: &[char], at: usize) -> bool {
    let Some(before) = chars[..at].iter().rposition(|c| !c.is_whitespace()) else {
        return true;
    };
    let escaped = chars[..before]
        .iter()
        .rev()
        .take_while(|c| **c == '\\')
        .count()
        % 2
        == 1;
    match chars[before] {
        '[' | '(' | '|' => !escaped,
        '&' if before > 0 && chars[before - 1] == '&' => !escaped,
        // `/&&b/`: the operator is `&&`.
        '&' => before + 1 == at && opens_branch(chars, before),
        _ => false,
    }
}

#[cfg(test)]
mod code_variable_tests {
    use super::code_variable_end;

    fn names(source: &str) -> Vec<String> {
        let chars: Vec<char> = source.chars().collect();
        (0..chars.len())
            .filter_map(|at| code_variable_end(&chars, at).map(|end| (at, end)))
            .map(|(at, end)| chars[at..end].iter().collect())
            .collect()
    }

    #[test]
    fn a_name_right_behind_makes_a_variable() {
        assert_eq!(names("a &b"), ["&b"]);
        assert_eq!(names("a&b-c+"), ["&b-c"]);
        assert_eq!(names("a &*b &.c &P::d"), ["&*b", "&.c", "&P::d"]);
        assert_eq!(names("a &infix:<+> b"), ["&infix:<+>"]);
        assert_eq!(names("a & &b"), ["&b"]);
        assert_eq!(names("a &&b"), ["&&b", "&b"]);
        assert_eq!(names("& &b"), ["&b"]);
    }

    #[test]
    fn an_operator_makes_none() {
        for source in [
            "a & b", "a && b", "&b", "&&b", "a |&b", "[ &b]", "(&b)", "a && &b", "a &&&b",
        ] {
            assert_eq!(names(source), [""; 0], "{source}");
        }
        assert_eq!(names(r"\[ &b"), ["&b"]);
        // `&&` is the operator in front of a twigil.
        let twigil: Vec<char> = "a &&.b".chars().collect();
        assert_eq!(code_variable_end(&twigil, 2), None);
    }
}
