use super::regex_parse::*;
use super::*;
use crate::regex_tree::RegexTree;
use std::hash::{Hash, Hasher};

/// Lower the static subset of the shared source tree directly to the matcher
/// plan.  Prefixes are the execution spelling produced by the existing parser;
/// anything outside this small flag set stays on `parse_regex_structural`,
/// because it may carry sigspace, captures, interpolation, or package state.
pub(super) fn static_execution_policy(pattern: &str) -> Option<(bool, bool, bool, &str)> {
    fn strip_flag<'a>(source: &'a str, flag: &str) -> Option<&'a str> {
        let rest = source.strip_prefix(flag)?;
        if rest.is_empty()
            || rest.starts_with(char::is_whitespace)
            || rest.starts_with(':')
            || rest.starts_with('/')
        {
            Some(rest.trim_start())
        } else {
            None
        }
    }

    let mut source = pattern.trim_start();
    let mut ratchet = false;
    let mut ignore_case = false;
    let mut ignore_mark = false;
    loop {
        if let Some(rest) = strip_flag(source, ":ratchet") {
            ratchet = true;
            source = rest;
        } else if let Some(rest) = strip_flag(source, ":i") {
            ignore_case = true;
            source = rest;
        } else if let Some(rest) = strip_flag(source, ":ignorecase") {
            ignore_case = true;
            source = rest;
        } else if let Some(rest) = strip_flag(source, ":m") {
            ignore_mark = true;
            source = rest;
        } else if let Some(rest) = strip_flag(source, ":ignoremark") {
            ignore_mark = true;
            source = rest;
        } else if source.starts_with(":s") || source.starts_with(":sigspace") {
            // `WithWhitespace` is a source/model wrapper, but sigspace changes
            // matching and requires the runtime's WsRule policy.
            return None;
        } else {
            break;
        }
    }

    Some((ratchet, ignore_case, ignore_mark, source))
}

fn lower_static_execution_pattern(pattern: &str) -> Option<RegexPattern> {
    // A proto-token candidate's `<sym>` expansion carries a marked capture
    // name the tree lowerer does not know; the established parser reads it.
    if pattern.contains(super::regex_parse_core::SYM_LITERAL_CAPTURE_MARK) {
        return None;
    }
    let (ratchet, ignore_case, ignore_mark, source) = static_execution_policy(pattern)?;
    // `lower_execution` declines every bare `<name>` / `<.name>` subrule, so
    // building the tree for such a pattern is work thrown away before the
    // established parser runs anyway. Nearly every grammar rule body is one,
    // and the tree parse runs each subrule's argument text through the full
    // expression parser (#17640).
    if super::regex_bare_subrule_scan::has_bare_subrule_call(source) {
        return None;
    }
    let tree = RegexTree::parse_static(source, false)?;
    tree.lower_execution(ratchet, ignore_case, ignore_mark)
}

/// Lower a parser-produced tree using the execution policy already encoded in
/// the regex value. The value's string remains the compatibility spelling, but
/// the body is no longer reparsed when the tree can provide the static plan.
fn lower_static_execution_tree(pattern: &str, tree: &RegexTree) -> Option<RegexPattern> {
    let (ratchet, ignore_case, ignore_mark, _) = static_execution_policy(pattern)?;
    // The direct VarInterp plan reads the match environment, while the
    // established parser resolves an outer lexical at each regex evaluation.
    // Keep the combination on that path until the tree carries lexical-cell
    // identity; otherwise a pattern such as `m/^ $value $/` can retain the
    // first loop iteration's value.
    if tree.contains_anchor() && !tree.interpolation_names().is_empty() {
        return None;
    }
    tree.lower_execution(ratchet, ignore_case, ignore_mark)
}

/// If the iterator is positioned right after a `<` that opens a code
/// assertion (`<?{ ... }>`, `<!{ ... }>`) or closure interpolation
/// (`<{ ... }>`), consume the whole thing verbatim into `current` and
/// return `true`. Otherwise leave the iterator untouched and return `false`.
///
/// The body is arbitrary Raku code and may contain unbalanced `<`/`>` (e.g.
/// `<=`, `>=`), which would desynchronize a naive angle-bracket depth
/// counter and hide a top-level `|` that follows the assertion — see
/// `split_top_level_alternation`. Mirrors the real `CodeAssertion` scanner
/// in `regex_parse_core.rs`, which tracks braces only, not angle brackets.
pub(super) fn consume_code_assertion_verbatim(
    open_ch: char,
    chars: &mut std::iter::Peekable<std::str::Chars>,
    current: &mut String,
) -> bool {
    let mut lookahead = chars.clone();
    let marker = lookahead.next();
    let opens_code = matches!(marker, Some('?') | Some('!')) && lookahead.peek() == Some(&'{')
        || marker == Some('{');
    if !opens_code {
        return false;
    }
    current.push(open_ch); // '<'
    if marker != Some('{') {
        current.push(chars.next().unwrap()); // '?' or '!'
    }
    current.push(chars.next().unwrap()); // '{'
    let mut brace_depth = 1usize;
    for ch in chars.by_ref() {
        current.push(ch);
        if ch == '{' {
            brace_depth += 1;
        } else if ch == '}' {
            brace_depth -= 1;
            if brace_depth == 0 {
                break;
            }
        }
    }
    if chars.peek() == Some(&'>') {
        current.push(chars.next().unwrap());
    }
    true
}

impl Interpreter {
    fn regex_alternation_separator(out: &str) -> Option<&'static str> {
        let trimmed = out.trim_end_matches(char::is_whitespace);
        if trimmed.ends_with("||") {
            Some("||")
        } else if trimmed.ends_with('|') {
            Some("|")
        } else {
            None
        }
    }

    pub(super) fn push_regex_interpolated_alternation(out: &mut String, alts: &[String]) {
        // An empty list is an alternation with no branches: it never
        // matches (an empty `[]` group would be a null regex). Grouped so a
        // following quantifier applies to it.
        if alts.is_empty() {
            out.push_str("[<!>]");
            return;
        }
        if alts.len() == 1 {
            out.push_str(&alts[0]);
            return;
        }
        if let Some(separator) = Self::regex_alternation_separator(out) {
            out.push_str(&alts.join(separator));
            return;
        }
        let mut ordered = alts.to_vec();
        ordered.sort_by_key(|alt| alt.len());
        out.push('[');
        out.push_str(&ordered.into_iter().rev().collect::<Vec<_>>().join("|"));
        out.push(']');
    }

    /// ADR-0046 Slice 1: `push_regex_interpolated_alternation`, but wraps the
    /// spliced span in `NON_DECLARATIVE_INTERP_MARK` so the tokenizer marks
    /// every token it produces as non-declarative (ADR §2.1: array
    /// interpolation terminates the LTM declarative prefix unconditionally).
    ///
    /// Must NOT simply push the opening mark before calling
    /// `push_regex_interpolated_alternation`: that function's own
    /// `regex_alternation_separator` peeks at the END of the text already in
    /// `out` to detect a preceding `||@list` / `|@list` sequential-alternation
    /// marker, and a mark character sitting there instead of the real `||`/`|`
    /// would hide it (regressed `roast/S05-metasyntax/sequential-alternation.t`
    /// during development). Instead, record the insertion point first, let
    /// the separator lookup see the real preceding text, then splice the
    /// opening mark in at that boundary afterward.
    pub(super) fn push_regex_interpolated_alternation_marked(out: &mut String, alts: &[String]) {
        let mark_start = out.len();
        Self::push_regex_interpolated_alternation(out, alts);
        out.insert(mark_start, Self::NON_DECLARATIVE_INTERP_MARK);
        out.push(Self::NON_DECLARATIVE_INTERP_MARK);
    }

    /// Split a regex pattern on top-level `|` or `||` alternation operators.
    /// Respects grouping: `(...)`, `[...]`, `{...}`, `<...>` and escapes.
    pub(super) fn split_top_level_alternation(pattern: &str) -> (Vec<String>, bool) {
        let mut parts = Vec::new();
        let mut current = String::new();
        let mut depth_paren = 0i32;
        let mut depth_bracket = 0i32;
        let mut depth_brace = 0i32;
        let mut depth_angle = 0i32;
        let mut escaped = false;
        // The closer of the quoted literal currently open, if any. Tracking the
        // CLOSER (not a per-delimiter bool) is what lets the Unicode quote
        // pairs be skipped too -- see `regex_quote_closer`.
        let mut quote: Option<char> = None;
        let mut is_sequential = false;
        // One entry per open `<...>`: whether it is a lookaround, whose body
        // is a nested regex where a quote IS a delimiter. `<!before '>' | '~'>`
        // (DOM::Tiny's CSS `join-op`) otherwise closed the assertion at the
        // quoted `>` and opened a quote at its `'` that hid the next `|`.
        let mut angle_lookaround: Vec<bool> = Vec::new();
        let mut chars = pattern.chars().peekable();

        while let Some(ch) = chars.next() {
            if escaped {
                current.push(ch);
                escaped = false;
                continue;
            }
            if ch == '\\' {
                current.push(ch);
                escaped = true;
                continue;
            }
            if depth_angle == 0
                && quote.is_none()
                && consume_regex_comment(ch, &mut chars, &mut current)
            {
                continue;
            }
            // Inside a `<...>` assertion, `'` and `"` are ordinary characters, not
            // quote delimiters: a `< a b ' c >` alternation may list a lone quote
            // as a one-character word (the HTTP `tchar` set does). Toggling on it
            // left the scanner "inside a string" for the rest of the pattern, so a
            // following `||` never split. The split operators below all require
            // `depth_angle == 0` anyway, so an assertion's contents cannot produce
            // a spurious split and need no quote tracking at all.
            if let Some(closer) = quote {
                if ch == closer {
                    quote = None;
                }
                current.push(ch);
                continue;
            }
            if (depth_angle == 0 || angle_lookaround.last() == Some(&true))
                && let Some(closer) = super::regex_parse::regex_quote_closer(ch)
            {
                quote = Some(closer);
                current.push(ch);
                continue;
            }
            if (ch == '<' && chars.peek() == Some(&'('))
                || (ch == ')' && chars.peek() == Some(&'>') && depth_angle == 0)
            {
                current.push(ch);
                current.push(chars.next().unwrap());
                continue;
            }
            // Delimiters inside an assertion belong to its nested regex, not
            // to the outer pattern being split. This is especially important
            // for quoted assertion literals: quote tracking is intentionally
            // disabled while `depth_angle > 0`, so a literal `(` must still
            // not hide a following top-level `||` from this scanner.
            match ch {
                '(' if depth_angle == 0 => {
                    depth_paren += 1;
                    current.push(ch);
                }
                ')' if depth_angle == 0 => {
                    depth_paren -= 1;
                    current.push(ch);
                }
                '[' if depth_angle == 0 => {
                    depth_bracket += 1;
                    current.push(ch);
                }
                ']' if depth_angle == 0 => {
                    depth_bracket -= 1;
                    current.push(ch);
                }
                '{' if depth_angle == 0 => {
                    depth_brace += 1;
                    current.push(ch);
                }
                '}' if depth_angle == 0 => {
                    depth_brace -= 1;
                    current.push(ch);
                }
                '<' => {
                    if chars.peek() == Some(&'<') {
                        current.push(ch);
                        current.push(chars.next().unwrap());
                        continue;
                    }
                    if skip_char_class_content(&mut chars, &mut current, ch) {
                        continue;
                    }
                    if consume_code_assertion_verbatim(ch, &mut chars, &mut current) {
                        continue;
                    }
                    depth_angle += 1;
                    let rest = chars.clone().take(9).collect::<String>();
                    angle_lookaround.push(
                        super::regex_parse_core::LOOKAROUND_PREFIXES
                            .iter()
                            .any(|kw| rest.starts_with(kw)),
                    );
                    current.push(ch);
                }
                '>' => {
                    // `>>` is the right word boundary only outside an
                    // assertion; inside one it closes two nested `<…<…>>`
                    // levels (`<value:sym<number>>`).
                    if depth_angle == 0 && chars.peek() == Some(&'>') {
                        current.push(ch);
                        current.push(chars.next().unwrap());
                        continue;
                    }
                    if depth_angle > 0 {
                        depth_angle -= 1;
                        angle_lookaround.pop();
                    }
                    current.push(ch);
                }
                '|' if depth_paren == 0
                    && depth_bracket == 0
                    && depth_brace == 0
                    && depth_angle == 0 =>
                {
                    // Check for || (sequential alternation). Rakudo also
                    // accepts a third adjacent bar (`|||`) here: it is the
                    // sequential separator followed immediately by the
                    // alignment bar that starts the next branch. Consume it
                    // with the separator so it does not become a spurious
                    // empty branch. A fourth bar must remain a real empty
                    // branch and is rejected by the null-regex check.
                    if chars.peek() == Some(&'|') {
                        chars.next();
                        is_sequential = true;
                        if chars.peek() == Some(&'|') {
                            chars.next();
                        }
                    }
                    parts.push(std::mem::take(&mut current));
                }
                _ => current.push(ch),
            }
        }
        if !current.is_empty() || !parts.is_empty() {
            parts.push(current);
        }
        (parts, is_sequential)
    }

    /// Split a regex pattern on top-level `&` (conjunction) or `&&`.
    /// Returns the parts; if there's only one part, no conjunction was present.
    pub(super) fn split_top_level_conjunction(pattern: &str) -> Vec<String> {
        let mut parts = Vec::new();
        let mut current = String::new();
        let mut depth_paren = 0i32;
        let mut depth_bracket = 0i32;
        let mut depth_brace = 0i32;
        let mut depth_angle = 0i32;
        let mut escaped = false;
        // The closer of the quoted literal currently open, if any. Tracking the
        // CLOSER (not a per-delimiter bool) is what lets the Unicode quote
        // pairs be skipped too -- see `regex_quote_closer`.
        let mut quote: Option<char> = None;
        let mut chars = pattern.chars().peekable();

        while let Some(ch) = chars.next() {
            if escaped {
                current.push(ch);
                escaped = false;
                continue;
            }
            if ch == '\\' {
                current.push(ch);
                escaped = true;
                continue;
            }
            if depth_angle == 0
                && quote.is_none()
                && consume_regex_comment(ch, &mut chars, &mut current)
            {
                continue;
            }
            // See `split_top_level_alternation`: `'`/`"` inside a `<...>` assertion
            // are literal word characters, and the `&`/`&&` split below requires
            // `depth_angle == 0`, so quote tracking must pause inside an assertion.
            if let Some(closer) = quote {
                if ch == closer {
                    quote = None;
                }
                current.push(ch);
                continue;
            }
            if depth_angle == 0
                && let Some(closer) = super::regex_parse::regex_quote_closer(ch)
            {
                quote = Some(closer);
                current.push(ch);
                continue;
            }
            if (ch == '<' && chars.peek() == Some(&'('))
                || (ch == ')' && chars.peek() == Some(&'>') && depth_angle == 0)
            {
                current.push(ch);
                current.push(chars.next().unwrap());
                continue;
            }
            match ch {
                '(' => {
                    depth_paren += 1;
                    current.push(ch);
                }
                ')' => {
                    depth_paren -= 1;
                    current.push(ch);
                }
                '[' => {
                    depth_bracket += 1;
                    current.push(ch);
                }
                ']' => {
                    depth_bracket -= 1;
                    current.push(ch);
                }
                '{' => {
                    depth_brace += 1;
                    current.push(ch);
                }
                '}' => {
                    depth_brace -= 1;
                    current.push(ch);
                }
                '<' => {
                    if skip_char_class_content(&mut chars, &mut current, ch) {
                        continue;
                    }
                    depth_angle += 1;
                    current.push(ch);
                }
                '>' => {
                    if depth_angle > 0 {
                        depth_angle -= 1;
                    }
                    current.push(ch);
                }
                '&' if depth_paren == 0
                    && depth_bracket == 0
                    && depth_brace == 0
                    && depth_angle == 0 =>
                {
                    // Skip && (also conjunction, same semantics for now)
                    if chars.peek() == Some(&'&') {
                        chars.next();
                    }
                    parts.push(std::mem::take(&mut current));
                }
                _ => current.push(ch),
            }
        }
        if !current.is_empty() || !parts.is_empty() {
            parts.push(current);
        }
        parts
    }

    fn has_unquoted_ltm_separator(pattern: &str) -> bool {
        // See `regex_quote_closer`: a `%` inside ANY quoted literal is data.
        // Tracking only `'`/`"` here made `/ ‘a%b’ /` look like a separated
        // quantifier, and the string rewrite below then mangled the pattern.
        let mut quote: Option<char> = None;
        let mut escaped = false;
        let chars_vec: Vec<char> = pattern.chars().collect();
        let mut i = 0;
        while i < chars_vec.len() {
            let ch = chars_vec[i];
            if escaped {
                escaped = false;
                i += 1;
                continue;
            }
            if ch == '\\' {
                escaped = true;
                i += 1;
                continue;
            }
            if let Some(closer) = quote {
                if ch == closer {
                    quote = None;
                }
                i += 1;
                continue;
            }
            if let Some(closer) = super::regex_parse::regex_quote_closer(ch) {
                quote = Some(closer);
                i += 1;
                continue;
            }
            // Skip <...> angle brackets — % inside assertions/character classes
            // is not a separator
            if quote.is_none() && ch == '<' {
                i += 1;
                let mut angle_depth = 1u32;
                while i < chars_vec.len() && angle_depth > 0 {
                    let c = chars_vec[i];
                    if c == '\\' {
                        i += 2; // skip escaped char
                        continue;
                    }
                    if c == '<' {
                        angle_depth += 1;
                    } else if c == '>' {
                        angle_depth -= 1;
                    }
                    i += 1;
                }
                continue;
            }
            // Skip [...] bracket groups — % inside bracket character classes
            // is not a separator
            if quote.is_none() && ch == '[' {
                i += 1;
                let mut bracket_depth = 1u32;
                while i < chars_vec.len() && bracket_depth > 0 {
                    let c = chars_vec[i];
                    if c == '\\' {
                        i += 2; // skip escaped char
                        continue;
                    }
                    if c == '[' {
                        bracket_depth += 1;
                    } else if c == ']' {
                        bracket_depth -= 1;
                    }
                    i += 1;
                }
                continue;
            }
            // Skip { ... } code blocks — a `%` inside embedded main-slang code
            // is not a regex separator.
            if quote.is_none() && ch == '{' {
                i += 1;
                let mut brace_depth = 1u32;
                while i < chars_vec.len() && brace_depth > 0 {
                    match chars_vec[i] {
                        '{' => brace_depth += 1,
                        '}' => brace_depth -= 1,
                        _ => {}
                    }
                    i += 1;
                }
                continue;
            }
            // Skip an embedded declaration `:my … ;` / `:our …` / `:constant …` —
            // its body is main-slang code, so a `%*var` in it (`:my %*PLAYED = ()`)
            // is not a regex separator.
            if quote.is_none() && ch == ':' {
                let rest: String = chars_vec[i + 1..].iter().collect();
                if rest.starts_with("my ")
                    || rest.starts_with("our ")
                    || rest.starts_with("constant ")
                    || rest.starts_with("let ")
                    || rest.starts_with("temp ")
                {
                    while i < chars_vec.len() {
                        let c = chars_vec[i];
                        i += 1;
                        if c == ';' {
                            break;
                        }
                    }
                    continue;
                }
            }
            if quote.is_none() && ch == '%' {
                // Check if this is hash aliasing: %<name>= or %ident=
                let mut j = i + 1;
                if j < chars_vec.len() && chars_vec[j] == '<' {
                    // Skip to >
                    j += 1;
                    while j < chars_vec.len() && chars_vec[j] != '>' {
                        j += 1;
                    }
                    if j < chars_vec.len() {
                        j += 1;
                    } // skip >
                    // Skip whitespace
                    while j < chars_vec.len() && chars_vec[j].is_whitespace() {
                        j += 1;
                    }
                    if j < chars_vec.len() && chars_vec[j] == '=' {
                        // This is hash aliasing, not a separator
                        i += 1;
                        continue;
                    }
                } else if j < chars_vec.len()
                    && (chars_vec[j].is_alphabetic() || chars_vec[j] == '_')
                {
                    while j < chars_vec.len()
                        && (chars_vec[j].is_alphanumeric()
                            || chars_vec[j] == '_'
                            || chars_vec[j] == '-')
                    {
                        j += 1;
                    }
                    while j < chars_vec.len() && chars_vec[j].is_whitespace() {
                        j += 1;
                    }
                    if j < chars_vec.len() && chars_vec[j] == '=' {
                        // This is hash aliasing, not a separator
                        i += 1;
                        continue;
                    }
                }
                return true;
            }
            i += 1;
        }
        false
    }

    /// Strip a quantifier from a bracket-delimited atom like `<value>*`.
    fn strip_bracket_quantifier(atom: &str) -> Option<(String, String)> {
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
    fn strip_group_quantifier(atom: &str) -> Option<(String, String)> {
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
    fn split_prefix_and_quantified_bracket(atom: &str) -> Option<(String, String, String)> {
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

    fn split_simple_quantified_atom(atom: &str) -> Option<(String, String)> {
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
    pub(super) fn parse_quantifier_range(count_str: &str) -> (usize, Option<usize>) {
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
    pub(super) fn split_separator_atom(s: &str) -> String {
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
        let (atom, _) = Self::split_first_atom(&rest);
        let prefix: String = chars[..prefix_len].iter().collect();
        format!("{prefix}{atom}")
    }

    fn split_first_atom(s: &str) -> (String, String) {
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
            // A variable (`$sep`, `$*sep`, `$kebab-name`): one interpolation
            // atom, read at match time, not the `$` end anchor followed by a
            // name.
            '$' if chars
                .get(1)
                .is_some_and(|c| c.is_alphabetic() || matches!(c, '_' | '*' | '?')) =>
            {
                let mut j = 2;
                while j < chars.len() {
                    let kebab = chars[j] == '-'
                        && chars.get(j + 1).is_some_and(|n| n.is_alphabetic() || *n == '_');
                    if chars[j].is_alphanumeric() || chars[j] == '_' || kebab {
                        j += 1;
                    } else {
                        break;
                    }
                }
                j
            }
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
    fn compact_regex_whitespace(pattern: &str) -> String {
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
    fn leading_regex_decl_end(trimmed: &str) -> Option<usize> {
        let is_decl = ["my ", "our ", "constant ", "let ", "temp "]
            .iter()
            .any(|kw| trimmed.strip_prefix(':').is_some_and(|r| r.starts_with(kw)));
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

    pub(super) fn expand_ltm_pattern(pattern: &str, sigspace: bool) -> String {
        // A leading embedded declaration (`:my %*X = (); …`) is main-slang code,
        // not part of the separated-quantifier pattern — hold it aside so a `%` in
        // it is never treated as a separator, then expand only the remainder.
        let trimmed = pattern.trim_start();
        if let Some(decl_end) = Self::leading_regex_decl_end(trimmed) {
            let lead_ws = &pattern[..pattern.len() - trimmed.len()];
            let decl = &trimmed[..decl_end];
            let rest = &trimmed[decl_end..];
            return format!(
                "{lead_ws}{decl}{}",
                Self::expand_ltm_pattern(rest, sigspace)
            );
        }
        // A leading `^` / `^^` start-of-string/line anchor is not part of the
        // quantified atom. The whole-string LTM regexes below would otherwise
        // fold it into the atom (`^\d ** 4 % '.'` -> atom `^\d`, which is not a
        // single atom), defeating single-atom detection and mis-expanding the
        // pattern as a bare `%` separator (so the anchored form silently dropped
        // the separator). Hold the anchor aside, expand the rest, re-prepend it.
        {
            let anchor_len = if trimmed.starts_with("^^") {
                2
            } else if trimmed.starts_with('^') {
                1
            } else {
                0
            };
            if anchor_len > 0 {
                let lead_ws = &pattern[..pattern.len() - trimmed.len()];
                let anchor = &trimmed[..anchor_len];
                let rest = &trimmed[anchor_len..];
                return format!(
                    "{lead_ws}{anchor}{}",
                    Self::expand_ltm_pattern(rest, sigspace)
                );
            }
        }
        let compact: String = Self::compact_regex_whitespace(pattern);
        if compact.is_empty() {
            return pattern.to_string();
        }
        // A block quantifier is match-time code, not a literal count that can
        // be lowered by the string-based LTM expansion below. In particular,
        // the bare `%` expansion would otherwise rewrite `** {2} % ','` before
        // the native parser can attach the separator to its `RepeatCode` token.
        // Leave the whole pattern for the normal parser, which evaluates the
        // block with the current capture environment.
        if Self::contains_block_quantifier(&compact) {
            return pattern.to_string();
        }

        // Under sigspace, a separated quantifier is parsed natively: the
        // per-token parser records the separator's `<.ws>` boundaries in the
        // separator plan (`consume_repeat_separator`), which keeps a frugal
        // quantifier's priority and a capture's structure intact. Expanding
        // it to text here lost both (#10339).
        if sigspace && Self::has_unquoted_ltm_separator(pattern) {
            return pattern.to_string();
        }
        if let Some(counted) = super::regex_ltm_split::split_counted_atom(&compact) {
            let atom = counted.atom;
            let frugal = counted.frugal;
            let count_spec = counted.count;
            let sep_mode = counted.sep.map(|(mode, _)| mode);
            let full_sep_str = counted.sep.map_or("", |(_, sep)| sep);
            if frugal && (sep_mode.is_none() || !sigspace) {
                return pattern.to_string();
            }
            // `%` takes only a single atom as separator
            let (sep_atom_str, sep_rest_str) = if sep_mode.is_some() {
                Self::split_first_atom(full_sep_str)
            } else {
                (String::new(), String::new())
            };
            let sep = if sep_mode.is_some() {
                Some(sep_atom_str.as_str())
            } else {
                None
            };
            let is_single_atom = Self::is_single_regex_atom(atom);
            // The string-based LTM expansion (which duplicates the atom text and
            // wraps alternations in `(...)`) renumbers captures and introduces
            // spurious positional groups. It is only needed for the separator
            // form `**N..M %sep`. For a plain `**N..M` whose atom contains a
            // capture (positional `(...)` or named `<name>`), defer to the
            // normal parser, which produces a proper `Repeat` quantifier with
            // capture folding that preserves the Match structure.
            let atom_has_capture =
                Self::atom_contains_capture(atom) || Self::atom_contains_named_capture(atom);
            // The separator form `**N..M %sep` was previously always string-
            // expanded, which renumbers a capturing atom's group into one
            // spurious positional slot per repetition (`(\d)**4 % '.'` yielded
            // `0,1,2,3` instead of folding all four into group `0`). The native
            // separated-quantifier path now folds separated captures
            // correctly, so when the atom or the separator carries a capture
            // (and sigspace is off — the spaced expansion still inserts `<ws>`
            // the native path lacks), defer to it. Mirrors the bare-`%` path.
            let sep_has_capture = sep.is_some_and(|s| {
                Self::atom_contains_capture(s) || Self::atom_contains_named_capture(s)
            });
            if sep_mode.is_some() && !sigspace && (atom_has_capture || sep_has_capture) {
                return pattern.to_string();
            }
            if is_single_atom && (sep_mode.is_some() || !atom_has_capture) {
                // Detect empty range (e.g. 2..1) before LTM expansion
                let (parsed_min, parsed_max) = Self::parse_quantifier_range(count_spec);
                if let Some(max_val) = parsed_max
                    && parsed_min > max_val
                {
                    return pattern.to_string();
                }
                // A plain (no-separator) BOUNDED `**min..max` (including an
                // exact `**N`) strings out to an alternation of fully
                // unrolled literal repeats below, one branch per count from
                // `max` down to `min`. That loses the quantifier's own
                // identity: LTM measurement of the resulting bare
                // `RegexAtom::Alternation` credits it with its LONGEST
                // branch's real length and, unlike a quantifier, does not
                // end `litlen` at the atom. Rakudo's declarative prefix for
                // a bounded repeat never exceeds `min(min+1, max)`, and
                // never contributes to `litlen` at all (#9637) — both of
                // which the native `RegexQuant::Repeat` parser already
                // gets right (`build_counted`, and `regex_ltm_litend`'s
                // "a quantifier closes `litlen`" rule), so defer to it for any
                // BOUNDED count instead of string-unrolling. The unbounded
                // `**min..*` shape below is unaffected by #9637 and keeps
                // the string expansion.
                if sep_mode.is_none() && parsed_max.is_some() {
                    return pattern.to_string();
                }
                let use_spaced = sigspace && pattern.len() != compact.len();
                let expanded = if use_spaced {
                    Self::build_ltm_expansion_spaced(atom, count_spec, sep_mode, sep)
                } else {
                    Self::build_ltm_expansion(atom, count_spec, sep_mode, sep)
                };
                return if sep_rest_str.is_empty() {
                    expanded
                } else if use_spaced {
                    format!("{expanded} {sep_rest_str}")
                } else {
                    format!("{expanded}{sep_rest_str}")
                };
            }
            // The atom in front of `**` is NOT a single atom — i.e. the
            // quantified atom has preceding tokens (`Z "b" ** 2 % "; "`).
            // Letting the bare-`%` expansion below at it would treat the WHOLE
            // prefix (`Z"b"**2`) as the repeated atom and mangle the pattern
            // (the separator was silently dropped between real iterations).
            // The per-token parser attaches `Repeat` + separator natively at
            // any token position, so defer to it. (Sigspace still falls
            // through: the spaced expansion inserts `<ws>` around the
            // separator, which the native path does not.)
            if sep_mode.is_some() && !sigspace {
                return pattern.to_string();
            }
            // Fall through to let the normal parser handle ** quantifiers
        }
        if !Self::has_unquoted_ltm_separator(pattern) {
            return pattern.to_string();
        }
        if let Some((atom, sep_mode, full_sep)) =
            super::regex_ltm_split::split_bare_separator(&compact)
        {
            let atom = atom.to_string();
            if !sigspace && (atom.ends_with("*?") || atom.ends_with("+?")) {
                return pattern.to_string();
            }
            let sep_mode = Some(sep_mode);
            // `%` takes only a single atom as separator; split off the remainder.
            let (sep_atom, sep_rest) = Self::split_first_atom(full_sep);
            let sep = Some(sep_atom.as_str());
            if sep_atom.trim_start().starts_with('[') {
                return pattern.to_string();
            }
            // When the quantified atom or the separator contains a capture, the
            // string-based expansion (`atom[sep atom]*`) would renumber captures
            // and break the Match structure. Leave the `%`/`%%` text in place so
            // the per-token parser builds a proper separator-quantifier instead.
            //
            // Under sigspace (`:s`), however, the string expansion correctly
            // inserts `<ws>` matchers around the separator, which the native
            // separator-quantifier path does not yet handle. So only defer to the
            // native path when sigspace is NOT active.
            //
            // The native separator-quantifier path now backtracks the separator
            // and an optional trailing separator against an outer anchor, so it
            // correctly handles sequential
            // alternation (`||`) atoms and frugal separators (`(.+?)`) too — and
            // unlike the string expansion it preserves the per-iteration capture
            // structure. So whenever a capture is present (and sigspace is off),
            // defer to the native path regardless of backtracking shape.
            if !sigspace
                && (Self::atom_contains_capture(&atom)
                    || Self::atom_contains_named_capture(&atom)
                    || Self::atom_contains_capture(&sep_atom)
                    || Self::atom_contains_named_capture(&sep_atom))
            {
                return pattern.to_string();
            }
            let use_spaced = sigspace && pattern.len() != compact.len();
            let build_with_rest = |expanded: String| -> String {
                if sep_rest.is_empty() {
                    expanded
                } else if use_spaced {
                    format!("{expanded} {sep_rest}")
                } else {
                    format!("{expanded}{sep_rest}")
                }
            };
            let expand = if use_spaced {
                Self::build_ltm_expansion_spaced
            } else {
                Self::build_ltm_expansion
            };
            let sp = if use_spaced { " " } else { "" };
            if let Some((prefix, quantified_tail)) = Self::split_simple_quantified_atom(&atom) {
                // `quantified_tail` still carries its trailing quantifier (e.g.
                // "\w+", "u*"). Split it off and translate it into the repetition
                // count, otherwise the atom is double-quantified: `\w+ %% X` would
                // expand to `\w+ (X \w+)*` (each iteration greedily eats a run)
                // instead of `\w (X \w)*` (one `\w` per separated item).
                let q = quantified_tail.chars().last().unwrap_or('+');
                let base = &quantified_tail[..quantified_tail.len() - q.len_utf8()];
                let count = match q {
                    '*' => "0..*",
                    '?' => "0..1",
                    _ => "1..*",
                };
                return build_with_rest(format!(
                    "{prefix}{sp}{}",
                    expand(base, count, sep_mode, sep)
                ));
            }
            // Handle prefix + quantified bracket: e.g. `'u'<cp>+` where 'u' is a
            // non-repeating prefix and only the bracket atom repeats with the separator.
            if let Some((prefix, bracket_atom, count_spec)) =
                Self::split_prefix_and_quantified_bracket(&atom)
            {
                return build_with_rest(format!(
                    "{prefix}{sp}{}",
                    expand(&bracket_atom, &count_spec, sep_mode, sep)
                ));
            }
            // Handle bracket-delimited atoms with quantifiers (e.g. `<value>*`)
            if let Some((base, count_spec)) = Self::strip_bracket_quantifier(&atom) {
                return build_with_rest(expand(&base, &count_spec, sep_mode, sep));
            }
            // Handle a `[...]` group atom with a trailing quantifier (`[.]+`,
            // `[[.]+?]*`): quantify the group once per separated item.
            if let Some((base, count_spec)) = Self::strip_group_quantifier(&atom) {
                return build_with_rest(expand(&base, &count_spec, sep_mode, sep));
            }
            // Anything else in front of the `%` is not one quantified atom: a
            // run of tokens ending in one (`b [\d]+ % "-"`, `. [x]+ % ','`).
            // Expanding that whole run as the repeated atom repeated the
            // prefix too and dropped the separator between real iterations, so
            // defer to the per-token parser, which attaches the separator to
            // the quantified token natively -- as the `**` branch above does.
            return pattern.to_string();
        }
        pattern.to_string()
    }

    /// Check whether an atom string contains a positional capture group `(...)`.
    /// Used to guard LTM string-expansion of `**N..M`, which duplicates the atom
    /// text and would otherwise renumber captures.
    fn atom_contains_capture(atom: &str) -> bool {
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
    fn contains_block_quantifier(pattern: &str) -> bool {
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
    fn atom_contains_named_capture(atom: &str) -> bool {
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
    fn is_single_regex_atom(s: &str) -> bool {
        if s.is_empty() {
            return false;
        }
        let (first, rest) = Self::split_first_atom(s);
        !first.is_empty() && rest.is_empty()
    }

    fn build_ltm_expansion(
        atom: &str,
        count_spec: &str,
        sep_mode: Option<&str>,
        sep: Option<&str>,
    ) -> String {
        Self::build_ltm_expansion_inner(atom, count_spec, sep_mode, sep, false)
    }

    fn build_ltm_expansion_spaced(
        atom: &str,
        count_spec: &str,
        sep_mode: Option<&str>,
        sep: Option<&str>,
    ) -> String {
        Self::build_ltm_expansion_inner(atom, count_spec, sep_mode, sep, true)
    }

    fn build_ltm_expansion_inner(
        atom: &str,
        count_spec: &str,
        sep_mode: Option<&str>,
        sep: Option<&str>,
        spaced: bool,
    ) -> String {
        let (min, max) = Self::parse_quantifier_range(count_spec);

        let allow_trailing_sep = matches!(sep_mode, Some("%%"));
        let sep = sep.unwrap_or_default();
        let sp = if spaced { " " } else { "" };
        // In spaced mode, insert explicit <ws> around the separator inside
        // repetition groups so sigspace works at iteration boundaries.
        let sws = if spaced { "<ws>" } else { "" };

        let repeat_atom = |count: usize| -> String {
            if spaced {
                let atoms: Vec<&str> = (0..count).map(|_| atom).collect();
                atoms.join(" ")
            } else {
                atom.repeat(count)
            }
        };
        let build_exact_list_inner = |count: usize, trailing: bool| -> String {
            if count == 0 {
                return String::new();
            }
            let mut out = atom.to_string();
            for _ in 1..count {
                out.push_str(&format!("{sws}{sep}{sws}{atom}"));
            }
            if trailing && allow_trailing_sep {
                out.push_str(&format!("[{sws}{sep}]?"));
            }
            out
        };
        let build_exact_list = |count: usize| -> String { build_exact_list_inner(count, true) };

        if sep_mode.is_none() {
            return match max {
                // `**0` matches exactly zero repetitions — an empty match, not a
                // null regex. Emit an empty string literal (a zero-width atom)
                // rather than a bare empty pattern, which would be rejected as
                // X::Syntax::Regex::NullRegex.
                Some(max) if max == min => {
                    if min == 0 {
                        "''".to_string()
                    } else {
                        repeat_atom(min)
                    }
                }
                Some(max) => {
                    // For `**0..max`, build the 1..=max alternatives and make the
                    // whole group optional (`[...]?`) for the zero-rep case,
                    // instead of appending an empty trailing alternation branch
                    // like `(aa|a|)` — that empty branch would be misdetected as
                    // a null regex.
                    let lo = if min == 0 { 1 } else { min };
                    let alts: Vec<String> = (lo..=max).rev().map(repeat_atom).collect();
                    let core = if alts.len() == 1 {
                        alts.into_iter().next().unwrap_or_default()
                    } else {
                        // Non-capturing `[...]`: a plain `**N..M` on a
                        // non-capturing atom must not introduce a positional
                        // capture (`(...)` would). Capture-bearing atoms never
                        // reach this string-expansion path.
                        format!("[{}]", alts.join("|"))
                    };
                    if min == 0 { format!("[{core}]?") } else { core }
                }
                None => format!("{}[{sp}{atom}]*", repeat_atom(min)),
            };
        }

        if max.is_none() && min == 1 && atom.ends_with('?') && !sep.is_empty() {
            if allow_trailing_sep {
                return format!("{atom}[{sws}{sep}]?");
            }
            return atom.to_string();
        }

        match max {
            Some(max) if max == min => build_exact_list(min),
            Some(max) => {
                // LONGEST alternative first, and never an EMPTY trailing branch.
                //
                // Order: `|` is LTM, so with a purely declarative atom the
                // longest branch wins whatever the order — but an atom carrying
                // a code block ends the declarative prefix (ADR-0009), every
                // branch then measures the same prefix, and the tie breaks by
                // ORDER. Ascending order made `[ \w+ { $c++ } ] ** 1..3 % ','`
                // on "a,b,c" match just `a`, while `[ \w+ ] ** 1..3 % ','`
                // matched the whole string. A separated quantifier is greedy,
                // so the longest branch has to come first.
                //
                // Zero: `build_exact_list(0)` is the empty string, and putting
                // it LAST would make `[AA|A|]` — a trailing empty branch, which
                // is misdetected as a null regex (`roast/S05-metasyntax/
                // proto-token-ltm.t`). Build `1..=max` and make the whole group
                // optional instead. Both rules mirror the no-separator arm
                // above, which already builds its alternatives `.rev()` and
                // wraps a `**0..max` in `[...]?`.
                let lo = if min == 0 { 1 } else { min };
                let alts: Vec<String> = (lo..=max).rev().map(build_exact_list).collect();
                let core = if alts.len() == 1 {
                    alts.into_iter().next().unwrap_or_default()
                } else {
                    // Non-capturing `[...]`: a `**N..M % sep` on a
                    // non-capturing atom must not introduce a positional
                    // capture (`(...)` would, and `$/.list` answered 1 element
                    // where raku answers 0). Capture-bearing atoms and
                    // separators never reach this string expansion — they are
                    // deferred to the native separated-quantifier path above,
                    // precisely so their capture structure survives.
                    format!("[{}]", alts.join("|"))
                };
                if min == 0 { format!("[{core}]?") } else { core }
            }
            None => {
                if min == 0 {
                    // 0..* with separator: [atom[sep atom]*]?
                    let mut inner = format!("{atom}[{sws}{sep}{sws}{atom}]*");
                    if allow_trailing_sep {
                        inner.push_str(&format!("[{sws}{sep}]?"));
                    }
                    format!("[{inner}]?")
                } else {
                    // Use inner without trailing sep — the trailing sep is
                    // added after the unbounded repetition group below.
                    let mut out = build_exact_list_inner(min, false);
                    out.push_str(&format!("[{sws}{sep}{sws}{atom}]*"));
                    if allow_trailing_sep {
                        out.push_str(&format!("[{sws}{sep}]?"));
                    }
                    out
                }
            }
        }
    }

    /// Parse a runtime (`Match`-mode) regex pattern, returning a shared
    /// `Arc<RegexPattern>`. For a static pattern the compiled tree is memoized
    /// in `REGEX_PARSE_CACHE`, so a repeat call (the hot match loop re-fetches
    /// the same pattern on every step / iteration) is a refcount bump rather
    /// than a deep clone of the whole token tree (the previous owned-`RegexPattern`
    /// cache cloned the tree on every hit — analysis-2026-09 §8.4).
    pub(super) fn parse_regex(&self, pattern: &str) -> Option<std::sync::Arc<RegexPattern>> {
        // A regex parsed (and cached) on its own, even when a `<$var>` splice
        // asks for it in the middle of another pattern's parse.
        let _independent = super::regex_parse_numbering::IndependentParseScope::enter();
        // A qq atom's fallback parse is not cached (see
        // `in_regex_qq_fallback_parse`).
        if super::regex_qq_array_interp::in_regex_qq_fallback_parse() {
            return self
                .parse_regex_uncached(pattern, RegexParseMode::Match)
                .map(std::sync::Arc::new);
        }
        let package = self.current_package_sym();
        let tok_gen =
            crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(std::sync::atomic::Ordering::Relaxed);
        if regex_pattern_is_static(pattern) {
            // Parsing resolves grammar tokens against the current package (and
            // may fold their bodies in), so the cache key includes the package;
            // a stale token-registry generation forces a re-parse.
            let cache_key = (package, None);
            let cached = REGEX_PARSE_CACHE.with(|c| {
                c.borrow()
                    .get(&cache_key)
                    .and_then(|bucket| bucket.get(pattern))
                    .filter(|(cached_gen, _)| *cached_gen == tok_gen)
                    .map(|(_, p)| std::sync::Arc::clone(p))
            });
            if let Some(cached) = cached {
                crate::vm::vm_stats::record_regex_parse_cache(true);
                return Some(cached);
            }
            crate::vm::vm_stats::record_regex_parse_cache(false);
            let parsed = lower_static_execution_pattern(pattern)
                .or_else(|| self.parse_regex_uncached(pattern, RegexParseMode::Match))
                .map(std::sync::Arc::new);
            if let Some(ref p) = parsed {
                REGEX_PARSE_CACHE.with(|c| {
                    c.borrow_mut()
                        .entry(cache_key)
                        .or_default()
                        .insert(pattern.to_owned(), (tok_gen, std::sync::Arc::clone(p)));
                });
            }
            return parsed;
        }

        // Interpolation is the unavoidable allocation for a dynamic pattern;
        // retain that concrete text as the cache key so an unchanged runtime
        // value parses only once. The structural parse can still consult
        // ambient state (for example `<$var>` or `<~~>`), so such entries are
        // kept out of this cache by the flag maintained by the parser.
        // Every plain scalar the pattern names is read where the cursor
        // reaches it (ADR-12917 direction 2, #14510), whichever entry point
        // parses it.
        let pattern = &*self.with_match_time_scalars(pattern, Vec::new());
        // A pattern whose pre-pass reads nothing parses the same way every
        // time (`REGEX_PURE_DYNAMIC_PARSE_CACHE`).
        let pure_cached = crate::runtime::regex_parse::REGEX_PURE_DYNAMIC_PARSE_CACHE.with(|c| {
            c.borrow()
                .get(&package)
                .and_then(|bucket| bucket.get(pattern))
                .filter(|(cached_gen, _)| *cached_gen == tok_gen)
                .map(|(_, p)| std::sync::Arc::clone(p))
        });
        if let Some(cached) = pure_cached {
            crate::vm::vm_stats::record_regex_parse_cache(true);
            return Some(cached);
        }
        use super::regex_value_keyed_parse::KeyedBy;
        // Its parse read only `<$var>` values, and they are still bound.
        if let Some((cached, _)) =
            self.value_keyed_parse_lookup(KeyedBy::Source, package, pattern, tok_gen, false)
        {
            crate::vm::vm_stats::record_regex_parse_cache(true);
            return Some(cached);
        }
        let (interpolated, consulted) = match self.interpolate_regex_scalars_traced(pattern) {
            Ok(s) => s,
            Err(e) => {
                crate::runtime::regex_parse::PENDING_REGEX_ERROR.with(|err| {
                    *err.borrow_mut() = Some(e);
                });
                return None;
            }
        };
        let cached = crate::runtime::regex_parse::REGEX_INTERPOLATED_PARSE_CACHE.with(|c| {
            c.borrow()
                .get(&package)
                .and_then(|bucket| bucket.get(interpolated.as_str()))
                .filter(|(cached_gen, _)| *cached_gen == tok_gen)
                .map(|(_, p)| std::sync::Arc::clone(p))
        });
        if let Some(cached) = cached {
            crate::vm::vm_stats::record_regex_parse_cache(true);
            // That cache holds only parses that read no ambient state, so a
            // text whose pre-pass read nothing may skip the pre-pass next time.
            if !consulted {
                Self::pure_dynamic_parse_store(package, pattern, tok_gen, &cached);
            }
            return Some(cached);
        }
        // A pattern that splices a Regex value (`<$rx>`) is stored keyed by the
        // value's identity as well (`regex_value_keyed_parse`).
        if let Some((cached, reads)) = self.value_keyed_parse_lookup(
            KeyedBy::Interpolated,
            package,
            &interpolated,
            tok_gen,
            !consulted,
        ) {
            crate::vm::vm_stats::record_regex_parse_cache(true);
            if let Some(reads) = reads {
                let source = pattern.to_owned();
                Self::value_keyed_store_reads(KeyedBy::Source, package, source, tok_gen, &reads, &cached);
            }
            return Some(cached);
        }
        crate::vm::vm_stats::record_regex_parse_cache(false);

        // The ambient-read flag belongs to one top-level parse. Clear a flag
        // left by a previous parse before entering the recursive parser, then
        // consume this parse's result so an impure pattern does not disable
        // caching for all later independent patterns.
        crate::runtime::regex_parse::PARSE_CONSULTED_AMBIENT_STATE.with(|flag| flag.set(false));
        let enclosing = super::regex_value_keyed_parse::begin_window();
        let parsed = self
            .parse_regex_uncached_interpolated(&interpolated, RegexParseMode::Match)
            .map(std::sync::Arc::new);
        let reads = super::regex_value_keyed_parse::end_window(enclosing);
        let ambient_read = crate::runtime::regex_parse::PARSE_CONSULTED_AMBIENT_STATE
            .with(|flag| flag.replace(false));
        if ambient_read {
            if let Some(ref p) = parsed {
                if !consulted {
                    let source = pattern.to_owned();
                    Self::value_keyed_parse_store(KeyedBy::Source, package, source, tok_gen, &reads, p);
                }
                Self::value_keyed_parse_store(KeyedBy::Interpolated, package, interpolated, tok_gen, &reads, p);
            }
        } else if !consulted && let Some(ref p) = parsed {
            Self::pure_dynamic_parse_store(package, pattern, tok_gen, p);
        } else if let Some(ref p) = parsed {
            crate::runtime::regex_parse::REGEX_INTERPOLATED_PARSE_CACHE.with(|c| {
                let mut cache = c.borrow_mut();
                let bucket = cache.entry(package).or_default();
                if bucket.len() >= crate::runtime::regex_parse::INTERPOLATED_PARSE_CACHE_MAX {
                    bucket.clear();
                }
                bucket.insert(interpolated, (tok_gen, std::sync::Arc::clone(p)));
            });
        }
        parsed
    }

    /// Record the parse of a dynamic `pattern` whose interpolation pre-pass
    /// read nothing (`REGEX_PURE_DYNAMIC_PARSE_CACHE`).
    // Cost: O(n), n = the pattern's length (one hash and one copy).
    fn pure_dynamic_parse_store(
        package: crate::symbol::Symbol,
        pattern: &str,
        tok_gen: u64,
        parsed: &std::sync::Arc<RegexPattern>,
    ) {
        crate::runtime::regex_parse::REGEX_PURE_DYNAMIC_PARSE_CACHE.with(|c| {
            let mut cache = c.borrow_mut();
            let bucket = cache.entry(package).or_default();
            if bucket.len() >= crate::runtime::regex_parse::INTERPOLATED_PARSE_CACHE_MAX {
                bucket.clear();
            }
            bucket.insert(pattern.to_owned(), (tok_gen, std::sync::Arc::clone(parsed)));
        });
    }

    /// Parse a regex value while retaining parser-produced source provenance.
    /// Values with a supported source tree use it directly, including the
    /// match-time angle value interpolation node. Values synthesized by
    /// runtime code, and trees outside the current execution subset, retain
    /// the established string parser path.
    pub(super) fn parse_regex_value(&self, value: &Value) -> Option<std::sync::Arc<RegexPattern>> {
        let _independent = super::regex_parse_numbering::IndependentParseScope::enter();
        // A refcount bump: this runs on every match attempt.
        let pattern: std::sync::Arc<String> = match value.view() {
            ValueView::Regex(pattern) => std::sync::Arc::clone(&pattern),
            ValueView::RegexWithAdverbs(adverbs) => std::sync::Arc::clone(&adverbs.pattern),
            _ => return None,
        };
        let Some(tree) = value.regex_source_tree() else {
            return self.parse_regex_for_match(&pattern);
        };
        // What this tree says about itself is decided once per tree
        // (`regex_value_memo`), not on every match.
        let facts = super::regex::regex_value_memo::regex_value_facts(value, tree, &pattern);
        self.parse_regex_value_with_facts(&pattern, tree, &facts)
    }

    /// [`Self::parse_regex_value`] for a caller that already holds the value's
    /// pattern text, source tree and `regex_value_facts`: the facts lookup
    /// (a thread-local probe and a compare of the pattern text) is then not
    /// paid a second time on the same match attempt.
    pub(super) fn parse_regex_value_with_facts(
        &self,
        pattern: &std::sync::Arc<String>,
        tree: &crate::regex_tree::RegexTree,
        facts: &super::regex::regex_value_memo::RegexValueFacts,
    ) -> Option<std::sync::Arc<RegexPattern>> {
        let _independent = super::regex_parse_numbering::IndependentParseScope::enter();
        // Array interpolation is retained in the source tree for RakuAST,
        // but the established parser resolves its elements at match time.
        // Do not cache the resulting execution plan under either the
        // source-tree fingerprint or the ordinary pattern key, neither of
        // which has an array-content component. This is especially important
        // for `<?before @values>`: the array is nested inside a lookaround, so
        // the outer pattern can otherwise look static to the top-level cache
        // even though its inner plan was built from the old array value.
        if facts.contains_array_interpolation {
            return self
                .parse_regex_uncached(pattern, RegexParseMode::Match)
                .map(std::sync::Arc::new);
        }
        // Angle value interpolation is source-representable, but its lexical
        // value is read and reparsed while the runtime builds the nested
        // regex. Do not cache that plan by source tree alone: the lexical may
        // be reassigned to a different aggregate, string, Regex, or other
        // value before the next match.
        // `parse_regex` keys such a plan by the values it read
        // (`regex_value_keyed_parse`), so a rebound lexical re-parses.
        if facts.contains_regex_value_interpolation {
            return self.parse_regex_for_match(pattern);
        }
        let interpolation_names = &facts.interpolation_names;
        // The direct tree plan's VarInterp atom intentionally handles the
        // plain scalar case. Regex values, collections, and other objects
        // retain the established parser path because their interpolation has
        // type-specific semantics (a Regex is recompiled, a Hash is
        // rejected, and a Junction becomes alternatives). Do this before the
        // tree-plan cache lookup because the lexical may change type between
        // matches.
        // Case-folding and ignore-mark also stay on the parser path: their
        // value-aware Unicode expansion needs the interpolated text to join
        // the pattern's fold/remapping pass.
        if (!interpolation_names.is_empty() && facts.folds)
            || interpolation_names.iter().any(|name| {
                self.env
                    .get(name)
                    .or_else(|| self.env.get(&format!("${name}")))
                    .is_some_and(|value| {
                        !matches!(
                            value.deref_container().view(),
                            ValueView::Int(_)
                                | ValueView::BigInt(_)
                                | ValueView::Num(_)
                                | ValueView::Str(_)
                                | ValueView::Bool(_)
                                | ValueView::Rat(_, _)
                                | ValueView::FatRat(_, _)
                                | ValueView::BigRat(_, _)
                                | ValueView::Complex(_, _)
                                | ValueView::Nil
                        )
                    })
            })
        {
            return self.parse_regex_for_match(pattern);
        }
        let pkg = self.current_package_sym();
        let tok_gen =
            crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(std::sync::atomic::Ordering::Relaxed);
        // The plan this tree was lowered to for this package and token
        // generation: the same answer the plan cache below gives, without
        // hashing the tree and the pattern to find it.
        if let Some(plan) = facts.plan_for(pkg, tok_gen) {
            crate::vm::vm_stats::record_regex_parse_cache(true);
            return Some(plan);
        }
        // Include the tree fingerprint in the existing plan-cache key. This
        // keeps the cache honest if a future parser creates two source trees
        // with the same compatibility spelling.
        let mut hasher = std::collections::hash_map::DefaultHasher::new();
        tree.hash(&mut hasher);
        let cache_key = (pkg, Some(hasher.finish()));
        let cached = REGEX_PARSE_CACHE.with(|c| {
            c.borrow()
                .get(&cache_key)
                .and_then(|bucket| bucket.get(pattern.as_str()))
                .filter(|(cached_gen, _)| *cached_gen == tok_gen)
                .map(|(_, p)| std::sync::Arc::clone(p))
        });
        if let Some(cached) = cached {
            crate::vm::vm_stats::record_regex_parse_cache(true);
            facts.store_plan(pkg, tok_gen, std::sync::Arc::clone(&cached));
            return Some(cached);
        }
        crate::vm::vm_stats::record_regex_parse_cache(false);

        // Only a direct tree plan may be cached under the tree fingerprint:
        // its VarInterp atoms read the lexical at match time. The parser
        // fallback interpolates the current value into the plan, so it goes
        // through `parse_regex`, whose caches key by the interpolated text.
        let Some(parsed) = lower_static_execution_tree(pattern, tree).map(std::sync::Arc::new)
        else {
            let parsed = self.parse_regex_for_match(pattern);
            if facts.parse_plan_is_static
                && let Some(plan) = &parsed
            {
                facts.store_plan(pkg, tok_gen, std::sync::Arc::clone(plan));
            }
            return parsed;
        };
        REGEX_PARSE_CACHE.with(|c| {
            c.borrow_mut()
                .entry(cache_key)
                .or_default()
                .insert(pattern.to_string(), (tok_gen, std::sync::Arc::clone(&parsed)));
        });
        facts.store_plan(pkg, tok_gen, std::sync::Arc::clone(&parsed));
        Some(parsed)
    }
}

#[cfg(test)]
mod static_execution_tests {
    use super::*;

    #[test]
    fn lowers_literal_sequence_without_runtime_reparse() {
        let pattern = lower_static_execution_pattern("test").expect("static pattern");
        assert_eq!(pattern.tokens.len(), 4);
        assert!(
            pattern
                .tokens
                .iter()
                .all(|token| matches!(token.atom, RegexAtom::Literal(_)))
        );
    }

    #[test]
    fn lowers_flags_and_quantifiers() {
        let pattern = lower_static_execution_pattern(":ratchet :i \\d+").expect("static pattern");
        assert!(pattern.ignore_case);
        assert!(matches!(
            pattern.tokens.as_slice(),
            [RegexToken {
                atom: RegexAtom::CharClass(_),
                quant: RegexQuant::OneOrMore,
                ratchet: true,
                ..
            }]
        ));
    }

    #[test]
    fn leaves_sigspace_and_unsupported_syntax_on_the_parser_path() {
        assert!(lower_static_execution_pattern(":s a b").is_none());
        assert!(lower_static_execution_pattern("a.b").is_some());
        assert!(lower_static_execution_pattern("\\c[SPACE]").is_none());
        assert!(lower_static_execution_pattern("[ab]+ %% ','").is_none());
        let capture = lower_static_execution_pattern("(a)").expect("capture group");
        assert!(matches!(
            capture.tokens.as_slice(),
            [RegexToken {
                atom: RegexAtom::CaptureGroup(_),
                quant: RegexQuant::One,
                ..
            }]
        ));
        // A quoted escape decodes to the character it denotes.
        let space = lower_static_execution_pattern(r#""\x20""#).expect("decoded quote");
        assert!(matches!(
            space.tokens.as_slice(),
            [RegexToken {
                atom: RegexAtom::Literal(' '),
                ..
            }]
        ));
        assert!(lower_static_execution_pattern("\u{1}42\u{1}").is_none());
    }

    #[test]
    fn preserves_start_anchor_through_whitespace_wrapper() {
        let tree = RegexTree::parse_static("^ '/'+ ", false).expect("source tree");
        let pattern = tree
            .lower_execution(false, false, false)
            .expect("execution plan");
        assert!(pattern.anchor_start);
    }

    #[test]
    fn lowers_from_parser_tree_without_using_value_spelling() {
        let tree = RegexTree::parse_static("tree", false).expect("source tree");
        let value = Value::regex("stale".to_string()).with_regex_source_tree(tree);
        let interp = Interpreter::new();
        let parsed = interp.parse_regex_value(&value).expect("execution plan");
        let literals: String = parsed
            .tokens
            .iter()
            .filter_map(|token| match token.atom {
                RegexAtom::Literal(ch) => Some(ch),
                _ => None,
            })
            .collect();
        assert_eq!(literals, "tree");
    }

    #[test]
    fn lowers_rule_declaration_whitespace_from_source_tree() {
        let mut tree = RegexTree::parse_static("a b", true).expect("source tree");
        tree.declaration_kind = Some(crate::regex_tree::RegexDeclKind::Rule);
        let pattern = tree
            .lower_execution(false, false, false)
            .expect("execution plan");
        assert!(matches!(
            pattern.tokens.as_slice(),
            [
                RegexToken {
                    atom: RegexAtom::Literal('a'),
                    ..
                },
                RegexToken {
                    atom: RegexAtom::WsRule,
                    ..
                },
                RegexToken {
                    atom: RegexAtom::Literal('b'),
                    ..
                }
            ]
        ));
    }
}
