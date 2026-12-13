//! The regex parser's top-level splits of a pattern's text: `|`/`||`
//! alternation, `&` conjunction, the interpolated-alternation spelling and
//! the unquoted `%` separator test.
//!
//! Pure functions of the text, kept on [`RegexParser`] rather than on
//! `Interpreter` so the parser names no runtime (#20250).

use super::regex_parse::*;
use super::regex_parser::RegexParser;

impl RegexParser<'_> {
    pub(crate) fn regex_alternation_separator(out: &str) -> Option<&'static str> {
        let trimmed = out.trim_end_matches(char::is_whitespace);
        if trimmed.ends_with("||") {
            Some("||")
        } else if trimmed.ends_with('|') {
            Some("|")
        } else {
            None
        }
    }

    pub(crate) fn push_regex_interpolated_alternation(out: &mut String, alts: &[String]) {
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
    pub(crate) fn push_regex_interpolated_alternation_marked(out: &mut String, alts: &[String]) {
        let mark_start = out.len();
        Self::push_regex_interpolated_alternation(out, alts);
        out.insert(mark_start, Self::NON_DECLARATIVE_INTERP_MARK);
        out.push(Self::NON_DECLARATIVE_INTERP_MARK);
    }

    /// Split a regex pattern on top-level `|` or `||` alternation operators.
    /// Respects grouping: `(...)`, `[...]`, `{...}`, `<...>` and escapes.
    pub(crate) fn split_top_level_alternation(pattern: &str) -> (Vec<String>, bool) {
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
    pub(crate) fn split_top_level_conjunction(pattern: &str) -> Vec<String> {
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

    pub(crate) fn has_unquoted_ltm_separator(pattern: &str) -> bool {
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
pub(crate) fn consume_code_assertion_verbatim(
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
