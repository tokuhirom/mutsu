//! Delimiter scanning: scan_to_delim and its inner implementation.
//!
//! The main scan lives in `inner`; helpers here handle embedded code, character
//! classes, declarations, and replacement text.

fn is_regex_quote_open(ch: char) -> bool {
    crate::regex_qq_atoms::quote_closer(ch).is_some()
}

fn is_regex_quote_terminator(open: char, ch: char) -> bool {
    crate::regex_qq_atoms::quote_closes(open, ch)
}

/// Does `$` immediately followed by `c` spell a Raku special variable? Only
/// `$/` (the match) and `$!` (the error) qualify: a substitution delimiter is
/// always a non-word character, so the word-named specials (`$_`, `$0`) can
/// never arise this way, and no other punctuation delimiter names a variable —
/// Rakudo diagnoses `s,a,$,,` as "Non-variable $ must be backslashed".
fn is_special_var_char(c: char) -> bool {
    matches!(c, '/' | '!')
}

/// Scan `input` for content delimited by `close_ch`, handling backslash escapes,
/// single-quoted strings, and paired-delimiter nesting.
/// Returns `(content, rest_after_close)` or None.
/// The closing delimiter of a quote-like regex construct (`rx`, `m`, `s`,
/// `tr`) opened by `open`, and whether the pair nests. Every Unicode bracket
/// pair Raku quotes with is a nesting pair (`rx«…»`, `m「…」`, `s‹…›`); any
/// other character closes itself.
// Cost: O(1).
pub(in crate::parser) fn regex_delim_close(open: char) -> (char, bool) {
    match crate::parser::primary::string::unicode_bracket_close_pub(open) {
        Some(close) => (close, true),
        None => (open, false),
    }
}

pub(in crate::parser) fn scan_to_delim(
    input: &str,
    open_ch: char,
    close_ch: char,
    is_paired: bool,
) -> Option<(&str, &str)> {
    scan_to_delim_inner(input, open_ch, close_ch, is_paired, false)
}

/// Scan the *replacement* half of a substitution (`s/pat/REPL/`).
///
/// The replacement is a qq-like string, NOT a regex, so the regex-specific
/// constructs that `scan_to_delim` recognizes — character classes `<[...]>`,
/// `<...>` assertions, `<<`/`>>` word boundaries, `#` comments, and bare
/// single/double-quoted atoms — are all literal text here. Only these affect
/// where the closing delimiter is found:
/// - `\` escapes the next char,
/// - `{...}` interpolated closures skip a balanced (string-aware) brace block,
/// - `$(...)`/`@(...)` interpolation skips a balanced paren block,
/// - for paired delimiters, a nested open delimiter raises the depth.
///
/// Without this, `s:g/ '[' /<[/` (replacement is the literal text `<[`) would
/// have `scan_to_delim` treat `<[` as the start of a `<[...]>` character class
/// and scan past the closing `/`, breaking the whole expression.
pub(in crate::parser) fn scan_to_delim_replacement(
    input: &str,
    open_ch: char,
    close_ch: char,
    is_paired: bool,
) -> Option<(&str, &str)> {
    let mut depth = 1u32;
    let mut chars = input.char_indices();
    while let Some((i, c)) = chars.next() {
        if c == close_ch {
            // Skip '.' when it's part of '..' (range operator).
            if close_ch == '.' && input[i + 1..].starts_with('.') {
                chars.next();
                continue;
            }
            depth -= 1;
            if depth == 0 {
                return Some((&input[..i], &input[i + c.len_utf8()..]));
            }
        } else if is_paired && c == open_ch {
            depth += 1;
        } else if c == '{' {
            // Interpolated closure `{ ... }`: skip a balanced brace block so a
            // delimiter char inside it (including inside a nested string) does
            // not end the replacement early (e.g. `s/x/{ "a/b" }/`). Only
            // reached when '{' is not itself the paired delimiter (that case is
            // handled by the depth bump above).
            skip_interp_block(&mut chars)?;
        } else if (c == '$' || c == '@') && input[i + c.len_utf8()..].starts_with('(') {
            // `$(...)` / `@(...)` interpolation: skip the balanced paren block.
            chars.next(); // consume '('
            let mut paren_depth = 1u32;
            loop {
                match chars.next() {
                    Some((_, '(')) => paren_depth += 1,
                    Some((_, ')')) => {
                        paren_depth -= 1;
                        if paren_depth == 0 {
                            break;
                        }
                    }
                    Some((_, '\\')) => {
                        chars.next();
                    }
                    Some(_) => {}
                    None => return None,
                }
            }
        } else if c == '$'
            && !is_paired
            && input[i + 1..].starts_with(close_ch)
            && is_special_var_char(close_ch)
        {
            // A `$` immediately followed by the close delimiter, where that
            // delimiter also spells a Raku special variable (`$/`, `$!`).
            //
            // In the REPLACEMENT half there is no competing reading: the
            // replacement is a `qq` quote, so a trailing `$` is not an anchor and
            // not a literal either — Rakudo rejects `s/a/x$/` outright with
            // "Malformed replacement part; couldn't find final /", and accepts
            // `s/(a)/[$/]/` and `s:g/<[ab]>/$//` because it lexes `$/` as a term
            // unconditionally. So consume the delimiter as part of the variable
            // rather than only when a `[`/`.`/`<` postfix follows it.
            //
            // A delimiter that does NOT spell a variable (`s,a,$,,`) keeps the
            // old behaviour of ending the replacement; Rakudo diagnoses that
            // separately as "Non-variable $ must be backslashed".
            chars.next(); // skip the delimiter char (it is part of the variable)
        } else if c == '\\' {
            chars.next();
        }
    }
    None
}

/// Does `rest` (the text right after a `:`) open an embedded regex
/// declaration `:my … ;` / `:our …` / `:constant …` / `:let …` / `:temp …`?
/// Mirrors the keyword set `regex_parse_ltm::leading_regex_decl_end` uses for
/// the same construct once the pattern text has already been extracted.
fn starts_regex_decl(rest: &str) -> bool {
    crate::regex_source_scan::regex_declarator(rest).is_some()
}

/// If `rest` (the text right after a `:`, i.e. starting at the declarator
/// keyword) opens the *block form* of an embedded regex declaration —
/// `my token NAME { … }` / `my rule NAME { … }` / `my regex NAME { … }` (and
/// the `our`/`constant`/`let`/`temp` equivalents) — return the BYTE length of
/// the prefix up to and including the body's opening `{`. This form declares
/// a lexically-scoped named sub-rule and is terminated by BODY's own closing
/// `}`, NOT by a `;` (`roast/S05-modifier/my.t`'s `:my token SIGN { <[+-]> }`
/// has no trailing `;` at all). Returns None for the scalar `$var = EXPR;`
/// form, which the caller scans for a terminating `;` instead.
fn block_form_decl_prefix_len(rest: &str) -> Option<usize> {
    let (kw_len, after_kw) = ["my ", "our ", "constant ", "let ", "temp "]
        .iter()
        .find_map(|kw| rest.strip_prefix(kw).map(|r| (kw.len(), r)))?;
    for rule_kw in ["token ", "rule ", "regex "] {
        let Some(after_rule_kw) = after_kw.strip_prefix(rule_kw) else {
            continue;
        };
        let name_len = after_rule_kw
            .find(|c: char| !(c.is_alphanumeric() || c == '_' || c == '-'))
            .unwrap_or(after_rule_kw.len());
        if name_len == 0 {
            continue;
        }
        let after_name = &after_rule_kw[name_len..];
        let ws_len = after_name.len() - after_name.trim_start().len();
        let after_ws = &after_name[ws_len..];
        if after_ws.starts_with('{') {
            return Some(kw_len + rule_kw.len() + name_len + ws_len + 1);
        }
    }
    None
}

/// Skip an embedded regex declaration clause, having already consumed the
/// leading `:`. `rest` is the same text the dispatch site used to recognize
/// the clause (`&input[i + 1..]`, i.e. `chars`'s remaining text) — a cheap
/// zero-copy peek used only to classify the clause's shape; `chars` is
/// advanced to do the actual skipping.
///
/// Two shapes exist:
///  - **scalar form** — `:my $c = $/;` / `:our …;` / `:constant …;` /
///    `:let …;` / `:temp …;` — the RHS is Main-slang code, not regex text, so
///    the regex-specific delimiter rules do not apply inside it: in
///    particular a bare `/` (the enclosing regex's own delimiter, e.g. from
///    `$/`) must NOT end the regex early. Only backslash escapes, quoted
///    strings, and balanced `()`/`[]`/`{}` nesting matter; the clause ends at
///    the first unescaped, unnested `;`. Mirrors
///    `regex_parse_ltm::leading_regex_decl_end`, which does the same depth
///    tracking for the already-extracted pattern text.
///  - **block form** — `:my token NAME { … }` (see
///    `block_form_decl_prefix_len`) — ends at BODY's own closing `}`.
///
/// Returns None if the clause never terminates.
fn skip_regex_decl_clause(chars: &mut std::str::CharIndices<'_>, rest: &str) -> Option<()> {
    if let Some(byte_len) = block_form_decl_prefix_len(rest) {
        let char_count = rest[..byte_len].chars().count();
        for _ in 0..char_count {
            chars.next()?;
        }
        return skip_interp_block(chars);
    }
    let mut paren = 0i32;
    let mut bracket = 0i32;
    let mut brace = 0i32;
    while let Some((_, c)) = chars.next() {
        match c {
            '\\' => {
                chars.next();
            }
            '\'' | '"' => {
                let quote = c;
                loop {
                    match chars.next() {
                        Some((_, '\\')) => {
                            chars.next();
                        }
                        Some((_, c2)) if c2 == quote => break,
                        Some(_) => {}
                        None => return None,
                    }
                }
            }
            '(' => paren += 1,
            ')' => paren -= 1,
            '[' => bracket += 1,
            ']' => bracket -= 1,
            // A block's comments and strings are its own.
            '{' => skip_interp_block(chars)?,
            '#' if !chars.as_str().starts_with(['`', '|', '=']) => {
                chars.find(|(_, c)| *c == '\n')?;
            }
            '}' => brace -= 1,
            ';' if paren == 0 && bracket == 0 && brace == 0 => return Some(()),
            _ => {}
        }
    }
    None
}

/// Skip a balanced `{ ... }` block, having already consumed the opening `{`.
/// String literals inside are skipped whole so a `}` within a string does not
/// close the block early. Returns None if the braces never balance.
fn skip_interp_block(chars: &mut std::str::CharIndices<'_>) -> Option<()> {
    let mut brace_depth = 1u32;
    // The last non-whitespace code character, to tell a `/` that opens a
    // nested regex literal (term position: after `~~`, `(`, `,`, ...) from a
    // division or the `$/` variable.
    let mut prev_sig: Option<char> = Some('{');
    let mut prev: Option<char> = None;
    // The block's code so far, for the word-before-`/` tests that
    // `regex_code_nested::code_block_body_len` also applies: `make rx/.*?/`,
    // `return /x/` (IO::Glob). O(block length).
    let mut seen: Vec<char> = Vec::new();
    while let Some((_, ch)) = chars.next() {
        let before = prev.replace(ch);
        if ch == '/'
            && (prev_sig.is_some_and(crate::regex_code_nested::slash_opens_regex_after)
                || crate::regex_code_nested::follows_term_listop(&seen, seen.len())
                || crate::regex_code_nested::follows_regex_quote_word(&seen, seen.len()))
        {
            // A nested regex literal (`<!{ $s ~~ / <["']> $/ }>`): its quote
            // characters are regex text, not string openers. Skip it with the
            // regex-aware scanner.
            let rest = chars.as_str();
            let (_, after) = scan_to_delim_inner(rest, '/', '/', false, false)?;
            let target = chars.offset() + (rest.len() - after.len());
            while chars.offset() < target && chars.next().is_some() {}
            prev_sig = Some('/');
            seen.push('/');
            continue;
        }
        seen.push(ch);
        if !ch.is_whitespace() {
            prev_sig = Some(ch);
        }
        match ch {
            // `q["]`, `qq{…}`: a quote whose text is literal (#21791).
            'q' | 'Q'
                if !before.is_some_and(crate::regex_code_nested::continues_name)
                    && skip_q_construct(chars, ch, &mut seen) =>
            {
                prev_sig = seen.last().copied();
                prev = prev_sig;
            }
            '{' => brace_depth += 1,
            '}' => {
                brace_depth -= 1;
                if brace_depth == 0 {
                    return Some(());
                }
            }
            // An embedded comment (`#`( c )`, #22962) ends at its closing
            // bracket, not at the end of the line.
            '#' if chars.as_str().starts_with('`')
                && chars
                    .as_str()
                    .chars()
                    .nth(1)
                    .is_some_and(|open| embedded_comment_closer(open).is_some()) =>
            {
                chars.next();
                let (_, open) = chars.next()?;
                let close = embedded_comment_closer(open)?;
                let mut depth = 1u32;
                while depth > 0 {
                    let (_, c2) = chars.next()?;
                    if c2 == open {
                        depth += 1;
                    } else if c2 == close {
                        depth -= 1;
                    }
                }
            }
            '#' => {
                // Code assertions use Main-slang comments. Skip the rest of
                // the line before looking for quotes or braces: an apostrophe
                // in a comment such as "it's valid" must not open a string,
                // and a brace in the comment must not change the depth.
                for (_, c2) in chars.by_ref() {
                    if c2 == '\n' {
                        break;
                    }
                }
            }
            '\\' => {
                chars.next();
            }
            // An apostrophe inside an identifier (`don't`, allowed between
            // two letters) opens no string (#13928).
            '\'' if before.is_some_and(char::is_alphanumeric)
                && chars
                    .clone()
                    .next()
                    .is_some_and(|(_, next)| next.is_alphabetic()) => {}
            '\'' | '"' => {
                let quote = ch;
                loop {
                    match chars.next() {
                        Some((_, '\\')) => {
                            chars.next();
                        }
                        Some((_, c2)) if c2 == quote => break,
                        Some(_) => {}
                        None => return None,
                    }
                }
            }
            // A curly-quoted string (`“}”`, `‘a’`) holds no brace either.
            open if !open.is_ascii() && crate::regex_qq_atoms::quote_closer(open).is_some() => {
                loop {
                    match chars.next() {
                        Some((_, '\\')) => {
                            chars.next();
                        }
                        Some((_, c2)) if crate::regex_qq_atoms::quote_closes(open, c2) => break,
                        Some(_) => {}
                        None => return None,
                    }
                }
            }
            _ => {}
        }
    }
    None
}

/// Having read the `q`/`Q` at `first`, skip the rest of a quote with a
/// bracketing delimiter (`q["]`, `qq:x{…}`) and return `true`; leave `chars`
/// untouched and return `false` when no such quote starts here. The skipped
/// characters are appended to `seen`. The same recognizer as
/// [`crate::regex_code_nested::q_construct_end`].
// Cost: O(n), n = quoted source length.
fn skip_q_construct(
    chars: &mut std::str::CharIndices<'_>,
    first: char,
    seen: &mut Vec<char>,
) -> bool {
    let rest = chars.as_str();
    // The prefix (`q`, `qq`, `qw`, adverbs) is short: look at a bounded window
    // first, so a plain `q` in a name costs O(1).
    let probe: Vec<char> = std::iter::once(first)
        .chain(rest.chars().take(32))
        .collect();
    let Some(prefix_end) = crate::regex_code_nested::q_construct_open(&probe, 0) else {
        return false;
    };
    let src: Vec<char> = std::iter::once(first).chain(rest.chars()).collect();
    let Some(end) = crate::regex_code_nested::q_construct_end(&src, 0) else {
        return false;
    };
    debug_assert!(prefix_end < end);
    for _ in 1..end {
        if let Some((_, c)) = chars.next() {
            seen.push(c);
        }
    }
    true
}

/// Like `scan_to_delim` but for the *pattern* half of a substitution
/// (`s/pattern/replacement/`). There the closing delimiter is a mandatory
/// separator, so a trailing `$` is always the end-of-string anchor — never the
/// `$/` match variable. Disables the `$/` disambiguation heuristic that
/// `scan_to_delim` applies for match regexes, which otherwise swallows the
/// separator in `s/foo$/.bar/` (a `$` anchor followed by a replacement starting
/// with `.`/`[`/`<`).
pub(in crate::parser) fn scan_to_delim_subst_pattern(
    input: &str,
    open_ch: char,
    close_ch: char,
    is_paired: bool,
) -> Option<(&str, &str)> {
    scan_to_delim_inner(input, open_ch, close_ch, is_paired, true)
}

/// Skip a character-class body (`<[...]>`, `<-[...]>`, `<+[...]>`, `<![...]>`,
/// including compound classes like `<-[...]+[...]>`). The iterator must be
/// positioned just after the leading `<`. Consumes through the class's closing
/// `>`. Class content is literal — quote characters and brackets inside it
/// must not affect any outer quote/bracket state. Inside each `[...]`, an
/// unescaped `[` is a literal character (only `\]` escapes `]`).
fn skip_char_class(chars: &mut std::str::CharIndices<'_>) -> Option<()> {
    // Advance past any prefix chars before '['
    loop {
        if let Some((_, ch)) = chars.next() {
            if ch == '[' {
                break;
            }
        } else {
            return None;
        }
    }
    // Scan bracket groups sequentially. After ']', check for compound class
    // operators (+[, -[) or the closing '>'.
    'char_class: loop {
        // Scan inside a [...] group until unescaped ']'
        loop {
            match chars.next() {
                Some((_, '\\')) => {
                    // Skip the escaped char — and a bracketed codepoint escape
                    // whole (`\x[10FFFF]`, `\c[QUOTATION MARK]`), whose `]` does
                    // not end the group (Grammar::Modelica).
                    if let Some((_, 'x' | 'X' | 'o' | 'O' | 'c' | 'C')) = chars.next()
                        && let Some((_, '[')) = chars.clone().next()
                    {
                        for (_, c) in chars.by_ref() {
                            if c == ']' {
                                break;
                            }
                        }
                    }
                }
                Some((_, ']')) => {
                    break; // end of this bracket group
                }
                Some(_) => {}
                None => return None,
            }
        }
        // After ']', check for compound class or closing '>'.
        // Whitespace may separate the ']' from a compound continuation
        // (`+[`, `-[`) or the closing '>' — Raku permits `<[x] + [y]>`.
        'between_items: loop {
            let saved = chars.clone();
            let mut probe = chars.clone();
            while matches!(probe.clone().next(), Some((_, c)) if c.is_whitespace()) {
                probe.next();
            }
            match probe.next() {
                Some((_, '>')) => {
                    *chars = probe;
                    break; // done
                }
                Some((_, '+' | '-')) => {
                    // Whitespace may also separate the `+`/`-` from its `[`
                    // (`<[x] + [y]>`).
                    while matches!(probe.clone().next(), Some((_, c)) if c.is_whitespace()) {
                        probe.next();
                    }
                    if let Some((_, '[')) = probe.clone().next() {
                        probe.next();
                        *chars = probe;
                        continue 'char_class;
                    }
                    // A named item between groups (`<+[x] -digit +[/]>`,
                    // `<+[\D] -punct +[./]>`, TXN::Parser): skip it and keep
                    // scanning, so a later group's literal `/` is not the end of
                    // the regex.
                    if skip_named_class_item(&mut probe) {
                        *chars = probe;
                        continue 'between_items;
                    }
                    // Not a compound group; try consuming '>'
                    *chars = saved;
                    if let Some((_, '>')) = chars.next() {
                        break;
                    }
                    break;
                }
                Some((_, '[')) => {
                    *chars = probe;
                    continue 'char_class;
                }
                _ => {
                    *chars = saved;
                    if let Some((_, '>')) = chars.next() {
                        break;
                    }
                    break;
                }
            }
        }
        break;
    }
    Some(())
}

/// Skip one named item of a combined character class (`digit`, `:L`,
/// `:!Script<Latin>`, `:Block(｢Basic Latin｣)`) right after its `+`/`-`.
/// Returns false, consuming nothing, when no name starts there.
fn skip_named_class_item(chars: &mut std::str::CharIndices<'_>) -> bool {
    let mut probe = chars.clone();
    if let Some((_, ':')) = probe.clone().next() {
        probe.next();
        if let Some((_, '!')) = probe.clone().next() {
            probe.next();
        }
    }
    if !matches!(probe.clone().next(), Some((_, c)) if c.is_alphabetic() || c == '_') {
        return false;
    }
    while let Some((_, c)) = probe.clone().next() {
        match c {
            c if c.is_alphanumeric() || c == '_' => {
                probe.next();
            }
            // A kebab-case hyphen sits between two word characters; any other
            // `-` is the next set operator.
            '-' if {
                let mut after = probe.clone();
                after.next();
                after
                    .next()
                    .is_some_and(|(_, n)| n.is_alphanumeric() || n == '_')
            } =>
            {
                probe.next();
            }
            '(' | '<' => {
                let close = if c == '(' { ')' } else { '>' };
                probe.next();
                let mut depth = 1u32;
                loop {
                    match probe.next() {
                        Some((_, ch)) if ch == c => depth += 1,
                        Some((_, ch)) if ch == close => {
                            depth -= 1;
                            if depth == 0 {
                                break;
                            }
                        }
                        Some(_) => {}
                        None => return false,
                    }
                }
                break;
            }
            _ => break,
        }
    }
    *chars = probe;
    true
}

/// Does `rest` (the text just after a `<`) open a character class?
fn starts_char_class(rest: &str) -> bool {
    rest.starts_with('[')
        || rest.starts_with("-[")
        || rest.starts_with("+[")
        || rest.starts_with("![")
        || rest.starts_with("?[")
}

/// Skip a slash-delimited regex inside Main-slang code. Character classes
/// contain literal quote characters, so code's quote scanner cannot do this.
fn skip_nested_slash_regex(chars: &mut std::str::CharIndices<'_>) -> Option<()> {
    while let Some((_, ch)) = chars.next() {
        match ch {
            '/' => return Some(()),
            '\\' => {
                chars.next()?;
            }
            '<' if starts_char_class(chars.as_str()) => skip_char_class(chars)?,
            q if is_regex_quote_open(q) => loop {
                match chars.next() {
                    Some((_, '\\')) if q != '\u{FF62}' => {
                        chars.next()?;
                    }
                    Some((_, end)) if is_regex_quote_terminator(q, end) => break,
                    Some(_) => {}
                    None => return None,
                }
            },
            _ => {}
        }
    }
    None
}

mod inner;

use inner::scan_to_delim_inner;

/// The closing bracket of an embedded comment opened with `#`` and `open`.
// Cost: O(1).
fn embedded_comment_closer(open: char) -> Option<char> {
    match open {
        '(' => Some(')'),
        '[' => Some(']'),
        '{' => Some('}'),
        '<' => Some('>'),
        '\u{AB}' => Some('\u{BB}'),
        _ => None,
    }
}
