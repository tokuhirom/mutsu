use super::*;
use crate::ast::Expr;
use crate::parser::parse_result::{PError, PResult, parse_char};
use crate::token_kind::lookup_unicode_name_string;

use super::helpers::literal_str;
pub fn single_quoted_string(input: &str) -> PResult<'_, Expr> {
    let (input, _) = parse_char(input, '\'')?;
    let mut rest = input;
    let mut parts = Vec::new();
    let mut current = String::new();
    loop {
        if rest.is_empty() {
            crate::parser::unclosed::quote("single quotes", input);
            return Err(PError::expected("closing '"));
        }
        if let Some(after_quote) = rest.strip_prefix('\'') {
            // A quote followed by a combining mark forms a single grapheme cluster,
            // so it is string content, not a closing delimiter.
            if let Some(next_ch) = after_quote.chars().next()
                && unicode_normalization::char::is_combining_mark(next_ch)
            {
                // Keep the quote + combining mark(s) as content.
                current.push('\'');
                current.push(next_ch);
                rest = &after_quote[next_ch.len_utf8()..];
                // Skip any additional combining marks
                while let Some(ch) = rest.chars().next() {
                    if unicode_normalization::char::is_combining_mark(ch) {
                        current.push(ch);
                        rest = &rest[ch.len_utf8()..];
                    } else {
                        break;
                    }
                }
                continue;
            }
            return Ok((
                after_quote,
                super::interp_content::finalize_interpolation(parts, current),
            ));
        }
        if rest.starts_with("\\q")
            && let Some(after_q) = crate::parser::primary::quote_adverbs::process_q_escape(
                rest,
                &mut parts,
                &mut current,
            )?
        {
            rest = after_q;
            continue;
        }
        if rest.starts_with('\\') && rest.len() > 1 {
            // Skip backslash + next character (which may be multi-byte)
            let after_backslash = &rest[1..];
            let next_ch = after_backslash.chars().next().unwrap();
            if next_ch == '\'' || next_ch == '\\' {
                current.push(next_ch);
            } else {
                current.push('\\');
                current.push(next_ch);
            }
            rest = &after_backslash[next_ch.len_utf8()..];
        } else {
            let ch = rest.chars().next().unwrap();
            current.push(ch);
            rest = &rest[ch.len_utf8()..];
        }
    }
}

/// Parse smart single-quoted string literal (no interpolation).
/// Accepts \u{2018}...\u{2019}, \u{201A}...\u{2019}, \u{201A}...\u{2018}, \u{2019}...\u{2019}, \u{2019}...\u{2018}
pub fn smart_single_quoted_string(input: &str) -> PResult<'_, Expr> {
    let first = input
        .chars()
        .next()
        .ok_or_else(|| PError::expected("smart single quote"))?;
    // Determine the set of valid closing characters based on opener
    let closers: &[char] = match first {
        '\u{2018}' => &['\u{2019}'],
        '\u{201A}' => &['\u{2019}', '\u{2018}'],
        '\u{2019}' => &['\u{2019}', '\u{2018}'],
        _ => return Err(PError::expected("smart single quote")),
    };
    // Describe-by-adverb / goal text for an unterminated string, matching
    // Rakudo's X::Comp::FailGoal for these smart-quote forms.
    let (dba, goal): (&str, &str) = match first {
        '\u{201A}' => ("low curly single quotes", "<[\u{2019}\u{2018}]>"),
        // `\u{2018}`/`\u{2019}` both report as plain curly single quotes.
        _ => ("curly single quotes", "\"\u{2019}\""),
    };
    let nests = quote_pair_nests(first, closers);
    let input = &input[first.len_utf8()..];
    let mut rest = input;
    let start = input;
    let mut depth: usize = 0;
    loop {
        if rest.is_empty() {
            return Err(crate::parser::primary::container::fail_goal_error(
                dba,
                goal,
                crate::parser::primary::current_line_number(input),
                Some(rest),
            ));
        }
        let ch = rest.chars().next().unwrap();
        if closers.contains(&ch) {
            if depth == 0 {
                let content = &start[..start.len() - rest.len()];
                return Ok((
                    &rest[ch.len_utf8()..],
                    Expr::Literal(literal_str(content.to_string())),
                ));
            }
            depth -= 1;
        } else if nests && ch == first {
            depth += 1;
        }
        rest = &rest[ch.len_utf8()..];
    }
}

/// Whether a Unicode smart-quote pair nests, i.e. whether an inner occurrence of
/// the *opening* character raises the nesting depth instead of being literal
/// text. Raku's directional quote pairs (`“…”`, `„…”`, `‘…’`, `‚…’`) are
/// brackets and do nest — `“here: “no problem” at all!”` is one string, as
/// `raku-doc/doc/Language/unicode_entry.rakudoc` shows ("You can nest them!").
/// The reversed-direction spellings (`”…”`, `’…’`) open and close with the same
/// character, so like `/…/` they have no nesting to track and any occurrence of
/// that character closes the string.
fn quote_pair_nests(opener: char, closers: &[char]) -> bool {
    !closers.contains(&opener)
}

/// Parse corner bracket string literal: ｢...｣ (no interpolation, supports nesting)
pub fn corner_bracket_string(input: &str) -> PResult<'_, Expr> {
    let rest = input
        .strip_prefix('｢')
        .ok_or_else(|| PError::expected("corner bracket string"))?;
    let mut depth: usize = 1;
    let mut pos = 0;
    for (i, ch) in rest.char_indices() {
        if ch == '｢' {
            depth += 1;
        } else if ch == '｣' {
            depth -= 1;
            if depth == 0 {
                pos = i;
                break;
            }
        }
    }
    if depth == 0 {
        let content = &rest[..pos];
        let after = &rest[pos + '｣'.len_utf8()..];
        Ok((after, Expr::Literal(literal_str(content.to_string()))))
    } else {
        Err(crate::parser::primary::container::fail_goal_error(
            "corner quotes",
            "'｣'",
            crate::parser::primary::current_line_number(input),
            Some(&rest[rest.len()..]),
        ))
    }
}

/// Parse `\c[NAME, NAME, ...]` Unicode character name escape.
/// Returns the resulting string and the remaining input after the `]`.
/// `rest` should point right after `\c[`.
pub fn parse_backslash_c_bracket(rest: &str) -> Result<Option<(String, &str)>, String> {
    let Some(end) = rest.find(']') else {
        return Ok(None);
    };
    let names_str = &rest[..end];
    let full_name = names_str.trim();

    // First try the full content as a single name (handles emoji sequences)
    if !full_name.contains(',')
        && let Some(s) = lookup_unicode_name_string(full_name)
    {
        return Ok(Some((s, &rest[end + 1..])));
    }

    let mut result = String::new();
    for part in names_str.split(',') {
        let name = part.trim();
        if name.is_empty() {
            continue;
        }
        // Try as a Unicode character name, name alias or named sequence
        if let Some(s) = lookup_unicode_name_string(name) {
            result.push_str(&s);
        } else {
            // Try as hex codepoint (e.g. 0x0041)
            let hex = name.strip_prefix("0x").or_else(|| name.strip_prefix("0X"));
            if let Some(hex) = hex
                && let Ok(n) = u32::from_str_radix(hex, 16)
            {
                result.push(super::escape_codepoint::scalar(i64::from(n))?);
                continue;
            }
            // Try as decimal codepoint
            if let Ok(n) = name.parse::<u32>() {
                result.push(super::escape_codepoint::scalar(i64::from(n))?);
                continue;
            }
            // Unknown name - skip
            return Ok(None);
        }
    }
    Ok(Some((result, &rest[end + 1..])))
}

/// Parse a double-quoted string with interpolation support.
pub fn double_quoted_string(input: &str) -> PResult<'_, Expr> {
    let (input, _) = parse_char(input, '"')?;
    let mut parts: Vec<Expr> = Vec::new();
    let mut current = String::new();
    let mut rest = input;

    loop {
        if rest.is_empty() && crate::parser::primary::is_source_end(rest) {
            // The string runs to the end of the source: rakudo's
            // X::Comp::FailGoal "couldn't find final '\"'" (#19957), which
            // a REPL reads as incomplete input. A backtrackable failure here
            // let the statement parser report a generic Confused instead.
            return Err(crate::parser::primary::container::fail_goal_error(
                "double quotes",
                "'\"'",
                crate::parser::primary::current_line_number(input),
                Some(rest),
            ));
        }
        if rest.is_empty() {
            // The end of a fragment (an interpolation block's body sliced at
            // its `}`): the caller decides what the unclosed quote means.
            return Err(PError::expected("closing \""));
        }
        if rest.starts_with('"') {
            // A quote followed by a combining mark forms a single grapheme cluster,
            // so it is string content, not a closing delimiter.
            let after_quote = &rest[1..];
            if let Some(next_ch) = after_quote.chars().next()
                && unicode_normalization::char::is_combining_mark(next_ch)
            {
                current.push('"');
                current.push(next_ch);
                rest = &after_quote[next_ch.len_utf8()..];
                while let Some(ch) = rest.chars().next() {
                    if unicode_normalization::char::is_combining_mark(ch) {
                        current.push(ch);
                        rest = &rest[ch.len_utf8()..];
                    } else {
                        break;
                    }
                }
                continue;
            }
            rest = after_quote;
            break;
        }
        if rest.starts_with('\\') && rest.len() > 1 {
            // `\q[...]` / `\qq[...]` / `\qw[...]` re-quote their body into a
            // whole expression, so they run before the char-level handler.
            if let Some(r) = crate::parser::primary::quote_adverbs::process_q_escape(
                rest,
                &mut parts,
                &mut current,
            )? {
                rest = r;
                continue;
            }
            match process_escape_sequence(rest, &mut current, &['"', '{', '}']) {
                Ok(Some((r, needs_continue))) => {
                    rest = r;
                    if needs_continue {
                        continue;
                    }
                }
                Ok(None) => {
                    let c = rest[1..].chars().next().unwrap();
                    return Err(unrecognized_backslash_perror(c));
                }
                Err(msg) => {
                    return Err(PError::fatal(msg));
                }
            }
            continue;
        }
        if has_malformed_angle_interpolation(rest) {
            return Err(PError::expected("closing '>' in interpolated index"));
        }
        if let Some(r) = interpolate_var(rest, &mut parts, &mut current)? {
            rest = r;
            continue;
        }
        // Block interpolation: { expr }
        if rest.starts_with('{') {
            if !current.is_empty() {
                parts.push(Expr::Literal(literal_str(std::mem::take(&mut current))));
            }
            // Find matching close brace (tracking nesting). Braces inside a
            // quoted string within the block must NOT count — e.g.
            // `"{ $x.subst(/'{' .+? $/, '') }"` carries a literal `{` inside a
            // single-quoted string (here nested in a regex), and `"{ '}' }"`
            // a literal `}`. Skip over `'...'` and `"..."` (honoring `\`
            // escapes) so their braces don't unbalance the scan. `｢...｣`
            // (corner-bracket strings, e.g. `"{ ｢'｣ }"`) nest and never
            // escape, so they need their own counter — otherwise a `'`
            // inside one wrongly starts single-quote tracking and swallows
            // the block's closing `}`.
            let mut depth = 0;
            let mut end = 0;
            let mut in_quote: Option<char> = None;
            let mut escaped = false;
            let mut corner_depth: u32 = 0;
            for (i, c) in rest.char_indices() {
                if corner_depth > 0 {
                    match c {
                        '｢' => corner_depth += 1,
                        '｣' => corner_depth -= 1,
                        _ => {}
                    }
                    continue;
                }
                if let Some(q) = in_quote {
                    if escaped {
                        escaped = false;
                    } else if c == '\\' {
                        escaped = true;
                    } else if c == q {
                        in_quote = None;
                    }
                    continue;
                }
                match c {
                    '｢' => corner_depth = 1,
                    '\'' | '"' => in_quote = Some(c),
                    // Curly quotes are strings too (`"{ ‘a}’ }"`, #22962).
                    '‘' | '‚' => in_quote = Some('’'),
                    '“' | '„' => in_quote = Some('”'),
                    '{' => depth += 1,
                    '}' => {
                        depth -= 1;
                        if depth == 0 {
                            end = i;
                            break;
                        }
                    }
                    _ => {}
                }
            }
            if end == 0 {
                // The count lost the closer inside what it took for a quoted
                // string (`"{ <'> }"`): parse the closure in place instead.
                end = super::interp_content::closure_end_in_place(rest).unwrap_or(0);
            }
            if end > 0 {
                // The body of a heredoc the closure starts follows the line
                // the closure is on (`"{q:to/E/}"`), outside its braces.
                let pulled = crate::parser::stmt::class::token_heredoc::pull_closure_heredocs(
                    &rest[1..end],
                    &rest[end + 1..],
                );
                if let Some((code, tail)) = pulled
                    && let Ok(Some(block)) =
                        crate::parser::primary::string::parse_interpolation_block(Box::leak(
                            code.into_boxed_str(),
                        ))
                {
                    parts.push(block);
                    rest = tail;
                    continue;
                }
                let block_src = rest[1..end].trim();
                // DoStmt(Block) for scope isolation — block-local `my` doesn't
                // leak, and a bare `$` is a `state` of THIS block (see
                // `parse_interpolation_block`). An empty `{ }` is still a block
                // (rakudo: `Block`, and `Nil` in string context).
                let parsed = crate::parser::primary::string::parse_interpolation_block(block_src)
                    .map_err(|error| error.within(rest, block_src))?;
                if parsed.is_none() {
                    // The body did not parse as sliced at the brace that
                    // matched by count. rakudo parses the closure in place,
                    // so its first error is the one the unsliced text gives
                    // (`"a { inside string" }"`: "Two terms in a row" at the
                    // quote, #19957). Report that one when it is fatal.
                    if let Err(error) = crate::parser::stmt::stmt_list_pub(&rest[1..])
                        && error.is_fatal()
                    {
                        return Err(error);
                    }
                }
                if let Some(block) = parsed {
                    // Where the block is written: the statement its terms
                    // belong to in the RakuAST view.
                    crate::parser::term_origins::note(
                        &block,
                        crate::parser::primary::source_span(rest, &rest[end + 1..]),
                    );
                    parts.push(block);
                }
                rest = &rest[end + 1..];
                continue;
            }
            // A `{` with no matching `}` anywhere in the remaining source is an
            // unterminated closure interpolation: the closing `"` is swallowed by
            // the never-closed block, so the string is itself unterminated.
            // Matches rakudo's X::Comp::FailGoal ("couldn't find final '\"'").
            // Unless the closure's own text fails first: rakudo parses it in
            // place, so a quote right after a term inside it is "Two terms in
            // a row" before any string can swallow the closer (#19957).
            if let Err(error) = crate::parser::stmt::stmt_list_pub(&rest[1..])
                && error.is_fatal()
                && !error.to_string().contains("couldn't find final")
            {
                return Err(error);
            }
            return Err(crate::parser::primary::container::fail_goal_error(
                "double quotes",
                "'\"'",
                crate::parser::primary::current_line_number(input),
                Some(&rest[rest.len()..]),
            ));
        }
        // A `$` that reached here did not introduce a variable or `${...}`/
        // `{...}` interpolation, so it is a non-variable dollar and must be
        // backslashed (Raku: "Non-variable $ must be backslashed"). A `$`
        // immediately followed by another sigil (`$@arr`, `$$aref`, `$%hash`,
        // `$&code`) is a contextualizer prefix on the following sigil-variable,
        // not a bare dollar — leave it so the sigil-variable interpolates on
        // the next iteration.
        // `"$::('a')"`: a symbolic variable lookup interpolates (#22962).
        if rest.starts_with("$::(")
            && let Ok((after, expr)) = crate::parser::primary::primary(rest)
        {
            if !current.is_empty() {
                parts.push(Expr::Literal(literal_str(std::mem::take(&mut current))));
            }
            parts.push(expr);
            rest = after;
            continue;
        }
        if rest.starts_with('$') && !rest[1..].starts_with(['$', '@', '%', '&']) {
            return Err(non_variable_dollar_perror());
        }
        let ch = rest.chars().next().unwrap();
        current.push(ch);
        rest = &rest[ch.len_utf8()..];
    }

    Ok((rest, finalize_interpolation(parts, current)))
}

/// Parse a Unicode smart-quoted string with interpolation support.
/// Accepts \u{201C}...\u{201D}, \u{201E}...\u{201D}, \u{201E}...\u{201C},
/// \u{201D}...\u{201D}, \u{201D}...\u{201C}
pub fn smart_double_quoted_string(input: &str) -> PResult<'_, Expr> {
    let first = input
        .chars()
        .next()
        .ok_or_else(|| PError::expected("smart double quote"))?;
    let closers: &[char] = match first {
        '\u{201C}' => &['\u{201D}'],
        '\u{201E}' => &['\u{201D}', '\u{201C}'],
        '\u{201D}' => &['\u{201D}', '\u{201C}'],
        _ => return Err(PError::expected("smart double quote")),
    };
    // Describe-by-adverb / goal text for an unterminated string, matching
    // Rakudo's X::Comp::FailGoal for these smart-quote forms.
    let (dba, goal): (&str, &str) = match first {
        '\u{201E}' => ("low curly double quotes", "<[\u{201D}\u{201C}]>"),
        // `\u{201C}`/`\u{201D}` both report as plain curly double quotes.
        _ => ("curly double quotes", "'\u{201D}'"),
    };
    let nests = quote_pair_nests(first, closers);
    let input = &input[first.len_utf8()..];
    let mut parts: Vec<Expr> = Vec::new();
    let mut current = String::new();
    let mut rest = input;
    let mut depth: usize = 0;

    loop {
        if rest.is_empty() {
            return Err(crate::parser::primary::container::fail_goal_error(
                dba,
                goal,
                crate::parser::primary::current_line_number(input),
                Some(rest),
            ));
        }
        let next_ch = rest.chars().next().unwrap();
        if closers.contains(&next_ch) {
            rest = &rest[next_ch.len_utf8()..];
            if depth == 0 {
                break;
            }
            // A nested closer is literal text; only the one that brings the
            // depth back to zero ends the string.
            depth -= 1;
            current.push(next_ch);
            continue;
        }
        if nests && next_ch == first {
            depth += 1;
            current.push(next_ch);
            rest = &rest[next_ch.len_utf8()..];
            continue;
        }
        if rest.starts_with('\\') && rest.len() > 1 {
            if let Some(r) = crate::parser::primary::quote_adverbs::process_q_escape(
                rest,
                &mut parts,
                &mut current,
            )? {
                rest = r;
                continue;
            }
            match process_escape_sequence(rest, &mut current, &['\u{201D}', '{', '}']) {
                Ok(Some((r, needs_continue))) => {
                    rest = r;
                    if needs_continue {
                        continue;
                    }
                }
                Ok(None) => {
                    let c = rest[1..].chars().next().unwrap();
                    return Err(unrecognized_backslash_perror(c));
                }
                Err(msg) => {
                    return Err(PError::fatal(msg));
                }
            }
            continue;
        }
        if has_malformed_angle_interpolation(rest) {
            return Err(PError::expected("closing '>' in interpolated index"));
        }
        if let Some(r) = interpolate_var(rest, &mut parts, &mut current)? {
            rest = r;
            continue;
        }
        if rest.starts_with('{') {
            if !current.is_empty() {
                parts.push(Expr::Literal(literal_str(std::mem::take(&mut current))));
            }
            let mut depth = 0;
            let mut end = 0;
            for (i, c) in rest.char_indices() {
                match c {
                    '{' => depth += 1,
                    '}' => {
                        depth -= 1;
                        if depth == 0 {
                            end = i;
                            break;
                        }
                    }
                    _ => {}
                }
            }
            if end > 0 {
                // The body of a heredoc the closure starts follows the line
                // the closure is on (`"{q:to/E/}"`), outside its braces.
                let pulled = crate::parser::stmt::class::token_heredoc::pull_closure_heredocs(
                    &rest[1..end],
                    &rest[end + 1..],
                );
                if let Some((code, tail)) = pulled
                    && let Ok(Some(block)) =
                        crate::parser::primary::string::parse_interpolation_block(Box::leak(
                            code.into_boxed_str(),
                        ))
                {
                    parts.push(block);
                    rest = tail;
                    continue;
                }
                let block_src = rest[1..end].trim();
                // DoStmt(Block) for scope isolation — block-local `my` doesn't
                // leak, and a bare `$` is a `state` of THIS block (see
                // `parse_interpolation_block`). An empty `{ }` is still a block
                // (rakudo: `Block`, and `Nil` in string context).
                if let Some(block) =
                    crate::parser::primary::string::parse_interpolation_block(block_src)
                        .map_err(|error| error.within(rest, block_src))?
                {
                    // Where the block is written: the statement its terms
                    // belong to in the RakuAST view.
                    crate::parser::term_origins::note(
                        &block,
                        crate::parser::primary::source_span(rest, &rest[end + 1..]),
                    );
                    parts.push(block);
                }
                rest = &rest[end + 1..];
                continue;
            }
        }
        current.push(next_ch);
        rest = &rest[next_ch.len_utf8()..];
    }

    Ok((rest, finalize_interpolation(parts, current)))
}
