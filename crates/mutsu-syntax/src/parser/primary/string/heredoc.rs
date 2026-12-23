use super::*;
use crate::ast::{Expr, spelled::Spelling};
use crate::parser::parse_result::{PError, PResult};
use crate::symbol::Symbol;

use super::helpers::literal_str;
/// Find the newline that ends the *logical* source line starting at `r`.
///
/// A heredoc body begins after the line on which the heredoc was introduced, but a
/// newline that a string literal or a comment has already swallowed does not end that
/// line. `q:to/END/, "a\nb";` therefore keeps its body below the `b";` line, not below
/// the `a` line. Returns the byte offset of the terminating newline.
fn logical_line_end(r: &str) -> Option<usize> {
    let bytes = r.as_bytes();
    let mut i = 0usize;
    while i < bytes.len() {
        match bytes[i] {
            b'\n' => return Some(i),
            // A comment runs to the end of the line, so the next newline ends the line.
            b'#' => return r[i..].find('\n').map(|nl| i + nl),
            q @ (b'"' | b'\'') => {
                // An apostrophe between word characters is part of an identifier
                // (`isn't-ok`), not the start of a string.
                let ident_tick = q == b'\''
                    && i > 0
                    && (bytes[i - 1].is_ascii_alphanumeric() || bytes[i - 1] == b'_')
                    && bytes.get(i + 1).is_some_and(|c| c.is_ascii_alphabetic());
                i += 1;
                if ident_tick {
                    continue;
                }
                while i < bytes.len() && bytes[i] != q {
                    // Skip the escaped character so `"\""` does not close early.
                    i += if bytes[i] == b'\\' { 2 } else { 1 };
                }
                i += 1;
            }
            _ => i += 1,
        }
    }
    None
}

pub fn parse_to_heredoc_delimiter(input: &str) -> PResult<'_, &'_ str> {
    // Raku allows optional whitespace — including a newline — before the
    // delimiter in q:to/qq:to forms, e.g. `q:to /END/;` and the form where the
    // quoted delimiter sits on the next line:
    //     say qq:to
    //     '====='
    //     body
    //     =====
    // The delimiter itself must still be a non-alphanumeric quote/bracket char
    // (a bareword after the whitespace is rejected below, matching rakudo's
    // "Alphanumeric character is not allowed as a delimiter").
    let input = input.trim_start();
    let open = input
        .chars()
        .next()
        .ok_or_else(|| PError::expected("heredoc delimiter"))?;
    if open.is_alphanumeric() || open.is_whitespace() {
        return Err(PError::expected("heredoc delimiter"));
    }

    if let Some(close) = unicode_bracket_close(open) {
        let repeated = count_repeated_bracket(input, open);
        if repeated > 1 {
            let (opener, closer) = (open.to_string(), close.to_string());
            return read_multi_bracketed(
                input,
                &opener.repeat(repeated),
                &closer.repeat(repeated),
                false,
                false,
            );
        }
        let (rest, delimiter) = read_bracketed(input, open, close, false)?;
        return Ok((rest, delimiter));
    }

    // Symmetric non-bracket delimiter such as /.../
    let body = &input[open.len_utf8()..];
    let end = body
        .find(open)
        .ok_or_else(|| PError::expected("closing heredoc delimiter"))?;
    let delimiter = &body[..end];
    let rest = &body[end + open.len_utf8()..];
    Ok((rest, delimiter))
}

/// The delimiter of a heredoc whose `:to`/`:heredoc` adverb ends right before
/// `input` (`<ERR>` → `ERR`), as [`parse_to_heredoc_delimiter`] reads it.
// Cost: O(n), n = bytes up to the closing delimiter.
pub fn heredoc_delimiter_after(input: &str) -> Option<String> {
    parse_to_heredoc_delimiter(input)
        .ok()
        .map(|(_, delimiter)| delimiter.to_string())
}

/// Parse heredoc with flags (supports :c, :w adverbs on heredoc).
pub fn parse_to_heredoc_with_flags<'a>(
    input: &'a str,
    flags: &crate::parser::primary::quote_adverbs::QuoteFlags,
    interpolate: bool,
) -> PResult<'a, Expr> {
    use crate::parser::primary::quote_adverbs::process_content_with_flags;

    let (r, delimiter) = parse_to_heredoc_delimiter(input)?;
    let (rest_of_line, heredoc_start) = if let Some(nl) = logical_line_end(r) {
        (&r[..nl], &r[nl + 1..])
    } else {
        return Err(heredoc_terminator_missing(delimiter));
    };
    // Find the terminator line
    let mut content_end = None;
    let mut terminator_end = None;
    let mut terminator_indent = 0usize;
    let mut search_pos = 0;
    while search_pos <= heredoc_start.len() {
        let line = &heredoc_start[search_pos..];
        let leading_ws_bytes: usize = line
            .chars()
            .take_while(|c| matches!(c, ' ' | '\t'))
            .map(char::len_utf8)
            .sum();
        let term_pos = search_pos + leading_ws_bytes;
        if heredoc_start[term_pos..].starts_with(delimiter) {
            let after_delim = &heredoc_start[term_pos + delimiter.len()..];
            // Blanks may follow the terminator on its line.
            let after_delim = match after_delim.trim_start_matches([' ', '\t']) {
                blank if blank.is_empty() || blank.starts_with(['\n', '\r']) => blank,
                _ => after_delim,
            };
            if after_delim.is_empty()
                || after_delim.starts_with('\n')
                || after_delim.starts_with('\r')
                || after_delim.starts_with(';')
            {
                content_end = Some(search_pos);
                terminator_end = Some(heredoc_start.len() - after_delim.len());
                terminator_indent = ws_column_width(line);
                break;
            }
        }
        if let Some(nl) = heredoc_start[search_pos..].find('\n') {
            search_pos += nl + 1;
        } else {
            break;
        }
    }
    if let Some(end) = content_end {
        let (content_end_pos, terminator_end_pos) = (end, terminator_end.expect("terminator end"));
        let content = &heredoc_start[..end];
        let content = if terminator_indent == 0 {
            content.to_string()
        } else {
            dedent_heredoc(content, terminator_indent)
        };
        let after_terminator = &heredoc_start[terminator_end.expect("terminator end")..];
        let after_terminator = after_terminator
            .strip_prefix('\n')
            .unwrap_or(after_terminator);

        // Process content based on flags
        //
        // A `}` remaining on the heredoc marker's own line (before the body/
        // terminator, spliced in below via `combined`) means an enclosing
        // block closes on that same line, ahead of this heredoc's terminator —
        // the one shape where a `my` local declared in that block can be out
        // of scope by the time Raku resolves the heredoc body. See the
        // `HeredocInterpolation` doc comment and `parser::outer_redecl::heredoc`.
        // Only an *unbalanced* `}` closes an enclosing block: the braces of a
        // subscript or a block opened on the same line (`... unless
        // %h{$k}{$v};`) close nothing.
        let closes_blocks = enclosing_blocks_closed(rest_of_line);
        let expr = if interpolate {
            // The body is read as a `qq` string when the unit compiles; its
            // unrecognized escapes are rejected with the unit's parse.
            if content.contains('\\') {
                crate::parser::primary::quote_adverbs::process_content_with_flags(
                    &content,
                    &crate::parser::primary::quote_adverbs::QuoteFlags::qq_double(),
                )?;
            }
            Expr::HeredocInterpolation(content, closes_blocks)
        } else if flags.has_interpolation() || flags.words || flags.backslash {
            // Use flags-based processing for heredoc with adverbs
            process_content_with_flags(&content, flags)?
        } else if flags.q_mode && content.contains("\\qq") {
            // `\qq[...]` re-enables interpolation inside a `q` heredoc. `Q` has
            // no escapes at all, so there the sequence is literal text.
            parse_single_quote_qq(&content)?
        } else if flags.q_mode {
            // q:heredoc processes \\ → \ (same as single-quoted strings)
            let processed = process_q_escapes(&content, '\0');
            Expr::Literal(literal_str(processed))
        } else {
            // `Q:to/.../` is verbatim: no interpolation, no escape processing.
            Expr::Literal(literal_str(content))
        };

        // Apply word splitting if :w
        let expr = if flags.words {
            if let Expr::Literal(lit) = &expr
                && let crate::ast::LitView::Str(s) = lit.view()
            {
                let words: Vec<Expr> = s
                    .split_whitespace()
                    .map(|w| Expr::Literal(literal_str(w.to_string())))
                    .collect();
                Expr::ArrayLiteral(words)
            } else {
                Expr::MethodCall {
                    target: Box::new(expr),
                    name: Symbol::intern("words"),
                    args: vec![],
                    modifier: None,
                    quoted: false,
                    sugar: false,
                }
            }
        } else {
            expr
        };

        // The terminator line as written (`    END\n`), for RakuAST's `stop`.
        // `:w` splits the text, which RakuAST keeps as a processor instead.
        let expr = if flags.words {
            expr
        } else {
            Expr::spelled(expr, || Spelling::Heredoc {
                stop: terminator_line(heredoc_start, content_end_pos, terminator_end_pos).into(),
                body: crate::parser::primary::source_span(
                    heredoc_start,
                    &heredoc_start[content_end_pos..],
                ),
            })
        };

        if rest_of_line.trim().is_empty() {
            return Ok((after_terminator, expr));
        }
        let decl_line = crate::parser::primary::current_line_number(rest_of_line);
        let heredoc_body_lines = heredoc_start[..terminator_end.expect("terminator end")]
            .matches('\n')
            .count() as i64;
        let rest_of_line_lines = rest_of_line.matches('\n').count() as i64;
        let after_term_line = decl_line + rest_of_line_lines + 1 + heredoc_body_lines + 1;
        let combined = format!("{}\n{}", rest_of_line, after_terminator);
        let leaked: &'static str = Box::leak(combined.into_boxed_str());
        crate::parser::primary::register_leaked_region_with_jump(
            leaked,
            rest_of_line.len() + 1,
            decl_line,
            after_term_line,
            rest_of_line,
            after_terminator,
        );
        return Ok((leaked, expr));
    }
    Err(heredoc_terminator_missing(delimiter))
}

/// rakudo's compile-time error for a heredoc whose terminator line never
/// comes (`q:to/END/` at the end of the source): `X::Comp::AdHoc` "Ending
/// delimiter END not found" (#19957). A backtrackable failure here let the
/// expression parser read `q:to` as a call of an undeclared routine.
// Cost: O(len(delimiter)).
fn heredoc_terminator_missing(delimiter: &str) -> PError {
    let message = format!("Ending delimiter {delimiter} not found");
    let exception = crate::ast::compile_error::CompileError::make_exception(
        "X::Comp::AdHoc",
        &[
            (
                "message",
                crate::ast::compile_error::ErrAttr::str(message.clone()),
            ),
            (
                "payload",
                crate::ast::compile_error::ErrAttr::str(message.clone()),
            ),
        ],
    );
    PError::fatal_with_exception(message, Box::new(exception))
}

/// The terminator line of a heredoc body, from its indentation through the
/// newline that ends it (none at the end of the source).
// Cost: O(1), the terminator line is a slice of the body.
fn terminator_line(body: &str, line_start: usize, delimiter_end: usize) -> &str {
    let end = match body[delimiter_end..].strip_prefix('\n') {
        Some(_) => delimiter_end + 1,
        None => delimiter_end,
    };
    &body[line_start..end]
}

/// Compute the visual column width of leading whitespace, treating tabs as
/// stops at every 8 columns.
pub fn ws_column_width(s: &str) -> usize {
    let mut col = 0usize;
    for ch in s.chars() {
        match ch {
            ' ' => col += 1,
            '\t' => col = (col / 8 + 1) * 8,
            _ => break,
        }
    }
    col
}

/// Dedent heredoc content by removing leading whitespace matching the terminator's
/// visual column width. Tabs are treated as stops at every 8 columns so that
/// mixed tab/space indentation is handled correctly.
pub fn dedent_heredoc(content: &str, terminator_indent_bytes: usize) -> String {
    // First, compute the terminator indent as a column width.
    // We receive the raw byte length of the terminator's leading whitespace,
    // so reconstruct the whitespace string to measure its column width.
    // However, the caller only passes byte length, so we need the actual
    // whitespace chars. Instead, accept the byte-based indent and re-derive
    // the column width from the terminator line.
    // Since we can't access the terminator line here, we use an alternative:
    // compute column width from the content's context.
    //
    // Actually, the cleanest approach: take column-based indent directly.
    // For now, we'll use the byte-based indent for the simple (spaces-only
    // or tabs-only) case and fall through to column-based for mixed.
    dedent_heredoc_by_columns(content, terminator_indent_bytes)
}

pub fn dedent_heredoc_by_columns(content: &str, target_cols: usize) -> String {
    let mut dedented = String::new();
    for segment in content.split_inclusive('\n') {
        let mut col = 0usize;
        let mut strip_pos = 0usize;
        for ch in segment.chars() {
            if col >= target_cols {
                break;
            }
            match ch {
                ' ' => {
                    col += 1;
                    strip_pos += 1;
                }
                '\t' => {
                    let next_col = (col / 8 + 1) * 8;
                    if next_col > target_cols {
                        // Tab overshoots the target — stop here without
                        // consuming it (the tab will remain in the output).
                        break;
                    }
                    col = next_col;
                    strip_pos += 1;
                }
                _ => break,
            }
        }
        dedented.push_str(&segment[strip_pos..]);
    }
    dedented
}

/// How many blocks open before the marker `rest` (the text after a heredoc
/// marker on its own line) closes: its `}` with no matching `{` earlier on the
/// line.
// Cost: O(n), n = `rest.len()`.
fn enclosing_blocks_closed(rest: &str) -> u32 {
    let mut depth = 0usize;
    let mut closed = 0u32;
    for c in rest.chars() {
        match c {
            '{' => depth += 1,
            '}' if depth == 0 => closed += 1,
            '}' => depth -= 1,
            _ => {}
        }
    }
    closed
}

#[cfg(test)]
mod enclosing_blocks_closed_tests {
    use super::enclosing_blocks_closed;

    #[test]
    fn only_an_unbalanced_brace_closes_a_block() {
        assert_eq!(enclosing_blocks_closed(" }"), 1);
        assert_eq!(enclosing_blocks_closed("; say 1 }"), 1);
        assert_eq!(enclosing_blocks_closed(")).throw unless %h{$a}{$b};"), 0);
        assert_eq!(enclosing_blocks_closed(" if %h{$a} }"), 1);
        assert_eq!(enclosing_blocks_closed(";"), 0);
        assert_eq!(enclosing_blocks_closed(" } }"), 2);
    }
}
