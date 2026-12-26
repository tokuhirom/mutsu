use super::*;
use crate::ast::Expr;
use crate::parser::expr::expression;
use crate::parser::parse_result::PError;

use super::helpers::literal_str;
/// Assemble interpolation parts into a final expression.
pub fn finalize_interpolation(parts: Vec<Expr>, current: String) -> Expr {
    if parts.is_empty() {
        Expr::Literal(literal_str(current))
    } else {
        let mut parts = parts;
        if !current.is_empty() {
            parts.push(Expr::Literal(literal_str(current)));
        }
        if parts.len() == 1
            && matches!(&parts[0], Expr::Literal(v) if matches!(v.view(), crate::ast::LitView::Str(_)))
        {
            return parts.into_iter().next().unwrap();
        }
        Expr::StringInterpolation(parts)
    }
}

/// Interpolate variables in string content (used by qq// etc.)
pub fn interpolate_string_content(content: &str) -> Result<Expr, PError> {
    interpolate_string_content_with_modes(content, true, false)
}

pub fn interpolate_string_content_with_modes(
    content: &str,
    interpolate_vars: bool,
    interpolate_closures: bool,
) -> Result<Expr, PError> {
    let mut parts: Vec<Expr> = Vec::new();
    let mut current = String::new();
    let mut rest = content;

    while !rest.is_empty() {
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
            match process_escape_sequence(rest, &mut current, &[]) {
                Ok(Some((r, needs_continue))) => {
                    rest = r;
                    if needs_continue {
                        continue;
                    }
                }
                Err(error) => return Err(error),
                Ok(None) => {
                    let escaped = rest.chars().nth(1).map_or(1, |c| 1 + c.len_utf8());
                    current.push_str(&rest[..escaped]);
                    rest = &rest[escaped..];
                }
            }
            continue;
        }
        if interpolate_closures
            && rest.starts_with('{')
            && let Some((after, inner)) = parse_braced_interpolation(rest)
        {
            let expr = parse_closure_part(inner.trim())?;
            if !current.is_empty() {
                parts.push(Expr::Literal(literal_str(std::mem::take(&mut current))));
            }
            parts.push(expr);
            rest = after;
            continue;
        }
        if interpolate_vars && let Some(r) = interpolate_var(rest, &mut parts, &mut current)? {
            rest = r;
            continue;
        }
        let ch = rest.chars().next().unwrap();
        current.push(ch);
        rest = &rest[ch.len_utf8()..];
    }

    Ok(finalize_interpolation(parts, current))
}

/// A `{ … }` closure part of a `qq`-interpolated body (a heredoc, `qq{…}`, a
/// `qq:to`, an `s///` replacement): the same scope-isolated `DoStmt(Block(…))`
/// the `"…"` parser builds, so it is its own Raku call frame (`callframe(0)`
/// in it is the `Block`) and its placeholders belong to it. A body that does
/// not parse is the compile error of the quote. It has no position: `inner` may
/// be a copy (an unescaped or dedented body).
pub(in crate::parser::primary) fn parse_closure_part(inner: &str) -> Result<Expr, PError> {
    parse_interpolation_block(inner).map_err(|mut error| {
        error.remaining_len = None;
        error
    })
}

/// Parse the body of a `"…{ … }…"` interpolation block into the scope-isolated
/// `DoStmt(Block(…))` the double-quote parser wraps it in.
///
/// The block is its own block, so a bare `$` in it is a `state` of that block and its
/// implicit declaration belongs inside the returned statement list, not hoisted
/// into the enclosing routine.
pub(in crate::parser::primary) fn parse_interpolation_block(
    block_src: &str,
) -> Result<Expr, PError> {
    crate::parser::stmt::simple::push_scope();
    let stmts = parse_interpolation_block_stmts(block_src);
    crate::parser::stmt::simple::pop_scope();
    stmts.map(|stmts| Expr::DoStmt(Box::new(crate::ast::Stmt::Block(stmts))))
}

/// [`parse_interpolation_block`]'s body, with the block's scope already pushed.
fn parse_interpolation_block_stmts(block_src: &str) -> Result<Vec<crate::ast::Stmt>, PError> {
    let listed = match crate::parser::stmt::stmt_list_pub(block_src) {
        Ok((sr, stmts)) if sr.trim().is_empty() => Ok(stmts),
        Ok((sr, _)) => Err(PError::expected_at("statement", sr)),
        Err(error) if error.is_fatal() => return Err(error),
        Err(error) => Err(error),
    };
    let mut stmts = match listed {
        Ok(stmts) => stmts,
        Err(failure) => match expression(block_src) {
            Ok((expr_rest, expr)) if expr_rest.trim().is_empty() => {
                vec![crate::ast::Stmt::Expr(expr)]
            }
            Err(error) if error.is_fatal() => return Err(error),
            _ => return Err(crate::parser::refused_part(block_src, failure)),
        },
    };
    crate::parser::stmt::simple::prepend_anon_state_decls(&mut stmts);
    Ok(stmts)
}

/// The byte offset in `rest` (which starts at the `{` of a `"…{ … }…"`
/// closure) of the `}` that closes the closure, found by parsing its body in
/// place as rakudo does. The double-quote parser's brace counter skips quoted
/// text, so a quote character that opens no string there (`<'>`, a word list
/// of one apostrophe) makes it miss the closer; this parse does not. `None`
/// when the body does not parse up to a `}`.
// Cost: O(n), n = the length of the closure body (a trial parse).
pub(in crate::parser::primary) fn closure_end_in_place(rest: &str) -> Option<usize> {
    let body = rest.strip_prefix('{')?;
    crate::parser::stmt::simple::push_scope();
    let parsed = crate::parser::stmt::stmt_list_pub(body);
    crate::parser::stmt::simple::pop_scope();
    let (after, _) = parsed.ok()?;
    let after = after.trim_start();
    after.starts_with('}').then(|| rest.len() - after.len())
}

/// The `{ … }` closure `input` starts with: the text after it and its body.
// Cost: O(n), n = length of `input` up to the closure's end; O(length of
// `input`) when the closure holds a quote, a regex or a comment.
pub fn parse_braced_interpolation(input: &str) -> Option<(&str, &str)> {
    if !input.starts_with('{') {
        return None;
    }
    let split = |close: usize| (&input[close + 1..], &input[1..close]);
    let mut depth = 0usize;
    let mut plain = true;
    for (idx, ch) in input.char_indices() {
        match ch {
            '{' => depth += 1,
            '}' => {
                depth -= 1;
                if depth == 0 && plain {
                    return Some(split(idx));
                }
                if depth == 0 {
                    // A brace inside a quote, a comment or a regex of the
                    // closure is text (`qq[{ '}' }]`), so read it as code.
                    let chars: Vec<char> = input[1..].chars().collect();
                    let close = crate::regex_code_nested::code_block_body_len(&chars)
                        .map_or(idx, |len| {
                            1 + chars[..len].iter().map(|c| c.len_utf8()).sum::<usize>()
                        });
                    return Some(split(close));
                }
            }
            '\'' | '"' | '/' | '#' | '‘' | '“' | '„' | '‚' | '’' | '”' | '｢' | '\\' =>
            {
                plain = false;
            }
            _ => {}
        }
    }
    None
}

/// Try to consume an embedded `\qqw[...]` or `\qw[...]` quote-words escape at
/// the start of `rest`. `\qqw` interpolates the body first, `\qw` keeps it
/// literal; both then split on whitespace into a word list, which joins with
/// single spaces in string context (matching raku). Returns the remainder and
/// the word-list expression, or `None` when the marker does not match.
pub fn try_embedded_qw(rest: &str) -> Result<Option<(&str, Expr)>, PError> {
    for &(marker, interpolate) in &[("\\qqw", true), ("\\qw", false)] {
        let Some(after_marker) = rest.strip_prefix(marker) else {
            continue;
        };
        let Some(open) = after_marker.chars().next() else {
            continue;
        };
        if open.is_alphanumeric() || open.is_whitespace() || open == '(' {
            continue;
        }
        let parsed = if let Some(close) = unicode_bracket_close(open) {
            read_bracketed(after_marker, open, close, true).ok()
        } else {
            let body = &after_marker[open.len_utf8()..];
            body.find(open)
                .map(|end| (&body[end + open.len_utf8()..], &body[..end]))
        };
        let Some((after, inner)) = parsed else {
            return Ok(None);
        };
        let base = if interpolate {
            interpolate_string_content(inner)?
        } else {
            Expr::Literal(literal_str(inner.to_string()))
        };
        let words = Expr::MethodCall {
            target: Box::new(base),
            name: crate::symbol::Symbol::intern("words"),
            args: vec![],
            modifier: None,
            quoted: false,
            sugar: false,
        };
        return Ok(Some((after, words)));
    }
    Ok(None)
}

pub fn parse_single_quote_qq(content: &str) -> Result<Expr, PError> {
    let mut parts: Vec<Expr> = Vec::new();
    let mut current = String::new();
    let mut rest = content;

    while !rest.is_empty() {
        // The whole `\q`/`\qq`/`\qw`/`\qqw` family goes through the one shared
        // implementation (see `quote_adverbs::process_q_escape`); this walk used
        // to carry its own partial copy that knew `\qq` and `\qw` but not `\q`.
        if let Some(r) =
            crate::parser::primary::quote_adverbs::process_q_escape(rest, &mut parts, &mut current)?
        {
            rest = r;
            continue;
        }

        if let Some(after_backslash) = rest.strip_prefix('\\')
            && let Some(next) = after_backslash.chars().next()
        {
            if next == '\'' || next == '\\' {
                current.push(next);
            } else {
                current.push('\\');
                current.push(next);
            }
            rest = &after_backslash[next.len_utf8()..];
            continue;
        }

        let ch = rest.chars().next().unwrap();
        current.push(ch);
        rest = &rest[ch.len_utf8()..];
    }

    Ok(finalize_interpolation(parts, current))
}
