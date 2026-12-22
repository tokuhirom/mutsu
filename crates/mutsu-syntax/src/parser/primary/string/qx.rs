use super::*;
use crate::ast::Expr;
use crate::parser::parse_result::{PError, PResult};

use super::helpers::literal_str;
/// Parse qx{...}, qqx{...} forms.
/// qx executes with single-quote (backslash) interpolation.
/// qqx executes with full interpolation.
pub fn qx_string(input: &str) -> PResult<'_, Expr> {
    // A declared `qx`/`qqx` wins over the quote language (see
    // `crate::parser::quote_shadow`).
    if crate::parser::quote_shadow::quote_lang_shadowed(input) {
        return Err(PError::expected("qx string"));
    }
    // Try qqx first, then qx
    let (after_qx, is_qq) = if let Some(r) = input.strip_prefix("qqx") {
        (r, true)
    } else if let Some(r) = input.strip_prefix("qx") {
        (r, false)
    } else {
        return Err(PError::expected("qx string"));
    };
    // Quote adverbs (`qx:s/…/`, `qqx:!c/…/`, #22962): `:!c` turns closures
    // off; any interpolating adverb on `qx` interpolates.
    // TODO: interpolate only the forms the adverbs name, not all of them.
    let mut after_qx = after_qx;
    let mut is_qq = is_qq;
    let mut closures_off = false;
    while let Some(adverb) = after_qx.strip_prefix(':') {
        let (negated, adverb) = match adverb.strip_prefix('!') {
            Some(rest) => (true, rest),
            None => (false, adverb),
        };
        let len = adverb
            .find(|c: char| !c.is_ascii_alphanumeric())
            .unwrap_or(adverb.len());
        if len == 0 {
            return Err(PError::expected("qx adverb"));
        }
        let name = &adverb[..len];
        match (name, negated) {
            ("c" | "closure", true) => closures_off = true,
            (
                "s" | "scalar" | "a" | "array" | "h" | "hash" | "f" | "function" | "c" | "closure"
                | "b" | "backslash" | "qq",
                false,
            ) => is_qq = true,
            ("q" | "single", false) => is_qq = false,
            _ => {}
        }
        after_qx = &adverb[len..];
    }
    let delim = after_qx
        .chars()
        .next()
        .ok_or_else(|| PError::expected("qx string delimiter"))?;
    // `qx(...)` is a call to a routine named `qx`, as `q(...)` is: a quote
    // takes `(` only after whitespace (#22962).
    if delim == '(' {
        return Err(PError::expected("qx string"));
    }
    // `qx-l` / `qx'y` is an identifier: a `-` or `'` followed by a letter
    // joins it (`qx-l: for 1 { next qx-l }`, #22962).
    let joins_identifier = matches!(delim, '-' | '\'')
        && after_qx[1..]
            .chars()
            .next()
            .is_some_and(|c| c.is_alphabetic() || c == '_');
    // `(` directly after `qx`/`qqx` is call syntax, never a delimiter.
    if delim.is_alphanumeric() || delim.is_whitespace() || delim == '(' || joins_identifier {
        return Err(PError::expected("qx string delimiter"));
    }

    let (rest, content) = if let Some(close_char) = unicode_bracket_close(delim) {
        read_bracketed(after_qx, delim, close_char, true)?
    } else {
        let body = &after_qx[delim.len_utf8()..];
        let end = body
            .find(delim)
            .ok_or_else(|| PError::expected(format!("closing '{delim}'")))?;
        (&body[end + delim.len_utf8()..], &body[..end])
    };

    let command_expr = if is_qq {
        // qqx does full qq interpolation, including `{ EXPR }` closure blocks.
        // Closures are disabled only when the quote delimiter is itself a brace
        // (`qqx{ ... }`), where `{`/`}` are the delimiters, not interpolation.
        let closures = !closures_off && unicode_bracket_close(delim) != Some('}');
        interpolate_string_content_with_modes(content, true, closures)?
    } else {
        // qx uses q-style backslash (only \\ → \)
        let s = content.replace("\\\\", "\\");
        Expr::Literal(literal_str(s))
    };

    Ok((rest, crate::ast::quote_processing::exec(command_expr)))
}
