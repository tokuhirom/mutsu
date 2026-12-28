//! Substitution expression building helpers.

use super::adverbs::{
    MatchAdverbs, apply_inline_match_adverbs, reject_trailing_p5_modifiers,
    validate_regex_pattern_or_perror,
};
use super::call_args::has_unescaped_statement_boundary;
use super::lit::{
    delim_commits_to_regex, malformed_replacement_error, missing_assignment_error,
    scan_replacement, starts_method_name,
};
use super::quoted_terms::refuse_interpolated;
use super::scan::{regex_delim_close, scan_to_delim};
use super::stray_closer::RegexHome;
use super::subst_source::subst_expr;
use super::unterminated;
use crate::ast::{Expr, SubstThunk};
use crate::parser::expr::expression_no_word_logical;
use crate::parser::helpers::{delim_is_identifier_continuation, ws};
use crate::parser::parse_result::PError;
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

/// Try to strip a compound assignment operator (e.g. `+=`, `x=`, `~=`) from the input.
/// Returns the operator string (without `=`) and the remaining input after `=`.
fn try_strip_subst_compound_assign(input: &str) -> Option<(&str, &str)> {
    // Multi-char operators first
    for op in &["**", "//", "||", "&&", "+|", "+&", "+^", "~|", "~&", "~^"] {
        if let Some(rest) = input.strip_prefix(op)
            && let Some(after_eq) = rest.strip_prefix('=')
        {
            return Some((op, after_eq));
        }
    }
    // Single-char operators
    for op in &["+", "-", "*", "/", "~", "%"] {
        if let Some(rest) = input.strip_prefix(op)
            && let Some(after_eq) = rest.strip_prefix('=')
            // Make sure it's not `==`
            && !after_eq.starts_with('=')
        {
            return Some((op, after_eq));
        }
    }
    // Word operators: x=, fromplus=, etc. — any identifier followed by =
    let mut i = 0;
    let bytes = input.as_bytes();
    if i < bytes.len() && (bytes[i].is_ascii_alphabetic() || bytes[i] == b'_') {
        i += 1;
        while i < bytes.len()
            && (bytes[i].is_ascii_alphanumeric() || bytes[i] == b'_' || bytes[i] == b'-')
        {
            i += 1;
        }
        if i < bytes.len() && bytes[i] == b'=' && (i + 1 >= bytes.len() || bytes[i + 1] != b'=') {
            return Some((&input[..i], &input[i + 1..]));
        }
    }
    None
}

/// The per-match replacement of `s[pattern] OP= EXPR`: `$/ OP EXPR`, with a
/// user operator called as `infix:<OP>($/, EXPR)`. The parser and the RakuAST
/// lowering both build it here; [`subst_compound_rhs`] reads `EXPR` back.
// Cost: O(1).
pub fn subst_compound_thunk(op: &str, rhs: Expr) -> Expr {
    // `$/` is stored as Var("/") in the AST (the parser strips the sigil).
    let match_var = Expr::Var("/".to_string());
    let op_token = match op {
        "+" => Some(TokenKind::Plus),
        "-" => Some(TokenKind::Minus),
        "*" => Some(TokenKind::Star),
        "/" => Some(TokenKind::Slash),
        "~" => Some(TokenKind::Tilde),
        "x" => Some(TokenKind::Ident("x".to_string())),
        "%" => Some(TokenKind::Percent),
        "**" => Some(TokenKind::StarStar),
        "//" => Some(TokenKind::SlashSlash),
        "||" => Some(TokenKind::OrOr),
        "&&" => Some(TokenKind::AndAnd),
        _ => None,
    };
    match op_token {
        Some(op) => Expr::Binary {
            left: Box::new(match_var),
            op,
            right: Box::new(rhs),
            form: Default::default(),
        },
        None => Expr::Call {
            name: Symbol::intern(&format!("infix:<{op}>")),
            args: vec![match_var, rhs],
            listop: false,
        },
    }
}

/// The written `EXPR` of a [`subst_compound_thunk`].
// Cost: O(1).
pub fn subst_compound_rhs(thunk: &Expr) -> Option<&Expr> {
    match thunk {
        Expr::Binary { right, .. } => Some(right),
        Expr::Call { args, .. } if args.len() == 2 => Some(&args[1]),
        _ => None,
    }
}

/// `s[pattern] op= value` (or `S`, with `destructive` false): the substitution
/// whose pattern ends before `after_pat`, with the text after it. `None` when
/// no compound assignment follows. `pattern` is the pattern as written with the
/// unit from its start on.
// Cost: that of the parse of the value and the pattern.
pub(super) fn compound_assignment<'a>(
    after_pat: &'a str,
    destructive: bool,
    pattern: (&str, &str),
    close_ch: char,
    adverbs: &MatchAdverbs,
) -> Result<Option<(&'a str, Expr)>, PError> {
    let (after_pat, _) = ws(after_pat)?;
    let Some((op, value)) = try_strip_subst_compound_assign(after_pat) else {
        return Ok(None);
    };
    let (value, _) = ws(value)?;
    // Item-assignment precedence: stop before `and`/`or`/...
    let (rest, value) = expression_no_word_logical(value)?;
    let (raw, at) = pattern;
    let normalized = apply_inline_match_adverbs(raw.to_string(), adverbs);
    validate_regex_pattern_or_perror(&normalized, raw, at, RegexHome::Substitution(close_ch))?;
    // Each match is replaced by `$/ OP EXPR`, evaluated per match like the
    // thunk of `s[...] = EXPR`.
    let thunk = SubstThunk {
        expr: subst_compound_thunk(op, value),
        infix: Some(op.into()),
        item: false,
    };
    let subst = subst_expr(
        destructive,
        pattern,
        normalized,
        String::new(),
        adverbs,
        Some(Box::new(thunk)),
    )?;
    Ok(Some((rest, subst)))
}

/// Whether `open_ch`, the first character of `spec`, delimits a quote-like form
/// (`s`, `S`, `ss`, `m`, `mm`); `had_ws` says whitespace or an adverb came
/// between the form's name and `spec`.
///
/// `(` is only a delimiter after whitespace (`s(a)` is a call). `:` is never
/// one: it starts an adverb, or (when what follows isn't a valid adverb name,
/// e.g. the second `:` of a package-qualified `Pkg::sub()`) rakudo rejects it
/// outright ("Colons may not be used to delimit quoting constructs"); either
/// way `Pkg::sub()` must fall through to identifier/call parsing (#8363).
/// A closing bracket is never one either (#17176).
// Cost: O(1).
pub(super) fn opens_with_delimiter(spec: &str, open_ch: char, had_ws: bool) -> bool {
    !open_ch.is_alphanumeric()
        && !open_ch.is_whitespace()
        && !matches!(open_ch, ':' | ')' | ']' | '}')
        && (had_ws || (!matches!(open_ch, '_' | '(') && !delim_is_identifier_continuation(spec)))
}

/// The part of `s///`, `S///` (`destructive` false) or `ss///` after the name
/// and the adverbs, from the opening delimiter on. `None` when `spec` opens no
/// substitution, so the name is an identifier.
// Cost: that of the parse of the pattern and the replacement.
pub(super) fn substitution<'a>(
    spec: &'a str,
    had_ws: bool,
    destructive: bool,
    adverbs: &MatchAdverbs,
) -> Result<Option<(&'a str, Expr)>, PError> {
    let Some(open_ch) = spec.chars().next() else {
        return Ok(None);
    };
    // `s.identifier` is a method call on a bare `s` when the identifier has two
    // or more characters; `s.a.b.` is a substitution.
    let looks_like_method =
        !had_ws && open_ch == '.' && spec.len() > 2 && starts_method_name(&spec[1..]);
    if looks_like_method || !opens_with_delimiter(spec, open_ch, had_ws) {
        return Ok(None);
    }
    let (close_ch, is_paired) = regex_delim_close(open_ch);
    let r = &spec[open_ch.len_utf8()..];
    // The *pattern* half: a trailing `$` is the anchor, never `$/`, since the
    // delimiter always separates pattern from replacement (`s/foo$/.bar/`).
    let Some((pattern, after_pat)) = scan_to_delim(r, open_ch, close_ch, is_paired) else {
        if delim_commits_to_regex(open_ch) {
            return Err(unterminated::error(r, RegexHome::Substitution(close_ch)));
        }
        return Ok(None);
    };
    // `s-foo` is an identifier when the `-`-delimited candidate would span a
    // statement boundary.
    let spans_statements =
        |text: &str| !is_paired && open_ch == '-' && has_unescaped_statement_boundary(text);
    let normalized = || -> Result<String, PError> {
        let normalized = apply_inline_match_adverbs(pattern.to_string(), adverbs);
        let home = RegexHome::Substitution(close_ch);
        validate_regex_pattern_or_perror(&normalized, pattern, r, home)?;
        Ok(normalized)
    };
    let r2 = if is_paired {
        let (r2, _) = ws(after_pat)?;
        r2.strip_prefix(open_ch).unwrap_or(r2)
    } else {
        after_pat
    };
    let replacement_scan = if is_paired && !r2.starts_with(open_ch) {
        None
    } else {
        scan_replacement(r2, open_ch, close_ch, is_paired)
    };
    if let Some((replacement, rest)) = replacement_scan {
        if spans_statements(pattern) || spans_statements(replacement) {
            return Err(PError::expected("substitution"));
        }
        // Obsolete Perl 5 trailing flags (`s/a/b/i`, now `s:i/a/b/`), as for `m//`.
        reject_trailing_p5_modifiers(rest)?;
        if open_ch != '\'' {
            refuse_interpolated(replacement, r2)?;
        }
        let replacement = replacement.to_string();
        let at = (pattern, r);
        let subst = subst_expr(destructive, at, normalized()?, replacement, adverbs, None)?;
        return Ok(Some((rest, subst)));
    }
    if !is_paired && delim_commits_to_regex(open_ch) {
        return Err(malformed_replacement_error(close_ch).or_at(r2));
    }
    // `s[pattern] op= value`
    if let Some(assigned) =
        compound_assignment(after_pat, destructive, (pattern, r), close_ch, adverbs)?
    {
        return Ok(Some(assigned));
    }
    // `s[pattern] = value`. The replacement is always the expression, even a
    // lone literal: `s{a} = q{$x}` assigns the string `$x` as written, and
    // `.AST` keeps the `Assignment` and the expression.
    if let Some(value) = ws(after_pat)?.0.strip_prefix('=')
        && !value.starts_with('=')
    {
        if spans_statements(pattern) {
            return Err(PError::expected("substitution"));
        }
        // Item-assignment precedence: `s{p} = "" and f()` assigns only `""`;
        // `and f()` belongs to the enclosing statement.
        let (rest, value) = expression_no_word_logical(ws(value)?.0)?;
        // The expression is compiled as a thunk evaluated once per match with
        // `$/`, `$0`, ... bound to that match (see `Expr::Subst::replacement_thunk`).
        // It neither rebinds `$_` nor takes the enclosing block's placeholder
        // parameters (`$^a`), and the node's value stays the Match, or the list
        // of matches under `:g`.
        let thunk = Some(Box::new(SubstThunk::assign(value)));
        let at = (pattern, r);
        let subst = subst_expr(
            destructive,
            at,
            normalized()?,
            String::new(),
            adverbs,
            thunk,
        )?;
        return Ok(Some((rest, subst)));
    }
    if is_paired && delim_commits_to_regex(open_ch) {
        return Err(missing_assignment_error(after_pat));
    }
    Ok(None)
}
