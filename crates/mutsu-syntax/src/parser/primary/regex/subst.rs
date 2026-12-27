//! Substitution expression building helpers.

use super::adverbs::{MatchAdverbs, apply_inline_match_adverbs, validate_regex_pattern_or_perror};
use super::stray_closer::RegexHome;
use super::subst_source::subst_expr;
use crate::ast::{Expr, SubstThunk};
use crate::parser::expr::expression_no_word_logical;
use crate::parser::helpers::ws;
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
