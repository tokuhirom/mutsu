//! The `:name(EXPR)` colon pair of an extended routine or rule name.
//!
//! A declaration name may end in colon pairs, and rakudo evaluates a
//! parenthesized value at compile time and spells it as `<value>` in the
//! canonical name: with `constant NAWS = "naws"`, `token data:sym(NAWS)` is the
//! rule `data:sym<naws>`, and `method w:a(1+2)` is the method `w:a<3>`. The
//! text is the value's `Str`: an `Int` enum value names its key, a `Str` enum
//! value its string.
//!
//! The parser names it only when the value is known now: a literal, a string
//! `constant`, or an expression the program's parse-time run takes. Any other
//! value leaves the parenthesis to the caller.

use super::*;
use crate::ast_visit::{Visit, walk_expr};

/// Read the `(EXPR)` value of a colon pair at `input` (which starts at the
/// `(`) and return what follows it with the value's canonical name text.
///
/// `None` leaves the parenthesis alone: it is not a colon-pair value the
/// parser can name, such as a signature (`method foo:bar($x)` names an
/// undeclared `$x` in rakudo, and the caller's diagnostics stay as they were)
/// or an expression the compile-time run does not take.
// Cost: O(n) besides a compile-time run of the value, n = the value's length.
pub fn parse_colonpair_paren_value(input: &str) -> Option<(&str, String)> {
    // `:sym["ab"]` names the rule as `:sym("ab")` does (#22962).
    let (inner, close) = match input.strip_prefix('(') {
        Some(inner) => (inner, ')'),
        None => (input.strip_prefix('[')?, ']'),
    };
    let (r, _) = ws(inner).ok()?;
    // `method a:x() { }`: the empty list, whose `Str` is empty (`a:x<>`,
    // #22962).
    if let Some(rest) = r.strip_prefix(')').filter(|_| close == ')') {
        return Some((rest, String::new()));
    }
    let mut texts = Vec::new();
    let mut r = r;
    loop {
        let (after, expr) = expression(r).ok()?;
        let (after, _) = ws(after).ok()?;
        texts.push(colonpair_value_text(expr)?);
        if let Some(rest) = after.strip_prefix(close) {
            // `:sym["a", "b"]` is `:sym<a b>`.
            return Some((rest, texts.join(" ")));
        }
        r = ws(after.strip_prefix(',')?).ok()?.0;
    }
}

/// The refusal of the value at `input` (which starts at its `(`) that is a
/// heredoc whose line goes on (`method m:sym(q:to/END/) { }`): the name needs
/// the text before it is read.
// Cost: O(1) when no heredoc starts the value, else as its parse.
pub(in crate::parser) fn awaited_value_error(input: &str) -> Option<PError> {
    let inner = input.strip_prefix(['(', '['])?;
    if !crate::parser::heredoc_timing::starts_heredoc(inner) {
        return None;
    }
    let (rest, _) = expression(inner).ok()?;
    crate::parser::primary::source_regions::marker_line_left(inner, rest)
        .filter(|left| !left.trim().is_empty())?;
    let written = inner
        .split_once([')', ']'])
        .map_or(inner, |(value, _)| value);
    Some(super::op_name::too_complex_value(written, input))
}

/// The declared sub that `base` with a parenthesized colon pair at `rest`
/// names (`a:x()` is `a:x<>`, `a:x(3)` is `a:x<3>`), and what follows the
/// name. `input` starts at `base`. `None` when no such sub is declared, so a
/// call with an adverb (`f :x(3)`) keeps its reading.
// Cost: O(u + n) besides a compile-time run of the value, u = user subs in
// scope, n = the name's length; O(1) when `rest` is at no colon pair.
pub fn declared_paren_name<'a>(
    base: &str,
    input: &'a str,
    rest: &'a str,
) -> Option<(&'a str, String)> {
    let (value, _) = ident(rest.strip_prefix(':')?).ok()?;
    if !value.starts_with('(') || !crate::parser::stmt::simple::is_extended_user_sub_base(base) {
        return None;
    }
    let (after, name) = crate::parser::stmt::parse_extended_sub_name(input, rest, true)?;
    crate::parser::stmt::simple::is_user_declared_sub(&name).then_some((after, name))
}

/// The name text of a colon-pair value, when it is known at parse time.
// Cost: O(n) besides a compile-time run, n = size of `expr`.
fn colonpair_value_text(expr: Expr) -> Option<String> {
    if let Some(value) = known_int(&expr) {
        return Some(value.to_string());
    }
    match &expr {
        Expr::Literal(value) => return written_text(value),
        // `constant $n = "q"; sub a:x($n) { }`.
        Expr::Var(name) => {
            return crate::parser::stmt::simple::lookup_compile_time_constant(name);
        }
        // `:sym("a" ~ "b")`: a concatenation of literals.
        Expr::Binary {
            op: crate::token_kind::TokenKind::Tilde,
            ..
        } => return concatenated_literal_text(&expr),
        Expr::Host(value) => return value.object().name_text(),
        Expr::BareWord(name) => {
            if let Some(value) = crate::parser::stmt::simple::lookup_compile_time_constant(name) {
                return Some(value);
            }
            if let Some(text) = crate::parser::stmt::simple::lookup_enum_value_text(name) {
                return Some(text);
            }
            if name == "True" || name == "False" {
                return Some(name.clone());
            }
        }
        _ => {}
    }
    if mentions_variable(&expr) {
        return None;
    }
    use crate::parser::stmt::simple::{UnitBeginValue, run_unit_begin_value};
    if let UnitBeginValue::Ran(ran) = run_unit_begin_value(&[Stmt::Expr(expr.clone())], true)
        && let Some(value) = ran.constant_literal()
        && let Some(text) = name_text(&value)
    {
        return Some(text);
    }
    // A term whose value no parse-time run knows (an enum value computed in
    // a module, `'NAWS' => 0x1F.chr`, #20670) is named when the declaration
    // registers, in its declaring scope.
    match &expr {
        Expr::BareWord(name) if is_term_name(name) => Some(format!("{DEFERRED_NAME_MARK}{name}")),
        _ => None,
    }
}

/// The value of integer arithmetic over literals and integer constants
/// (`a:x(1+2)`, `a:x($n * 2)`), which needs no parse-time run: a source with no
/// loader to run it (`EVAL`, `.AST`) names the routine all the same. `None` for
/// anything else, an overflow included.
// Cost: O(n), n = size of `expr`.
fn known_int(expr: &Expr) -> Option<i64> {
    use crate::token_kind::TokenKind;
    enum Step<'a> {
        Read(&'a Expr),
        Negate,
        Apply(fn(i64, i64) -> Option<i64>),
    }
    let mut steps = vec![Step::Read(expr)];
    let mut values: Vec<i64> = Vec::new();
    while let Some(step) = steps.pop() {
        let value = match step {
            Step::Read(Expr::Grouped(inner)) => {
                steps.push(Step::Read(inner));
                continue;
            }
            Step::Read(Expr::Literal(value)) => match value.view() {
                crate::ast::LitView::Int(i) => i,
                _ => return None,
            },
            Step::Read(Expr::Var(name) | Expr::BareWord(name)) => {
                crate::parser::stmt::simple::lookup_int_constant(name)?
            }
            Step::Read(Expr::Unary {
                op: TokenKind::Minus,
                expr,
                ..
            }) => {
                steps.extend([Step::Negate, Step::Read(expr)]);
                continue;
            }
            Step::Read(Expr::Binary {
                left, op, right, ..
            }) => {
                let apply = match op {
                    TokenKind::Plus => i64::checked_add,
                    TokenKind::Minus => i64::checked_sub,
                    TokenKind::Star => i64::checked_mul,
                    _ => return None,
                };
                steps.extend([Step::Apply(apply), Step::Read(right), Step::Read(left)]);
                continue;
            }
            Step::Read(_) => return None,
            Step::Negate => values.pop()?.checked_neg()?,
            Step::Apply(apply) => {
                let right = values.pop()?;
                apply(values.pop()?, right)?
            }
        };
        values.push(value);
    }
    values.pop()
}

/// Marks a colon-pair value in a declaration name (`d:sym<\u{E000}NAWS>`)
/// that is the `Str` of the term `NAWS`, read when the declaration registers
/// ([`resolve_deferred_name`]).
pub const DEFERRED_NAME_MARK: char = '\u{E000}';

/// Whether `name` spells a term a deferred colon-pair value may name: an
/// identifier, possibly `::`-qualified.
// Cost: O(len).
fn is_term_name(name: &str) -> bool {
    !name.is_empty()
        && name.split("::").all(|seg| {
            let mut chars = seg.chars();
            chars.next().is_some_and(|c| c.is_alphabetic() || c == '_')
                && chars.all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''))
        })
}

/// `name` with each deferred colon-pair value replaced by the text `text_of`
/// gives its term: `Ok(None)` when `name` defers nothing, `Err(term)` for a
/// term `text_of` does not know.
// Cost: O(len) plus one `text_of` call per deferred value.
pub fn resolve_deferred_name(
    name: &str,
    mut text_of: impl FnMut(&str) -> Option<String>,
) -> Result<Option<String>, String> {
    if !name.contains(DEFERRED_NAME_MARK) {
        return Ok(None);
    }
    let mut out = String::with_capacity(name.len());
    let mut rest = name;
    while let Some(at) = rest.find(DEFERRED_NAME_MARK) {
        out.push_str(&rest[..at]);
        let after = &rest[at + DEFERRED_NAME_MARK.len_utf8()..];
        let end = after.find('>').unwrap_or(after.len());
        let term = &after[..end];
        out.push_str(&text_of(term).ok_or_else(|| term.to_string())?);
        rest = &after[end..];
    }
    out.push_str(rest);
    Ok(Some(out))
}

/// The `Str` of a colon-pair value written as a literal.
// Cost: O(len) of the literal's text.
fn written_text(value: &crate::ast::Literal) -> Option<String> {
    match value.view() {
        crate::ast::LitView::Str(s) => Some(s.to_string()),
        crate::ast::LitView::Int(i) => Some(i.to_string()),
        crate::ast::LitView::BigInt(i) => Some(i.to_string()),
        crate::ast::LitView::Bool(b) => Some(if b { "True" } else { "False" }.to_string()),
        _ => None,
    }
}

/// Whether `expr` reads a variable anywhere: a signature-like `($x)` is never
/// run at parse time.
// Cost: O(n), n = size of `expr`.
fn mentions_variable(expr: &Expr) -> bool {
    struct Finder(bool);
    impl<'ast> Visit<'ast> for Finder {
        fn visit_expr(&mut self, expr: &'ast Expr) {
            if matches!(
                expr,
                Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::CodeVar(_)
            ) {
                self.0 = true;
                return;
            }
            walk_expr(self, expr);
        }
    }
    let mut finder = Finder(false);
    finder.visit_expr(expr);
    finder.0
}

/// The `Str` of a colon-pair value computed at parse time: a string, an
/// integer, a boolean, or an enum value the host made.
// Cost: O(len) of the value's text.
fn name_text(value: &crate::ast::Literal) -> Option<String> {
    match value.host() {
        Some(host) => host.object().name_text(),
        None => written_text(value),
    }
}

/// The text of a `~` chain of literals (`"a" ~ "b" ~ "c"`), read along its
/// left spine; `None` when any operand is not a literal with a name text.
// Cost: O(n), n = operands of the chain.
fn concatenated_literal_text(expr: &Expr) -> Option<String> {
    let mut parts = Vec::new();
    let mut current = expr;
    while let Expr::Binary {
        left,
        op: crate::token_kind::TokenKind::Tilde,
        right,
        ..
    } = current
    {
        parts.push(right.as_ref());
        current = left;
    }
    parts.push(current);
    parts
        .iter()
        .rev()
        .try_fold(String::new(), |mut text, part| match part {
            Expr::Literal(value) => {
                text.push_str(&written_text(value)?);
                Some(text)
            }
            _ => None,
        })
}
