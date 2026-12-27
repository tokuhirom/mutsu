//! Heredocs whose value the compiler needs before it has read their body.
//!
//! The body of a heredoc starts on the line after its marker, so code that runs
//! at compile time (`BEGIN`, a constant, a trait, a type argument) and ends on
//! the marker's line sees no text yet: rakudo refuses it with "Premature heredoc
//! consumption". The same code may have its heredoc when the line ends right
//! behind it. A heredoc in a closure is read when the closure runs.

use super::expr::expression;
use super::parse_result::PError;
use super::primary::source_regions::{is_heredoc_body, marker_line_left};
use crate::ast::compile_error::{CompileError, ErrAttr};
use crate::ast::{Expr, LitView, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};

const PREMATURE: &str = "Premature heredoc consumption";

// Cost: O(|message|).
fn ad_hoc(message: &str) -> CompileError {
    CompileError::make_exception(
        "X::Comp::AdHoc",
        &[
            ("message", ErrAttr::str_from(message)),
            ("payload", ErrAttr::str_from(message)),
        ],
    )
}

/// The refusal of a heredoc a declaration needs too early.
// Cost: O(1).
fn premature(at: &str) -> PError {
    PError::fatal_with_exception_at(PREMATURE.to_string(), Box::new(ad_hoc(PREMATURE)), at)
}

/// The refusal of a heredoc that code run at `BEGIN` time needs too early.
// Cost: O(1).
fn premature_in_begin(at: &str) -> PError {
    let use_case = "evaluating a BEGIN";
    let message = format!("An exception X::Comp::AdHoc occurred while {use_case}:\n{PREMATURE}");
    let exception = CompileError::make_exception(
        "X::Comp::BeginTime",
        &[
            ("message", ErrAttr::str_from(&message)),
            ("exception", ErrAttr::Error(Box::new(ad_hoc(PREMATURE)))),
            ("use-case", ErrAttr::str_from(use_case)),
        ],
    );
    PError::fatal_with_exception_at(message, Box::new(exception), at)
}

/// Finds a heredoc that is read when the visited code runs, not when a closure
/// or a routine in it does.
#[derive(Default)]
struct EagerHeredoc {
    found: bool,
}

impl<'ast> Visit<'ast> for EagerHeredoc {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::Literal(value) => {
                if let LitView::Str(text) = value.view() {
                    self.found |= is_heredoc_body(text);
                }
            }
            Expr::HeredocInterpolation(text, ..) => self.found |= is_heredoc_body(text),
            Expr::AnonSub { .. }
            | Expr::AnonSubParams { .. }
            | Expr::Lambda { .. }
            | Expr::WhateverCurry(..) => {}
            _ if self.found => {}
            _ => walk_expr(self, expr),
        }
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::SubDecl { .. }
            | Stmt::MethodDecl { .. }
            | Stmt::TokenDecl { .. }
            | Stmt::RuleDecl { .. }
            | Stmt::HasDecl { .. } => {}
            _ => walk_stmt(self, stmt),
        }
    }
}

// Cost: O(n·h), n = size of the tree, h = heredocs of the unit so far.
fn reads_heredoc(expr: &Expr) -> bool {
    let mut eager = EagerHeredoc::default();
    eager.visit_expr(expr);
    eager.found
}

/// Whether code still follows on the marker's line behind a statement that ends
/// where `left` starts.
// Cost: O(n), n = length of `left`.
fn statement_goes_on(left: &str) -> bool {
    let left = left.trim_start();
    let left = left.strip_prefix(';').unwrap_or(left).trim_start();
    !left.is_empty() && !left.starts_with('#')
}

/// Refuses the `BEGIN` written from `input` up to `rest` when `body` reads a
/// heredoc whose line goes on behind it.
// Cost: O(1) without a heredoc on the line, else O(n), n = size of `body`.
pub(in crate::parser) fn check_begin(input: &str, rest: &str, body: &[Stmt]) -> Result<(), PError> {
    if !marker_line_left(input, rest).is_some_and(|left| statement_goes_on(&left)) {
        return Ok(());
    }
    let mut eager = EagerHeredoc::default();
    eager.visit_stmts(body);
    match eager.found {
        true => Err(premature_in_begin(input)),
        false => Ok(()),
    }
}

/// [`check_begin`] for the constant whose value `value` is written from `input`
/// up to `rest`.
// Cost: as `check_begin`.
pub(in crate::parser) fn check_constant(
    input: &str,
    rest: &str,
    value: &Expr,
) -> Result<(), PError> {
    let goes_on = marker_line_left(input, rest).is_some_and(|left| statement_goes_on(&left));
    match goes_on && reads_heredoc(value) {
        true => Err(premature_in_begin(input)),
        false => Ok(()),
    }
}

/// Refuses the argument `value` of a `use`, written from `input` up to `rest`,
/// that reads a heredoc whose line goes on behind the statement.
// Cost: as `check_begin`.
pub(in crate::parser) fn check_use_argument(
    input: &str,
    rest: &str,
    value: &Expr,
) -> Result<(), PError> {
    let goes_on = marker_line_left(input, rest).is_some_and(|left| statement_goes_on(&left));
    match goes_on && reads_heredoc(value) {
        true => Err(premature(input)),
        false => Ok(()),
    }
}

/// Refuses `value`, written from `input` up to `rest`, that a declaration reads
/// as soon as it is parsed: only the end of the line may follow it, not even a
/// `;`. A `)` at `rest` still belongs to the declaration.
// Cost: as `check_begin`.
pub(in crate::parser) fn check_declared(
    input: &str,
    rest: &str,
    value: &Expr,
) -> Result<(), PError> {
    let goes_on = marker_line_left(input, rest).is_some_and(|left| {
        let left = left.trim_start();
        !left.strip_prefix(')').unwrap_or(left).trim().is_empty()
    });
    match goes_on && reads_heredoc(value) {
        true => Err(premature(input)),
        false => Ok(()),
    }
}

/// Refuses the routine written from `input` up to `rest` whose trait arguments
/// or literal return value read a heredoc, when its line goes on behind the
/// routine.
// Cost: O(1) without a heredoc on the line, else O(n·h), n = size of the
// traits, h = heredocs of the unit so far.
pub(in crate::parser) fn check_routine(
    input: &str,
    rest: &str,
    return_type: Option<&str>,
    traits: &[(String, Option<Expr>)],
) -> Result<(), PError> {
    if !marker_line_left(input, rest).is_some_and(|left| statement_goes_on(&left)) {
        return Ok(());
    }
    let in_trait = traits.iter().any(|(name, argument)| {
        argument.as_ref().is_some_and(reads_heredoc)
            || name
                .split_once(':')
                .is_some_and(|(_, text)| is_heredoc_body(text))
    });
    let returned = return_type
        .filter(|text| text.contains('"'))
        .and_then(|text| expression(text).ok())
        .is_some_and(|(_, value)| reads_heredoc(&value));
    match in_trait || returned {
        true => Err(premature(input)),
        false => Ok(()),
    }
}

/// Whether `text` may start a heredoc: a cheap test before a closer look.
// Cost: O(n), n = length of `text`.
fn mentions_heredoc(text: &str) -> bool {
    text.contains(":to") || text.contains(":heredoc")
}

/// Whether `input` starts a heredoc (`q:to/END/`).
// Cost: O(1).
pub(in crate::parser) fn starts_heredoc(input: &str) -> bool {
    ["qq", "q", "Q"].iter().any(|word| {
        input
            .strip_prefix(word)
            .and_then(|r| r.strip_prefix(":to").or_else(|| r.strip_prefix(":heredoc")))
            .is_some_and(|r| {
                !r.starts_with(|c: char| c.is_alphanumeric() || matches!(c, '_' | '-'))
            })
    })
}

/// Whether `input` starts a quote with an adverb (`q:to/END/`, `Q:c{...}`),
/// which a type with a smiley (`q:D`) looks like.
// Cost: O(1).
pub(in crate::parser) fn starts_adverbed_quote(input: &str) -> bool {
    ["qq", "q", "Q"].iter().any(|word| {
        input
            .strip_prefix(word)
            .and_then(|r| r.strip_prefix(':'))
            .is_some_and(|r| r.starts_with(|c: char| c.is_ascii_lowercase()))
    })
}

/// A piece of source that is cut out and parsed on its own, with the bodies of
/// its heredocs in it, and the source behind it without them.
pub(in crate::parser) type Pulled = (&'static str, &'static str);

/// The text `content` between two brackets with the bodies of its heredocs, and
/// `after`, the source behind it, without them; `None` without a heredoc whose
/// body is outside.
// Cost: O(|content|); with a heredoc O(n), n = length of `after`.
pub(in crate::parser) fn pull_bodies(content: &str, after: &str) -> Option<Pulled> {
    if !mentions_heredoc(content) {
        return None;
    }
    let (code, after) = super::stmt::class::token_heredoc::pull_closure_heredocs(content, after)?;
    Some((Box::leak(code.into_boxed_str()), after))
}

/// The type arguments `input[..end]` (`[q:to/END/]`) with the bodies of their
/// heredocs, as [`pull_bodies`]. A role is parameterized where
/// its name is parsed, so only the end of the line may follow.
// Cost: as `pull_bodies`, plus the parse of the arguments.
pub(in crate::parser) fn pull_type_arguments(
    input: &str,
    end: usize,
) -> Result<Option<Pulled>, PError> {
    let (written, after) = input.split_at(end);
    let Some(inner) = written.strip_prefix('[').and_then(|w| w.strip_suffix(']')) else {
        return Ok(None);
    };
    let Some((code, behind)) = pull_bodies(inner, after) else {
        return Ok(None);
    };
    let code: &'static str = Box::leak(format!("[{code}]").into_boxed_str());
    let goes_on = after.lines().next().is_some_and(|l| !l.trim().is_empty());
    let eager = goes_on
        && super::stmt::class::parse_bracket_arg_exprs(code)
            .is_some_and(|arguments| arguments.iter().any(reads_heredoc));
    match eager {
        true => Err(premature(input)),
        false => Ok(Some((code, behind))),
    }
}

/// Refuses the type at the start of `input` whose arguments read a heredoc too
/// early (`my R[q:to/END/] $x`): a type that does not parse is no type for the
/// declaration, which would go on to complain about something else.
// Cost: O(n), n = length of the type.
pub(in crate::parser) fn check_type(input: &str) -> Result<(), PError> {
    let name_end = input
        .find(|c: char| !(c.is_alphanumeric() || matches!(c, '_' | '-' | '\'' | ':')))
        .unwrap_or(input.len());
    if name_end == 0 || !input[name_end..].starts_with('[') {
        return Ok(());
    }
    let brackets = &input[name_end..];
    match super::stmt::class::parse_optional_bracket_suffix(brackets) {
        Err(error) if error.is_fatal() => Err(error),
        _ => Ok(()),
    }
}

/// `code` with each heredoc in it, whose bodies it holds, as a string literal on
/// one line; `None` when one interpolates.
// Cost: O(n), n = length of `code`.
pub(in crate::parser) fn literal_heredocs(code: &'static str) -> Option<String> {
    let mut out = String::with_capacity(code.len());
    let mut rest = code;
    let mut in_word = false;
    while let Some(c) = rest.chars().next() {
        if !in_word && starts_heredoc(rest) {
            let (after, value) = super::primary::primary(rest).ok()?;
            push_quoted(&mut out, literal_text(&value)?);
            rest = after;
            continue;
        }
        in_word = c.is_alphanumeric() || matches!(c, '_' | '-');
        out.push(c);
        rest = &rest[c.len_utf8()..];
    }
    Some(out)
}

/// Appends `text` as a `"..."` literal on one line.
// Cost: O(|text|).
fn push_quoted(out: &mut String, text: &str) {
    out.push('"');
    for c in text.chars() {
        match c {
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\\' | '"' | '$' | '@' | '%' | '&' | '{' | '}' => {
                out.push('\\');
                out.push(c);
            }
            _ => out.push(c),
        }
    }
    out.push('"');
}

/// The text of a string literal.
// Cost: O(1).
// ast-walkers: allow -- only looks through the spelling of one literal
fn literal_text(value: &Expr) -> Option<&str> {
    match value {
        Expr::Spelled(spelled) => literal_text(&spelled.expr),
        Expr::Literal(value) => value.as_str(),
        _ => None,
    }
}

/// [`super::helpers::parenthesized`] that leaves the bodies of the heredocs in
/// the parentheses there (`is DEPRECATED(q:to/END/)`).
// Cost: as `helpers::parenthesized` and `pull_bodies`.
pub(in crate::parser) fn parenthesized(input: &str) -> Option<(&str, &str)> {
    let (content, after) = super::helpers::parenthesized(input)?;
    Some(pull_bodies(content, after).unwrap_or((content, after)))
}

/// The return value at `input`, behind a `-->`, with its heredocs as literals,
/// and what follows it; `None` when it has no heredoc.
// Cost: O(n), n = length of the line; with a heredoc, of `input`.
pub(in crate::parser) fn pull_return_type(input: &str) -> Result<Option<Pulled>, PError> {
    let line = input.lines().next().unwrap_or_default();
    if !mentions_heredoc(line) {
        return Ok(None);
    }
    let mut depth = 0usize;
    let end = line.bytes().position(|b| {
        match b {
            b'(' => depth += 1,
            b')' if depth == 0 => return true,
            b')' => depth -= 1,
            _ => {}
        }
        false
    });
    let Some(end) = end else {
        return Ok(None);
    };
    let Some((code, behind)) = pull_bodies(&input[..end], &input[end..]) else {
        return Ok(None);
    };
    match literal_heredocs(code) {
        Some(annotation) => Ok(Some((Box::leak(annotation.into_boxed_str()), behind))),
        None => {
            let message = "Return value after --> may only be a type or a constant";
            Err(PError::fatal_with_exception_at(
                message.to_string(),
                Box::new(ad_hoc(message)),
                input,
            ))
        }
    }
}

/// Refuses the literal parameter written from `input` up to `rest` when it is a
/// heredoc whose line goes on: it is part of the candidate's signature at once.
// Cost: O(1).
pub(in crate::parser) fn check_literal_parameter(input: &str, rest: &str) -> Result<(), PError> {
    let goes_on = starts_heredoc(input)
        && marker_line_left(input, rest).is_some_and(|left| !left.trim().is_empty());
    match goes_on {
        true => Err(premature(input)),
        false => Ok(()),
    }
}
