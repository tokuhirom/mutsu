//! `use fatal` turns the worries of its scope into compile errors (#23972), and
//! `no worries` drops them (#24016).
//!
//! A sink worry is judged by the pragma its scope ends with, wherever in the
//! scope it is; a worry of the grammar by the pragmas written before it. The
//! scopes are read off the finished unit, and only when it has a worry.

use super::primary::span_text;
use crate::ast::Stmt;
use crate::ast::compile_error::{CompileError, ErrAttr};
use crate::ast::parse_failure::{ParseFailure, RuntimeErrorCode};
use crate::ast_visit::{Visit, walk_stmts};

/// The exception a worry is under `use fatal`.
#[derive(Clone)]
pub(super) enum Kind {
    /// `X::Comp::AdHoc`.
    Plain,
    /// `X::Redeclaration` of this symbol.
    Redeclared(String),
    /// `X::Useless::Declaration` of the method `name` in `place`.
    Useless { name: String, place: &'static str },
    /// `X::Whatever::ShortCircuit` of `what` (`WhateverCode`) before `operator`.
    ShortCircuit {
        what: &'static str,
        operator: String,
    },
    /// `X::WhateverCode::SmartMatch::LHS`.
    CurriedMatchee,
}

/// One worry of the unit, as it is reported.
#[derive(Clone)]
pub(super) struct Worry {
    pub message: String,
    pub line: i64,
    /// The unit offset it points at, `u32::MAX` when unknown.
    pub at: u32,
    pub kind: Kind,
}

/// A stretch of the unit where the pragma is switched on or off.
struct Stretch {
    from: u32,
    to: u32,
    on: bool,
}

/// Where in a unit a pragma (`use fatal`, `no worries`) is in effect.
pub(super) struct PragmaScopes {
    pragma: &'static str,
    /// The scopes that have a pragma, outer ones first, each with the state it
    /// ends with.
    scopes: Vec<Stretch>,
    /// What follows each pragma in its scope, in source order.
    after: Vec<Stretch>,
}

impl PragmaScopes {
    // Cost: O(n), n = size of the unit.
    pub(super) fn of(pragma: &'static str, stmts: &[Stmt]) -> Self {
        let mut scopes = PragmaScopes {
            pragma,
            scopes: Vec::new(),
            after: Vec::new(),
        };
        scopes.visit_stmts(stmts);
        scopes
    }

    /// Whether the pragma is on or off for `worry`; `None` when no scope around
    /// it has one.
    // Cost: O(p), p = uses of the pragma in the unit.
    pub(super) fn state(&self, worry: &Worry) -> Option<bool> {
        let stretches = match worry.kind {
            Kind::Redeclared(_) => &self.after,
            Kind::Plain
            | Kind::Useless { .. }
            | Kind::ShortCircuit { .. }
            | Kind::CurriedMatchee => &self.scopes,
        };
        stretches
            .iter()
            .rev()
            .find(|s| s.from <= worry.at && worry.at <= s.to)
            .map(|s| s.on)
    }
}

impl<'ast> Visit<'ast> for PragmaScopes {
    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        let mut spans = body.iter().filter_map(|stmt| match stmt {
            Stmt::SetLine(_, span) if span.from != u32::MAX => Some(*span),
            _ => None,
        });
        if let Some(first) = spans.next() {
            let end = spans.next_back().unwrap_or(first).to;
            let mut at = first.from;
            let mut state = None;
            for stmt in body {
                match stmt {
                    Stmt::SetLine(_, span) if span.from != u32::MAX => at = span.from,
                    Stmt::Use { module, .. } | Stmt::No { module, .. } if module == self.pragma => {
                        let on = matches!(stmt, Stmt::Use { .. });
                        state = Some(on);
                        self.after.push(Stretch {
                            from: at,
                            to: end,
                            on,
                        });
                    }
                    _ => {}
                }
            }
            if let Some(on) = state {
                self.scopes.push(Stretch {
                    from: first.from,
                    to: end,
                    on,
                });
            }
        }
        walk_stmts(self, body);
    }
}

/// The compile error of the worries that are `errors`, next to those that stay
/// `worries`: the lone error itself, or rakudo's `X::Comp::Group` of them all.
// Cost: O(w·l), w = number of worries, l = length of the line each is on.
pub(super) fn failure(errors: Vec<Worry>, worries: &[Worry]) -> Option<ParseFailure> {
    let message = errors
        .iter()
        .chain(worries)
        .map(|w| w.message.as_str())
        .collect::<Vec<_>>()
        .join("\n");
    let grouped = errors.len() + worries.len() > 1;
    // The last error is the group's panic, the ones before it are its sorrows.
    let group = grouped.then(|| {
        let mut sorrows: Vec<_> = errors.iter().map(exception_of).collect();
        let panic = sorrows.pop();
        let worries = worries.iter().map(exception_of).collect();
        CompileError::make_comp_group(message, panic, sorrows, worries)
    });
    let mut errors = errors.iter().map(positioned);
    let mut first = errors.next()?;
    if let Some(group) = group {
        first.exception = Some(Box::new(group));
        let detail = first.detail_mut();
        detail.grouped = errors.collect();
        detail.other_worries = worries.iter().map(listed).collect();
    }
    Some(first)
}

/// The exception `worry` is as an error.
// Cost: O(m), m = the message's length.
fn exception_of(worry: &Worry) -> CompileError {
    let text = || ErrAttr::str(worry.message.clone());
    let line = ("line", ErrAttr::int(worry.line));
    match &worry.kind {
        Kind::Redeclared(symbol) => CompileError::make_exception(
            "X::Redeclaration",
            &[
                ("symbol", ErrAttr::str(symbol.clone())),
                ("what", ErrAttr::str("symbol".to_string())),
                ("message", text()),
                line,
            ],
        ),
        Kind::Useless { name, place } => CompileError::make_exception(
            "X::Useless::Declaration",
            &[
                ("name", ErrAttr::str(name.clone())),
                ("where", ErrAttr::str(place.to_string())),
                ("message", text()),
                line,
            ],
        ),
        Kind::ShortCircuit { what, operator } => CompileError::make_exception(
            "X::Whatever::ShortCircuit",
            &[
                ("what", ErrAttr::str(what.to_string())),
                ("operator", ErrAttr::str(operator.clone())),
                ("message", text()),
                line,
            ],
        ),
        Kind::CurriedMatchee => CompileError::make_exception(
            "X::WhateverCode::SmartMatch::LHS",
            &[("message", text()), line],
        ),
        Kind::Plain => CompileError::make_exception(
            "X::Comp::AdHoc",
            &[("message", text()), ("payload", text()), line],
        ),
    }
}

/// `worry` as a compile error of its own, with its position.
// Cost: O(l), l = length of its line.
fn positioned(worry: &Worry) -> ParseFailure {
    let mut failure = ParseFailure::typed(exception_of(worry));
    failure.set_code(Some(RuntimeErrorCode::ParseGeneric));
    failure.set_line(usize::try_from(worry.line).ok());
    if let Some((before, after)) = span_text::around(worry.at) {
        failure.set_column(Some(before.chars().count() + 1));
        failure.set_pre_post_context(before, after);
    }
    failure
}

/// `worry` as a "Potential difficulties" report lists it.
// Cost: O(m + l), m = the message's length, l = length of its line.
fn listed(worry: &Worry) -> String {
    super::worry_text(
        &worry.message,
        worry.line,
        span_text::here_pointer(worry.at),
    )
}
