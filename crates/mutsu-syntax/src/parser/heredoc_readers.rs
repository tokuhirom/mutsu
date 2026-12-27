//! Which code reads a heredoc when it runs: the tree of the code itself, the
//! closures it calls, and the routines declared on the line of the marker.
//!
//! The body of a heredoc is read when its line ends, so a routine that holds
//! one cannot be called before that: `sub f { q:to/END/ }; BEGIN f; ...`. Code
//! under a condition the source does not decide is taken as not run.

use super::primary::current_line_number;
use super::primary::source_regions::is_heredoc_body;
use crate::ast::parsed::{ConditionalKind, ModifierKind, ParsedStmt};
use crate::ast::{Expr, LitView, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};
use crate::token_kind::TokenKind;
use std::cell::RefCell;
use std::collections::HashSet;

/// A routine whose body reads a heredoc of the line `line` when it is called.
struct Reader {
    line: i64,
    /// The name of a sub, or of a method behind a `.`.
    name: String,
}

thread_local! {
    static READERS: RefCell<Vec<Reader>> = const { RefCell::new(Vec::new()) };
}

/// Forgets the routines of the unit before.
// Cost: O(r), r = recorded routines.
pub(in crate::parser) fn clear() {
    READERS.with(|readers| readers.borrow_mut().clear());
}

/// The per-unit state of this module, for [`super::unit_state::suspend`].
// Cost: O(1).
pub(in crate::parser) fn suspend_unit_state(unit: &mut super::unit_state::SuspendedUnit) {
    unit.take(&READERS, Vec::new());
}

/// Records the routine `name` (`.name` for a method) that ends where `rest`
/// starts, on the line of a heredoc marker, when a call of it reads a heredoc
/// of that line; a later declaration of the name replaces an earlier one.
// Cost: O(n·h), n = size of `body`, h = heredocs of the unit so far.
pub(in crate::parser) fn note_routine(name: &str, body: &[Stmt], rest: &str) {
    let line = current_line_number(rest);
    let mut code = RunCode::on_line(line);
    code.visit_stmts(body);
    READERS.with(|readers| {
        let mut readers = readers.borrow_mut();
        readers.retain(|reader| reader.line == line && reader.name != name);
        if code.found {
            readers.push(Reader {
                line,
                name: name.to_string(),
            });
        }
    });
}

/// Whether a routine that reads a heredoc is declared on the line of `at`,
/// whose heredoc bodies are still ahead.
// Cost: O(1) in a unit without such a routine, else O(r + n), r = recorded
// routines, n = length of the unit up to `at`.
pub(in crate::parser) fn on_line_of(at: &str) -> bool {
    if READERS.with(|readers| readers.borrow().is_empty()) {
        return false;
    }
    let line = current_line_number(at);
    READERS.with(|readers| readers.borrow().iter().any(|reader| reader.line == line))
}

/// Whether evaluating `expr`, written before `rest`, reads a heredoc.
// Cost: O(n·h), n = size of the tree, h = heredocs of the unit so far.
pub(in crate::parser) fn expr_reads(expr: &Expr, rest: &str) -> bool {
    let mut code = RunCode::on_line(current_line_number(rest));
    code.visit_expr(expr);
    code.found
}

/// Whether running `body`, written before `rest`, reads a heredoc.
// Cost: as `expr_reads`.
pub(in crate::parser) fn body_reads(body: &[Stmt], rest: &str) -> bool {
    let mut code = RunCode::on_line(current_line_number(rest));
    code.visit_stmts(body);
    code.found
}

/// Walks the code that runs, and stops at the first heredoc it reads.
struct RunCode {
    line: i64,
    /// The variables that hold a closure that reads a heredoc, and the subs the
    /// visited code declares that do.
    callables: HashSet<String>,
    found: bool,
    /// A `return` ended the routine.
    ended: bool,
}

impl RunCode {
    fn on_line(line: i64) -> Self {
        RunCode {
            line,
            callables: HashSet::new(),
            found: false,
            ended: false,
        }
    }

    fn calls(&mut self, name: &str) {
        self.found |= self.callables.contains(name)
            || READERS.with(|readers| {
                let readers = readers.borrow();
                readers
                    .iter()
                    .any(|reader| reader.line == self.line && reader.name == name)
            });
    }

    /// Whether a call of the closure `expr` reads a heredoc.
    fn closure_reads(&mut self, expr: &Expr) -> bool {
        match expr.peel_parens() {
            Expr::AnonSub { body, .. }
            | Expr::AnonSubParams { body, .. }
            | Expr::Lambda { body, .. } => self.body_reads(body),
            Expr::CodeVar(name) | Expr::Var(name) => {
                let before = std::mem::replace(&mut self.found, false);
                self.calls(name);
                std::mem::replace(&mut self.found, before)
            }
            _ => false,
        }
    }

    fn body_reads(&mut self, body: &[Stmt]) -> bool {
        let before = (self.found, self.ended);
        (self.found, self.ended) = (false, false);
        self.visit_stmts(body);
        let reads = self.found;
        (self.found, self.ended) = before;
        reads
    }

    fn declare(&mut self, name: &str, reads: bool) {
        if reads {
            self.callables.insert(name.to_string());
        } else {
            self.callables.remove(name);
        }
    }
}

/// The truth of a condition that is a literal.
// Cost: O(1).
fn known_truth(cond: &Expr) -> Option<bool> {
    match cond.peel_parens() {
        Expr::Literal(value) => Some(value.truthy()),
        _ => None,
    }
}

/// The list methods and subs that call their closure for each element.
fn calls_its_closure(name: &str) -> bool {
    matches!(name, "map" | "grep" | "first")
}

impl<'ast> Visit<'ast> for RunCode {
    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        for stmt in body {
            if self.found || self.ended {
                return;
            }
            self.visit_stmt(stmt);
        }
    }

    // ast-walkers: allow -- a `Visit` method: of a conditional only the operands that
    // run, else `walk_expr`
    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found {
            return;
        }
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
            Expr::BareWord(name) => self.calls(name),
            Expr::Call { name, args, .. } => {
                self.calls(name.as_str());
                if calls_its_closure(name.as_str())
                    && let Some(closure) = args.first()
                {
                    self.found |= self.closure_reads(closure);
                }
                walk_expr(self, expr);
            }
            Expr::MethodCall { name, args, .. } => {
                self.calls(&format!(".{name}"));
                if calls_its_closure(name.as_str())
                    && let Some(closure) = args.first()
                {
                    self.found |= self.closure_reads(closure);
                }
                walk_expr(self, expr);
            }
            Expr::CallOn { target, .. } => {
                self.found |= self.closure_reads(target);
                walk_expr(self, expr);
            }
            Expr::Ternary {
                cond,
                then_expr,
                else_expr,
            } => {
                self.visit_expr(cond);
                match known_truth(cond) {
                    Some(true) => self.visit_expr(then_expr),
                    Some(false) => self.visit_expr(else_expr),
                    None => {}
                }
            }
            Expr::Binary {
                left, op, right, ..
            } => {
                self.visit_expr(left);
                let right_runs = match op {
                    TokenKind::AndAnd | TokenKind::AndWord => known_truth(left) == Some(true),
                    TokenKind::OrOr | TokenKind::OrWord => known_truth(left) == Some(false),
                    TokenKind::SlashSlash => false,
                    _ => true,
                };
                if right_runs {
                    self.visit_expr(right);
                }
            }
            _ => walk_expr(self, expr),
        }
    }

    // ast-walkers: allow -- a `Visit` method: of a conditional only the branch that
    // runs, else `walk_stmt`
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::SubDecl { name, body, .. } => {
                let reads = self.body_reads(body);
                self.declare(name.as_str(), reads);
            }
            Stmt::MethodDecl { .. }
            | Stmt::TokenDecl { .. }
            | Stmt::RuleDecl { .. }
            | Stmt::HasDecl { .. }
            | Stmt::When { .. } => {}
            Stmt::If {
                cond,
                then_branch,
                else_branch,
                ..
            } => {
                self.visit_expr(cond);
                match known_truth(cond) {
                    Some(true) => self.visit_stmts(then_branch),
                    Some(false) => self.visit_stmts(else_branch),
                    None => {}
                }
            }
            Stmt::Ast(node) => match &**node {
                ParsedStmt::Conditional(conditional) => {
                    self.visit_expr(&conditional.condition);
                    let decided = known_truth(&conditional.condition)
                        .filter(|_| conditional.clauses.is_empty());
                    let run = match (conditional.kind, decided) {
                        (ConditionalKind::If, Some(truth))
                        | (ConditionalKind::Unless, Some(truth)) => {
                            let then = truth == (conditional.kind == ConditionalKind::If);
                            match then {
                                true => Some(&conditional.then),
                                false => conditional.else_block.as_ref(),
                            }
                        }
                        _ => None,
                    };
                    if let Some(block) = run {
                        self.visit_stmts(&block.body);
                    }
                }
                ParsedStmt::When { .. } => {}
                // The statement may not run.
                ParsedStmt::Modified(modified) if modified.condition.is_some() => {
                    let condition = modified.condition.as_ref();
                    let runs = condition.and_then(|modifier| {
                        let truth = known_truth(&modifier.expr)?;
                        match modifier.kind {
                            ModifierKind::If => Some(truth),
                            ModifierKind::Unless => Some(!truth),
                            _ => None,
                        }
                    });
                    if runs == Some(true) {
                        self.visit_stmt(&modified.stmt);
                    }
                }
                _ => walk_stmt(self, stmt),
            },
            Stmt::VarDecl { name, expr, .. } => {
                let reads = self.closure_reads(expr);
                self.declare(name.trim_start_matches('&'), reads);
                walk_stmt(self, stmt);
            }
            Stmt::Return(value) => {
                self.visit_expr(value);
                self.ended = true;
            }
            _ => walk_stmt(self, stmt),
        }
    }
}
