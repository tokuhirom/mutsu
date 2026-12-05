//! Whether a `BEGIN` body hands source text to a routine that `EVAL`s it in
//! the caller (`throws-like 'helper()', X::Foo`): the names that text reaches
//! are invisible to the scan, like an `EVAL`'s (#20166).

use crate::ast::{CallArg, Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};

/// The `Test` routines that `EVAL` a string first argument where they are
/// called.
const STRING_EVALERS: &[&str] = &["throws-like", "eval-lives-ok", "eval-dies-ok"];

/// Whether `body` calls one of [`STRING_EVALERS`] with a string literal as its
/// first argument.
// Cost: O(n), n = size of `body`.
pub(super) fn evals_string_argument(body: &[Stmt]) -> bool {
    let mut finder = Finder(false);
    for stmt in body {
        finder.visit_stmt(stmt);
    }
    finder.0
}

struct Finder(bool);

/// Whether `arg` is a string literal (the text the routine evaluates).
// Cost: O(1).
fn is_source_text(arg: &Expr) -> bool {
    matches!(arg.peel_parens(), Expr::Literal(v) if matches!(v.view(), crate::value::ValueView::Str(_)))
}

impl<'ast> Visit<'ast> for Finder {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::Call { name, args, .. } = stmt
            && STRING_EVALERS.contains(&name.resolve().as_str())
            && matches!(args.first(), Some(CallArg::Positional(arg)) if is_source_text(arg))
        {
            self.0 = true;
        }
        if !self.0 {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if let Expr::Call { name, args, .. } = expr
            && STRING_EVALERS.contains(&name.resolve().as_str())
            && args.first().is_some_and(is_source_text)
        {
            self.0 = true;
        }
        if !self.0 {
            walk_expr(self, expr);
        }
    }
}
