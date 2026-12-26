//! Whether a block creates a closure when it runs.
//!
//! A loop that keeps its parameter in one variable of the scope around it has
//! to declare the parameter in the body instead when a closure may capture it:
//! each iteration's closure holds that iteration's parameter.

use super::{Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};

struct ClosureLiterals(bool);

impl<'ast> Visit<'ast> for ClosureLiterals {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.0 |= matches!(
            expr,
            Expr::AnonSub { .. }
                | Expr::AnonSubParams { .. }
                | Expr::Lambda { .. }
                | Expr::Gather(_)
                | Expr::Block(_)
        );
        if !self.0 {
            walk_expr(self, expr);
        }
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        self.0 |= matches!(stmt, Stmt::SubDecl { .. });
        if !self.0 {
            walk_stmt(self, stmt);
        }
    }
}

/// Whether running `body` may create a closure.
// Cost: O(n), n = AST nodes of the body, up to the first closure.
pub fn creates_closure(body: &[Stmt]) -> bool {
    let mut literals = ClosureLiterals(false);
    for stmt in body {
        literals.visit_stmt(stmt);
    }
    literals.0
}
