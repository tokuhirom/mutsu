//! A pure-expression `EVAL` unit: one whose statements are expressions built
//! only from literals, operator applications and calls with such arguments
//! (`EVAL "3e0-4e0/5e0**6e0+7!"`).
//!
//! Such a unit declares nothing: no variable, routine, type, phaser or
//! `use`, and it holds no block or closure that could. The EVAL steps that
//! exist to handle declarations (the BEGIN prologue lifts and phaser
//! reordering, the snapshot of the caller's lexicals that finds a leaked
//! `my`, and the CHECK-time scans of declarations, variables and type names)
//! have nothing to do for it, and it skips them (ADR-22586 D5). The checks
//! that judge its calls (undeclared routines and names, argument types) still
//! run. Debug builds run the skipped steps anyway and assert they agree.

use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};

/// True when every statement of `stmts` is a line marker or a pure
/// expression (see the module doc).
// Cost: O(n), n = nodes of `stmts`; stops at the first impure node.
pub(crate) fn is_pure_expression_unit(stmts: &[Stmt]) -> bool {
    let mut scan = PureScan(true);
    scan.visit_stmts(stmts);
    scan.0
}

/// Stays true while every node seen is one a pure expression is built of.
struct PureScan(bool);

impl<'ast> Visit<'ast> for PureScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if !self.0 {
            return;
        }
        self.0 = matches!(stmt, Stmt::SetLine(..) | Stmt::Expr(_));
        if self.0 {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !self.0 {
            return;
        }
        self.0 = matches!(
            expr,
            Expr::Literal(_)
                | Expr::Binary { .. }
                | Expr::Unary { .. }
                | Expr::Grouped(_)
                | Expr::Call { .. }
        );
        if self.0 {
            walk_expr(self, expr);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::is_pure_expression_unit;

    fn pure(src: &str) -> bool {
        let (stmts, _) = crate::parser::parse_program(src).expect("parses");
        is_pure_expression_unit(&stmts)
    }

    #[test]
    fn literal_arithmetic_and_calls_are_pure() {
        assert!(pure("3e0-4e0/5e0**6e0/7e0**8e0+1"));
        assert!(pure("-(1 + 2) * 3"));
        assert!(pure("abs(-3) + 1"));
    }

    #[test]
    fn anything_that_declares_or_reads_a_name_is_not() {
        assert!(!pure("my $x = 1"));
        assert!(!pure("$x + 1"));
        assert!(!pure("sub f { 1 }; f()"));
        assert!(!pure("{ 1 }"));
        assert!(!pure("BEGIN { 1 }; 2"));
        assert!(!pure("use Test; 1"));
        assert!(!pure("1 + { my $y = 2 }()"));
    }
}
