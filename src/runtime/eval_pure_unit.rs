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
        // `require Foo` declares a stub package on entry to the unit
        // (`compiler::require_stubs`): not a pure expression.
        if let Expr::Call { name, .. } = expr
            && name.as_str() == "require"
        {
            self.0 = false;
        }
        if self.0 {
            walk_expr(self, expr);
        }
    }
}

/// True when every statement of `stmts` is a line marker or an expression
/// that at most reads variables and calls routines and methods on what it
/// reads (`$x + 1`, `[1, 2, $n].sum`, `f(@a[0])`). Like a pure expression it
/// declares nothing and holds no block, type name or bareword; it may name a
/// variable or placeholder that is not there.
// Cost: O(n), n = nodes of `stmts`; stops at the first other node.
pub(crate) fn declares_nothing(stmts: &[Stmt]) -> bool {
    let mut scan = ReadScan(true);
    scan.visit_stmts(stmts);
    scan.0
}

/// Whether `literal` is a number, a string or a `Bool`, and names no type.
// Cost: O(1).
fn is_plain_literal(literal: &crate::ast::Literal) -> bool {
    use crate::ast::LitView::*;
    matches!(
        literal.view(),
        Bool(_) | Int(_) | BigInt(_) | Num(_) | Str(_) | Rat(..) | FatRat | BigRat | Complex(..)
    )
}

/// Stays true while every node seen is one [`declares_nothing`] allows.
struct ReadScan(bool);

impl<'ast> Visit<'ast> for ReadScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        self.0 = self.0 && matches!(stmt, Stmt::SetLine(..) | Stmt::Expr(_));
        if self.0 {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.0 = self.0
            && match expr {
                // `Nil[0]` is judged as the subscript of a type.
                Expr::Literal(literal) => is_plain_literal(literal),
                Expr::Binary { .. }
                | Expr::Unary { .. }
                | Expr::Grouped(_)
                | Expr::Var(_)
                | Expr::ArrayVar(_)
                | Expr::HashVar(_)
                | Expr::Index { .. }
                | Expr::MethodCall { .. }
                | Expr::ArrayLiteral(_)
                | Expr::BracketArray(..)
                | Expr::StringInterpolation(_) => true,
                // (As in a pure expression.)
                Expr::Call { name, .. } => name.as_str() != "require",
                _ => false,
            };
        if self.0 {
            walk_expr(self, expr);
        }
    }
}

/// True when every call of `stmts` is an operator routine (`postfix:<!>`).
/// The parser reads an operator only where the calling scope declares it,
/// so the name checks have no name of such a unit to judge (#22586).
// Cost: O(n), n = nodes of `stmts`; stops at the first named call.
pub(crate) fn calls_only_operators(stmts: &[Stmt]) -> bool {
    let mut scan = OperatorCalls(true);
    scan.visit_stmts(stmts);
    scan.0
}

/// True when `stmts` holds a call: in a unit of operator calls, one of a user
/// operator. A built-in operator is a `Binary` or `Unary` node.
// Cost: O(n), n = nodes of `stmts`; stops at the first call.
pub(crate) fn calls_a_routine(stmts: &[Stmt]) -> bool {
    let mut scan = AnyCall(false);
    scan.visit_stmts(stmts);
    scan.0
}

struct AnyCall(bool);

impl<'ast> Visit<'ast> for AnyCall {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.0 |= matches!(expr, Expr::Call { .. });
        if !self.0 {
            walk_expr(self, expr);
        }
    }
}

/// Stays true while every call seen names an operator routine.
struct OperatorCalls(bool);

impl<'ast> Visit<'ast> for OperatorCalls {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !self.0 {
            return;
        }
        if let Expr::Call { name, .. } = expr
            && !name.with_str(|name| {
                matches!(
                    mutsu_syntax::op_names::split_category(name).map(|(category, _)| category),
                    Some("prefix" | "postfix" | "infix" | "circumfix" | "postcircumfix")
                )
            })
        {
            self.0 = false;
            return;
        }
        walk_expr(self, expr);
    }
}

#[cfg(test)]
mod tests {
    use super::{calls_a_routine, calls_only_operators, declares_nothing, is_pure_expression_unit};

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

    #[test]
    fn an_expression_over_variables_declares_nothing() {
        let plain =
            |src: &str| declares_nothing(&crate::parser::parse_program(src).expect("parses").0);
        assert!(plain("$x + 1"));
        assert!(plain("[1, 2, @a[0]].sum; \"a$x\" ~ %h<k>"));
        assert!(plain("abs(-3).Str"));
        assert!(!plain("my $x = 1; $x"));
        assert!(!plain("@a.map({ $_ + 1 })"));
        assert!(!plain("$x = 1"));
        assert!(!plain("(my $y) + 1"));
        assert!(!plain("Int.new(3)"));
        assert!(!plain("Nil[0]"));
        assert!(!plain("$x if 1"));
    }

    #[test]
    fn only_operator_calls_are_operator_only() {
        let ops =
            |src: &str| calls_only_operators(&crate::parser::parse_program(src).expect("parses").0);
        assert!(ops("3e0 - 4 * (5 + 6)"));
        assert!(ops("sub postfix:<!>($n) { 1 }; 3! + 4"));
        assert!(!ops("abs(-3) + 1"));
    }

    #[test]
    fn a_user_operator_is_a_call() {
        let calls =
            |src: &str| calls_a_routine(&crate::parser::parse_program(src).expect("parses").0);
        assert!(calls("sub postfix:<!>($n) { 1 }; 3 + 4 * (5!)"));
        assert!(!calls("3e0 - -4 * (5 + 6)"));
    }
}
