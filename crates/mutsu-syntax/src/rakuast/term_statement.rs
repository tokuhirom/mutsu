//! Statements the parser keeps in term position, across the RakuAST
//! boundary: a declaration or labelled statement wrapped in a `DoStmt`, and
//! the assignment to a zen slice (#22962).

use super::RakuAstNode;
use super::view::{assignment_around, unsupported, view_expr};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{Expr, Stmt};
use crate::lvalue_call::LvalueCallForm;
use crate::scope::NameScope;

/// The term a `DoStmt` holding `stmt` stands for: an expression statement
/// is its expression, and `(L: do for ^3 { $_ })` is the labelled statement's
/// own term, as in rakudo's tree, which keeps no label there.
// Cost: O(n), n = size of the statement.
pub(super) fn view(names: &NameScope, stmt: &Stmt) -> Result<RakuAstNode, ParseFailure> {
    match stmt {
        Stmt::Expr(expr) => view_expr(names, expr),
        Stmt::Label { stmt: inner, .. } => view_expr(names, &Expr::DoStmt(inner.clone())),
        _ => Err(unsupported("statement in term position")),
    }
}

/// An internal lvalue call. An assignment through the value of an expression
/// (`@a[] = 1`, `[$a, $b] = LIST`, `([,] @a) = 3, 4`) is the assignment to
/// that expression; any other is a desugared construct with no RakuAST shape.
// Cost: O(n), n = size of the arguments.
pub(super) fn lvalue_call(
    names: &NameScope,
    form: LvalueCallForm,
    args: &[Expr],
) -> Result<RakuAstNode, ParseFailure> {
    match (form, args) {
        (
            LvalueCallForm::AssignCallable,
            [
                target,
                Expr::ArrayLiteral(call_args),
                value,
            ],
        ) if call_args.is_empty() => {
            assignment_around(names, view_expr(names, target)?, false, value)
        }
        _ => Err(unsupported(&format!(
            "desugared construct (internal name `{}`)",
            form.name()
        ))),
    }
}
