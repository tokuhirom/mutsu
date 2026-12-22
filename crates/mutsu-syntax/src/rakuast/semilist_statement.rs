//! The statements a `SemiList` holds as they are: `(EXPR for LIST)`, and a
//! pragma statement (`(use Test; 3)`, #23068). Any other section is an
//! expression, in a `Statement::Expression`.

use super::{RakuAstClass, RakuAstNode};
use crate::ast::Stmt;
use crate::ast::parsed::ParsedStmt;

/// Whether `stmt`, held in a `DoStmt`, is a statement of its semilist rather
/// than a term.
// Cost: O(1).
pub(super) fn is_statement(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::Ast(node) => matches!(node.as_ref(), ParsedStmt::Modified(_)),
        Stmt::Use { .. } | Stmt::No { .. } | Stmt::Need { .. } => true,
        _ => false,
    }
}

/// The statement node of a section viewed as `node`.
// Cost: O(1).
pub(super) fn of(node: RakuAstNode) -> RakuAstNode {
    match node.class {
        RakuAstClass::StatementExpression
        | RakuAstClass::StatementUse
        | RakuAstClass::StatementNeed
        | RakuAstClass::Pragma => node,
        _ => super::view::statement_expression(node),
    }
}
