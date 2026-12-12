//! Shared parser expansion for an inline `subset` used as a term.

use super::{Expr, Stmt};
use crate::token_kind::TokenKind;

/// An inline subset term: kept as the declaration written, for the
/// conversion to lower (ADR-10723 Stage 2, #14966).
// Cost: O(n), n = size of the declaration.
pub(crate) fn expand(declaration: Stmt) -> Expr {
    Expr::Ast(Box::new(super::parsed::ParsedExpr::InlineSubset(Box::new(
        declaration,
    ))))
}

/// Expand a subset term to its declaration and the value of its generated name.
// Cost: O(n), n = size of the declaration.
pub(crate) fn lower(declaration: Stmt) -> Expr {
    let Stmt::SubsetDecl { name, .. } = &declaration else {
        unreachable!("inline subset term must contain a subset declaration")
    };
    let name = name.resolve();
    Expr::desugar_block(vec![declaration, Stmt::Expr(Expr::BareWord(name))])
}

/// The subset declaration that starts a statement with a loose logical tail.
// Cost: O(d), d = depth of the logical operator chain.
pub(crate) fn leading_declaration(statement: &Stmt) -> Option<&Stmt> {
    let Stmt::Expr(operand @ Expr::Binary { .. }) = statement else {
        return None;
    };
    let mut operand = operand;
    while let Expr::Binary {
        left,
        op:
            TokenKind::AndWord
            | TokenKind::OrWord
            | TokenKind::XorXor
            | TokenKind::AndThen
            | TokenKind::NotAndThen
            | TokenKind::OrElse,
        ..
    } = operand
    {
        operand = left;
    }
    let Expr::Ast(node) = operand else {
        return None;
    };
    match node.as_ref() {
        super::parsed::ParsedExpr::InlineSubset(declaration) => Some(declaration),
        _ => None,
    }
}
