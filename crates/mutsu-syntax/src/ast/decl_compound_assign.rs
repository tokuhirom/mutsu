//! `my $x *= 5`: a declaration whose initializer is a compound assignment.
//!
//! The parser expands it into the declaration (with its default value) and an
//! assignment of `$x * 5` to it. Rakudo's tree keeps the source form: an
//! `ApplyInfix` whose `left` is the `VarDeclaration` and whose infix is
//! `MetaInfix::Assign` (measured on 2026.09). A `.AST` parse keeps that form as
//! `ParsedStmt::DeclCompound`, whose lowering (`rakuast::decl_compound_assign`)
//! builds [`expand`].

use super::{AssignOp, Expr, Stmt};
use crate::token_kind::TokenKind;

/// The declaration `decl` of `name`, then the assignment of `value` (the
/// compound operator applied to the declared variable) to it.
// Cost: O(1).
pub fn expand(decl: Stmt, name: String, value: Expr) -> Stmt {
    let assign = Stmt::Assign {
        name,
        expr: value,
        op: AssignOp::Assign,
        target_is_sigilless: false,
    };
    Stmt::DeclCompoundGroup(vec![decl, assign])
}

/// The declaration in `stmt`, when `stmt` is what [`expand`] built: its value
/// is the container of the variable it declares and assigns.
// Cost: O(1).
pub fn declared(stmt: &Stmt) -> Option<&Stmt> {
    match stmt {
        Stmt::DeclCompoundGroup(parts) => match parts.as_slice() {
            [
                decl @ Stmt::VarDecl { .. },
                Stmt::Assign { .. } | Stmt::Expr(Expr::Ternary { .. }),
            ] => Some(decl),
            _ => None,
        },
        _ => None,
    }
}

/// The name a variable declaration declares.
// Cost: O(1).
pub fn declared_name(decl: &Stmt) -> Option<&str> {
    match decl {
        Stmt::VarDecl { name, .. } => Some(name),
        _ => None,
    }
}

/// Makes the assignment in `parts`, which [`expand`] built, run only when a
/// short-circuit operator takes its right side, as `$x //= 5` does: the
/// variable may be a read-only parameter that has a value (#24918). Any other
/// operator always assigns and is left alone.
// Cost: O(1), plus O(n) to copy the kept operand, n = its nodes.
pub fn assign_when_taken(parts: &mut [Stmt]) {
    let [_, assignment] = parts else { return };
    let Stmt::Assign { name, expr, .. } = assignment else {
        return;
    };
    let (cond, value, assigns_if_true) = match expr {
        Expr::Binary {
            left, op, right, ..
        } => match op {
            TokenKind::OrOr | TokenKind::OrWord => (left, right, false),
            TokenKind::AndAnd | TokenKind::AndWord => (left, right, true),
            _ => return,
        },
        Expr::Ternary {
            cond, else_expr, ..
        } => (cond, else_expr, false),
        _ => return,
    };
    let assign = Box::new(Expr::AssignExpr {
        name: name.clone(),
        expr: value.clone(),
        is_bind: false,
    });
    let kept = Box::new(super::temporize::variable_expr(name));
    let (then_expr, else_expr) = match assigns_if_true {
        true => (assign, kept),
        false => (kept, assign),
    };
    *assignment = Stmt::Expr(Expr::Ternary {
        cond: cond.clone(),
        then_expr,
        else_expr,
    });
}
