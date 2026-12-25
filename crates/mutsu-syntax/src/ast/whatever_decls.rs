//! A `my` written inside a starred expression (`* + (my $x = 5)`).
//!
//! The closure such an expression makes is no block, so the variable belongs
//! to the scope around the expression, and each call of the closure assigns
//! it (#24191). [`lift`] splits the two: the scope gets the bare declaration,
//! and the closure's body keeps what the declaration does when it runs.
//!
//! ```raku
//! my $f = * + (my Int $x = 5);
//! # becomes
//! my Int $x;
//! my $f = * + ($x = 5);
//! ```

use super::var_marks::TermMark;
use super::{Expr, Literal, Stmt};
use crate::ast_visit::{VisitMut, walk_expr_mut};

/// Take the variables declared in `body`, the expression of a
/// `WhateverCurry`, out of it: their declarations, for the scope around it.
/// `state` variables stay, and so does what a block in `body` declares.
// Cost: O(n), n = size of `body`.
pub(super) fn lift(body: &mut Expr) -> Vec<Stmt> {
    let mut lift = Lift::default();
    lift.visit_expr_mut(body);
    lift.decls
}

#[derive(Default)]
struct Lift {
    decls: Vec<Stmt>,
}

/// Whether `stmt` declares a plain lexical or `our` variable.
// Cost: O(1).
fn is_variable(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::VarDecl {
            name,
            anonymous: false,
            is_state: false,
            constant: None,
            marks,
            ..
        } if marks.term == TermMark::No && !name.contains("__")
    )
}

/// Whether `stmt` declares a variable and gives it no value.
// Cost: O(1).
fn is_bare(stmt: &Stmt) -> bool {
    is_variable(stmt)
        && matches!(
            stmt,
            Stmt::VarDecl {
                has_initializer: false,
                bind: None,
                expr: Expr::Literal(_) | Expr::Hash(..),
                ..
            }
        )
}

impl Lift {
    /// Declare the variable of `decl` outside; what is left to run.
    // Cost: O(n), n = size of `decl`'s initializer.
    fn declare(&mut self, mut decl: Stmt) -> Option<Expr> {
        let Stmt::VarDecl {
            name,
            expr,
            has_initializer,
            bind,
            marks,
            ..
        } = &mut decl
        else {
            return None;
        };
        let name = name.clone();
        let is_bind = bind.take().is_some() || std::mem::take(&mut marks.bound);
        let assigns = std::mem::take(has_initializer) || is_bind;
        // Without an initializer, `expr` is what the variable starts with.
        if !assigns && !matches!(expr, Expr::CompoundAssign { .. }) {
            self.decls.push(decl);
            return Some(super::prefix_phaser_decls::read_var(&name));
        }
        let unset = if name.starts_with('%') {
            Expr::Hash(Vec::new(), super::HashSpelling::Composer)
        } else {
            Expr::Literal(Literal::NIL)
        };
        let mut value = std::mem::replace(expr, unset);
        self.decls.push(decl);
        // `my $x .= new`: the method runs on what the bare `$x` holds.
        if let Expr::CompoundAssign { expanded, .. } = value {
            value = *expanded;
        }
        Some(Expr::AssignExpr {
            name,
            expr: Box::new(value),
            is_bind,
        })
    }

    /// Declare what `stmt`, a statement written as an expression, declares
    /// outside; the expression that takes its place, if another does.
    // Cost: O(d), d = the declarations of `stmt`.
    fn lift_stmt(&mut self, stmt: &mut Stmt) -> Option<Expr> {
        match stmt {
            decl if is_variable(decl) => {
                let decl = std::mem::replace(decl, Stmt::SyntheticBlock(Vec::new()));
                self.declare(decl)
            }
            // `my $x := $y`; an array's group reads the variable afterwards.
            Stmt::BindGroup(stmts) if stmts.first().is_some_and(is_variable) => {
                self.declare(stmts.remove(0))
            }
            Stmt::GroupDecl(decls) if decls.iter().all(is_bare) => Some(Expr::ArrayLiteral(
                decls
                    .drain(..)
                    .filter_map(|decl| self.declare(decl))
                    .collect(),
            )),
            // The declarations head the group, and what follows assigns them.
            Stmt::DestructureGroup(stmts)
            | Stmt::DeclCompoundGroup(stmts)
            | Stmt::MethodAssignGroup(stmts)
                if stmts.first().is_some_and(is_bare) =>
            {
                let (decls, run) = std::mem::take(stmts).into_iter().partition(is_bare);
                self.decls.extend::<Vec<Stmt>>(decls);
                *stmt = Stmt::SyntheticBlock(run);
                None
            }
            _ => None,
        }
    }
}

impl VisitMut for Lift {
    /// A statement in the expression is a block's, or run by the closure.
    fn visit_stmt_mut(&mut self, _: &mut Stmt) {}

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        match expr {
            Expr::Block(_)
            | Expr::AnonSub { .. }
            | Expr::AnonSubParams { .. }
            | Expr::Lambda { .. }
            | Expr::DoBlock { .. } => return,
            Expr::DoStmt(stmt) => {
                if let Some(run) = self.lift_stmt(stmt) {
                    *expr = run;
                }
            }
            _ => {}
        }
        walk_expr_mut(self, expr);
    }
}
