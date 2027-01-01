//! The bindings that a computed value of a package body leaves behind.
//!
//! The parse computes `constant k = $z.defined` and `my $k = BEGIN $z.defined`
//! and leaves a replay there: `$z` bound to the container the value was
//! computed with, then the value. Written in the unit's code the replay lifts
//! into the prologue as a whole. Written in the body of a class or package it
//! ran with the declaration, at the declaration's position: the unit had
//! stored its run-time value into `$z` by then, and the binding hid it
//! (`my $z = 200; class B { constant k = $z.defined }; say $z`).
//!
//! The bindings name containers the parse made, so they need nothing of the
//! package and run ahead of its declaration.

use crate::ast::{AssignOp, Expr, PhaserKind, Stmt};
use crate::ast_visit::{VisitMut, walk_expr_mut, walk_stmt_mut};
use std::collections::HashSet;

/// Take the bindings of `unit_names` out of the replays in `stmt`, a class or
/// package at the unit's level, as one `BEGIN` for the prologue. `None` when it
/// holds none.
// Cost: O(n), n = size of `stmt`'s package bodies outside the code in them.
pub(super) fn take_bindings(stmt: &mut Stmt, unit_names: &HashSet<String>) -> Option<Stmt> {
    let mut taker = Taker {
        unit_names,
        hidden: Vec::new(),
        taken: Vec::new(),
    };
    for member in crate::ast::scope_members_mut(std::slice::from_mut(stmt)) {
        taker.take_from_package(member);
    }
    (!taker.taken.is_empty()).then(|| Stmt::Phaser {
        spans: None,
        kind: PhaserKind::Begin,
        body: taker.taken,
        condition: None,
        end_index: None,
        bare: false,
        scope: 0,
    })
}

struct Taker<'a> {
    unit_names: &'a HashSet<String>,
    /// The variables each package body being walked declares itself.
    hidden: Vec<HashSet<String>>,
    taken: Vec<Stmt>,
}

impl Taker<'_> {
    /// Walk the body of `stmt` when it is a class or package.
    // Cost: O(n), n = size of `stmt`.
    // ast-walkers: allow -- the entry to a package's body; the walk is the
    // `VisitMut` below.
    fn take_from_package(&mut self, stmt: &mut Stmt) {
        if let Stmt::ClassDecl { body, .. } | Stmt::Package { body, .. } = stmt {
            self.visit_stmts_mut(body);
        }
    }

    /// Whether `stmt` binds a variable of the unit to a container the parse
    /// made.
    // Cost: O(d), d = packages around it.
    fn is_unit_binding(&self, stmt: &Stmt) -> bool {
        matches!(
            stmt,
            Stmt::Assign {
                name,
                expr: Expr::Literal(_) | Expr::Host(_),
                op: AssignOp::Bind,
                ..
            } if self.unit_names.contains(name)
                && !self.hidden.iter().any(|own| own.contains(name))
        )
    }
}

impl VisitMut for Taker<'_> {
    // ast-walkers: allow -- a `VisitMut` impl that keeps the body's own names.
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        let own = crate::ast::scope_members(body)
            .filter_map(|member| match member {
                Stmt::VarDecl { name, .. } => Some(name.clone()),
                _ => None,
            })
            .collect();
        self.hidden.push(own);
        for stmt in body {
            self.visit_stmt_mut(stmt);
        }
        self.hidden.pop();
    }

    // ast-walkers: allow -- stops at the blocks and routines of a body,
    // whose replays the nested lift takes; every other variant goes on through `walk_stmt_mut`.
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        match stmt {
            Stmt::ClassDecl { .. } | Stmt::Package { .. } => self.take_from_package(stmt),
            Stmt::Block(_)
            | Stmt::If { .. }
            | Stmt::For { .. }
            | Stmt::While { .. }
            | Stmt::Loop { .. }
            | Stmt::Given { .. }
            | Stmt::When { .. }
            | Stmt::SubDecl { .. }
            | Stmt::MethodDecl { .. }
            | Stmt::RoleDecl { .. }
            | Stmt::Phaser { .. } => {}
            _ => walk_stmt_mut(self, stmt),
        }
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        match expr {
            Expr::PhaserExpr {
                kind: PhaserKind::Begin,
                body,
            } => {
                let (taken, kept) = std::mem::take(body)
                    .into_iter()
                    .partition(|stmt| self.is_unit_binding(stmt));
                self.taken.extend::<Vec<Stmt>>(taken);
                *body = kept;
            }
            Expr::Block(_)
            | Expr::AnonSub { .. }
            | Expr::AnonSubParams { .. }
            | Expr::Lambda { .. } => {}
            _ => walk_expr_mut(self, expr),
        }
    }
}
