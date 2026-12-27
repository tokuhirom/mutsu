//! Value-form `BEGIN`s of a type's body, run where they are written (#23411).
//!
//! Rakudo applies the traits of a type's header, then compiles the body, so a
//! `BEGIN` in the body runs after them and sees what they did:
//!
//! ```raku
//! class C is table("foo") { my $x = BEGIN { C.^table } }
//! ```
//!
//! A statement-form `BEGIN` of the body already runs while the prologue
//! declares the type. This pass makes one of a value-form `BEGIN`: the
//! statement stores the value in a unit-level slot, and the member reads it.

use super::cell_ast::{slot_read, value_slot};
use super::walk::replayed_bindings;
use super::{Walker, next_slot};
use crate::ast::{Expr, PhaserKind, Stmt};
use crate::ast_visit::{VisitMut, walk_expr_mut, walk_stmt_mut};

struct Values<'a, 'w> {
    walker: &'a mut Walker<'w>,
    /// The statements that fill the slots of the current member.
    found: Vec<Stmt>,
}

impl VisitMut for Values<'_, '_> {
    // A nested scope's `BEGIN`s are its own.
    fn visit_stmts_mut(&mut self, _: &mut Vec<Stmt>) {}

    // Cost: O(n), n = size of `expr`.
    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        let Expr::PhaserExpr {
            kind: PhaserKind::Begin,
            body,
        } = expr
        else {
            if !matches!(
                expr,
                Expr::Block(_)
                    | Expr::AnonSub { .. }
                    | Expr::AnonSubParams { .. }
                    | Expr::Lambda { .. }
            ) {
                walk_expr_mut(self, expr);
            }
            return;
        };
        // One that ran at parse time has only its bindings left.
        if replayed_bindings(body).is_some() {
            return;
        }
        let container = self.walker.begin_container_tail(body);
        let own_scalar = crate::runtime::phasers::ends_with_own_scalar(body);
        let slot = next_slot(crate::anon_names::BEGIN_VALUE_SLOT_PREFIX);
        self.walker.lifted.decls.push(value_slot(&slot));
        let store = Stmt::Assign {
            name: slot.clone(),
            expr: Expr::DoBlock {
                body: std::mem::take(body),
                label: None,
                origin: crate::ast::DoBlockOrigin::Desugar,
            },
            op: if own_scalar {
                crate::ast::AssignOp::Bind
            } else {
                crate::ast::AssignOp::Assign
            },
            target_is_sigilless: false,
        };
        self.found.push(Stmt::Phaser {
            spans: Default::default(),
            kind: PhaserKind::Begin,
            body: vec![store],
            condition: None,
            end_index: None,
            bare: false,
            scope: 0,
        });
        *expr = match container {
            Some(var) => Expr::Var(var),
            None if own_scalar => Expr::Var(slot),
            None => slot_read(slot),
        };
    }
}

impl Walker<'_> {
    /// Put a statement `BEGIN` ahead of each member of the type body `body`
    /// that holds a value-form one. An attribute's default is left to
    /// [`Walker::lift_attribute_begin`] unless `attributes` says that it has
    /// to wait for the type's traits.
    // Cost: O(n), n = size of the members, besides the nested scopes.
    pub(super) fn state_begin_values(&mut self, body: &mut Vec<Stmt>, attributes: bool) {
        let mut out = Vec::with_capacity(body.len());
        for mut member in std::mem::take(body) {
            let attribute = matches!(&member, Stmt::HasDecl { .. })
                || matches!(&member, crate::ast::sequence!(inner)
                    if matches!(inner.first(), Some(Stmt::HasDecl { .. })));
            let searched = match &member {
                Stmt::VarDecl { constant, .. } => constant.is_none(),
                Stmt::Block(_)
                | Stmt::Phaser { .. }
                | Stmt::SubDecl { .. }
                | Stmt::MethodDecl { .. }
                | Stmt::TokenDecl { .. }
                | Stmt::RuleDecl { .. }
                | Stmt::ClassDecl { .. }
                | Stmt::RoleDecl { .. }
                | Stmt::Package { .. } => false,
                _ => !attribute || attributes,
            };
            if searched {
                let mut values = Values {
                    walker: self,
                    found: Vec::new(),
                };
                walk_stmt_mut(&mut values, &mut member);
                out.append(&mut values.found);
                // `my $r := BEGIN { $x }` binds the scalar itself (ADR-19885).
                if let Stmt::VarDecl { expr: Expr::Var(_), bind, marks, .. } = &mut member
                    && *bind == Some(crate::ast::bind_decl::BindKind::Scalar)
                {
                    marks.bound = true;
                }
            }
            out.push(member);
        }
        *body = out;
    }
}
