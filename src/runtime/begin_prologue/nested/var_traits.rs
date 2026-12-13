//! A user variable trait as a BEGIN-time effect (ADR-0134 §5, #12278).
//!
//! In Raku a `trait_mod:<is>(Variable ...)` handler runs while the declaring
//! block is being compiled, so a handler that reads state a `BEGIN` left behind
//! sees the state in effect at the declaration. mutsu applies the trait when
//! the declaration executes, which is after every `BEGIN` of the unit has run.
//!
//! The declaration `my $x is foo(1);` of a nested scope is lifted the way a
//! `BEGIN` is: the trait application becomes a prologue effect over `$x`'s
//! static cell, ahead of every later `BEGIN`, and the declaration itself keeps
//! only the static half, starting from the cell on each entry.

use super::{Binding, BindingKind, Walker};
use crate::ast::{PhaserKind, Stmt};
use crate::var_trait_lift::{entry_phasers, liftable_traits, replay_call, seeded_decl, trait_body};

/// Gives the body of a class or package the phaser queues its variable traits
/// ask for (ADR-12131). The body runs when its declaration does, so the
/// declaration with a user trait moves to the head of the body with the traits
/// applied right after it, then the `ENTER` replay as the first statement of
/// the body and `LEAVE`/`KEEP`/`UNDO` phasers for the exit.
// Cost: O(n), n = number of statements in the body.
fn hoist_package_var_traits(body: &mut Vec<Stmt>) {
    if !body.iter().any(|s| liftable_traits(s, true).is_some()) {
        return;
    }
    let mut head = Vec::new();
    let mut exit = Vec::new();
    let mut rest = Vec::with_capacity(body.len());
    for stmt in std::mem::take(body) {
        let Some((name, applied)) = liftable_traits(&stmt, true) else {
            rest.push(stmt);
            continue;
        };
        // A scalar's initializer stays an assignment at the declaration's
        // position, after the traits applied at the head, so a descriptor a
        // handler bound sees it (`module { our $x is traced = 1 }`). Another
        // declaration with an initializer keeps its traits where they are.
        let init = match &stmt {
            Stmt::VarDecl {
                has_initializer: true,
                ..
            } if name.starts_with(['@', '%', '&']) => {
                rest.push(stmt);
                continue;
            }
            Stmt::VarDecl {
                has_initializer: true,
                expr,
                ..
            } => Some(expr.clone()),
            _ => None,
        };
        let site = super::next_slot("__var_trait_site_");
        let is_our = crate::var_trait_lift::declares_our(&stmt);
        let mut decl = stmt;
        crate::var_trait_lift::strip_user_traits(&mut decl);
        if let Some(init) = init {
            if let Stmt::VarDecl {
                expr,
                has_initializer,
                ..
            } = &mut decl
            {
                *expr = crate::ast::Expr::Literal(crate::ast::Literal::from(crate::value::Value::NIL));
                *has_initializer = false;
            }
            rest.push(Stmt::Assign {
                name: name.clone(),
                expr: init,
                op: crate::ast::AssignOp::Assign,
                target_is_sigilless: false,
            });
        }
        head.push(decl);
        head.extend(trait_body(&name, &applied, &site, "Block", is_our));
        head.push(replay_call(&name, &site, "ENTER"));
        exit.extend(entry_phasers(&name, &site).into_iter().skip(1));
    }
    head.append(&mut exit);
    head.append(&mut rest);
    *body = head;
}

struct PackageVarTraits;

impl crate::ast_visit::VisitMut for PackageVarTraits {
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        if let Stmt::ClassDecl { body, .. } | Stmt::Package { body, .. } = stmt {
            hoist_package_var_traits(body);
        }
        crate::ast_visit::walk_stmt_mut(self, stmt);
    }
}

/// [`hoist_package_var_traits`] for every class and package body in `stmts`.
// Cost: O(n), n = size of the unit's AST.
pub(crate) fn lift_package_var_traits(stmts: &mut Vec<Stmt>) {
    use crate::ast_visit::VisitMut;
    PackageVarTraits.visit_stmts_mut(stmts);
}

/// Lifts the traits of the unit-level scalar declarations in `stmts` (a
/// compilation unit's top level) into BEGIN phasers, and gives the unit's own
/// phaser queues the replays. A declaration without an initializer becomes its
/// static half followed by a `BEGIN` that applies the traits over it, so the
/// prologue runs the handlers before the mainline's `ENTER` queue does. Must
/// run before the unit's block phasers are split off.
// Cost: O(n), n = number of statements in the unit's top level.
pub(crate) fn lift_unit_var_traits(stmts: &mut Vec<Stmt>) {
    if !stmts.iter().any(|s| liftable_traits(s, true).is_some()) {
        return;
    }
    let mut out = Vec::with_capacity(stmts.len() + 2);
    let mut entry = Vec::new();
    for stmt in std::mem::take(stmts) {
        let Some((name, applied)) = liftable_traits(&stmt, true) else {
            out.push(stmt);
            continue;
        };
        let site = super::next_slot("__var_trait_site_");
        let is_our = crate::var_trait_lift::declares_our(&stmt);
        let mut decl = stmt;
        crate::var_trait_lift::strip_user_traits(&mut decl);
        out.push(decl);
        out.push(Stmt::Phaser { spans: Default::default(),
            kind: PhaserKind::Begin,
            body: trait_body(&name, &applied, &site, "Block", is_our),
            condition: None,
            end_index: None,
            bare: false,
            scope: 0,
        });
        entry.extend(entry_phasers(&name, &site));
    }
    entry.append(&mut out);
    *stmts = entry;
}

impl Walker<'_> {
    /// Lifts the trait application of the scalar declaration `stmt`, the
    /// statement at `index` of its scope. Returns whether it was lifted; when
    /// it was, `stmt` is left as the declaration's static half and bound.
    pub(super) fn lift_var_traits(&mut self, stmt: &mut Stmt, index: usize) -> bool {
        if self.frames.is_empty() {
            return false;
        }
        let in_role_body = self.current_frame().role.is_some();
        let Some((name, applied)) = liftable_traits(stmt, true) else {
            return false;
        };
        // `Variable.block.add_phaser` files its phaser under this site; the
        // scope's own phaser queues replay them.
        let site = super::next_slot("__var_trait_site_");
        let owner = match self.current_frame().owner {
            "" => "Block",
            owner => owner,
        };
        let body = trait_body(
            &name,
            &applied,
            &site,
            owner,
            crate::var_trait_lift::declares_our(stmt),
        );
        let mut stripped = stmt.clone();
        crate::var_trait_lift::strip_user_traits(&mut stripped);
        self.bind_decl(&stripped, Some(index));
        if let Some(Binding {
            kind: BindingKind::Local { lifted_traits, .. },
            ..
        }) = self.current_frame().bindings.last_mut()
        {
            *lifted_traits = true;
        }
        if self.lift(&body, None, &PhaserKind::Begin) {
            if !in_role_body {
                self.current_frame().entry.extend(entry_phasers(&name, &site));
            }
            // A role body keeps its declaration where the composition looks
            // for it: there is no replayed ENTER queue to seed the value from.
            *stmt = if in_role_body {
                stripped
            } else {
                seeded_decl(&name, stripped)
            };
            return true;
        }
        self.current_frame().bindings.pop();
        false
    }
}
