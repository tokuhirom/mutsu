//! Which frame-lexical routines (ADR-0113) need their hoisted registration.
//!
//! A `my sub` is declared twice per entry of its body: once at the entry, so
//! that a statement above the declaration can call it, and once in sequence.
//! The first one seeds the cells of the free variables, which are then
//! declared through those cells, and the second binds the same aliases again
//! (#23855). When nothing above the declaration can run the routine, the
//! in-sequence one alone does the whole work, and this pass takes the hoisted
//! op out.

use super::frame_lexical_ast_scan::stmt_names;
use super::*;
use crate::ast_visit::{Visit, walk_expr, walk_stmt};
use crate::opcode::CompiledDeclPlanRef;
use std::collections::HashSet;

/// Whether a phaser, a `CATCH`/`CONTROL` block or a `goto` of a body could run
/// one of `routines` out of the textual order: `LEAVE { f() }` also runs when
/// the body returned above `my sub f`.
struct OutOfOrder<'a> {
    routines: &'a [Symbol],
    found: bool,
}

impl<'ast> Visit<'ast> for OutOfOrder<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found {
            return;
        }
        match stmt {
            Stmt::Goto(..) => self.found = true,
            Stmt::Phaser { .. } | Stmt::DocPhaser(..) | Stmt::Catch(..) | Stmt::Control(..) => {
                self.found = names_any(stmt, self.routines);
            }
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found {
            return;
        }
        if let Expr::PhaserExpr { body, .. } = expr {
            self.found = body.iter().any(|stmt| names_any(stmt, self.routines));
            return;
        }
        walk_expr(self, expr);
    }
}

// Cost: O(n * r), n = size of `stmt`'s AST, r = `routines`.
fn names_any(stmt: &Stmt, routines: &[Symbol]) -> bool {
    routines.iter().any(|r| stmt_names(stmt, r.as_str()))
}

/// The routines `body` declares that no statement above their declaration
/// names, directly or through a sibling, with the variables `body` declares
/// above each. Empty unless every routine of `body` is in `lexicals`: one that
/// keeps the registry path can be reached in ways this does not follow.
// Cost: O(n * r), n = size of `body`'s AST, r = the routines it declares.
fn unused_before_declaration<'a>(
    body: &'a [Stmt],
    lexicals: &HashSet<Symbol>,
) -> Vec<(Symbol, HashSet<&'a str>)> {
    let routines: Vec<Symbol> = body
        .iter()
        .filter_map(|stmt| match stmt {
            Stmt::SubDecl { name, .. } => Some(*name),
            _ => None,
        })
        .collect();
    if !routines.iter().all(|r| lexicals.contains(r)) {
        return Vec::new();
    }
    let mut order = OutOfOrder {
        routines: &routines,
        found: false,
    };
    for stmt in body {
        order.visit_stmt(stmt);
    }
    if order.found {
        return Vec::new();
    }
    let mut out = Vec::new();
    let mut declared: HashSet<&str> = HashSet::new();
    for stmt in body {
        match stmt {
            Stmt::SubDecl { name, .. } => {
                // `MONKEY-SEE-NO-EVAL` is called by its hoisted registration.
                if name.as_str() != "MONKEY-SEE-NO-EVAL" {
                    out.push((*name, declared.clone()));
                }
            }
            // From here on a sibling can run, and call what is below.
            _ if names_any(stmt, &routines) => break,
            Stmt::VarDecl { name, .. } => {
                declared.insert(name);
            }
            _ => {}
        }
    }
    out
}

impl Compiler {
    /// Take out the hoisted registration of every routine in `lexicals`, the
    /// frame lexicals of `body`, that nothing can call before its declaration.
    // Cost: O(n * r + o), n = size of `body`'s AST, r = its routines, o = the
    // chunk's ops and declarations.
    pub(super) fn drop_unused_routine_hoists(&mut self, body: &[Stmt], lexicals: &HashSet<Symbol>) {
        let unused = unused_before_declaration(body, lexicals);
        if unused.is_empty() {
            return;
        }
        let mut dropped: HashSet<(Symbol, Option<u64>)> = HashSet::new();
        for at in 0..self.code.ops.len() {
            let OpCode::RegisterDecl(idx) = self.code.ops[at] else {
                continue;
            };
            let Some(CompiledDeclPlanRef::Sub(plan)) = self.code.decl_plans.get(idx as usize)
            else {
                continue;
            };
            let plan = &self.code.sub_decl_plans[*plan as usize];
            if !plan.pass.hoisted {
                continue;
            }
            let Some((_, declared)) = unused.iter().find(|(name, _)| *name == plan.name) else {
                continue;
            };
            // A cell seeded for a variable whose declaration is not plainly
            // above the routine is one that declaration still has to adopt.
            let settled = plan.hoist_seed_slots.iter().all(|&slot| {
                self.code
                    .locals
                    .get(slot as usize)
                    .is_some_and(|name| declared.contains(name.as_str()))
            });
            if settled {
                dropped.insert((plan.name, plan.fingerprint));
                self.code.ops[at] = OpCode::Jump(at as i32 + 1);
            }
        }
        // Nothing registers these at the entry of the body any more: the
        // declaration in its place makes the clone of each run.
        for plan in &mut self.code.sub_decl_plans {
            let twin = plan.pass.hoisted_twin.or(plan.fingerprint);
            if plan.pass.entered && dropped.contains(&(plan.name, twin)) {
                plan.pass.entered = false;
            }
        }
    }
}
