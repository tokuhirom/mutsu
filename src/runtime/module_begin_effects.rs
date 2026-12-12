//! Which `BEGIN` of a module unit runs at the module's parse (ADR-21056 M1).
//!
//! A `BEGIN` that ran at the module's parse leaves its values in the module's
//! variables, which the cached tree replays as their static values. Anything
//! else it did -- a stash binding (`OUR::<&f> := &g`), a method call on a
//! type, a routine call -- is in no cached tree, so a load from the cache
//! would miss it. Until the cache entry records that state (ADR-21056 §3 step
//! 3), a module's `BEGIN` runs at its parse only when its body passes this
//! allow-list: assignments to plain variables, output, and expressions built
//! from literals, variables and operators. Any other `BEGIN` waits for the
//! module's prologue, which runs it on every load.

use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};

/// Whether every effect of a module `BEGIN` with this `body` lands in the
/// module's variables (or is output), so a cache hit replays all of it.
// Cost: O(n), n = size of `body`.
pub(crate) fn module_begin_effects_replay(body: &[Stmt]) -> bool {
    let mut check = AllowList { ok: true };
    for stmt in body {
        check.visit_stmt(stmt);
    }
    check.ok
}

struct AllowList {
    ok: bool,
}

impl<'ast> Visit<'ast> for AllowList {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if !self.ok {
            return;
        }
        match stmt {
            Stmt::SetLine(..)
            | Stmt::Expr(_)
            | Stmt::Say(..)
            | Stmt::Put(..)
            | Stmt::Print(..)
            | Stmt::Note(..) => walk_stmt(self, stmt),
            // An assignment or binding to a plain variable: the replay
            // carries what it left.
            Stmt::Assign { name, expr, .. } if plain_name(name) => self.visit_expr(expr),
            _ => self.ok = false,
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !self.ok {
            return;
        }
        match expr {
            Expr::Literal(_)
            | Expr::LiteralSrc { .. }
            | Expr::Var(_)
            | Expr::ArrayVar(_)
            | Expr::HashVar(_)
            | Expr::Grouped(..)
            | Expr::StringInterpolation(..)
            | Expr::Binary { .. }
            | Expr::Unary { .. }
            | Expr::Ternary { .. }
            | Expr::ChainedCompare { .. }
            | Expr::ArrayLiteral(..)
            | Expr::BracketArray(..)
            | Expr::Hash(..)
            | Expr::Itemize(..) => walk_expr(self, expr),
            // A closure is a value the `BEGIN` hands on; its body runs
            // later. One the cache cannot hold makes the entry uncacheable.
            Expr::AnonSub { .. } | Expr::AnonSubParams { .. } | Expr::Lambda { .. } => {}
            Expr::Ast(node) => match node.as_ref() {
                crate::ast::parsed::ParsedExpr::Assign(assign)
                    if matches!(
                        &assign.target,
                        Expr::Var(name) | Expr::ArrayVar(name) | Expr::HashVar(name)
                            if plain_name(name)
                    ) =>
                {
                    self.visit_expr(&assign.source)
                }
                _ => self.ok = false,
            },
            _ => self.ok = false,
        }
    }
}

/// Whether `name` is a lexical of the unit, not a package, dynamic or
/// attribute variable (`$Foo::x`, `$*x`, `$!x`), whose write the replay of
/// the unit's variables would not carry.
// Cost: O(n), n = length of `name`.
fn plain_name(name: &str) -> bool {
    !crate::qualified::is_qualified_str(name) && !name.contains(['*', '!', '?', '.', '^', '='])
}
