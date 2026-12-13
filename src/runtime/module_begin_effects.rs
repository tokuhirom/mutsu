//! What a cache hit does with a module `BEGIN` that ran at the module's parse
//! (ADR-21056 M1, amendment A2).
//!
//! A `BEGIN` that ran at the module's parse leaves its values in the module's
//! variables, which the cached tree replays as their static values. Anything
//! else it did -- a stash binding (`OUR::<&f> := &g`), a method call on a
//! type, a routine call -- is in no cached tree, so a load from the cache
//! would miss it. A `BEGIN` whose body passes this allow-list (assignments to
//! plain variables, output, and expressions built from literals, variables
//! and operators) is *replay-safe*: the tree keeps its replay alone. Any other
//! is *replay-unsafe*: the tree keeps both forms (`Stmt::BeginRanAtParse`),
//! and a compile from the cached tree runs the `BEGIN` again in the module's
//! prologue (ADR-18012 §2.3, per `BEGIN`).

use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, VisitMut, walk_expr, walk_expr_mut, walk_stmt, walk_stmt_mut};

/// Settle each two-form `BEGIN` of a module's tree (`Stmt::BeginRanAtParse`)
/// into the one form a compile of this load emits: its replay when this
/// process's parse ran it, its body as written otherwise (a load from the
/// cached tree, which holds no replay). Whether a replay was taken: the load
/// then caches no bytecode, which the next load compiles from the cached
/// tree and writes (ADR-21056 A2).
// Cost: O(n), n = size of `stmts`.
pub(crate) fn settle_begins_ran_at_parse(stmts: &mut [Stmt]) -> bool {
    struct Settle(bool);
    // Cost: O(1) besides the move of `body`'s statements.
    fn settle(body: &mut Vec<Stmt>, taken: &mut bool) {
        if matches!(body.as_slice(), [Stmt::BeginRanAtParse { .. }])
            && let Some(Stmt::BeginRanAtParse {
                body: written,
                replay,
            }) = body.pop()
        {
            *body = match replay {
                Some(replay) => {
                    *taken = true;
                    replay
                }
                None => written,
            };
        }
    }
    impl VisitMut for Settle {
        // A value-form one stands in its expression's place.
        fn visit_expr_mut(&mut self, expr: &mut Expr) {
            if let Expr::PhaserExpr { body, .. } = expr {
                settle(body, &mut self.0);
            }
            walk_expr_mut(self, expr);
        }

        fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
            if let Stmt::Phaser { body, .. } = stmt {
                settle(body, &mut self.0);
            }
            walk_stmt_mut(self, stmt);
        }
    }
    let mut settle = Settle(false);
    for stmt in stmts {
        settle.visit_stmt_mut(stmt);
    }
    settle.0
}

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
            Stmt::Assign { name, .. } if plain_name(name) => walk_stmt(self, stmt),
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
                    walk_expr(self, expr)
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
