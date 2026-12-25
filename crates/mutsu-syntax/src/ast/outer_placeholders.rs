//! Reads of an enclosing block's placeholders from a frame of its own.

use super::{Expr, Stmt};
use crate::ast_visit::{VisitMut, walk_expr_mut, walk_stmts_mut};

struct ReadOuter;

impl VisitMut for ReadOuter {
    // ast-walkers: allow -- rewrites one frame's reads through the shared walker
    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if let Expr::Var(name) | Expr::ArrayVar(name) | Expr::HashVar(name) | Expr::CodeVar(name) =
            expr
            && let Some(bare) = name.strip_prefix(['^', ':'])
            && !bare.is_empty()
        {
            *name = bare.to_string();
            return;
        }
        // A block in it has placeholders of its own.
        if !super::scope_scan::opens_own_scope(expr) {
            walk_expr_mut(self, expr);
        }
    }
}

/// `body`, the statement of a `start EXPR` without a block, with `$^a` spelled
/// `$a`: the enclosing block declares the parameter, and the statement, which
/// runs in a frame of its own, reads it as a variable around it.
// Cost: O(n), n = size of the statement.
pub fn read_outer_placeholders(body: &[Stmt]) -> Vec<Stmt> {
    let mut body = body.to_vec();
    walk_stmts_mut(&mut ReadOuter, &mut body);
    body
}
