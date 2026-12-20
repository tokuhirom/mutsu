//! Whether an inline map/grep body reads its plain `$name` parameters only
//! through the compiler's slots (#22907, ADR-22833 D4).
//!
//! An inline `.map`/`.grep` loop used to bind each parameter in the consuming
//! frame's env by name for every element, and the body's frame setup copied
//! it back into the parameter's slot. A body that cannot reach a parameter by
//! name lets the loop seed hidden slots instead and skip the env bind.
//!
//! The proof is the `given`/`with` slot-closure allow-list (ADR-19613 D2,
//! `given_topic_slot.rs`): it already refuses everything that reads a lexical
//! by name -- a nested closure, `EVAL`, a pseudo-package, a phaser -- and a
//! callee cannot see the caller's lexicals. On top of it a parameter is
//! read-only, so a body that writes one (`$x = ...`, `$x++`, `$x op= ...`,
//! `$x := ...`) keeps the env bind, whose read-only mark refuses the write.

use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};
use crate::token_kind::TokenKind;

/// Whether `body` can read the parameters `names` (sigil-less) from slots alone.
// Cost: O(n * p), n = AST nodes of the body, p = parameters.
pub fn loop_params_slot_closed(body: &[Stmt], names: &[String]) -> bool {
    if !super::given_topic_slot::topic_slot_closed(body, true) {
        return false;
    }
    let mut scan = WriteScan { names, ok: true };
    for stmt in body {
        scan.visit_stmt(stmt);
        if !scan.ok {
            return false;
        }
    }
    true
}

struct WriteScan<'a> {
    names: &'a [String],
    ok: bool,
}

impl WriteScan<'_> {
    fn is_param(&self, name: &str) -> bool {
        self.names.iter().any(|n| n == name)
    }

    fn is_param_var(&self, expr: &Expr) -> bool {
        matches!(expr, Expr::Var(name) if self.is_param(name))
    }
}

impl<'ast> Visit<'ast> for WriteScan<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if !self.ok {
            return;
        }
        if let Stmt::Assign { name, .. } = stmt
            && self.is_param(name)
        {
            self.ok = false;
            return;
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !self.ok {
            return;
        }
        let writes = match expr {
            Expr::AssignExpr { name, .. } => self.is_param(name),
            Expr::CompoundAssign { target, .. } => self.is_param_var(target),
            Expr::Unary { op, expr, .. } | Expr::PostfixOp { op, expr } => {
                matches!(op, TokenKind::PlusPlus | TokenKind::MinusMinus) && self.is_param_var(expr)
            }
            _ => false,
        };
        if writes {
            self.ok = false;
            return;
        }
        walk_expr(self, expr);
    }
}
