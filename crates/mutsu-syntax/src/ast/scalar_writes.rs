//! Whether a block assigns or steps a scalar by name.
//!
//! A pointy parameter without `is rw`, `is copy` or `is raw` is read-only. The
//! statements that bind one as an ordinary scalar of the surrounding frame
//! (`if COND -> $x`, `while COND -> $x`) ask this, and bind it through the form
//! that refuses a write only for a block that contains one.

use super::{Expr, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr};
use crate::token_kind::TokenKind;

struct ScalarWrites<'a> {
    name: &'a str,
    found: bool,
}

impl<'ast> Visit<'ast> for ScalarWrites<'_> {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        if let Expr::CompoundAssign { target, .. }
        | Expr::PostfixOp {
            op: TokenKind::PlusPlus | TokenKind::MinusMinus,
            expr: target,
        }
        | Expr::Unary {
            op: TokenKind::PlusPlus | TokenKind::MinusMinus,
            expr: target,
            ..
        } = expr
        {
            self.found |= matches!(target.peel_parens(), Expr::Var(name) if name == self.name);
        }
        if !self.found {
            walk_expr(self, expr);
        }
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        self.found |= matches!(kind, NameKind::AssignTarget) && name == self.name;
    }
}

/// Whether `body` assigns or steps the scalar `name`, given with or without its
/// `$`, nested blocks included. An `@`, `%` or `&` name is no scalar.
// Cost: O(n), n = AST nodes of the body.
pub fn writes_scalar(body: &[Stmt], name: &str) -> bool {
    if name.starts_with(['@', '%', '&']) {
        return false;
    }
    let mut writes = ScalarWrites {
        name: name.trim_start_matches('$'),
        found: false,
    };
    for stmt in body {
        writes.visit_stmt(stmt);
    }
    writes.found
}
