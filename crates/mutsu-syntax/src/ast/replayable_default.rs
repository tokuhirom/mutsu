//! Which parameter defaults may be evaluated again without a trace, over the
//! typed AST visitor (ADR-0137).

use super::Expr;
use crate::ast_visit::{Visit, walk_expr};
use crate::token_kind::TokenKind;

struct Replayable(bool);

impl<'ast> Visit<'ast> for Replayable {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        let plain = match expr {
            Expr::Literal(_)
            | Expr::LiteralSrc(..)
            | Expr::Var(_)
            | Expr::ArrayVar(_)
            | Expr::HashVar(_)
            | Expr::BareWord(..)
            | Expr::Grouped(_)
            | Expr::ArrayLiteral(_)
            | Expr::BracketArray(..) => true,
            Expr::Binary { op, .. } | Expr::Unary { op, .. } => matches!(
                op,
                TokenKind::Plus | TokenKind::Minus | TokenKind::Star | TokenKind::Slash
            ),
            _ => false,
        };
        self.0 &= plain;
        if self.0 {
            walk_expr(self, expr);
        }
    }
}

/// Whether the default `expr` only reads constants, types and variables and
/// does arithmetic on them: evaluating it a second time, its value thrown
/// away, changes nothing a program can see.
// Cost: O(n), n = the expression's nodes.
pub fn default_is_replayable(expr: &Expr) -> bool {
    let mut v = Replayable(true);
    v.visit_expr(expr);
    v.0
}
