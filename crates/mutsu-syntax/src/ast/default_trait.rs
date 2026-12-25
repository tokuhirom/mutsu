//! When the argument of `is default(...)` on a variable or an attribute is
//! evaluated.
//!
//! Rakudo applies the trait while it compiles the declaration, so the
//! argument is evaluated once, then: a variable the program fills later still
//! has its static value (`my $t = 5; has $.x is default($t)` gives `(Any)`),
//! and every object shares the one value (#24050). The parse evaluates it when
//! the compile-time loader takes it, and the BEGIN prologue otherwise.

use super::Expr;
use crate::ast_visit::{Visit, walk_expr};

/// Whether evaluating an expression now or later can differ: it reads a
/// variable or calls something, outside the closures it only creates.
struct TimeDependent(bool);

impl<'ast> Visit<'ast> for TimeDependent {
    // Cost: O(n), n = size of `expr`.
    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::Var(_)
            | Expr::ArrayVar(_)
            | Expr::HashVar(_)
            | Expr::Call { .. }
            | Expr::MethodCall { .. } => self.0 = true,
            Expr::AnonSub { .. } | Expr::AnonSubParams { .. } | Expr::Lambda { .. } => {}
            _ if self.0 => {}
            _ => walk_expr(self, expr),
        }
    }
}

/// What a `BEGIN` in the place of the trait's argument `expr` evaluates, or
/// `None` when the time makes no difference to it.
// Cost: O(n), n = size of `expr`.
pub fn begin_argument(expr: &Expr) -> Option<Expr> {
    if matches!(expr, Expr::PhaserExpr { .. }) {
        return None;
    }
    let mut depends = TimeDependent(false);
    depends.visit_expr(expr);
    depends.0.then(|| match expr {
        // The trait takes the value of a scalar, not its container.
        Expr::Var(_) => Expr::ZenSlice(Box::new(expr.clone())),
        _ => expr.clone(),
    })
}
