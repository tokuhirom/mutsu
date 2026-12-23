//! Whether a parameter's `where` clause can set the routine's `$/`.

use super::{Expr, ParamDef};
use crate::ast_visit::{Visit, walk_expr};
use crate::token_kind::TokenKind;

/// Whether `expr` can only name a type: a smiley type (`Numeric:D`) or a
/// built-in one (`Pair`). A smartmatch against it is a type check, which
/// leaves `$/` alone. Another bare word may be a constant holding a regex.
// Cost: O(1), one catalog lookup.
fn names_a_type(expr: &Expr) -> bool {
    let Expr::BareWord(name) = expr else {
        return false;
    };
    name.ends_with(":D")
        || name.ends_with(":U")
        || crate::builtin_types::catalog::builtin_type_info(name).is_some()
}

/// Finds a regex match (`m/.../`) or a smartmatch against anything but a type
/// (`$x ~~ $regex`) anywhere in a `where` clause; either one stores its result
/// in `$/`.
#[derive(Default)]
struct SetsMatchVar {
    found: bool,
}

impl<'ast> Visit<'ast> for SetsMatchVar {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found {
            return;
        }
        match expr {
            Expr::MatchRegex(_)
            | Expr::MatchRegexTree { .. }
            | Expr::MatchRegexDynamicAdverbs { .. } => self.found = true,
            Expr::Binary {
                op: TokenKind::SmartMatch,
                right,
                ..
            } if !names_a_type(right) => self.found = true,
            _ => walk_expr(self, expr),
        }
    }
}

impl ParamDef {
    /// Whether the `where` clause may set `$/` -- a regex match (`where
    /// m/.../`) or a smartmatch against no type (`where .uc ~~ $re`), at any depth -- whose
    /// match is the `$/` the routine's body sees (`$<year>`, `$0`). Such a
    /// clause runs at bind time even when multi resolution already verified
    /// it, because resolution ran it in a scope that discarded `$/`.
    // Cost: O(n), n = number of nodes in the `where` clause (early exit on
    // the first match).
    pub fn where_is_regex_match(&self) -> bool {
        self.where_constraint.as_deref().is_some_and(|expr| {
            // A bare regex as the whole clause (`where /^(\d)/`) is
            // smartmatched against the argument, which sets `$/` too
            // (#21554, Clifford's `multi method new(Str $ where /.../)`).
            if matches!(expr, Expr::RegexLiteral { .. }) {
                return true;
            }
            let mut scan = SetsMatchVar::default();
            scan.visit_expr(expr);
            scan.found
        })
    }
}
