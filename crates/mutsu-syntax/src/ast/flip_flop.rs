//! The flip-flop operators.

use crate::ast::Expr;

/// Whether `name` is one of the flip-flop operators.
// Cost: O(1).
pub fn is_flip_flop_name(name: &str) -> bool {
    matches!(
        name,
        "ff" | "^ff" | "ff^" | "^ff^" | "fff" | "^fff" | "fff^" | "^fff^"
    )
}

/// Whether `expr` is a flip-flop, which holds a hidden `state` variable of
/// the block it is in.
// Cost: O(1).
pub fn is_flip_flop(expr: &Expr) -> bool {
    matches!(expr, Expr::InfixFunc { name, modifier: None, .. } if is_flip_flop_name(name))
}
