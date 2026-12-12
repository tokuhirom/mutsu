//! Recognizing an argument expression that builds a junction.

use super::*;

impl Compiler {
    /// Whether `expr` syntactically builds a junction: an `any`/`all`/`one`/
    /// `none` call or a `|`/`&`/`^` infix. The listop `map`/`grep` rewrite
    /// keeps the sub call for such a code argument (#21223).
    // Cost: O(1).
    pub(super) fn is_junction_constructor(expr: &Expr) -> bool {
        match expr {
            Expr::Call { name, .. } => {
                matches!(name.resolve().as_str(), "any" | "all" | "one" | "none")
            }
            Expr::Binary { op, .. } => {
                matches!(
                    op,
                    TokenKind::Pipe | TokenKind::Ampersand | TokenKind::Caret
                )
            }
            _ => false,
        }
    }
}
