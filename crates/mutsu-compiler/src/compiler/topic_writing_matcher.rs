//! `$x ~~ { $_ = 5 }`, `when { s/a/b/ }`: a block on the right of a match that
//! writes its topic. The match calls the block with its left side, so the write
//! reaches the variable there, and dies when there is a plain value (#23643).
//! Compiled as that call.

use super::Compiler;
use crate::ast::Expr;
use crate::opcode::OpCode;
use crate::token_kind::TokenKind;

/// The call of `matcher` with `topic` as its argument, as a `Bool`, when it is
/// a block that writes its topic.
// Cost: O(1) unless `matcher` is a block; then O(n), n = its size.
pub(super) fn topic_writing_call(topic: &Expr, matcher: &Expr) -> Option<Expr> {
    match matcher {
        Expr::AnonSub {
            body,
            is_block: true,
            ..
        } if super::body_scans::writes_topic(body) => Some(Expr::Unary {
            op: TokenKind::Question,
            word: false,
            expr: Box::new(Expr::CallOn {
                target: Box::new(matcher.clone()),
                args: vec![topic.clone()],
            }),
        }),
        _ => None,
    }
}

impl Compiler {
    /// Compile `left ~~ right` (`!~~` when `negate`) for a block that writes
    /// its topic; `false` leaves any other match to the ordinary path.
    // Cost: as `topic_writing_call`, plus the call's.
    pub(super) fn compile_topic_writing_match(
        &mut self,
        left: &Expr,
        right: &Expr,
        negate: bool,
    ) -> bool {
        let Some(call) = topic_writing_call(left, right) else {
            return false;
        };
        self.compile_expr(&call);
        if negate {
            self.code.emit(OpCode::Not);
        }
        true
    }
}
