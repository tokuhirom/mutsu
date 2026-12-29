//! `$x ~~ { $_ = 5 }`, `when { s/a/b/ }`: a block on the right of a match that
//! writes its topic. The match calls the block with its left side, so the write
//! reaches the variable there, and dies when there is a plain value (#23643).
//! Compiled as that call. So is one that writes the variable on the left
//! (`$x ~~ { $x = 2; $_ == 2 }`): the topic is the variable's container.

use super::Compiler;
use crate::ast::Expr;
use crate::opcode::OpCode;
use crate::token_kind::TokenKind;

/// The call of `matcher` with `topic` as its argument, as a `Bool`, when it is
/// a block that writes its topic, or the container the topic is read from.
// Cost: O(1) unless `matcher` is a block; then O(n), n = its size.
pub(super) fn topic_writing_call(topic: &Expr, matcher: &Expr) -> Option<Expr> {
    match matcher {
        Expr::AnonSub {
            body,
            is_block: true,
            ..
        } if super::body_scans::writes_topic(body)
            || super::late_writes::writes_container_of(topic, matcher) =>
        {
            Some(called_with(matcher, topic))
        }
        // `%h<a> ~~ -> $x is rw { ... }` binds the element's container.
        Expr::AnonSubParams {
            param_defs,
            declarator: crate::ast::RoutineDeclarator::PointyBlock,
            ..
        } if matches!(topic.peel_parens(), Expr::Index { .. })
            && matches!(&param_defs[..], [param]
                if param.sigilless || param.traits.iter().any(|t| t == "rw" || t == "raw")) =>
        {
            Some(called_with(matcher, topic))
        }
        _ => None,
    }
}

/// `?matcher(topic)`.
// Cost: O(s), s = size of both (cloned).
fn called_with(matcher: &Expr, topic: &Expr) -> Expr {
    Expr::Unary {
        op: TokenKind::Question,
        word: false,
        expr: Box::new(Expr::CallOn {
            target: Box::new(matcher.clone()),
            args: vec![topic.clone()],
        }),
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
