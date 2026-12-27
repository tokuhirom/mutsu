//! The condition an `unless` or `until` tests: the opposite of the written one.

use super::{Expr, Literal};
use crate::token_kind::TokenKind;

impl Expr {
    /// `!self`, for a condition written after `unless` or `until`. A primed
    /// condition (`until * == 3`) is a `WhateverCode`, which is true, as `*` is:
    /// a written `!` would become a part of it instead of testing it.
    // Cost: O(1).
    #[must_use]
    pub fn negated_condition(self) -> Expr {
        let primed = matches!(
            self.peel_parens(),
            Expr::Whatever | Expr::WhateverArg | Expr::WhateverCurry(..)
        );
        let tested = match primed {
            true => Expr::Literal(Literal::truth(true)),
            false => self,
        };
        Expr::Unary {
            op: TokenKind::Bang,
            expr: Box::new(tested),
            word: false,
        }
    }
}
