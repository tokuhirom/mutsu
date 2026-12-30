//! The order of two plain real operands that the comparison operators can
//! answer without the numeric bridge: a `Num` against an `Int`, and a `Rat`
//! against an `Int` or another `Rat`. The core moments (`Date`, `DateTime`,
//! `Instant`, `Duration`) are answered here too, for the operators' `+` and
//! `-` as well.

use crate::builtins::arith::moment;
use crate::runtime::Interpreter;
use crate::value::{Value, ValueView};
use std::cmp::Ordering;

/// The order of `left` and `right` when both are plain reals of a shape this
/// answers directly: `Some(None)` is an unordered pair (a `NaN`), `None` a
/// shape left to the general path.
///
/// A `Num` against an `Int` compares as two `Num`s, as the numeric bridge
/// would. A `Rat` against an `Int` or a `Rat` compares exactly by
/// cross-multiplying in `i128`, which cannot overflow for `i64` parts; a
/// `Rat` with a zero denominator (`Inf`, `NaN` as a Rat) takes the general
/// path.
// Cost: O(1).
pub(super) fn small_real_order(left: &Value, right: &Value) -> Option<Option<Ordering>> {
    let cross = |an: i64, ad: i64, bn: i64, bd: i64| {
        (an as i128 * bd as i128).cmp(&(bn as i128 * ad as i128))
    };
    match (left.view(), right.view()) {
        (ValueView::Num(a), ValueView::Int(b)) => Some(a.partial_cmp(&(b as f64))),
        (ValueView::Int(a), ValueView::Num(b)) => Some((a as f64).partial_cmp(&b)),
        (ValueView::Rat(n, d), ValueView::Int(b)) if d > 0 => Some(Some(cross(n, d, b, 1))),
        (ValueView::Int(a), ValueView::Rat(n, d)) if d > 0 => Some(Some(cross(a, 1, n, d))),
        (ValueView::Rat(an, ad), ValueView::Rat(bn, bd)) if ad > 0 && bd > 0 => {
            Some(Some(cross(an, ad, bn, bd)))
        }
        _ => None,
    }
}

impl Interpreter {
    /// [`moment::order`], unless the program has a class of its own under the
    /// name of a moment: its objects are not told apart by the class name.
    // Cost: O(d + l), as `moment::order`.
    pub(super) fn core_moment_order(
        &self,
        left: &Value,
        right: &Value,
    ) -> Option<Option<Ordering>> {
        let order = moment::order(left, right)?;
        (!self.declares_a_moment_class()).then_some(order)
    }

    /// Whether `left + right` / `left - right` is that of
    /// `arith_add`/`arith_sub` as the operands stand.
    // Cost: O(1).
    pub(super) fn core_moment_pair(&self, left: &Value, right: &Value) -> bool {
        moment::is_settled_pair(left, right) && !self.declares_a_moment_class()
    }

    // Cost: O(1).
    fn declares_a_moment_class(&self) -> bool {
        let declared = &self.types.user_declared_classes;
        !declared.is_empty()
            && ["Date", "DateTime", "Instant", "Duration"]
                .iter()
                .any(|class| declared.contains(*class))
    }
}
