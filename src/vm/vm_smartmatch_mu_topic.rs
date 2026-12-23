//! `$topic ~~ 2` for a topic that is not an `Any`.
//!
//! `Numeric.ACCEPTS(Any:D)` answers `False` for a topic it cannot read as a
//! number (a `Pair`, a `Block`, a plain object, a `Failure`), whether the
//! number is written as a literal or held in a variable. A defined topic whose
//! class descends from `Mu` alone reaches `infix:<===>(Any, Any)` instead,
//! which has no candidate for it.

use super::*;

impl Interpreter {
    /// `Err` when matching `topic` against the number `matcher` finds no
    /// `infix:<===>` candidate; `Ok(())` lets the ordinary smartmatch run.
    // Cost: O(1) unless `topic` is an instance and `matcher` a number, then
    // the memoized type check of `type_matches_value`.
    pub(super) fn refuse_mu_numeric_topic(
        &mut self,
        topic: &Value,
        matcher: &Value,
    ) -> Result<(), RuntimeError> {
        if !matcher.is_numeric() || matches!(matcher.view(), ValueView::Whatever) {
            return Ok(());
        }
        let ValueView::Instance { class_name, .. } = topic.view() else {
            return Ok(());
        };
        // Reading the topic as a number handles a `Failure`.
        if crate::value::failure_class::is_failure_class(class_name) {
            topic.mark_failure_handled();
            return Ok(());
        }
        if self.type_matches_value("Any", topic) {
            return Ok(());
        }
        Err(RuntimeError::typed_msg(
            "X::Multi::NoMatch",
            format!(
                "Cannot resolve caller infix:<===>({}:D, {}:D); none of these signatures matches:",
                crate::runtime::utils::value_type_name(matcher),
                crate::value::user_facing_type_name(class_name.as_str()),
            ),
        ))
    }
}
