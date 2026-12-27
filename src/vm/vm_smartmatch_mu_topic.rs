//! `$topic ~~ 2` for a topic that is not an `Any`.
//!
//! `Numeric.ACCEPTS(Any:D)` answers `False` for a topic it cannot read as a
//! number (a `Pair`, a `Block`, a plain object, a `Failure`), whether the
//! number is written as a literal or held in a variable. A defined topic whose
//! class descends from `Mu` alone reaches `infix:<===>(Any, Any)` instead,
//! which has no candidate for it.
//!
//! `$topic ~~ 1..3` compares the topic with the range's ends, which a value or
//! a type object outside `Any` cannot be: `X::Range::Incomparable`.

use super::*;

impl Interpreter {
    /// `Err` when `topic`, which is not an `Any`, cannot be matched against the
    /// number or the range `matcher`; `Ok(())` lets the ordinary smartmatch run.
    // Cost: O(1) unless `topic` is an instance or a type object and `matcher` a
    // number or a range, then the memoized type check of `type_matches_value`.
    pub(super) fn refuse_mu_topic(
        &mut self,
        topic: &Value,
        matcher: &Value,
    ) -> Result<(), RuntimeError> {
        if matcher.is_range() {
            return self.refuse_mu_range_topic(topic, matcher);
        }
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

    // Cost: as `refuse_mu_topic`, with the range as the matcher.
    pub(crate) fn refuse_mu_range_topic(
        &mut self,
        topic: &Value,
        range: &Value,
    ) -> Result<(), RuntimeError> {
        if !matches!(
            topic.view(),
            ValueView::Instance { .. } | ValueView::Package(_)
        ) || self.type_matches_value("Any", topic)
        {
            return Ok(());
        }
        let Some((endpoint, ..)) = super::vm_comparison_ops::extract_range_parts(range) else {
            return Ok(());
        };
        let mut attrs = crate::value::ValueMap::default();
        attrs.insert(
            "message".to_string(),
            Value::str(format!(
                "Value of type '{}' cannot be compared with range minimum of type '{}'",
                crate::value::what_type_name(topic),
                crate::value::what_type_name(&endpoint),
            )),
        );
        attrs.insert("topic".to_string(), topic.clone());
        attrs.insert("endpoint".to_string(), endpoint);
        attrs.insert("what-endpoint".to_string(), Value::str_from("minimum"));
        Err(RuntimeError::typed("X::Range::Incomparable", attrs))
    }
}
