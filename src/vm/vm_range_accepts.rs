//! `$topic ~~ $a .. $b` for a topic that is neither a number, a string nor a
//! list: an object, a type object, a block, a `Version`, a `Capture`.
//!
//! Rakudo's `Range.ACCEPTS` compares the topic with both ends by `cmp`
//! (`(topic cmp $!min) > -(!$!excludes-min)`, and the same for `$!max`), so an
//! object is placed by its string (`C.new ~~ 0..1` is `False`: `C<123>` comes
//! after `1`). The topics `value_in_range` knows need no interpreter.

use super::*;

/// Whether only `cmp`, which may call the topic's own methods, can place
/// `topic` in `range`.
// Cost: O(1).
pub(crate) fn is_placed_by_cmp(topic: &Value, range: &Value) -> bool {
    match topic.view() {
        // A path is `Cool`: its text is compared.
        ValueView::Instance { class_name, .. } => {
            !Interpreter::is_io_path_lexical_class(class_name.as_str())
        }
        ValueView::Package(_)
        | ValueView::Nil
        | ValueView::Sub(_)
        | ValueView::WeakSub(_)
        | ValueView::Routine { .. }
        | ValueView::Uni(_)
        | ValueView::Capture { .. } => true,
        // Two versions are compared part by part without it.
        ValueView::Version { .. } => crate::builtins::arith::range::range_bounds(range)
            .is_some_and(|(min, max, ..)| {
                ![&min, &max]
                    .iter()
                    .any(|end| matches!(end.view(), ValueView::Version { .. }))
            }),
        _ => false,
    }
}

/// The end of a range as `cmp` sees it: an open one is an infinity.
// Cost: O(1).
fn end_operand(end: Value, open: f64) -> Value {
    let unbounded = match end.view() {
        ValueView::Whatever | ValueView::HyperWhatever => true,
        ValueView::Int(n) => n == i64::MAX || n == i64::MIN,
        _ => false,
    };
    if unbounded { Value::num(open) } else { end }
}

impl Interpreter {
    /// Whether `topic`, a value [`is_placed_by_cmp`] names, lies in `range`.
    // Cost: two `cmp`s, each O(n) in the topic's text plus what the topic's
    // own `Str` costs.
    pub(crate) fn range_accepts_by_cmp(
        &mut self,
        topic: &Value,
        range: &Value,
    ) -> Result<bool, RuntimeError> {
        self.refuse_mu_range_topic(topic, range)?;
        let Some((min, max, excludes_min, excludes_max)) =
            crate::builtins::arith::range::range_bounds(range)
        else {
            return Ok(false);
        };
        let min = end_operand(min, f64::NEG_INFINITY);
        let max = end_operand(max, f64::INFINITY);
        let topic = &self.number_of_cool_object(topic, &min, &max)?;
        let order = self.cmp_value(topic.clone(), min)?;
        let above = crate::runtime::methods_collection_ops::sort::sort_result_to_ordering(&order);
        if above.is_lt() || (above.is_eq() && excludes_min) {
            return Ok(false);
        }
        let order = self.cmp_value(topic.clone(), max)?;
        let below = crate::runtime::methods_collection_ops::sort::sort_result_to_ordering(&order);
        Ok(below.is_lt() || (below.is_eq() && !excludes_max))
    }

    /// A `Cool` topic is asked for its number where both ends are numbers: an
    /// object of an `is Cool` class answers with its own `Numeric`.
    // Cost: O(d), d = the class's ancestors, plus what the `Numeric` costs.
    fn number_of_cool_object(
        &mut self,
        topic: &Value,
        min: &Value,
        max: &Value,
    ) -> Result<Value, RuntimeError> {
        use crate::vm::vm_smart_match::is_numericish_matcher;
        let ValueView::Instance { class_name, .. } = topic.view() else {
            return Ok(topic.clone());
        };
        let is_cool = is_numericish_matcher(min)
            && is_numericish_matcher(max)
            && self.has_user_method(class_name.as_str(), "Numeric")
            && self
                .types
                .class_mro(class_name.as_str())
                .iter()
                .any(|c| *c == crate::sym!("Cool"));
        if !is_cool {
            return Ok(topic.clone());
        }
        self.try_compiled_method_or_interpret(topic.clone(), "Numeric", vec![])
    }
}
