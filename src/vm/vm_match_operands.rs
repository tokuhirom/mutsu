//! Operands of `~~` that the matcher's `ACCEPTS` does not take as they are.
//!
//! `Numeric.ACCEPTS` compares `topic == self`, so a topic is the number it
//! stands for (a list, a `Capture` or a `Uni` its count of elements), and a
//! `Duration` matcher is a number itself. `Str.ACCEPTS` reads the `.Str` of a
//! topic, `Map.ACCEPTS` and the QuantHashes' the elements of a list one.

use super::*;

/// What a smartmatch comes to once its operands are read.
pub(crate) enum MatchRead {
    /// The answer itself.
    Answer(bool),
    /// The operands to match instead.
    Operands(Value, Value),
}

/// The number that a `Duration` is.
// Cost: O(1).
fn duration_number(value: &Value) -> Option<Value> {
    match value.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if class_name == crate::sym!("Duration") => {
            attributes.as_map().get(crate::sym!("value")).cloned()
        }
        _ => None,
    }
}

/// The elements of a list-like topic whose elements an associative matcher
/// looks up. `None` for any other topic, one of unread or endless elements
/// among them.
// Cost: O(n), n = the elements.
fn elements_of(topic: &Value) -> Option<Value> {
    let listed = match topic.view() {
        ValueView::Slip(_) => true,
        ValueView::Seq(body) => !body.needs_touch(),
        ValueView::Instance { attributes, .. } => {
            crate::value::value_buf::has_buf_elems(&attributes)
        }
        ValueView::Uni(uni) => {
            let codes = uni.codes.as_slice().iter();
            return Some(Value::array(
                codes.map(|code| Value::int(i64::from(*code))).collect(),
            ));
        }
        _ => topic.is_range() && !crate::builtins::methods_0arg::is_infinite_range(topic),
    };
    listed.then(|| Value::array(crate::value::to_list::value_to_list(topic)))
}

/// Whether two numbers are equal, a `Complex` one with its imaginary part.
// Cost: O(d), d = digits of the bigger operand.
pub(crate) fn numbers_match(left: &Value, right: &Value) -> bool {
    let parts = |v: &Value| match v.view() {
        ValueView::Complex(re, im) => (re, im),
        _ => (v.to_f64(), 0.0),
    };
    let complex = |v: &Value| matches!(v.view(), ValueView::Complex(..));
    if complex(left) || complex(right) {
        parts(left) == parts(right)
    } else {
        crate::vm::vm_comparison_ops::numbers_equal(left, right)
    }
}

/// The number of a topic that `Numeric.ACCEPTS` counts and the arms of
/// `pure_smart_match` do not.
// Cost: O(1); O(n) for a range of strings, n = its elements.
fn topic_number(topic: &Value) -> Option<Value> {
    match topic.view() {
        ValueView::Bool(b) => Some(Value::int(i64::from(b))),
        ValueView::Slip(items) => Some(Value::int(items.len() as i64)),
        ValueView::Capture { positional, .. } => Some(Value::int(positional.len() as i64)),
        ValueView::Uni(uni) => Some(Value::int(uni.codes.len() as i64)),
        _ if topic.is_range() => Some(Interpreter::range_as_number(topic)),
        _ => None,
    }
}

/// How `left ~~ right` reads its operands, or `None` when it takes them as
/// they are.
// Cost: O(1), or as reading the operand it names.
pub(crate) fn read_match_operands(left: &Value, right: &Value) -> Option<MatchRead> {
    use crate::vm::vm_smart_match::is_numericish_matcher;
    let topic = left.view();
    // Neither has an `ACCEPTS` of its own: `Mu`'s compares identities.
    if matches!(
        (&topic, right.view()),
        (
            ValueView::Package(_) | ValueView::Nil,
            ValueView::Capture { .. } | ValueView::Uni(_)
        )
    ) {
        return Some(MatchRead::Answer(false));
    }
    if matches!(
        topic,
        ValueView::Junction { .. }
            | ValueView::Package(_)
            | ValueView::Nil
            | ValueView::Scalar(_)
            | ValueView::ContainerRef(_)
    ) {
        return None;
    }
    match right.view() {
        ValueView::Instance { class_name, .. } => {
            // A `Uni` is not `Cool`, which a path's `ACCEPTS` asks for.
            if matches!(topic, ValueView::Uni(_))
                && Interpreter::is_io_path_lexical_class(class_name.as_str())
            {
                return Some(MatchRead::Answer(false));
            }
            let number = duration_number(right)?;
            let topic = duration_number(left).unwrap_or_else(|| left.clone());
            Some(MatchRead::Operands(topic, number))
        }
        ValueView::Str(_) => match topic {
            ValueView::Instance { class_name, .. }
                if class_name == crate::sym!("Duration")
                    || class_name == crate::sym!("Instant") =>
            {
                let text = Value::str(left.to_string_value());
                Some(MatchRead::Operands(text, right.clone()))
            }
            _ => None,
        },
        ValueView::Capture { .. } if !matches!(topic, ValueView::Capture { .. }) => {
            Some(MatchRead::Answer(false))
        }
        ValueView::Uni(_) if !matches!(topic, ValueView::Uni(_)) => Some(MatchRead::Answer(false)),
        ValueView::Hash(_) => match topic {
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
                Some(MatchRead::Answer(false))
            }
            _ => Some(MatchRead::Operands(elements_of(left)?, right.clone())),
        },
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
            if matches!(topic, ValueView::Instance { .. } | ValueView::Uni(_)) =>
        {
            Some(MatchRead::Operands(elements_of(left)?, right.clone()))
        }
        ValueView::Mixin(..) => None,
        // A `Slip` is a list.
        _ if right.is_range() && matches!(topic, ValueView::Slip(_)) => {
            Some(MatchRead::Operands(elements_of(left)?, right.clone()))
        }
        _ if is_numericish_matcher(right) => {
            // `NaN` asks whether the topic is one.
            if Interpreter::value_is_nan(right) {
                return None;
            }
            Some(MatchRead::Answer(numbers_match(
                &topic_number(left)?,
                right,
            )))
        }
        _ => None,
    }
}
