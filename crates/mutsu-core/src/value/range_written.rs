//! The ends of a Range as the program wrote them.
//!
//! `<1> .. <10>` holds two `IntStr`s: `.min`, `.max`, `.bounds` and `.raku`
//! answer them, while its elements are the plain numbers 1 to 10. A range with
//! such an end keeps the numbers as its ends, which everything that computes
//! with it reads, and the allomorphs beside them (#23962).
use crate::value::nanbox::{GenericRangeBox, NanBox};
use crate::value::{Value, ValueView};
use std::sync::Arc;

impl Value {
    /// The value under containers when it is an allomorph (`<1>`, `<1.5>`), a
    /// number with a role (`1 but R`) or an object that is a number
    /// (`class V is Int`).
    // Cost: O(1).
    pub fn as_mixed_in_number(&self) -> Option<Value> {
        match self.view() {
            ValueView::Mixin(inner, _) => {
                crate::value::types::is_built_in_number(inner).then(|| self.clone())
            }
            ValueView::Instance { .. } => {
                crate::value::numeric_payload::numeric_subclass_payload(self)
                    .is_some_and(|held| crate::value::types::is_built_in_number(&held))
                    .then(|| self.clone())
            }
            ValueView::Scalar(inner) => inner.as_mixed_in_number(),
            ValueView::ContainerRef(_) => self.deref_container().as_mixed_in_number(),
            _ => None,
        }
    }

    /// The generic range from `start` to `end`, written as `written`.
    // Cost: O(1).
    pub fn range_with_written_ends(
        (start, end): (Value, Value),
        (excl_start, excl_end): (bool, bool),
        written: (Value, Value),
    ) -> Value {
        Value(NanBox::from_generic_range(GenericRangeBox {
            start: Arc::new(start),
            end: Arc::new(end),
            written: Some(Box::new(written)),
            excl_start,
            excl_end,
        }))
    }

    /// The ends as the program wrote them, for a range with an allomorph end.
    // Cost: O(1).
    pub fn range_written_ends(&self) -> Option<&(Value, Value)> {
        self.0.generic_range_written()
    }

    /// The ends this range shows: the written ones, else `plain`, its own.
    // Cost: O(1).
    pub fn range_shown_ends<'a>(&'a self, plain: (&'a Value, &'a Value)) -> (&'a Value, &'a Value) {
        match self.range_written_ends() {
            Some((start, end)) => (start, end),
            None => plain,
        }
    }

    /// The integer range with the elements of this one, which was written with
    /// an allomorph end (`^$n` of a command-line `$n`). `None` for any other
    /// value, and for ends that are no small integers.
    // Cost: O(1).
    pub fn int_range_of_written(&self) -> Option<Value> {
        self.range_written_ends()?;
        let ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } = self.view()
        else {
            return None;
        };
        let (a, b) = (start.as_int()?, end.as_int()?);
        Some(match (excl_start, excl_end) {
            (false, false) => Value::range(a, b),
            (false, true) => Value::range_excl(a, b),
            (true, false) => Value::range_excl_start(a, b),
            (true, true) => Value::range_excl_both(a, b),
        })
    }
}
