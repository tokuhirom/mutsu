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
    /// The value under containers when it is an allomorph (`<1>`, `<1.5>`).
    // Cost: O(1).
    pub fn as_allomorph(&self) -> Option<Value> {
        match self.view() {
            ValueView::Mixin(inner, mixins) => {
                crate::value::types::allomorph_type_name(inner, mixins).map(|_| self.clone())
            }
            ValueView::Scalar(inner) => inner.as_allomorph(),
            ValueView::ContainerRef(_) => self.deref_container().as_allomorph(),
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
}
