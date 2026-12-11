//! The value a `Nil` store leaves in an Array/Hash element.

use super::*;

impl Interpreter {
    /// What storing `value` into an element of `container` whose slot holds
    /// `slot` leaves there: a real Array/Hash element is a Scalar, which
    /// cannot hold `Nil`, so `Nil` resets to the slot cell's own default, else
    /// the container's (`is default(...)`, element type object, `Any`;
    /// ADR-0049, #20946). Any other value is returned unchanged.
    // Cost: O(1).
    pub(crate) fn element_nil_reset(&mut self, container: &Value, slot: Option<&Value>, value: Value) -> Value {
        if !value.is_nil() {
            return value;
        }
        if let Some(slot) = slot
            && let ValueView::ContainerRef(cell) = slot.view()
        {
            return self.cell_nil_reset_value(&cell);
        }
        let reset = self.typed_container_default(container);
        if reset.is_nil() {
            Value::package(crate::symbol::wk::any())
        } else {
            reset
        }
    }
}
