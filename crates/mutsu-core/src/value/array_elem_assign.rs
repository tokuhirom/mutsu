//! Element writes that say what they are, for the VM's subscript-assignment
//! paths (ADR-19506, #21155).
//!
//! A raw slot write (`live_mut()[i] = v`) hides two different operations
//! behind one spelling: a *store*, which must apply ADR-0049's `Nil` decay,
//! and a *bind* (`:=`, cell promotion), which installs a shared cell and must
//! not. The two entries here keep them apart, so a caller no longer needs the
//! node's element vector for either:
//!
//! - [`ArrayData::assign_elem`] is `@a[$i] = $v`: through the element's
//!   container when a `:=` left a shared cell there, else a store through the
//!   store primitive ([`ArrayData::store_elem`]).
//! - [`ArrayData::bind_elem_cell`] installs a shared cell. It takes the cell,
//!   not a `Value`, so it cannot put a raw `Nil` into a real Array element,
//!   which is why it is not one of the ratcheted raw writers.

use super::{ArrayData, ArrayKind, ContainerCell, NativeNilStore, Value};
use crate::gc::Gc;

impl ArrayData {
    /// `@a[$i] = $v`: when element `i` is a `:=`-bound shared cell, write
    /// through the cell (as [`Value::assign_element_slot`] does) so every
    /// alias observes the value; otherwise store `value` at `i` through
    /// [`Self::store_elem`], which decays a `Nil` and refuses one into a
    /// native element.
    // Cost: O(1) amortized, plus the growth and the `nominal` call of
    // `store_elem`.
    pub fn assign_elem(
        &mut self,
        i: usize,
        value: Value,
        kind: ArrayKind,
        nominal: impl FnOnce(&str) -> Value,
    ) -> Result<(), NativeNilStore> {
        if let Some(bound) = self
            .get(i)
            .filter(|slot| slot.is_container_ref() && !slot.is_element_share_word())
        {
            // The clone shares the cell: writing through it leaves the slot
            // as it is.
            let mut bound = bound.clone();
            Value::assign_element_slot(&mut bound, value);
            return Ok(());
        }
        self.store_elem(i, value, kind, nominal)
    }

    /// Install the shared cell `cell` as element `i` (a `:=` bind, a cell
    /// promotion), growing with hole markers past the end as
    /// [`Self::store_element`] does. Reads decontainerize the cell; a later
    /// `=` writes through it ([`Self::assign_elem`]).
    // Cost: O(1) amortized; O(i - e) when growing, e = elements.
    pub fn bind_elem_cell(&mut self, i: usize, cell: Gc<ContainerCell>) {
        self.store_element(i, Value::container_ref(cell));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::value::ValueView;

    fn no_nominal(_: &str) -> Value {
        panic!("nominal type object not needed")
    }

    #[test]
    fn assign_decays_nil_into_a_real_array() {
        let mut node = ArrayData::new(vec![Value::int(1)]);
        node.assign_elem(0, Value::NIL, ArrayKind::Array, no_nominal)
            .unwrap();
        assert_eq!(node[0], Value::package(crate::symbol::wk::any()));
    }

    #[test]
    fn assign_writes_through_a_bound_cell() {
        let cell = Gc::new(ContainerCell::new(Value::int(1)));
        let mut node = ArrayData::new(vec![Value::int(0)]);
        node.bind_elem_cell(0, cell.clone());
        node.assign_elem(0, Value::int(7), ArrayKind::Array, no_nominal)
            .unwrap();
        assert_eq!(cell.load(), Value::int(7));
        assert!(matches!(node[0].view(), ValueView::ContainerRef(_)));
    }

    #[test]
    fn bind_grows_with_holes() {
        let cell = Gc::new(ContainerCell::new(Value::int(1)));
        let mut node = ArrayData::new(Vec::new());
        node.bind_elem_cell(2, cell);
        assert_eq!(node.len(), 3);
        assert!(matches!(node[2].view(), ValueView::ContainerRef(_)));
    }
}
