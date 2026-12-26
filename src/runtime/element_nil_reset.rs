//! The value a `Nil` store leaves in an Array/Hash element.

use super::*;
use crate::value::{NativeNilStoreOp, native_store_refuses};

/// Which element of its first argument [`Interpreter::leaf_store_value`] is
/// about.
#[derive(Clone, Copy)]
pub(crate) enum StoredLeaf<'a> {
    /// The one at this index or key.
    At(&'a Value),
    /// The one element, some levels down, a store into a shaped array names.
    Shaped,
    /// One of the elements a slice store into a shaped array names.
    ShapedSlice,
}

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

    /// `value` as an element store through a multi-dimensional subscript
    /// leaves it in `row`, the Array or Hash that holds the element at `leaf`:
    /// [`Self::element_nil_reset`], and a native element refuses a `Nil` or a
    /// type object. A List row keeps the `Nil`: it has no element containers.
    // Cost: O(1) expected.
    pub(crate) fn leaf_store_value(
        &mut self,
        row: &Value,
        leaf: StoredLeaf<'_>,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        if !native_store_refuses(&value) {
            return Ok(value);
        }
        let key = match leaf {
            StoredLeaf::At(key) => Some(key),
            StoredLeaf::Shaped | StoredLeaf::ShapedSlice => None,
        };
        match row.view() {
            ValueView::Array(items, kind) => {
                let index = key.and_then(crate::vm::vm_var_multidim_helpers::index_to_usize);
                if let Err(native) =
                    items.checked_nil_store(kind, |t| self.nominal_element_type_object(t))
                {
                    let got = match leaf {
                        StoredLeaf::Shaped if value.is_nil() => {
                            Value::package(crate::symbol::wk::any())
                        }
                        _ => value,
                    };
                    let op = match index {
                        Some(i) => NativeNilStoreOp::Element(i as i64),
                        None => NativeNilStoreOp::Grow,
                    };
                    return Err(native.with_got(got).into_error(op));
                }
                if !kind.is_real_array() {
                    return Ok(value);
                }
                let slot = index.and_then(|i| items.get(i));
                Ok(self.element_nil_reset(row, slot, value))
            }
            ValueView::Hash(map) if !row.is_immutable_map() => {
                let slot = key.and_then(|key| {
                    if map.key_type.is_some() {
                        map.map.get(&crate::runtime::utils::value_which_key(key))
                    } else {
                        map.map.get(&Value::hash_key_encode(key))
                    }
                });
                Ok(self.element_nil_reset(row, slot, value))
            }
            // A row the store is about to create is untyped.
            ValueView::Nil | ValueView::Package(_) if value.is_nil() => {
                Ok(Value::package(crate::symbol::wk::any()))
            }
            _ => Ok(value),
        }
    }
}
