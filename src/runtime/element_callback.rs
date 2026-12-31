//! `.deepmap`, `.duckmap` and `.nodemap` call their block on an element of an
//! Array or a Hash as `.map` does: the block's `$_` is the element's own
//! container, so it can write it, and keep it.

use super::*;
use crate::gc::Gc;
use crate::value::{ContainerCell, HashData, SubData, ValueView};
use crate::vm::LiveItems;

/// Where an element that a block is called on lives.
#[derive(Clone, Copy)]
pub(super) enum ElementSlot<'a> {
    /// In a container of an Array or a Hash.
    Array(&'a LiveItems, usize),
    Hash(&'a Gc<HashData>, &'a str),
    /// Nowhere that can be written: an item of a List, or no element at all.
    Value,
}

impl ElementSlot<'_> {
    /// The slot of element `index` of the Array or List that `live` reads.
    // Cost: O(1).
    pub(super) fn of_item(live: &LiveItems, index: usize) -> ElementSlot<'_> {
        if Interpreter::promotable_array_len(&live.array_or(&Value::NIL)).is_some() {
            ElementSlot::Array(live, index)
        } else {
            ElementSlot::Value
        }
    }

    /// The slot of the value of `key` in `map`.
    // Cost: O(1).
    pub(super) fn of_key<'a>(map: &'a Gc<HashData>, key: &'a str) -> ElementSlot<'a> {
        if map.declared_type.as_deref() == Some("Map") || map.bare_values {
            ElementSlot::Value
        } else {
            ElementSlot::Hash(map, key)
        }
    }

    /// The element's container when it checks what is stored in it.
    // Cost: O(1); O(k) for a Hash, k = the key's length.
    fn typed_cell(self) -> Option<Value> {
        let typed = |ty: Option<&str>| ty.is_some_and(|ty| !matches!(ty, "" | "Any" | "Mu"));
        match self {
            ElementSlot::Array(live, index) => {
                let array = live.array_or(&Value::NIL);
                let _structure =
                    crate::value::container_lock::ContainerStructGuard::acquire_for(None, &array);
                let ValueView::Array(data, _) = array.view() else {
                    return None;
                };
                (typed(data.value_type.as_deref()) && index < data.len())
                    .then(|| array.array_slot_ref(index, true))
                    .flatten()
            }
            ElementSlot::Hash(map, key) => typed(map.value_type.as_deref())
                .then(|| {
                    crate::vm::vm_element_producers::hash_element_cell_at(
                        &Value::hash_with_data(map.clone()),
                        key,
                    )
                })
                .flatten(),
            ElementSlot::Value => None,
        }
    }

    /// Store `value` in the slot, unless the block removed the element.
    // Cost: O(1); O(k) for a Hash, k = the key's length.
    fn put(self, value: Value) {
        match self {
            ElementSlot::Array(live, index) => live.replace(index, value),
            ElementSlot::Hash(map, key) => {
                // SAFETY: aliased in-place mutation of a shared container; see
                // `gc_contents_mut`. No borrow into the map is live here.
                let data = unsafe { crate::value::gc_contents_mut(map) };
                if let Some(slot) = data.map.get_mut(key) {
                    *slot = value;
                }
            }
            ElementSlot::Value => {}
        }
    }
}

/// Whether `block` can tell an element's container from its value: through its
/// `$_`, or a parameter that aliases its argument.
// Cost: O(p), p = parameters.
fn sees_container(block: &Value) -> bool {
    let ValueView::Sub(data) = block.view() else {
        return false;
    };
    let data: &SubData = &data;
    !super::resolution_map_grep::block_keeps_outer_topic(data)
        || data
            .param_defs
            .iter()
            .any(|pd| pd.sigilless || pd.traits.iter().any(|t| t == "rw" || t == "raw"))
}

impl Interpreter {
    /// Run `call`, the callback of one item of `.map` and the like, again for
    /// each `redo` that leaves it.
    // Cost: that of `call`, once more per `redo`.
    pub(crate) fn call_until_no_redo<T>(
        &mut self,
        mut call: impl FnMut(&mut Self) -> Result<T, RuntimeError>,
    ) -> Result<T, RuntimeError> {
        loop {
            match call(self) {
                Err(signal) if signal.is_own_redo() => {}
                outcome => return outcome,
            }
        }
    }

    /// [`Self::call_once_on_element`], again for each `redo`.
    // Cost: O(1) beyond the calls.
    pub(super) fn call_on_element(
        &mut self,
        block: &Value,
        element: &Value,
        slot: ElementSlot<'_>,
    ) -> Result<Value, RuntimeError> {
        self.call_until_no_redo(|vm| vm.call_once_on_element(block, element, slot))
    }

    /// Call `block` on `element`, which lives in `slot`: the result, still the
    /// container if the block answered it. What the block left in `$_` goes
    /// back to the slot, and so does the container itself once something holds
    /// on to it.
    // Cost: O(1) beyond the call.
    fn call_once_on_element(
        &mut self,
        block: &Value,
        element: &Value,
        slot: ElementSlot<'_>,
    ) -> Result<Value, RuntimeError> {
        if !sees_container(block) {
            return self.call_sub_value(block.clone(), vec![element.clone()]);
        }
        if matches!(slot, ElementSlot::Value)
            || element.is_container_ref()
            || element.is_proxy_value()
        {
            // `$_` is read-only for an element without a container.
            let site = crate::vm::TopicArgSite {
                value_decides: true,
                ..Default::default()
            };
            return self.vm_call_on_value_at(block.clone(), vec![element.clone()], None, site);
        }
        if let Some(cell) = slot.typed_cell() {
            return self.vm_call_on_value(block.clone(), vec![cell], None);
        }
        let cell = Gc::new(ContainerCell::new(element.clone()));
        let result = self.vm_call_on_value(
            block.clone(),
            vec![Value::container_ref(cell.clone())],
            None,
        );
        if cell.strong_count() > 1 {
            slot.put(Value::container_ref(cell));
        } else {
            let left = cell.load();
            if left != *element {
                slot.put(left);
            }
        }
        result
    }
}
