//! Stores into the entries of an immutable `Map`.
//!
//! A `Map` refuses a new key and a store into an entry that is a bare value.
//! An entry that is a container, as `Map.new((a => $x))` keeps `$x`'s, takes
//! the store: it is the variable that changes, not the `Map`.

use super::*;
use crate::runtime::refuse_map_assignment_of;

/// The container that the entry `key` of `map` is, `None` for a bare value and
/// for a missing key.
// Cost: O(k) expected, k = key length.
pub(crate) fn map_entry_container(map: &Value, key: &Value) -> Option<Value> {
    let ValueView::Hash(entries) = map.descalarize().view() else {
        return None;
    };
    let key = key.deref_container();
    let slot = if entries.has_typed_keys() {
        entries.get(&crate::runtime::utils::value_which_key(&key))
    } else {
        entries.get(&key.to_string_value())
    }?;
    (slot.is_container_ref() && !slot.is_immutable_element()).then(|| slot.clone())
}

/// Store `val` in the entry `key` of `map` where no interpreter is at hand, or
/// refuse. A container with a declared type is refused too: checking the type
/// needs one.
// Cost: O(k) expected, k = key length; O(m) for the message of a refusal.
pub(crate) fn store_into_untyped_map_entry(
    map: &Value,
    key: &Value,
    val: &Value,
) -> Result<(), RuntimeError> {
    if let Some(slot) = map_entry_container(map, key)
        && let ValueView::ContainerRef(cell) = slot.view()
        && cell.readonly_kind().is_none()
        && !val.is_nil()
        && crate::value::lookup_container_constraint(&cell).is_none()
    {
        Value::store_through_cell(&cell, &Interpreter::itemize_value(val.clone()));
        return Ok(());
    }
    Err(refuse_map_assignment_of("Map", map, key))
}

impl Interpreter {
    /// `$map{KEY} = VALUE`, and `$map{KEYS} = VALUES` when `key` is a list of
    /// keys: assign to the containers that the entries are, or refuse at the
    /// first key whose entry is none, naming the type `type_name`.
    // Cost: O(k + v), k = keys, v = assigned values; plus their type checks.
    pub(crate) fn store_into_map_entries(
        &mut self,
        type_name: &str,
        map: &Value,
        key: &Value,
        val: Value,
    ) -> Result<Value, RuntimeError> {
        let map = map.deref_container();
        let map = map.descalarize();
        let keys = match key.view() {
            ValueView::Array(keys, kind) if !kind.is_itemized() => keys.to_vec(),
            _ => {
                return match map_entry_container(map, key) {
                    Some(slot) => self.assign_map_entry(&slot, val),
                    None => Err(refuse_map_assignment_of(type_name, map, key)),
                };
            }
        };
        let mut slots = Vec::with_capacity(keys.len());
        for key in &keys {
            match map_entry_container(map, key) {
                Some(slot) => slots.push(slot),
                None => return Err(refuse_map_assignment_of(type_name, map, key)),
            }
        }
        let mut values = crate::runtime::utils::value_to_list(&val).into_iter();
        for slot in &slots {
            let value = values.next().map_or(Value::NIL, |v| v.deref_container());
            self.assign_map_entry(slot, value)?;
        }
        Ok(Value::array(slots))
    }

    /// Assign `val` to the container `slot`.
    // Cost: O(1) plus the check of the container's declared type.
    fn assign_map_entry(&mut self, slot: &Value, val: Value) -> Result<Value, RuntimeError> {
        self.assign_lvalue_container(slot, Self::itemize_value(val))
            .unwrap_or_else(|| Err(self.assignment_ro_error_for(slot.deref_container())))
    }
}
