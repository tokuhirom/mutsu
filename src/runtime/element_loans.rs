//! Element containers for callbacks that run on worker threads:
//! `@a.hyper.map({ $_++ })`, `hyper for @a { ... }`.
//!
//! The workers may write `$_`, or hand it to something that does, and nothing
//! in the callback says so for certain. Each element is lent out in a
//! container of its own, and the ones that were written are stored back once
//! the workers are done, so an array that is only read keeps plain values.

use super::*;
use crate::value::container_lock::ContainerStructGuard;

/// The elements of an Array lent out for one parallel run.
pub(crate) struct ElementLoans {
    source: Value,
    /// Index, container and value before the run of each element lent.
    lent: Vec<(usize, Value, Value)>,
}

impl ElementLoans {
    /// The elements of `source` in containers, to be settled with
    /// [`Interpreter::settle_element_loans`]; `None` when it is no Array of
    /// one dimension. An element that already is a container goes out as it is.
    // Cost: O(n), n = elements of `source`.
    pub(crate) fn lend(source: &Value) -> Option<(Vec<Value>, Self)> {
        let items = {
            let ValueView::Array(data, kind) = source.view() else {
                return None;
            };
            let _structure = ContainerStructGuard::acquire_for(None, source);
            if !kind.is_real_array() || data.shape.as_ref().is_some_and(|s| s.len() > 1) {
                return None;
            }
            crate::runtime::utils::value_to_list(source)
        };
        let mut lent = Vec::new();
        let items = items
            .into_iter()
            .enumerate()
            .map(|(i, item)| {
                if item.is_container_ref() {
                    return item;
                }
                let cell = Value::container_ref(crate::gc::Gc::new(
                    crate::value::ContainerCell::new(item.clone()),
                ));
                lent.push((i, cell.clone(), item));
                cell
            })
            .collect();
        Some((
            items,
            ElementLoans {
                source: source.clone(),
                lent,
            },
        ))
    }
}

/// `items`, the elements of a List or a Range, as a callback binds them: they
/// have no containers, so a write to one is refused.
// Cost: O(n), n = `items`.
pub(crate) fn container_less_items(items: Vec<Value>) -> Vec<Value> {
    items
        .into_iter()
        .map(|item| {
            if item.is_container_ref() {
                return item;
            }
            Value::container_ref(crate::gc::Gc::new(
                crate::value::ContainerCell::new_readonly(item),
            ))
        })
        .collect()
}

impl Interpreter {
    /// Store the elements the run has written back into their array. One that
    /// the array no longer has is dropped.
    // Cost: O(n), n = elements lent, plus one type check per written element
    // of a typed array.
    pub(crate) fn settle_element_loans(&mut self, loans: ElementLoans) -> Result<(), RuntimeError> {
        let mut indexes = Vec::new();
        let mut values = Vec::new();
        for (index, cell, before) in loans.lent {
            let after = cell.deref_container();
            if after.nanbox_bits() != before.nanbox_bits() {
                indexes.push(index);
                values.push(after);
            }
        }
        if indexes.is_empty() {
            return Ok(());
        }
        let values = self.checked_map_writes(&loans.source, values)?;
        let ValueView::Array(data, _) = loans.source.view() else {
            return Ok(());
        };
        let _structure = ContainerStructGuard::acquire_for(None, &loans.source);
        // SAFETY: the stripe is held, no user code runs below, and no other
        // borrow of the node is live: the elements were cloned out above.
        let node = unsafe { crate::value::gc_contents_mut(&data) };
        let len = node.len();
        for (index, value) in indexes.into_iter().zip(values) {
            if index < len {
                node.replace_elem_raw(index, value);
            }
        }
        Ok(())
    }
}
