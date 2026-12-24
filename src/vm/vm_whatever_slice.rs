//! `@a[*]`: the List of every element.

use super::*;
use crate::gc::Gc;
use crate::value::{ArrayData, ArrayKind};

impl Interpreter {
    /// The value of `target[*]`, `items` being the storage of the array
    /// `target`: a List of the elements' containers, so that a write to an
    /// element shows on both sides, while a later `push` or whole-array
    /// assignment does not show in the List. A List is never written, so its
    /// slice shares its storage; a native array has no element containers, and
    /// its slice reads the array itself, as in rakudo.
    // Cost: O(n), n = elements of an Array; O(1) for a List or a native array.
    pub(super) fn whatever_slice(target: &Value, items: &Gc<ArrayData>) -> Value {
        if crate::builtins::method_table::is_native_array(target) {
            return target.clone();
        }
        if let Some(cells) = Self::array_element_cells(target) {
            return Value::array(cells);
        }
        // The elements of a multi-dimensional array are its leaves.
        if let Some(leaves) = crate::value::shaped_array::shaped_array_iteration_leaves(target) {
            return Value::array(leaves);
        }
        Value::array_with_kind(items.clone(), ArrayKind::List)
    }

    /// [`Self::whatever_slice`] for a reader that hands no element on: the
    /// values, which leaves the array without a container per element. Takes
    /// the subscript off the stack; `None`, with the stack untouched, for
    /// anything but `ARRAY[*]`.
    // Cost: O(n), n = elements.
    pub(super) fn take_whatever_slice_values(&mut self) -> Option<Value> {
        let [.., target, index] = self.stack.as_slice() else {
            return None;
        };
        if !matches!(index.view(), ValueView::Whatever) {
            return None;
        }
        let target = if target.is_container_ref() {
            target.deref_container()
        } else {
            target.clone()
        };
        if crate::builtins::method_table::is_native_array(&target) {
            return None;
        }
        Self::promotable_array_len(&target)?;
        let ValueView::Array(items, kind) = target.view() else {
            return None;
        };
        let default = self.typed_container_default(&target);
        // Another thread may be restructuring the node (ADR-0068).
        let _structure =
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, &target);
        let elements = (0..items.len())
            .map(|i| self.resolve_array_entry(&items, kind, i, default.clone()))
            .collect();
        self.stack.truncate(self.stack.len() - 2);
        Some(Value::array(elements))
    }
}
