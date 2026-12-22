//! The fast lane for `$obj.attr = ()` through the plain generated public
//! accessor of an `@` attribute.
//!
//! The general route (`__mutsu_assign_method_lvalue`, see
//! `vm_accessor_write_lane.rs`) walks the lvalue shapes, normalizes the
//! empty list, and then clears the attribute's existing Array in place
//! (`replace_container_contents`), keeping the container's identity and its
//! metadata. That costs ~38k instructions for Text::CSV's per-row
//! `$!csv-row.fields = ()`, where Rakudo empties the container.
//!
//! For an instance whose class's generated public accessor wins dispatch,
//! with a plain Array in the slot, no pending detach after a twiddled
//! `clone`, and (for a typed attribute) a container that already carries its
//! declared type, every shape the builtin tries declines and its store is
//! that in-place clear, which this lane does directly. Anything else falls
//! through to the general call unchanged.

use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{ArrayKind, RuntimeError, Value, ValueView};

/// Whether `value` is an empty list or array: assigning it to an `@`
/// attribute empties the attribute's container.
// Cost: O(1).
pub(super) fn is_empty_list_value(value: &Value) -> bool {
    matches!(value.view(), ValueView::Array(items, _) if items.is_empty())
}

impl Interpreter {
    /// `$obj.attr = ()` for a plain public `@` attribute (see the module
    /// docs): empties the attribute's Array in place and leaves it on the
    /// stack as the assignment's value. `typed` says whether the attribute
    /// declares an element type. `None` leaves the stack as it was.
    // Cost: O(1) plus dropping the old elements, on a memo hit.
    pub(super) fn try_array_attr_clear(
        &mut self,
        base: usize,
        target: &Value,
        method_sym: Symbol,
        typed: bool,
        empty: &Value,
        target_var: &Value,
    ) -> Option<Result<(), RuntimeError>> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        let method = method_sym.as_str();
        if self.types.has_class_level_attr(class_name.as_str(), method)
            || attributes.peek(|map| map.any_detach_on_store())
            || self.accessor_assign_target_refuses(target_var, method)
        {
            return None;
        }
        let existing = attributes.as_map().get(method).cloned()?;
        if !matches!(existing.view(), ValueView::Array(_, ArrayKind::Array))
            || crate::runtime::utils::is_shaped_array(&existing)
            || (typed && !self.types.has_container_type_metadata(&existing))
        {
            return None;
        }
        if !existing.replace_container_contents(empty) {
            return None;
        }
        self.stack.truncate(base);
        self.stack.push(existing);
        Some(Ok(()))
    }
}
