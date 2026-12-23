//! Which variable a `for` loop's topic stands for (`topic_source_var`).

use super::*;

/// The list `for ELEMENT { }` iterates (`OpCode::ForElementSource`).
///
/// A container is one item whatever it holds: the element's cell, or the
/// deferred token of a missing element, which the first write creates. So is
/// an itemized value. A cell holding a `:=`-bound bare value is no container
/// to the program, so its value decides.
// Cost: O(1), O(e) for a row of a shaped array, e = its elements.
pub(super) fn element_loop_source(element: Value) -> Value {
    let one_item = match element.view() {
        ValueView::ContainerRef(_) => {
            if element.is_immutable_element() {
                return element_loop_source(element.without_readonly_cell());
            }
            // A Slip is spliced into the list even from inside a container.
            let held = element.deref_container();
            // The row of a multi-dimensional shaped array is bound in its slot,
            // not held in a container (#19282).
            if matches!(held.view(), ValueView::Slip(_))
                || crate::value::shaped_array::is_row_view(&held)
            {
                return element_loop_source(held);
            }
            true
        }
        ValueView::HashEntryRef { .. } | ValueView::Scalar(_) => true,
        // The loop runs over the row's own elements, so it binds their cells.
        ValueView::Array(row, _)
            if row.row_view && !crate::value::shaped_array::shaped_array_has_rows(&element) =>
        {
            return Interpreter::array_element_cells(&element).map_or(element, Value::array);
        }
        ValueView::Array(_, kind) => kind.is_itemized(),
        ValueView::Seq(body) => body.view().is_item(),
        _ => false,
    };
    if one_item {
        Value::array(vec![element])
    } else {
        element
    }
}

impl Interpreter {
    /// Does the loop's tagged source still hold `item` itself?
    ///
    /// An `@`/`%`/`&`/`$`-tagged source (an array, a hash's values, a
    /// dereferenced container) is a container OF the items and always
    /// qualifies; the per-element routing decides the rest. A bare name is a
    /// scalar variable, and the topic is that variable's container only while
    /// the variable holds the item: when the scalar holds a list the loop
    /// flattens, the items are the list's elements, not the scalar (#19609).
    // Cost: O(l) for the by-name slot lookup, l = frame locals; O(1) compare.
    pub(super) fn scalar_loop_source_holds_item(
        &self,
        code: &CompiledCode,
        source: &str,
        item: &Value,
    ) -> bool {
        if source.starts_with(['@', '%', '&', '$']) {
            return true;
        }
        let current = match self.find_local_slot(code, source) {
            Some(slot) => self.locals.get(slot).map(Value::deref_container),
            None => self
                .get_env_with_main_alias(source)
                .map(|v| v.deref_container()),
        };
        let item = item.deref_container();
        current.is_none_or(|v| {
            v.same_binding(&item) || crate::value::identity::values_identical(&v, &item)
        })
    }
}
