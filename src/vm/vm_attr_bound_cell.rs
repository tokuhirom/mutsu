//! A `$` attribute bound to a container of somebody else (`$!x := $typed`),
//! assigned through its accessor: the store goes to that container, which
//! brings its own type and default, not the attribute's.

use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

type Cell = crate::gc::Gc<crate::value::ContainerCell>;

/// Whether a store into `cell`, held by the attribute `$!attr`, goes by rules
/// the attribute's declaration does not know: a type given to the cell under
/// another name, a default, a custom descriptor or a QuantHash's weight. The
/// attribute's own container carries the type under the attribute's name.
// Cost: O(n), n = length of the attribute's name.
pub(super) fn cell_brings_rules(cell: &Cell, attr: &str) -> bool {
    if cell.may_have_side_edges() {
        return true;
    }
    crate::value::lookup_cell_constraint_unless_trivial(cell)
        .is_some_and(|c| c.assign_to.as_deref().and_then(|n| n.strip_prefix("$!")) != Some(attr))
}

impl Interpreter {
    /// `$obj.attr = value` where the attribute's slot holds `slot`. When that
    /// is a container that brings its own rules, checks and stores the value
    /// there and answers what was stored; else `None`, and the caller stores
    /// by the attribute's declaration.
    // Cost: O(1) plus the check of `value` against the container's type.
    pub(crate) fn store_into_bound_attr_cell(
        &mut self,
        slot: Option<Value>,
        attr: &str,
        value: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let Some(slot) = slot.filter(|slot| !slot.container_ref_is_itemized()) else {
            return Ok(None);
        };
        let ValueView::ContainerRef(cell) = slot.view() else {
            return Ok(None);
        };
        if value.is_container_ref() || !cell_brings_rules(&cell, attr) {
            return Ok(None);
        }
        let checked = self.coerce_container_cell_store(&cell, value.clone())?;
        let stored = if checked.is_nil() {
            self.cell_nil_reset_value(&cell)
        } else {
            Self::itemize_attr_store_value('$', checked)
        };
        Value::store_through_cell(&cell, &stored);
        Ok(Some(stored))
    }
}
