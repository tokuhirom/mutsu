//! The identity a `.VAR` reflection takes from its container (ADR-21433
//! D2/D3, on top of ADR-0057 D2).
//!
//! A scalar whose slot holds a shared `ContainerRef` cell reflects that cell:
//! every frame holding the same cell derives the same id. A name `:=`-bound to
//! another variable holds a binding cell in front of the bound container
//! (`Interpreter::binding_cell_of`), so the id is that of the container at the
//! end of the chain, the one reads and writes reach. `$a := $b` then reflects
//! `$b`'s container, as rakudo does.

use super::*;

impl Interpreter {
    /// The id the `.VAR` reflection of `target_var` derives from its
    /// container, or `None` when the name holds no cell (a plain slot keeps
    /// the per-frame reflection cache and its counter id).
    // Cost: O(c), c = binding cells chained in front of the value cell (1 in
    // practice).
    pub(crate) fn var_reflection_cell_id(&self, target_var: &str) -> Option<u64> {
        match self.env.get(target_var)?.view() {
            ValueView::ContainerRef(cell) => Some(Self::value_cell_of(&cell).identity_id()),
            _ => None,
        }
    }

    /// The container the `.VAR` reflection of `name` describes: the name's
    /// own cell, or, for a binding cell, the container at the end of its
    /// chain. `None` when the name holds no cell.
    // Cost: O(c), as `var_reflection_cell_id`.
    pub(crate) fn var_reflection_container(&self, name: &str) -> Option<Value> {
        let held = self.env.get(name)?;
        let ValueView::ContainerRef(cell) = held.view() else {
            return None;
        };
        Some(match Self::binding_cell_of(held) {
            Some(_) => Value::container_ref(Self::value_cell_of(&cell)),
            None => held.clone(),
        })
    }
}
