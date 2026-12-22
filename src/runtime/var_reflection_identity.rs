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
    ///
    /// Only peeks: the cell can still adopt the id of a reflection minted
    /// before it was boxed ([`Self::adopt_reflection_identity`]). A caller
    /// that hands the id out calls [`Self::take_var_reflection_cell_id`].
    pub(crate) fn var_reflection_cell_id(&self, target_var: &str) -> Option<u64> {
        match self.env.get(target_var)?.view() {
            ValueView::ContainerRef(cell) => Some(Self::value_cell_of(&cell).peek_identity_id()),
            _ => None,
        }
    }

    /// [`Self::var_reflection_cell_id`], handing the id out: the cell keeps
    /// it from now on.
    // Cost: O(c), as `var_reflection_cell_id`.
    pub(crate) fn take_var_reflection_cell_id(&self, target_var: &str) -> Option<u64> {
        match self.env.get(target_var)?.view() {
            ValueView::ContainerRef(cell) => Some(Self::value_cell_of(&cell).identity_id()),
            _ => None,
        }
    }

    /// The cell at the end of the container chain `name` holds, if it holds
    /// one: where a `.VAR` mixin lives so every alias sees it (#22983).
    // Cost: O(c), as `var_reflection_cell_id`.
    fn var_mixin_cell(&self, name: &str) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
        match self.env.get(name)?.view() {
            ValueView::ContainerRef(cell) => Some(Self::value_cell_of(&cell)),
            _ => None,
        }
    }

    /// Record a `.VAR` descriptor with a role mixed in on the container
    /// `name` is bound to (`$x.VAR does R`), so `$y := $x` and a sigilless
    /// parameter bound to `$x` see the same mixin (#22983).
    // Cost: O(c), as `var_reflection_cell_id`.
    pub(crate) fn set_var_mixin_on_container(&self, name: &str, descriptor: &Value) {
        if let Some(cell) = self.var_mixin_cell(name) {
            cell.set_var_mixin(descriptor.clone());
        }
    }

    /// The mixed-in `.VAR` descriptor recorded on the container `name` is
    /// bound to ([`Self::set_var_mixin_on_container`]).
    // Cost: O(c), as `var_reflection_cell_id`.
    pub(crate) fn var_mixin_on_container(&self, name: &str) -> Option<Value> {
        self.var_mixin_cell(name)?.var_mixin()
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

    /// Let the cell `target_var` was boxed into at run time adopt `cached_id`,
    /// the counter id of the `.VAR` reflection taken while the name had no
    /// cell (#22042). Only a name holding its value cell directly (a binding
    /// cell means a `:=` moved the name to another container, ADR-21433 D2)
    /// and a cell whose own address was never handed out qualify. Returns
    /// whether the cell now reports `cached_id`.
    // Cost: O(1).
    pub(crate) fn adopt_reflection_identity(&self, target_var: &str, cached_id: u64) -> bool {
        if !crate::value::is_counter_instance_id(cached_id) {
            return false;
        }
        let Some(held) = self.env.get(target_var) else {
            return false;
        };
        if Self::binding_cell_of(held).is_some() {
            return false;
        }
        match held.view() {
            ValueView::ContainerRef(cell) => cell.adopt_identity(cached_id),
            _ => false,
        }
    }
}
