//! `my $t := $_`: one container for the new name and the frame's topic
//! (#23692).

use super::*;

impl Interpreter {
    /// Bind the declared `name` (slot `idx`), whose bound value is `val`, to
    /// the container of this frame's own `$_`: a cell both hold from here on,
    /// so a closure that captures `name` writes the topic, and a loop that
    /// puts its outer `$_` back puts back that container. `false` when `$_` is
    /// read-only, is already a container, or belongs to another frame: an
    /// ancestor's topic must not become a cell on behalf of this one, whose
    /// link stays by name.
    // Cost: O(1) hash operations.
    pub(super) fn bind_own_topic(
        &mut self,
        code: &CompiledCode,
        idx: usize,
        name: &str,
        source_slot: Option<u32>,
        val: &Value,
    ) -> bool {
        let topic = crate::symbol::wk::topic();
        if name.starts_with(['@', '%', '&'])
            || name.starts_with("__")
            || val.is_container_ref()
            || matches!(val.view(), ValueView::Sub(..) | ValueView::Proxy { .. })
            || self.lexicals.is_readonly("_")
        {
            return false;
        }
        match self.env().overlay_get_sym(topic) {
            Some(held) if held.is_container_ref() => return false,
            Some(_) => {}
            // A routine, or the program, that has not set its `$_` yet.
            None if self.call_frames.is_empty() || self.env().owns_routine_state() => {}
            None => return false,
        }
        let container = val.clone().into_container_ref();
        if let ValueView::ContainerRef(cell) = container.view() {
            cell.set_binding_decision(None);
        }
        // A `my $_` has a slot too.
        if let Some(slot) =
            crate::vm::vm_local_cell_adoption::bind_source_local_slot(code, source_slot, "_")
        {
            self.locals[slot] = container.clone();
            // `Int $_ is copy`: the type is checked by what writes the cell.
            self.register_slot_cell_constraint(code, Some(slot as u32), &container, "_");
        }
        self.env_mut().insert_sym(topic, container.clone());
        // The cell is the link: a write by name would reach the topic of a loop
        // this frame is in by then.
        self.env_mut()
            .remove_sym(crate::runtime::utils::sigilless_alias_key(name));
        self.locals[idx] = container.clone();
        self.set_env_with_main_alias(name, container);
        self.flush_local_to_env(code, idx);
        true
    }
}
