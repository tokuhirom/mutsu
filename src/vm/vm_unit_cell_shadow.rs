//! A block's own `@`/`%` that shadows a captured file-scope one.
//!
//! A mainline `my %h` that a named sub captures lives in a shared cell
//! (`unit_lexicals`, ADR-0024), found by name. A block of the mainline that
//! declares its own `my %h` names a different variable, in a slot of its
//! own, so a store through that slot must not be redirected into the
//! file-scope cell.

use crate::runtime::Interpreter;
use crate::value::{ContainerCell, ValueView};

impl Interpreter {
    /// [`Self::unit_lexical_container_cell`] for a store into `name` through
    /// the running code's local `target_slot`: `None` when that slot holds a
    /// variable other than the cell (a block's own same-named lexical).
    // Cost: O(1) plus `unit_lexical_container_cell`.
    pub(crate) fn unit_lexical_container_cell_at(
        &self,
        name: &str,
        target_slot: Option<u32>,
    ) -> Option<crate::gc::Gc<ContainerCell>> {
        let cell = self.unit_lexical_container_cell(name)?;
        if let Some(local) = target_slot.and_then(|slot| self.locals.get(slot as usize))
            && !matches!(local.view(), ValueView::ContainerRef(c) if crate::gc::Gc::ptr_eq(&c, &cell))
        {
            return None;
        }
        Some(cell)
    }

    /// Whether the mainline's variable in `cell` is what the running code
    /// reads as `name`. A class or package body, a block's sub and a module's
    /// routine may declare a container of that spelling: a store through the
    /// mainline's cell there changed a variable the code never names.
    // Cost: O(1) at the mainline, else as one by-name read.
    pub(super) fn mainline_cell_is_read_here(
        &self,
        name: &str,
        cell: &crate::gc::Gc<ContainerCell>,
    ) -> bool {
        if !self.enclosing_routine_exists() {
            return true;
        }
        if let Some(code) = self.running_code()
            && self.package_scope_lexical_in(code, name).is_some()
        {
            return false;
        }
        let Some(read) = self.get_env_with_main_alias(name) else {
            return true;
        };
        match read.view() {
            ValueView::ContainerRef(found) => crate::gc::Gc::ptr_eq(&found, cell),
            // A copy of the mainline's binding, or another variable.
            _ => {
                let held = cell.load();
                match (read.view(), held.view()) {
                    (ValueView::Hash(a), ValueView::Hash(b)) => crate::gc::Gc::ptr_eq(&a, &b),
                    (ValueView::Array(a, _), ValueView::Array(b, _)) => {
                        crate::gc::Gc::ptr_eq(&a, &b)
                    }
                    _ => false,
                }
            }
        }
    }
}
