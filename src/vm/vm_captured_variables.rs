//! The variables of the scopes around a routine that a class, a role or a sub
//! declared in it reads: they are the ones the routine was written with, also
//! when a block that calls it has variables of the same names (#24623).
//!
//! What the declaration captures it takes from the env by name, and there the
//! caller's variable is the nearer one. So the routine's own captures are
//! bound under their names while the declaration registers.

use crate::opcode::CompiledCode;
use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::Value;

use super::vm_outer_types::HiddenTypes;

impl Interpreter {
    /// Bind each captured variable that only the code nested in `code` reads
    /// to the cell the running routine captured, for
    /// [`Self::restore_hidden_types`].
    // Cost: O(r * f), r = names read by routines nested in `code`, f = the
    // cells the running routine captured; O(1) outside of a routine and
    // for code with no nested routine that reads an outer variable.
    pub(super) fn bind_captured_variables(&mut self, code: &CompiledCode) -> HiddenTypes {
        let mut hidden = HiddenTypes::new();
        if code.nested_routine_free_reads.is_empty()
            || self.routine_stack().is_empty()
            || !self.captures_outside_env()
        {
            return hidden;
        }
        for &name in code.nested_routine_free_reads.iter().flatten() {
            if !code.free_var_syms.contains(&name) {
                continue;
            }
            let Some(cell) = self.captured_variable(name) else {
                continue;
            };
            let bound = self.env().get_sym(name);
            if bound.is_some_and(|bound| bound.nanbox_bits() == cell.nanbox_bits()) {
                continue;
            }
            hidden.push((name, bound.cloned()));
            self.env_mut().insert_sym(name, cell);
        }
        hidden
    }

    /// Whether the running routine keeps captures in a table of its own. The
    /// captures of any other routine are the entries of its env tier, which a
    /// lookup by name finds before anything else.
    // Cost: O(1).
    fn captures_outside_env(&self) -> bool {
        self.routine_stack().last().is_some_and(|frame| {
            self.lexicals
                .lexsub_call_cells
                .contains_key(&frame.invocation_id)
        }) || self.active_unit_lexical_entry().is_some()
    }

    /// The cell the running routine captured `name` in when it was declared. A
    /// sub keeps it in a table of its own, a closure or a method in the env
    /// tier of its frame.
    // Cost: O(f), f = the routine's captured cells.
    pub(super) fn captured_variable(&self, name: Symbol) -> Option<Value> {
        let cell = self.lexsub_call_cell(name).cloned().or_else(|| {
            let (_, cells) = self.active_unit_lexical_entry()?;
            cells.get(name.as_str()).cloned()
        });
        let cell = match cell {
            Some(cell) => cell,
            // The unit of an `EVAL` runs in the frame that called it, whose
            // variables are no captures (`eval_caller_capture`).
            None if !self.at_eval_unit_top_level()
                && crate::env::is_user_variable_key(name.as_str()) =>
            {
                // Plain for a variable that nothing assigns after the capture.
                return self.env().overlay_get_sym(name).cloned();
            }
            None => return None,
        };
        // A term (`constant c`, `my \c`) never changes, so its plain value is
        // as good as a cell.
        (cell.is_container_ref() || name.as_str().starts_with('\\')).then_some(cell)
    }

    /// [`Self::captured_variable`] for a method of the package `owner`, `None`
    /// for a variable the package declares itself.
    // Cost: O(f), f = the routine's captured cells.
    pub(super) fn captured_variable_of_owner(&self, name: Symbol, owner: &str) -> Option<Value> {
        if self.routine_stack().is_empty() || self.package_binds(Some(owner), name.as_str()) {
            return None;
        }
        self.captured_variable(name)
    }
}
