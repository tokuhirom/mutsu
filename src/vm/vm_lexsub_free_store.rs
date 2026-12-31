//! A routine-nested sub's writes to a scalar of its declaring routine
//! (#23855): `method parse { my $f; my sub done { $f = 1; $n++ } }`.
//!
//! The reads of such a variable go through a slot (`vm_lexsub_free_slot`).
//! The writes stayed by name, and each one walked the whole by-name store
//! cascade (~6k instructions) to reach the cell the call had already selected
//! at entry (`vm_lexsub_call_cells`). These lanes take that cell and store
//! through it, under the conditions of a closure's captured scalar
//! (`vm_set_upvalue`); whatever they decline runs by name as before.

use super::*;
use crate::vm::vm_scalar_incdec::IncDec;

impl Interpreter {
    /// The cell the running routine-nested sub's call selected for the free
    /// scalar `name_idx`, when it is what a by-name access of the running
    /// chunk resolves to: the chunk is the frame's own body, neither declares
    /// nor rebinds the name, and no probe that runs ahead of the alias can
    /// answer (the guards of `GetLexFree`). For a closure body, the cell of
    /// a captured variable it writes (`closure_capture_cell`).
    // Cost: O(v + l), v = the sub's free variables, l = names of the running
    // `for` parameters; O(1) outside a routine-nested sub.
    pub(super) fn lexsub_frame_cell(&self, code: &CompiledCode, name_idx: u32) -> Option<&Value> {
        if let Some(cell) = self.closure_capture_cell(code, name_idx) {
            return Some(cell);
        }
        if self.lexicals.lexsub_call_cells.is_empty() {
            return None;
        }
        self.lexsub_frame_cell_of(code, code.const_sym(name_idx))
    }

    /// [`Self::lexsub_frame_cell`] for the scalar named `sym`.
    // Cost: as `lexsub_frame_cell`.
    pub(super) fn lexsub_frame_cell_of(
        &self,
        code: &CompiledCode,
        sym: crate::symbol::Symbol,
    ) -> Option<&Value> {
        if self.lexicals.lexsub_call_cells.is_empty() {
            return None;
        }
        let frame = self.routine_stack().last()?;
        if frame.is_block || frame.code != std::ptr::from_ref(code) as usize {
            return None;
        }
        let cell = self.lexsub_call_cell(sym)?;
        let name = sym.as_str();
        (cell.is_container_ref()
            && !name.starts_with(['@', '%', '&'])
            && code.local_slots_of(sym).is_empty()
            && !code.free_var_rebinds.contains(&sym)
            // The variable of a package body is in the package's store.
            && code.package_home(sym).is_none()
            && self.lexsub_free_cache_guards_hold(name)
            && !self.env().frame_capture_holds_name(name, Some(sym)))
        .then_some(cell)
    }

    /// `$x = <scalar>` through [`Self::lexsub_frame_cell`]. `false`: declined,
    /// nothing consumed. `keep` leaves the stored value on the stack.
    // Cost: as `lexsub_frame_cell`.
    #[inline]
    pub(super) fn exec_lexsub_free_store(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        keep: bool,
    ) -> Result<bool, RuntimeError> {
        let Some(cell) = self.lexsub_frame_cell(code, name_idx).cloned() else {
            return Ok(false);
        };
        self.store_captured_scalar_cell(code, &cell, name_idx, keep)
    }

    /// `$x++` and its siblings on an `Int` through
    /// [`Self::lexsub_frame_cell`]. `false`: declined, nothing changed. Also
    /// declined for a cell with a declared type or a readonly mark, whose
    /// errors name the operator, and for a step out of the `i64` range.
    // Cost: as `lexsub_frame_cell`.
    pub(super) fn exec_lexsub_free_incdec(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        k: IncDec,
    ) -> Result<bool, RuntimeError> {
        let Some(cell) = self.lexsub_frame_cell(code, name_idx).cloned() else {
            return Ok(false);
        };
        let ValueView::ContainerRef(arc) = cell.view() else {
            return Ok(false);
        };
        // Another thread may step the same variable between the read and the
        // write below: the by-name path holds the cell across both.
        if arc.readonly_kind().is_some()
            || crate::value::lookup_cell_constraint_unless_trivial(&arc).is_some()
            || self.threads.shared_vars_active
            || crate::value::container_lock::multi_mutator_threads_live()
        {
            return Ok(false);
        }
        let current = cell.deref_clone();
        let ValueView::Int(old) = current.view() else {
            return Ok(false);
        };
        let Some(new) = (if k.increment {
            old.checked_add(1)
        } else {
            old.checked_sub(1)
        }) else {
            return Ok(false);
        };
        self.stack.push(Value::int(new));
        match self.store_captured_scalar_cell(code, &cell, name_idx, k.prefix) {
            Ok(true) => {
                if !k.prefix {
                    self.stack.push(Value::int(old));
                }
                Ok(true)
            }
            declined => {
                self.stack.pop();
                declined
            }
        }
    }
}
