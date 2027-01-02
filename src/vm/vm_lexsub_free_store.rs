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

    /// The cell a store to the free scalar `name_idx` of the running chunk
    /// reaches: [`Self::lexsub_frame_cell`], or the cell of a `my` of the file
    /// that declares the running routine (`unit module M; my $n; sub inc {
    /// $n++ }`, #26018). The by-name store resolved such a variable once for
    /// each of its questions (the readonly check, the read, the type, the
    /// write). `None` for a name any other table may answer for.
    // Cost: as `lexsub_frame_cell`, plus one `unit_lexical_slot`.
    pub(super) fn frame_store_cell(&self, code: &CompiledCode, name_idx: u32) -> Option<Value> {
        let sym = code.const_sym(name_idx);
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if let Some(cell) = self.lexsub_frame_cell(code, name_idx) {
            return self
                .captured_cell_is_read(code, name, sym, cell)
                .then(|| cell.clone());
        }
        if name == "_" || !crate::env::is_plain_user_lexical(name) || self.io.is_thread_clone() {
            return None;
        }
        let frame = self.routine_stack().last()?;
        if frame.is_block || frame.code != std::ptr::from_ref(code) as usize {
            return None;
        }
        if !code.local_slots_of(sym).is_empty()
            || code.free_var_rebinds.contains(&sym)
            || code.package_home(sym).is_some()
            || !self.lexsub_free_cache_guards_hold(name)
            || !self.captured_name_is_plain_but_for_type(name, sym)
        {
            return None;
        }
        let cell = self.unit_read_cell(name, sym)?;
        // A `my` or `our` of the package's own body comes ahead of the file's,
        // and so does an imported variable.
        (self.package_scope_lexical_in(code, name).is_none()
            && self.env_read_frame_probes_miss(name, sym))
        .then_some(cell)
    }

    /// Whether a by-name read of `name` in the running `code` answers from
    /// `cell`, the one its frame holds. A module's sub called through its code
    /// object (`my &f = &inc`) may have captured a variable of the caller, or
    /// what a `temp` of another module left behind. The read asks for the
    /// package's variables and the table of the file's ones first, and so must
    /// a store.
    // Cost: as `package_scope_lexical_in`, plus one `unit_lexical_slot` for a
    // name the table of the file's variables has.
    fn captured_cell_is_read(
        &self,
        code: &CompiledCode,
        name: &str,
        sym: crate::symbol::Symbol,
        cell: &Value,
    ) -> bool {
        let ValueView::ContainerRef(held) = cell.view() else {
            return false;
        };
        let is_held =
            |own: &crate::gc::Gc<crate::value::ContainerCell>| crate::gc::Gc::ptr_eq(own, &held);
        if let Some(own) = self.package_scope_lexical_in(code, name) {
            return matches!(own.view(), ValueView::ContainerRef(own) if is_held(&own));
        }
        if let Some((_, own)) = self.our_package_scalar_cell(name) {
            return is_held(&own);
        }
        if !self.lexicals.unit_lexicals.read().contains_name(name) {
            return true;
        }
        self.unit_lexical_slot(name, Some(sym))
            .is_none_or(|own| !matches!(own.view(), ValueView::ContainerRef(own) if !is_held(&own)))
    }

    /// Refuses a store through `cell`, the variable `name`'s own, when the
    /// variable is readonly.
    // Cost: O(c), c = cells on the binding chain.
    pub(super) fn check_store_cell_writable(
        &self,
        cell: &Value,
        name: &str,
        sym: crate::symbol::Symbol,
    ) -> Result<(), RuntimeError> {
        let decision = if crate::value::readonly_binding_cells_possible() {
            crate::vm::vm_check_read_only_binding::binding_chain_decision(cell.clone())
        } else {
            None
        };
        match decision {
            Some(crate::vm::vm_check_read_only::FreeVarBinding::Readonly(kind, bound)) => Err(
                crate::vm::vm_check_read_only::readonly_binding_error(kind, &bound),
            ),
            Some(crate::vm::vm_check_read_only::FreeVarBinding::Writable) => Ok(()),
            None => self.check_readonly_for_modify_sym(name, sym),
        }
    }

    /// `$x = <scalar>` through [`Self::frame_store_cell`]. `false`: declined,
    /// nothing consumed. `keep` leaves the stored value on the stack.
    // Cost: as `frame_store_cell`.
    #[inline]
    pub(super) fn exec_lexsub_free_store(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        keep: bool,
    ) -> Result<bool, RuntimeError> {
        let Some(cell) = self.frame_store_cell(code, name_idx) else {
            return Ok(false);
        };
        self.store_captured_scalar_cell(code, &cell, name_idx, keep)
    }

    /// `$x++` and its siblings on an `Int` through
    /// [`Self::frame_store_cell`]. `false`: declined, nothing changed. Also
    /// declined for a cell whose declared type is not exactly `Int` or that
    /// has a readonly mark, whose errors name the operator, and for a step out
    /// of the `i64` range.
    // Cost: as `frame_store_cell`.
    pub(super) fn exec_lexsub_free_incdec(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        k: IncDec,
    ) -> Result<bool, RuntimeError> {
        let Some(cell) = self.frame_store_cell(code, name_idx) else {
            return Ok(false);
        };
        let ValueView::ContainerRef(arc) = cell.view() else {
            return Ok(false);
        };
        // Another thread may step the same variable between the read and the
        // write below: the by-name path holds the cell across both.
        if arc.readonly_kind().is_some()
            || crate::value::lookup_cell_constraint_unless_trivial(&arc).is_some_and(|c| {
                c.element_of.is_some()
                    || c.ty != "Int"
                    || !super::vm_set_upvalue::is_exactly_of(&c, &Value::int(0))
            })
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
