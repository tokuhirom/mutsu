//! The lean element store for a captured `@` or `%` variable (#17497).
//!
//! `-> $i { @a[$i] = 1 }` compiles to `IndexAssignExprNamed`: the closure's
//! code declares no `@a`, so the store finds the container by name. When the
//! code has a light closure shape, the shape lists the variables the body uses
//! as captured cells (`LightClosureShape::captured_receivers`), and the capture
//! holds each as the cell its declaring scope shares. The store then has the
//! one place `vm_var_assign_element_lean` needs, and takes that lane. So does
//! the store of a routine into an array or a hash of its file (#26018).

use super::vm_var_assign_element_lean::LeanStorePlace;
use super::*;

impl Interpreter {
    /// Store the value on the stack into the element of the captured variable
    /// that the index on the stack names. `true` = stored, `false` = declined
    /// with the stack untouched, as `try_lean_local_element_store`.
    // Cost: O(1) amortized, plus O(c) for the body's captured containers c,
    // the env probe, and O(k) to copy a new hash key, k = key bytes.
    pub(super) fn try_lean_captured_element_store(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        is_positional: bool,
        index_first: bool,
    ) -> bool {
        let Some(place) = self.captured_store_place(code, name_idx) else {
            return false;
        };
        if is_positional {
            self.try_lean_array_store(code, &place, name_idx, index_first)
        } else {
            self.try_lean_hash_store(code, &place, name_idx, index_first)
        }
    }

    /// The place of the captured `@`/`%` variable named by constant
    /// `name_idx`; `None` when the lean lanes cannot tell it.
    // Cost: O(c) for the body's captured containers c, plus the env probe.
    pub(super) fn captured_store_place(
        &self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Option<LeanStorePlace> {
        let sym = code.const_sym(name_idx);
        let captured = code
            .light_closure_shape
            .get()
            .and_then(Option::as_ref)
            .is_some_and(|shape| shape.captured_receivers.contains(&sym));
        if captured {
            self.captured_container_cell(sym)
        } else {
            self.file_container_cell(code, sym)
        }
        .map(LeanStorePlace::Captured)
    }

    /// The cell of the file's array or hash `sym` that the running routine
    /// writes by name (`unit module M; my %h; sub put($k) { %h{$k} = 1 }`,
    /// #26018): what `with_own_lexical_seeded` would run the general store on,
    /// or what the env shows the program's own code. `None` for a name any
    /// other table may answer for, and once threads share variables.
    // Cost: O(1) expected, plus O(l), l = names of the running `for` parameters,
    // and O(d) probes, d = depth of the package.
    fn file_container_cell(&self, code: &CompiledCode, sym: Symbol) -> Option<Value> {
        let name = sym.as_str();
        if !code.is_routine
            || !name.starts_with(['@', '%'])
            || !crate::env::is_plain_user_lexical(name)
            || crate::qualified::is_qualified(sym)
            || self.io.is_thread_clone()
            || self.threads.shared_vars_active
        {
            return None;
        }
        let frame = self.routine_stack().last()?;
        if frame.is_block
            || frame.code != std::ptr::from_ref(code) as usize
            || !code.local_slots_of(sym).is_empty()
            || code.free_var_rebinds.contains(&sym)
            || code.package_home(sym).is_some()
            || self.package_body_has_nearer(name)
            || !self.lexsub_free_cache_guards_hold(name)
            || !self.lexicals.unit_lexicals_may_hold(name, Some(sym))
            || self.running_code_routine_scoped(name, Some(sym))
            || self.lexsub_alias_slot_sym(name, Some(sym)).is_some()
            || self
                .module
                .module_imported_lexical_names
                .contains_name(name)
        {
            return None;
        }
        if self.io.unit_of_source_sym(code.source_file) == crate::runtime::main_unit() {
            return self.captured_container_cell(sym);
        }
        if self.package_scope_lexical_in(code, name).is_some()
            || self.our_package_container_key(name).is_some()
        {
            return None;
        }
        self.unit_lexical_slot(name, Some(sym))
            .filter(Value::is_container_ref)
    }

    /// The cell the env binds `sym` to, when no store of variables by name
    /// that a read or the general store asks first has the name too: a package
    /// block's lexicals, an `our` container, or a compunit's file-scope cell
    /// other than this one.
    // Cost: O(1) expected, plus the env probe.
    fn captured_container_cell(&self, sym: Symbol) -> Option<Value> {
        let bound = self.env().get_sym(sym)?;
        let ValueView::ContainerRef(cell) = bound.view() else {
            return None;
        };
        let name = sym.as_str();
        if (!self.lexicals.package_lexicals.read().is_empty()
            && self.lexicals.package_lexicals.read().contains_name(name))
            || self.our_package_container_key(name).is_some()
            || self
                .unit_lexical_container_cell(name)
                .is_some_and(|unit| !crate::gc::Gc::ptr_eq(&unit, &cell))
        {
            return None;
        }
        Some(bound.clone())
    }
}
