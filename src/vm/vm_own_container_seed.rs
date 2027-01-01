//! By-name stores on the variable the code means, when the env shows another.
//!
//! The store paths for `%h<a><b> = 1`, `@a[0; 1] = 1`, `$s<k>++` and so on find
//! their target under its name in the env. In a routine of a module or a
//! package that name can be the caller's: the main file's variable of the
//! spelling is in the env as soon as a closure or a sub there took it along.
//! A file's own variable is in the per-compunit store and an `our` one in the
//! `our` store, so for the time of the store the env is given that container.

use super::*;

impl Interpreter {
    /// Whether `sym`, looked up by name now, is a local of the running `code`:
    /// it declares the name, and not in a block that is over.
    ///
    /// The declaration of such a block puts the variable into the frame's env.
    /// A call through a code object puts there what the routine closes over
    /// too, which can be the main file's variable of the spelling: that one is
    /// not the one in the slot.
    // Cost: O(1) for a name without a slot; else O(s + d), s = the body's
    // locals that hide an outer variable, d = the frame's env tiers.
    pub(super) fn local_in_scope(&self, code: &CompiledCode, sym: Symbol) -> bool {
        let slots = code.local_slots_of(sym);
        if slots.is_empty() {
            return false;
        }
        if !code.local_hides_outer(sym) {
            return true;
        }
        let Some(held) = self.env().get_sym_in_frame(sym) else {
            return false;
        };
        let same = |local: &Value| match held.view() {
            ValueView::ContainerRef(cell) => {
                matches!(local.view(), ValueView::ContainerRef(c) if crate::gc::Gc::ptr_eq(&c, &cell))
            }
            // What a store by name was given for its time (`with_own_lexical_seeded`).
            ValueView::Array(..) | ValueView::Hash(..) => local
                .deref_container()
                .same_binding(&held.deref_container()),
            _ => true,
        };
        slots
            .iter()
            .any(|&slot| self.locals.get(slot as usize).is_some_and(same))
    }

    /// The `our` variable of the running package that the code's reads of
    /// `name` answer while the env shows none or another variable of the
    /// spelling, the main file's that a closure took along: its key in the `our` store and
    /// what it holds.
    // Cost: O(1) in code of no package; else O(d) + one by-name read, d = depth
    // of the package's name.
    pub(super) fn own_our_container_behind(
        &self,
        code: &CompiledCode,
        name: &str,
        sym: Symbol,
    ) -> Option<(Symbol, Value)> {
        let package = self.current_package_sym();
        if crate::qualified::is_global_package(package)
            || crate::qualified::is_routine_scoped_package(package)
            || crate::qualified::is_qualified(sym)
            || self.local_in_scope(code, sym)
        {
            return None;
        }
        if !name.starts_with(['@', '%']) {
            let (key, cell) = self.our_package_scalar_cell(name)?;
            let shown = self.env().get_sym(sym).is_some_and(|shown| {
                matches!(shown.view(), ValueView::ContainerRef(c) if crate::gc::Gc::ptr_eq(&c, &cell))
            });
            return (!shown && self.our_package_scalar_for(name, Some(sym)).is_some())
                .then(|| (key, Value::container_ref(cell)));
        }
        let key = Symbol::intern(&self.our_package_container_key(name)?);
        let held = self.get_our_var_sym(key)?;
        let same = |a: &Value, b: &Value| a.deref_container().same_binding(&b.deref_container());
        if self
            .env()
            .get_sym(sym)
            .is_some_and(|shown| same(shown, &held))
        {
            return None;
        }
        let read = self.get_env_with_main_alias_sym(name, sym)?;
        same(&read, &held).then_some((key, held))
    }

    /// Run `store`, which finds its target in the env, on the variable `name`
    /// that the code means, of its file or of its package.
    // Cost: as `with_file_lexical_seeded` and `with_package_lexical_seeded`.
    pub(super) fn with_own_lexical_seeded<T>(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        store: impl FnOnce(&mut Self) -> T,
    ) -> T {
        self.with_file_lexical_seeded(code, name_idx, |vm| {
            vm.with_package_lexical_seeded(code, name_idx, store)
        })
    }

    /// Run `store`, which finds its target in the env, on the file-scope
    /// variable `name` of the running routine's file, when that is what the
    /// code means: the env shows none there or the caller's of the name.
    // Cost: O(1) in the program's own code and for a name the code has a slot
    // of; else two by-name lookups around `store`.
    fn with_file_lexical_seeded<T>(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        store: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let sym = code.const_sym(name_idx);
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        // The env has the program's own variables for the program's own code.
        let program = self.io.unit_of_source_sym(code.source_file) == crate::runtime::main_unit();
        let own =
            (!program && !self.local_in_scope(code, sym) && !crate::qualified::is_qualified(sym))
                .then(|| self.unit_lexical_slot(name, Some(sym)))
                .flatten();
        let Some(own) = own else {
            return store(self);
        };
        let ValueView::ContainerRef(cell) = own.view() else {
            return store(self);
        };
        let is_cell = |held: &Value| matches!(held.view(), ValueView::ContainerRef(c) if crate::gc::Gc::ptr_eq(&c, &cell));
        if self.env().get_sym(sym).is_some_and(is_cell) {
            return store(self);
        }
        let shadowed = self.env().overlay_get_sym(sym).cloned();
        self.env_mut().insert_sym(sym, own.clone());
        let result = store(self);
        if let Some(stored) = self.env_mut().remove_overlay_sym(sym)
            && !stored.is_container_ref()
        {
            cell.store(stored);
        }
        if let Some(previous) = shadowed {
            self.env_mut().insert_sym(sym, previous);
        }
        result
    }

    /// Record `stored`, what a store left of the container of `key`, which the
    /// code names `name`, in the `our` store.
    // Cost: as `refill_our_container`.
    pub(super) fn keep_our_container(&mut self, key: Symbol, name: &str, stored: Value) {
        // The store wrote through the cell itself unless it left a value.
        if !stored.is_container_ref() && !self.refill_our_container(key, name, &stored) {
            self.set_our_var(key.as_str().to_string(), stored);
        }
    }

    /// Run the assignment `store` of the whole variable `name` on the package's
    /// `our @x`/`our %x` when the code means that one and the env shows another.
    // Cost: O(1) for a scalar and in code of no package; else as
    // `own_our_container_behind` and `keep_our_container`.
    pub(super) fn with_our_container_seeded<T>(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        store: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let sym = code.const_sym(name_idx);
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if !name.starts_with(['@', '%']) {
            return store(self);
        }
        let Some((key, held)) = self.own_our_container_behind(code, name, sym) else {
            return store(self);
        };
        let shadowed = self.env().overlay_get_sym(sym).cloned();
        self.env_mut().insert_sym(sym, held);
        let result = store(self);
        if let Some(stored) = self.env_mut().remove_overlay_sym(sym) {
            self.keep_our_container(key, name, stored);
        }
        if let Some(previous) = shadowed {
            self.env_mut().insert_sym(sym, previous);
        }
        result
    }
}
