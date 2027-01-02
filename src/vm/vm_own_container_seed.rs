//! By-name stores on the variable the code means, when the env shows another.
//!
//! The store paths for `%h<a><b> = 1`, `@a[0; 1] = 1`, `$s<k>++` and so on find
//! their target under its name in the env. In a routine of a module or a
//! package that name can be the caller's: the main file's variable of the
//! spelling is in the env as soon as a closure or a sub there took it along.
//! A file's own variable is in the per-compunit store and an `our` one in the
//! `our` store, so for the time of the store the env is given that container.

use super::*;
use crate::runtime::topic_state::ValueBlock;

impl Interpreter {
    /// Whether `sym`, looked up by name now, is a local of the running `code`:
    /// it declares the name, and not only in blocks that are over or still to
    /// come.
    // Cost: O(1) for a name without a slot; else O(h + b), h = the body's
    // locals that hide an outer variable, b = the blocks and loops open in the
    // frame, and the value blocks open anywhere.
    pub(crate) fn local_in_scope(&self, code: &CompiledCode, sym: Symbol) -> bool {
        !code.local_slots_of(sym).is_empty()
            && (!code.local_hides_outer(sym)
                || self
                    .lexicals
                    .block_declared_vars
                    .iter()
                    .any(|block| block.contains(&sym))
                || self
                    .topic_state
                    .loop_local_vars
                    .iter()
                    .any(|block| block.contains(&sym))
                || self.topic_state.value_blocks.iter().any(|block| {
                    self.is_block_of_running_call(block, code) && block.hiding.contains(&sym)
                })
                || sym.with_str(|name| self.topic_state.name_bound_by_loop_param(name)))
    }

    // Cost: O(1).
    fn is_block_of_running_call(&self, block: &ValueBlock, code: &CompiledCode) -> bool {
        block.code == std::ptr::from_ref(code) as usize && block.depth == self.routine_stack_len()
    }

    /// Record a block in value position of `code` that starts to run, when a
    /// block of the code hides an outer variable. `true`: recorded, and
    /// [`Self::close_value_block`] ends it.
    // Cost: O(1).
    pub(super) fn open_value_block(&mut self, code: &CompiledCode) -> bool {
        if code.hiding_locals.is_empty() {
            return false;
        }
        let depth = self.routine_stack_len();
        self.topic_state.value_blocks.push(ValueBlock {
            code: std::ptr::from_ref(code) as usize,
            depth,
            hiding: Vec::new(),
            lent: Vec::new(),
        });
        true
    }

    /// End what [`Self::open_value_block`] recorded.
    // Cost: O(h), h = the block's names that hide an outer variable.
    pub(super) fn close_value_block(&mut self) {
        let Some(block) = self.topic_state.value_blocks.pop() else {
            return;
        };
        if let Some(around) = self.lexicals.block_declared_vars.last_mut() {
            for name in &block.lent {
                around.remove(name);
            }
        }
    }

    /// The declaration of `name`, which hides an outer variable, ran: note it
    /// for the value block it stands in. `lent`: a statement block around lists
    /// the name since.
    // Cost: O(1) amortized.
    pub(super) fn note_value_block_hides(&mut self, code: &CompiledCode, name: Symbol, lent: bool) {
        let running = self
            .topic_state
            .value_blocks
            .last()
            .is_some_and(|block| self.is_block_of_running_call(block, code));
        if running && let Some(block) = self.topic_state.value_blocks.last_mut() {
            block.hiding.push(name);
            if lent {
                block.lent.push(name);
            }
        }
    }

    /// Whether the slot of `sym` in the running `code` is a variable of a block
    /// that is over or still to come: the name means an outer one now.
    // Cost: as `local_in_scope`.
    pub(super) fn slot_of_closed_block(&self, code: &CompiledCode, sym: Option<Symbol>) -> bool {
        sym.is_some_and(|sym| code.local_hides_outer(sym) && !self.local_in_scope(code, sym))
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
        if crate::qualified::is_global_package(package) {
            let root = self.root_variable_out_of_sight(name, sym);
            // A method of a file without a package runs in no package either.
            if root.is_some() || self.running_method_class().is_none() {
                return root;
            }
        }
        if crate::qualified::is_routine_scoped_package(package)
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
    /// that the code means, of its file or of its package. An op with the `slot`
    /// of a block's variable means that one, also where the block runs without
    /// a scope of its own, as the last one of a routine does.
    // Cost: as `with_file_lexical_seeded` and `with_package_lexical_seeded`.
    pub(super) fn with_own_lexical_seeded<T>(
        &mut self,
        code: &CompiledCode,
        (name_idx, slot): (u32, Option<u32>),
        store: impl FnOnce(&mut Self) -> T,
    ) -> T {
        if slot.is_some() && code.local_hides_outer(code.const_sym(name_idx)) {
            return store(self);
        }
        self.with_file_lexical_seeded(code, name_idx, |vm| {
            vm.with_package_lexical_seeded(code, (name_idx, None), store)
        })
    }

    /// Whether the env shows another variable of the name than the one the code
    /// means, of its file or of its package: a store that is not run on the
    /// right one by [`Self::with_own_lexical_seeded`] must stay off.
    // Cost: O(1) in the program's own code while no package body has lexicals;
    // else two by-name lookups.
    #[cfg(feature = "jit")]
    pub(super) fn env_shows_another(&self, code: &CompiledCode, name_idx: u32) -> bool {
        let sym = code.const_sym(name_idx);
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if self.slot_of_closed_block(code, Some(sym)) {
            return true;
        }
        if self.local_in_scope(code, sym) || crate::qualified::is_qualified(sym) {
            return false;
        }
        let another = |own: Value| {
            self.env()
                .get_sym(sym)
                .is_none_or(|shown| !shown.deref_container().same_binding(&own.deref_container()))
        };
        if !self.lexicals.package_lexicals.read().is_empty()
            && let Some(own) = self.package_scope_lexical_in(code, name)
        {
            return another(own);
        }
        if let Some((_, own)) = self.own_our_container_behind(code, name, sym) {
            return another(own);
        }
        self.io.unit_of_source_sym(code.source_file) != crate::runtime::main_unit()
            && self.unit_lexical_slot(name, Some(sym)).is_some_and(another)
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

    /// Call the built-in `method` that may change the container `place`, the
    /// variable named by constant `name_idx`, on the one the code means: the
    /// write goes by name without a `slot` of it, also in the lane of
    /// arrays that threads share.
    // Cost: the method's, plus `with_own_lexical_seeded` for a name without a
    // slot once a package body has lexicals or a thread was started.
    pub(super) fn invoke_row_on_own(
        &mut self,
        code: &CompiledCode,
        (name_idx, slot): (u32, Option<u32>),
        place: &mut crate::builtins::method_table::ReceiverPlace<'_>,
        method: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let by_name = slot.is_none()
            && (self.threads.shared_vars_active
                || !self.lexicals.package_lexicals.read().is_empty());
        if !by_name {
            return crate::builtins::method_table::invoke_mut(self, place, method, args);
        }
        self.with_own_lexical_seeded(code, (name_idx, slot), |vm| {
            crate::builtins::method_table::invoke_mut(vm, place, method, args)
        })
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

    /// Run the assignment `store` of the whole variable `name` on the container
    /// the code means, of its file or of its package, when the env shows
    /// another: its types, shape and default decide what is stored.
    // Cost: O(1) for a scalar; else as `with_own_lexical_seeded`.
    pub(super) fn with_assigned_container_seeded<T>(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        store: impl FnOnce(&mut Self) -> T,
    ) -> T {
        if !crate::vm::vm_value_helpers::const_str(code, name_idx).starts_with(['@', '%']) {
            return store(self);
        }
        // `(my @a = ...)` makes a new variable.
        if self.vardecl_context().get() {
            return self.with_package_lexical_seeded(code, (name_idx, None), store);
        }
        self.with_own_lexical_seeded(code, (name_idx, None), store)
    }
}
