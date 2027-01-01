//! Re-binding a package body's lexicals for the body's run-time part
//! (ADR-0134, #10332).
//!
//! The BEGIN prologue registers a class or package with the BEGIN-time part
//! of its body. Its `my` lexicals then live in the package's static store
//! (`package_lexicals`), where its methods and subs read them. The body's
//! run-time part runs later, at the declaration's source position, in an
//! `OpCode::PackageScope` that names those lexicals. They are bound from the
//! store for the duration of the body, so a same-named outer lexical is
//! shadowed as it is in the source, and written back to it afterwards.
//!
//! Outside the body, a routine of the package reaches such a `my @a` / `my %h`
//! only through the store (`package_scope_lexical`), so an in-place mutation
//! from the routine has to land in the store too, not in a copy under the
//! name in the routine's own env (#10343).

use super::*;
use crate::compiler::CLASS_LEXICAL;

impl Interpreter {
    /// Bind each of `lexicals` (newline-joined `VarDecl` names) from
    /// `package`'s static store into the env. `$?CLASS` (named for a class
    /// body) is bound to the class itself, and the keys of the body's enums
    /// are terms again.
    // Cost: O(k), k = lexicals named.
    pub(super) fn bind_package_body_lexicals(
        &mut self,
        package: &str,
        lexicals: &str,
    ) -> Option<usize> {
        let package_lexicals = self.lexicals.package_lexicals.read();
        let store = package_lexicals.get(package);
        let values: Vec<(&str, Value)> = lexicals
            .split('\n')
            .filter_map(|name| {
                if name == CLASS_LEXICAL {
                    return None;
                }
                store?.get(name).map(|value| (name, value.clone()))
            })
            .collect();
        drop(package_lexicals);
        for (name, value) in values {
            self.env_mut().insert(name.to_string(), value);
        }
        if !lexicals.split('\n').any(|name| name == CLASS_LEXICAL) {
            return None;
        }
        self.bind_type_body_enum_keys(package);
        // `$?CLASS` is the class's frame record while the body runs
        // (ADR-14843); the caller closes the scope.
        Some(self.begin_class_scope(Symbol::intern(package)))
    }

    /// Write each of `lexicals` the store holds back to it, then put back
    /// whatever the enclosing scope bound under the name.
    // Cost: O(k), k = lexicals named.
    pub(super) fn unbind_package_body_lexicals(
        &mut self,
        package: &str,
        lexicals: &str,
        saved_env: &crate::env::Env,
    ) {
        for name in lexicals.split('\n') {
            if name == CLASS_LEXICAL {
                self.unbind_type_body_enum_keys(package, saved_env);
                continue;
            }
            // Only a name the store holds was bound from it; anything else
            // under the name belongs to the enclosing scope.
            if self
                .lexicals
                .package_lexicals
                .read()
                .get(package)
                .is_some_and(|store| store.contains_key(name))
                && let Some(value) = self.env().get(name).cloned()
            {
                self.lexicals.package_lexicals_write(|table| {
                    table
                        .entry(package.to_string())
                        .or_default()
                        .insert(name.to_string(), value)
                });
            }
            match saved_env.get(name) {
                Some(previous) => {
                    let previous = previous.clone();
                    self.env_mut().insert(name.to_string(), previous);
                }
                None => {
                    self.env_mut().remove(name);
                }
            }
        }
    }

    /// Whether the running code means the variable `name` of a block that
    /// stands in the package body (`CompiledCode::means_block_in_package_body`)
    /// or a package variable, and not the body's `my` of the name.
    // Cost: O(1) for most code; else O(n), n = such names of the code.
    fn running_code_means_block_of_body(&self, name: &str) -> bool {
        self.running_code().is_some_and(|code| {
            !(code.body_block_free.is_empty() && code.our_over_my.is_empty()) && {
                let sym = Symbol::intern(name);
                code.means_block_in_package_body(sym)
                    || (code.our_over_my.contains(&sym)
                        && !self.records_constant_of(code, sym, name))
            }
        })
    }

    /// The error a plain assignment to the current package's block lexical
    /// `name` raises when its store holds a readonly binding cell; `None`
    /// for a writable one, and for a name the store does not hold.
    // Cost: O(1) (one probe of the package store; none while it is empty).
    pub(super) fn package_scope_lexical_readonly_error(&self, name: &str) -> Option<RuntimeError> {
        let table = self.lexicals.package_lexicals.read();
        if table.is_empty() || self.running_code_means_block_of_body(name) {
            return None;
        }
        let package = self.package_lexical_home(name);
        let package = package.unwrap_or_else(|| self.current_package_sym());
        let bound = table.get(package.as_str())?.get(name)?;
        let ValueView::ContainerRef(cell) = bound.view() else {
            return None;
        };
        let kind = cell.readonly_kind()?;
        Some(crate::vm::vm_check_read_only::readonly_binding_error(
            kind,
            &bound.deref_container(),
        ))
    }

    /// Rebind companion of [`Self::writeback_package_scope_var`]: a `:=` of the
    /// package-block `my` lexical `name` to a value installs a fresh container
    /// in the package store instead of writing through the cell that every
    /// name `:=`-bound to the old binding shares (#12129). Reports `false`,
    /// touching nothing, when the current package's store has no such entry.
    // Cost: O(1) beyond `rebound_container`'s; the table is copied (O(p)) only
    // while a thread clone still shares it.
    pub(super) fn package_scope_lexical_rebind(
        &mut self,
        name: &str,
        val: &Value,
        source_kind: Option<crate::ast::ReadonlyKind>,
    ) -> bool {
        if self.lexicals.package_lexicals.read().is_empty()
            || self.running_code_means_block_of_body(name)
        {
            return false;
        }
        let package = self.package_lexical_home(name);
        let package = package.unwrap_or_else(|| self.current_package_sym());
        let cur: &str = package.as_str();
        if !self
            .lexicals
            .package_lexicals
            .read()
            .get(cur)
            .is_some_and(|m| m.contains_key(name))
            || self.running_code_means_block_variable(crate::qualified::known_symbol(name))
        {
            return false;
        }
        // The code reads the name elsewhere: an `our` of the package, or what an
        // `our sub` of a block keeps of it.
        if self.package_scope_lexical_key(name).is_none() {
            return false;
        }
        if !self.lexicals.escaping_our_lexical_names.is_empty()
            && self
                .escaping_our_read(name)
                .is_some_and(|held| held.is_container_ref())
        {
            return false;
        }
        let scalar = !name.starts_with(['@', '%', '&']);
        // A closure of the block captured the variable: it and the store share
        // a binding cell, and the new binding goes inside that.
        let shared = self
            .lexicals
            .package_lexicals
            .read()
            .get(cur)
            .and_then(|m| m.get(name))
            .and_then(Self::binding_cell_of);
        if let Some(cell) = shared {
            crate::vm::vm_var_assign_set_local::seat_in_binding_cell(
                val.clone(),
                cell,
                scalar,
                source_kind,
            );
            self.lexicals.unit_lexical_gen = self.lexicals.unit_lexical_gen.wrapping_add(1);
            return true;
        }
        let (container, decision) =
            crate::vm::vm_var_assign_set_local::rebound_container(val.clone(), scalar, source_kind);
        // A `:=` of an immutable value seated a readonly binding cell, whose
        // kind is the decision: recording the writable one over it let a
        // later assignment through (#22110).
        if scalar
            && let ValueView::ContainerRef(fresh) = container.view()
            && !fresh.is_readonly()
        {
            fresh.set_binding_decision(decision);
        }
        let rebound = self.lexicals.package_lexicals.write(|table| {
            table
                .get_value_mut(cur, name)
                .map(|slot| *slot = container.clone())
                .is_some()
        });
        if !rebound {
            return false;
        }
        // A live `@`/`%` binding in `env` is read ahead of the store; keep it in
        // step so a stale entry does not keep resolving to the old container.
        if self.env().contains_key(name) {
            self.env_mut().insert(name.to_string(), container);
        }
        // TRIR's free-variable cache may hold the replaced container.
        self.lexicals.unit_lexical_gen = self.lexicals.unit_lexical_gen.wrapping_add(1);
        true
    }

    /// The cell holding the package-block `@`/`%` lexical `name` resolves to
    /// through [`Self::package_scope_lexical`], for a write chokepoint that
    /// mutates the container in place (`env_root_descended_mut`). A routine of
    /// the block reaches the lexical only through the store, so a mutation
    /// made anywhere else (the routine's own env) is a copy no later read
    /// consults (#10343).
    ///
    /// The store is a world table shared by every thread (ADR-17216 slice
    /// 4a), so no reference into it may outlive its lock: an entry that is
    /// not a cell yet is boxed into one, under the write lock, and the
    /// mutation goes through the cell. The caller holds the returned cell
    /// for as long as it mutates through it (another thread's rebind may
    /// drop it from the table meanwhile).
    // Cost: O(1) beyond `package_scope_lexical_key`'s; one table write the
    // first time an entry is boxed (the copy-on-write clone, O(n), n =
    // entries, only while another thread holds a snapshot).
    pub(crate) fn package_scope_lexical_cell(&mut self, name: &str) -> Option<Value> {
        if !name.starts_with(['@', '%']) {
            return None;
        }
        let (cur, key) = self.package_scope_lexical_key(name)?;
        let key = key.into_owned();
        let entry = self
            .lexicals
            .package_lexicals
            .read()
            .get(cur)
            .and_then(|m| m.get(key.as_str()).cloned())?;
        if entry.is_container_ref() {
            return Some(entry);
        }
        // `get_value_mut`: only the entry's value is reached, so the table's
        // name filter stays valid.
        self.lexicals.package_lexicals_write(|table| {
            let slot = table.get_value_mut(cur, &key)?;
            if !slot.is_container_ref() {
                *slot = slot.clone().into_container_ref();
            }
            Some(slot.clone())
        })
    }

    /// The cell of the package block's own scalar `name`, when the running
    /// routine means it and the name shows another variable in the env.
    // Cost: O(1) while no package block has lexicals; else as
    // `package_scope_lexical_in`, plus one env probe.
    pub(super) fn hidden_package_scalar_cell(&self, name: &str) -> Option<Value> {
        if name.starts_with(['@', '%', '&'])
            || self.lexicals.package_lexicals.read().is_empty()
            || !crate::env::is_plain_user_lexical(name)
        {
            return None;
        }
        let code = self.running_code()?;
        let sym = crate::qualified::known_symbol(name);
        if self.local_in_scope(code, sym) || self.escaping_our_write_cell(code, name).is_some() {
            return None;
        }
        let cell = self
            .package_scope_lexical_in(code, name)
            .filter(Value::is_container_ref)?;
        let named = self.env().get_sym(sym)?;
        (!Self::bound_container(named.clone()).same_binding(&Self::bound_container(cell.clone())))
            .then_some(cell)
    }

    /// The cell a plain store of the running code to the free scalar `sym`
    /// lands in when the variable is a package block's own `my`, found in the
    /// order a by-name read looks (`get_global_chain_value`).
    // Cost: O(1) while no package block has lexicals; else as
    // `package_scope_lexical_in`.
    pub(super) fn package_lexical_store_cell(
        &self,
        code: &CompiledCode,
        sym: crate::symbol::Symbol,
    ) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
        let name = sym.as_str();
        if self.lexicals.package_lexicals.read().is_empty()
            || !(crate::env::is_plain_user_lexical(name)
                || crate::runtime::term_names::term_spelling(name).is_some())
            || name.starts_with(['@', '%', '&'])
            || self.local_in_scope(code, sym)
            || self.escaping_our_write_cell(code, name).is_some()
        {
            return None;
        }
        match self.package_scope_lexical_in(code, name)?.view() {
            ValueView::ContainerRef(cell) => Some(Self::value_cell_of(&cell)),
            _ => None,
        }
    }

    /// The cell a plain assignment of the whole `@`/`%` variable `sym` lands in
    /// when the variable is a package block's own `my` and the env shows
    /// another of the name. A container that the package holds without a cell
    /// gets one for the store, which fills the container in place.
    // Cost: O(1) while no package block has lexicals, for a scalar, and when
    // the env shows no cell; else as `package_scope_lexical_in`.
    pub(super) fn package_container_store_cell(
        &self,
        code: &CompiledCode,
        sym: crate::symbol::Symbol,
    ) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
        let name = sym.as_str();
        if !name.starts_with(['@', '%'])
            || self.lexicals.package_lexicals.read().is_empty()
            || self.local_in_scope(code, sym)
        {
            return None;
        }
        let shown = self.env().get_sym(sym).filter(|v| v.is_container_ref())?;
        let own = self.package_scope_lexical_in(code, name)?;
        if own.deref_container().same_binding(&shown.deref_container()) {
            return None;
        }
        let boxed = if own.is_container_ref() {
            own
        } else if matches!(own.view(), ValueView::Array(..) | ValueView::Hash(..)) {
            own.into_container_ref()
        } else {
            return None;
        };
        match boxed.view() {
            ValueView::ContainerRef(cell) => Some(Self::value_cell_of(&cell)),
            _ => None,
        }
    }

    /// Store `value` as the package-block `@`/`%` lexical `name` resolves to
    /// (the entry's cell when it is boxed, else the entry itself).
    // Cost: O(1) beyond `package_scope_lexical_key`'s, plus one table write
    // for an unboxed entry.
    fn store_package_scope_lexical(&mut self, name: &str, value: Value) -> bool {
        let Some((cur, key)) = self.package_scope_lexical_key(name) else {
            return false;
        };
        let key = key.into_owned();
        let cell = self
            .lexicals
            .package_lexicals
            .read()
            .get(cur)
            .and_then(|m| m.get(key.as_str()))
            .and_then(|slot| match slot.view() {
                ValueView::ContainerRef(cell) => Some(cell.clone()),
                _ => None,
            });
        match cell {
            Some(cell) => {
                // The seeded value was the cell itself: the store already
                // wrote through it.
                if let ValueView::ContainerRef(stored) = value.view()
                    && crate::gc::Gc::ptr_eq(&stored, &cell)
                {
                    return true;
                }
                cell.lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .clone_from(&value);
                true
            }
            None => {
                self.lexicals
                    .package_lexicals_write(|table| match table.get_value_mut(cur, &key) {
                        Some(slot) => {
                            *slot = value;
                            true
                        }
                        None => false,
                    })
            }
        }
    }

    /// Run the element store `store` on the package-block `@`/`%` lexical
    /// `name` when that is what the running code's reads resolve it to
    /// (`package_scope_lexical_in`, ahead of the env): the env-centric store paths find the container under
    /// the name for the duration, and whatever they leave there is the
    /// store's new value. Anything else runs `store` unchanged.
    ///
    /// Still needed for the `Named` shape only: a package-block lexical lives in
    /// the package store, not in a local slot of the running code, so no
    /// `StorePlace::Slot` ever reaches it (ADR-14632).
    // Cost: O(f) around `store`, f = the code's `routine_scoped_free` and
    // `forced_free_var_syms` (both usually empty;
    // one store lookup, two env overlay probes and, when the store ran
    // against a package lexical, one store write).
    pub(super) fn with_package_lexical_seeded<T>(
        &mut self,
        code: &CompiledCode,
        (name_idx, slot): (u32, Option<u32>),
        store: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let sym = code.const_sym(name_idx);
        if slot.is_some() && code.local_hides_outer(sym) {
            return store(self);
        }
        // The store resolves the name exactly as the read does
        // (`GetHashVar`/`GetArrayVar` ask `package_scope_lexical_in` before
        // the env): a frame whose env merely *sees* the name -- a closure's
        // capture answering it ahead of its callers (#18237) -- otherwise
        // stored into that env copy while every read kept answering from the
        // package store, so the write was lost.
        let seed = if name.starts_with(['@', '%'])
            && !self.lexicals.package_lexicals.read().is_empty()
            // A forced capture's slot is a nested block's own `my` (#23556), in
            // sight only while that block is open.
            && (!self.local_in_scope(code, sym)
                || (code.forced_free_var_syms.contains(&sym) && !code.local_hides_outer(sym)))
            // A package-qualified name the read answers from `our_vars` first.
            && !((crate::qualified::is_package_hash(sym) || crate::qualified::is_package_array(sym))
                && self.get_our_var(name).is_some())
        {
            self.package_scope_lexical_in(code, name)
        } else {
            None
        };
        let mut ours = None;
        let Some(seed) = seed.or_else(|| {
            let (key, held) = self.own_our_container_behind(code, name, sym)?;
            ours = Some(key);
            Some(held)
        }) else {
            return store(self);
        };
        // The frame's env may bind the name itself (a promoted capture copy):
        // the seed stands in for it during the store and it comes back
        // afterwards, and a binding of an outer tier is never tombstoned.
        let shadowed = self.env().overlay_get_sym(sym).cloned();
        self.env_mut().insert_sym(sym, seed);
        let result = store(self);
        if let Some(stored) = self.env_mut().remove_overlay_sym(sym) {
            match ours {
                Some(key) => self.keep_our_container(key, name, stored),
                None => {
                    self.store_package_scope_lexical(name, stored);
                }
            }
            // TRIR's free-variable cache may hold the replaced value.
            self.lexicals.unit_lexical_gen = self.lexicals.unit_lexical_gen.wrapping_add(1);
        }
        if let Some(previous) = shadowed {
            self.env_mut().insert_sym(sym, previous);
        }
        result
    }

    /// A call of a routine with the body `code` starts: put the variables of its
    /// package bodies that it edits by name (`CompiledCode::named_edits`) under
    /// their names where the env shows another variable, the caller's or the
    /// main file's: `module M { my $z = [1]; our sub f { $z.push: 2 } }; my $z =
    /// [9]; M::f`. So are its `our` arrays and hashes (#26062). The displaced
    /// bindings go to `saved`, for `restore_class_body_statics`. The current package is the routine's.
    // Cost: O(1) for a body without such an edit or a program without package
    // variables; else O(e), e = named edits.
    pub(super) fn show_package_variables(
        &mut self,
        code: &CompiledCode,
        saved: &mut Vec<(Symbol, Option<Value>)>,
    ) {
        if self.lexicals.package_lexicals.read().is_empty() && self.lexicals.our_vars_is_empty() {
            return;
        }
        let current = self.current_package_sym();
        for &name in code.named_edits() {
            if code.is_routine_scoped_free(name) || code.our_over_my.contains(&name) {
                continue;
            }
            // A block of the body has its own, in the cell the sub took along.
            if code.means_block_in_package_body(name) {
                if let Some(own) = self.escaping_our_write_cell(code, name.as_str()) {
                    saved.push((name, self.env().overlay_get_sym(name).cloned()));
                    self.env_mut().insert_sym_noting(name, own);
                }
                continue;
            }
            let package = code.package_home(name).unwrap_or(current);
            let own = self
                .lexicals
                .package_lexicals
                .read()
                .get(package.as_str())
                .and_then(|names| names.get(name.as_str()))
                .cloned();
            let own = match own {
                // Shown by the calling routine of the package, it is not
                // where the frame looks past its caller.
                Some(own) => self
                    .env()
                    .get_sym(name)
                    .is_some_and(|shown| {
                        !own.same_binding(shown) || self.env().overlay_get_sym(name).is_none()
                    })
                    .then_some(own),
                None => self.our_container_behind_env_cell(code, name),
            };
            let Some(own) = own else {
                continue;
            };
            saved.push((name, self.env().overlay_get_sym(name).cloned()));
            self.env_mut().insert_sym_noting(name, own);
        }
    }

    /// Make the local `slot` of a routine, which holds the scalar `sym` of the
    /// body of the class `package` declared there, the entry of that scalar in
    /// the package's store too. A method of the class reads the variable
    /// through its capture and `++$x` through the store (#23708).
    // Cost: O(1); one table write when the store has the name.
    pub(super) fn share_package_lexical(&mut self, package: &str, sym: Symbol, slot: usize) {
        let name = sym.as_str();
        let Some(cell) = self.locals.get(slot).filter(|cell| cell.is_container_ref()) else {
            return;
        };
        if name.starts_with(['@', '%', '&'])
            || !self.lexicals.package_lexicals.read().contains_name(name)
        {
            return;
        }
        let cell = cell.clone();
        self.lexicals.package_lexicals_write(|table| {
            if let Some(entry) = table.get_value_mut(package, name) {
                *entry = cell;
            }
        });
    }
}
