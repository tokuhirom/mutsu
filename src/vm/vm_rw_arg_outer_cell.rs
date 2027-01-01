//! The container an `is rw` / `:=` argument binds to when the variable is a
//! free variable owned by an *outer store* rather than a frame slot.
//!
//! Three stores outlive the scope that declared their lexicals and are the
//! authoritative home of a free-variable read from inside the routines that
//! close over them — `GetGlobal` consults each BEFORE `env`:
//!
//! * `escaped_our_lexical_cells` — a bare block's `my` captured by an `our sub`
//!   (`escaping_our_read` / `escaping_our_write_cell`);
//! * `package_lexicals` — a `module M { my $x; ... }` block's `my`
//!   (`package_scope_lexical`);
//! * `unit_lexicals` — a loaded `unit module`'s file-scope `my`
//!   (`unit_lexical_slot`).
//!
//! `WrapVarRef` used to tag such an argument with the value it read and leave
//! the container to a by-name write-back into the calling routine's env — a
//! copy no later read consults, so `sub set($f is rw) { $f = ... }; our sub go
//! { set($x) }` silently lost the write (or, for a typed variable whose read
//! produced a bare type object, died with "expects a writable container").
//! Handing the callee the store's own cell makes the write land where every
//! read looks (#10372).

use super::*;

impl Interpreter {
    /// The store-owned `ContainerRef` cell behind the free variable `sym`, or
    /// `None` when no outer store owns it (an ordinary env / closure lexical,
    /// which `exec_wrap_var_ref_op`'s other paths handle). Probes in
    /// `GetGlobal`'s order so the cell is the one a read of the name resolves.
    ///
    /// A `package_lexicals` entry recorded as a plain value (its block never
    /// boxed it, because no nested routine *assigns* it — a call argument is
    /// not a syntactic write) is promoted to a cell in place: every reader
    /// resolves the name through that entry first and derefs a cell, so the
    /// promotion is invisible except that the callee's write now sticks.
    // Cost: O(d + p), d = package nesting depth of the running routine (the
    // unit-lexical chain walk), p = escaping-`our` names (both stores are
    // empty — a pair of `is_empty` checks — for ordinary programs).
    pub(super) fn outer_store_lexical_cell(
        &mut self,
        code: &CompiledCode,
        sym: crate::symbol::Symbol,
    ) -> Option<Value> {
        let name = sym.as_str();
        // An `@`/`%` variable is its own container: the argument is the
        // aggregate the read produced, which is the store's own (shared)
        // Array or Hash. Handing out the store's binding cell instead made
        // the argument a Scalar, so a slurpy or a list routine took the whole
        // aggregate as one item (`first { ... }, @users`, #10343).
        if name.starts_with(['@', '%']) {
            return None;
        }
        // A free variable an enclosing routine declares is that routine's
        // binding, reached through the capture, never an outer store (#17466).
        if code.is_routine_scoped_free(sym) {
            // Unless the package has a nearer `our` variable of the name.
            return code
                .our_over_my
                .contains(&sym)
                .then(|| self.our_package_scalar_cell(name))
                .flatten()
                .map(|(_, cell)| Value::container_ref(cell));
        }
        if !self.lexicals.escaping_our_lexical_names.is_empty()
            && let Some(cell) = self.escaping_our_write_cell(code, name)
        {
            return Some(cell);
        }
        if let Some(stored) = self.package_scope_lexical(name) {
            // What a closure captured is what it reads, also after the routine
            // that made it is gone (`our sub f { @a.map({ $z }) }`).
            if !code.is_routine
                && let Some(j) = code.upvalue_syms.iter().position(|s| *s == sym)
                && let Some(Some(captured)) = self.upvalues.get(j)
                && captured.is_container_ref()
            {
                return Some(captured.clone());
            }
            if stored.is_container_ref() {
                return Some(stored);
            }
            return self.promote_package_lexical_to_cell(sym, stored);
        }
        if let Some((_, cell)) = self.our_package_scalar_cell(name) {
            return Some(Value::container_ref(cell));
        }
        // Only a module routine's compunit lexical: a mainline sub's captured
        // cells (ADR-0024's `UNIT<mainline>` bucket) and a routine-nested
        // sub's aliases already reach `WrapVarRef` through their own capture
        // paths, which keep a same-named shadow in the caller apart.
        if crate::qualified::is_global_package(self.current_package_sym())
            && !self.module.code_is_loaded_module_code(code)
        {
            return None;
        }
        self.unit_lexical_slot(name, Some(sym))
            .filter(|v| v.is_container_ref())
    }

    /// `$x := ...` in a method whose class declares `our $x`: the package
    /// variable is bound to `container` as well.
    // Cost: O(1), two table probes.
    pub(super) fn bind_our_var_of_method_class(&mut self, name: Symbol, container: &Value) {
        if let Some(class) = self.types.method_class_stack_top_sym() {
            self.bind_our_var_of(class, name, container);
        }
    }

    /// `$x := $y` in a routine of a package that declares `our $x`, or stands
    /// in one that does: the package variable is bound to `container` as well.
    // Cost: O(d), d = depth of the package's name, plus the name probes.
    pub(super) fn bind_our_var_of_package(&mut self, name: Symbol, container: &Value) {
        let package = self.current_package_sym();
        if crate::qualified::is_global_package(package)
            || crate::qualified::is_qualified(name)
            || self.running_code_routine_scoped(name.as_str(), Some(name))
            || self.escaping_our_read(name.as_str()).is_some()
            || self.running_code_means_block_variable(name)
            // The variable of a block around the sub, which it captured.
            || self.lexsub_call_cell(name).is_some()
            || self.lexsub_alias_slot_sym(name.as_str(), Some(name)).is_some()
            || self.env().frame_capture_holds_name(name.as_str(), Some(name))
        {
            return;
        }
        let declaring = crate::qualified::package_ancestors(package).find(|&around| {
            self.has_our_var(crate::qualified::qualified(around, name).as_str())
                || self
                    .lexicals
                    .package_lexicals
                    .read()
                    .get(around.as_str())
                    .is_some_and(|held| held.contains_key(name.as_str()))
        });
        if let Some(around) = declaring {
            self.bind_our_var_of(around, name, container);
        }
    }

    // Cost: O(1), two table probes.
    fn bind_our_var_of(&mut self, package: Symbol, name: Symbol, container: &Value) {
        let qualified = crate::qualified::qualified(package, name).as_str();
        if self.has_our_var(qualified) {
            self.set_our_var(qualified.to_string(), container.clone());
            self.env_mut()
                .insert(qualified.to_string(), container.clone());
        }
    }

    /// Why the source of a `:=` refuses assignment: the variable `source`, or
    /// the binding of `val` when it came as a cell without its name.
    // Cost: as `source_readonly_kind`, plus O(c), c = cells `val` chains.
    pub(super) fn bind_source_kind(
        &self,
        source: Option<&str>,
        val: &Value,
    ) -> Option<crate::ast::ReadonlyKind> {
        match source {
            Some(source) => self.source_readonly_kind(source),
            None => Self::binding_chain_readonly_kind(val).flatten(),
        }
    }

    /// Whether `sym` was bound to another variable by name (`my $z := $p`).
    // Cost: O(1), one env probe.
    fn is_alias_of_variable(&self, sym: Symbol) -> bool {
        crate::env::closure_meta_keys_possible()
            && self
                .env()
                .get_sym(crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(sym))
                .is_some_and(|source| matches!(source.view(), ValueView::Str(_)))
    }

    /// The container of the module's or package's own scalar `name_idx`, which
    /// a routine hands out as its value, when the name shows another variable:
    /// `module M { my $z = 4; our sub f is rw { $z } }; my $z = 9; M::f() = 5`.
    // Cost: as `outer_store_lexical_cell`, plus one env probe.
    pub(super) fn hidden_store_cell(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Option<Value> {
        self.hidden_store_cell_of(code, code.const_sym(name_idx))
    }

    /// The container of the package's own scalar `sym`, also when the env shows
    /// the same one or nothing of the name.
    // Cost: as `outer_store_lexical_cell`.
    pub(super) fn store_scalar_cell_of(
        &mut self,
        code: &CompiledCode,
        sym: Symbol,
    ) -> Option<Value> {
        let name = sym.as_str();
        if name.starts_with(['@', '%', '&', '\\']) || !crate::env::is_plain_user_lexical(name) {
            return None;
        }
        self.outer_store_lexical_cell(code, sym)
            .map(Self::bound_container)
    }

    /// [`Self::hidden_store_cell`] of the variable `sym`.
    // Cost: as `hidden_store_cell`.
    pub(super) fn hidden_store_cell_of(
        &mut self,
        code: &CompiledCode,
        sym: Symbol,
    ) -> Option<Value> {
        let cell = self.store_scalar_cell_of(code, sym)?;
        let named_here = self
            .env()
            .get_sym(sym)
            .is_none_or(|named| Self::bound_container(named.clone()).same_binding(&cell));
        (!named_here).then_some(cell)
    }

    /// The container of the captured scalar `name_idx`, the source of a `:=`,
    /// when the name finds another variable: a `:=` looks its source up by
    /// name, and the caller can have a variable of that name
    /// (`sub g { $y := $x }; { my $x = 5; g() }`).
    // Cost: O(1) for an upvalue, else as `lex_free_binding`; plus one env probe.
    pub(super) fn hidden_bind_source(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        upvalue: u32,
    ) -> Option<Value> {
        let sym = code.const_sym(name_idx);
        let name = sym.as_str();
        if name.starts_with(['@', '%', '&', '\\']) || !crate::env::is_plain_user_lexical(name) {
            return None;
        }
        // `exec_wrap_var_ref_op` finds a variable of a module or a package.
        if self.outer_store_lexical_cell(code, sym).is_some() {
            return None;
        }
        let captured = match self.upvalues.get(upvalue as usize) {
            Some(cell) => cell.clone(),
            None => self.lex_free_binding(code, name_idx, crate::opcode::LexFreeKind::Scalar),
        }
        .filter(Value::is_container_ref)?;
        // The name finds it as well, and knows more about it (its type, its
        // default). It does not when the variable is another name of one that
        // is out of reach by name.
        let same_cell = |named: &Value| {
            let of = |v: &Value| match Self::bound_container(v.clone()).view() {
                ValueView::ContainerRef(cell) => Some(crate::gc::Gc::as_ptr(&cell) as usize),
                _ => None,
            };
            of(named) == of(&captured)
        };
        let decided = Self::binding_chain_readonly_kind(&captured);
        let marked = self.source_readonly_kind(name);
        // A bind by name gives an Array or a List a container of its own.
        let holds_items = captured.with_deref(|held| !held.is_inert_scalar_store_payload());
        if !holds_items
            && Self::binding_cell_of(&captured).is_none()
            && !self.is_alias_of_variable(sym)
            // A variable of the same name in an inner block took the mark.
            && !(marked.is_none() && decided.flatten().is_some())
            && self.env().get_sym(sym).is_some_and(same_cell)
        {
            return None;
        }
        let decided = decided.unwrap_or(marked);
        let mut cell = Self::bound_container(captured);
        if let Some(kind) = decided
            && !cell.is_readonly_cell()
        {
            cell = super::vm_register_ops::readonly_binding_of(cell, kind);
        }
        if matches!(cell.view(), ValueView::ContainerRef(c) if c.descriptor_name().is_none()) {
            crate::value::name_container_cell(&cell, sym.as_str());
        }
        Some(cell)
    }

    /// The container of the module's or package's own scalar `name_idx`, the
    /// source of a `:=`. A bind by name would seat the container under the
    /// name in the env, from where it reaches the caller's variable of the
    /// name: `class M { my $z = 4; our sub f { my $q := $z } }; my $z = 9`.
    // Cost: as `outer_store_lexical_cell`.
    pub(super) fn outer_store_bind_source(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Option<Value> {
        let sym = code.const_sym(name_idx);
        let cell = self.store_scalar_cell_of(code, sym)?;
        if matches!(cell.view(), ValueView::ContainerRef(c) if c.descriptor_name().is_none()) {
            crate::value::name_container_cell(&cell, sym.as_str());
        }
        Some(cell)
    }

    /// Replace the current package's plain `package_lexicals` entry `name`
    /// with a `ContainerRef` cell holding `stored`, and return the cell. Only
    /// a bare scalar name is promoted: the qualified spelling
    /// `package_scope_lexical` also accepts comes from a body compiled under
    /// the plain package name, which does not pass rw arguments by `WrapVarRef`
    /// slot sentinel, and an `@`/`%` binds its container value directly.
    pub(crate) fn promote_package_lexical_to_cell(
        &mut self,
        sym: crate::symbol::Symbol,
        stored: Value,
    ) -> Option<Value> {
        let name = sym.as_str();
        if name.starts_with(['@', '%', '&']) || crate::qualified::is_qualified(sym) {
            return None;
        }
        let container = stored.into_container_ref();
        self.register_container_cell_constraint_for_name(&container, name);
        self.mark_fresh_cell_declared_untyped(&container, name);
        let pkg = self.package_lexical_owner(name);
        self.lexicals.package_lexicals_write(|table| {
            table
                .entry(pkg)
                .or_default()
                .insert(name.to_string(), container.clone())
        });
        Some(container)
    }

    /// The package whose `package_lexicals` entry `package_scope_lexical`
    /// answers `name` from: the composing class's copy when a role's code
    /// runs for that class (its `?ROLE` fixture is the current package), so
    /// promoting the entry to a cell replaces the value that was read; else
    /// the current package. Writing the role's own entry instead left one
    /// parameterization's role parameter there, which a later pun's
    /// attribute default read (#22449).
    // Cost: O(1) plus one table probe when a role fixture is present.
    fn package_lexical_owner(&self, name: &str) -> String {
        if let Some(home) = self.package_lexical_home(name) {
            return home.resolve();
        }
        let cur = self.current_package();
        if let Some(fixtures) = self.frame_fixtures()
            && fixtures.role.is_some_and(|role| role.as_str() == cur)
            && let Some(ValueView::Package(class)) = fixtures.class.as_ref().map(Value::view)
            && self
                .lexicals
                .package_lexicals
                .read()
                .get(class.as_str())
                .is_some_and(|m| m.get(name).is_some())
        {
            return class.as_str().to_string();
        }
        cur
    }
}
