//! Bare-name resolution for a package's `our`-declared variables.
//!
//! `our @arr` inside `unit module UFL3` is a PACKAGE variable. Its canonical
//! storage is the package-qualified mirror `@UFL3::arr`: the declaration
//! compiles to `Dup; SetLocalDecl(slot); SetGlobal("@UFL3::arr")`, and the
//! `SetGlobal` arm mirrors every package-qualified write into `our_vars`
//! (`vm_exec_dispatch.rs`).
//!
//! The module's OWN routines, however, reference it by the BARE name. A sub
//! body compiles in a fresh `Compiler` whose `current_package` was overwritten
//! with the mangled state-scope name `UFL3::&arr-push/1`
//! (`compiler/helpers_sub_body.rs`), and `qualify_variable_name`
//! (`compiler/mod.rs`) returns the name verbatim for any package containing
//! `::&`. So `Expr::ArrayVar` emits a bare `GetArrayVar("@arr")`.
//!
//! Resolved against `env` alone, that bare key belongs to whatever scope
//! loaded the module — so a consumer's own `my @arr` hijacked every read and
//! every mutation the module made, while `@UFL3::arr` sat holding the correct
//! value nobody consulted. This module supplies the missing step: reconstruct
//! the qualified key from the package the running routine belongs to and
//! prefer the mirror.
//!
//! This is the RESOLUTION fix ADR-0039 §4.1 deliberately excluded from slice
//! 1's `unit_lexicals` store. `our` variables are externally visible
//! (`@UFL3::arr` must stay readable and writable from outside the module), so
//! the qualified mirror — not a private per-compunit cell — is their canonical
//! store; the bug was never a missing store, only a resolution that never
//! looked at it.
//!
//! Containers need nothing beyond this. Their mutation is
//! write-through-the-shared-node (ADR-0013 / ADR-0039 §2), so once a read or a
//! write chokepoint resolves to the mirror's `Gc`, `push` / element-assign /
//! `:delete` land on the module's own container with no separate write-back.
//!
//! SCALARS need one thing more, and it is why they were a separate fix. A
//! scalar write *replaces* a value rather than mutating a shared node, so a
//! read-side preference alone leaves the write landing on the bare `env` key —
//! the loading scope's `my $s`. A plain `our $x` does have a single canonical
//! home for both halves (`OpCode::DeclareOurScalar`'s `ContainerRef` cell), so
//! the write chokepoints (`SetGlobal` and the read-modify-write ops, via
//! `store_scalar_by_name_for`) write THROUGH that cell and suppress their bare
//! stores. See `our_package_scalar_cell`.

use super::*;
use crate::runtime::registration_role_composition_scope::composer_and_role;

impl Interpreter {
    /// The container that the root package's stash holds for the scalar `key`,
    /// which a `:=` of the variable leaves there: `our $z = 1; $z := $q` binds
    /// the lexical alone, and `$OUR::z` is still 1. `None` for a name that is
    /// qualified or has a sigil, or that no `our` of the root declares.
    // Cost: O(d), d = env tiers.
    pub(super) fn root_stash_scalar(&self, key: &str) -> Option<&Value> {
        if key.starts_with(['@', '%', '&']) || crate::qualified::is_qualified_str(key) {
            return None;
        }
        // A `GLOBAL::`-spelled store is the variable's one home (#18835).
        let spelling = format!("GLOBAL::{key}");
        if self.has_our_var(&spelling) || !self.has_our_var(key) {
            return None;
        }
        self.env()
            .get(&spelling)
            .filter(|cell| cell.is_container_ref())
    }

    /// `OpCode::PublishReplayedOur`: the container on top of the stack, which a
    /// parse-time `BEGIN` used as the variable `name`, takes the place of the
    /// one the declaration made in the root stash. Nothing for a `name` that
    /// is another variable here than the root's `our` one.
    // Cost: O(d), d = env tiers.
    pub(super) fn publish_replayed_our(&mut self, name: &str) {
        let Some(cell) = self.stack.last().filter(|cell| cell.is_container_ref()) else {
            return;
        };
        let cell = cell.clone();
        let Some(declared) = self.root_stash_scalar(name) else {
            return;
        };
        let current = self
            .env()
            .get(name)
            .is_some_and(|v| v.same_binding(declared));
        if current {
            self.env_mut().insert(format!("GLOBAL::{name}"), cell);
        }
    }

    /// The package-qualified `our_vars` key for a bare `@`/`%` container name,
    /// as seen from the routine that is running, or `None` when the name does
    /// not name an `our` container of a package in scope.
    ///
    /// Candidate packages mirror [`Interpreter::unit_lexical_slot`]'s order
    /// exactly — the running frame's `lexical_package` (the only one that
    /// survives a mixin), the method class, the frame package, then
    /// `current_package` — each walked up its `::` chain so a class declared
    /// inside a module resolves through its owner.
    ///
    /// A container the RUNNING FRAME declares itself shadows the package
    /// variable (`sub f { my @arr = ...; @arr.push(1) }` inside the very
    /// module that declares `our @arr`), so a name present in the frame's own
    /// `locals` is never redirected. That check is what keeps this a
    /// resolution *preference* rather than a hijack in the other direction.
    pub(crate) fn our_package_container_key(&self, name: &str) -> Option<String> {
        self.our_package_container_entry(name, None, |key| {
            // `has_our_var` does not see a variable deleted from its stash.
            self.get_our_var_sym(key).map(|_| key.as_str().to_string())
        })
    }

    /// [`Self::our_package_container_key`] for a removal from `name` through the
    /// running code's local `slot`: `None` when that slot holds a container
    /// other than the package's (a block's own variable of the name).
    // Cost: as `our_package_container_key`.
    pub(super) fn our_container_key_at(&self, name: &str, slot: Option<u32>) -> Option<String> {
        let key = self.our_package_container_key(name)?;
        if let Some(local) = slot.and_then(|slot| self.locals.get(slot as usize))
            && let Some(held) = self.get_our_var(&key)
            && !local
                .deref_container()
                .same_binding(&held.deref_container())
        {
            return None;
        }
        Some(key)
    }

    /// The container of the `our` variable `name`, an `@` or a `%`, that a
    /// routine `code` of the current package means, when the env shows another
    /// variable of the name as a cell: one of the routine's caller, which a
    /// closure there captured (#26062), or none of the frame's own: what a
    /// block that imports the variable shows is out of the routine's sight
    /// once it runs, and a store would replace the container (#25995). A plain
    /// value there is passed by in favour of the package's everywhere.
    // Cost: O(1) for a name that the env shows no cell of; else O(d) probes,
    // d = depth of the package.
    pub(super) fn our_container_behind_env_cell(
        &self,
        code: &CompiledCode,
        name: Symbol,
    ) -> Option<Value> {
        let shown = self.env().get_sym(name);
        let in_frame = self.env().overlay_get_sym(name).is_some();
        if (in_frame && shown.is_some_and(|shown| !shown.is_container_ref()))
            || !name.as_str().starts_with(['@', '%'])
            || code.my_over_our.contains(&name)
            || !self.lexicals.our_var_unqualified_exists_sym(name)
        {
            return None;
        }
        let held = crate::qualified::package_ancestors(self.current_package_sym())
            .filter_map(|package| {
                crate::vm::vm_env_helpers::package_qualified_candidate(name, package)
            })
            .find_map(|key| self.get_our_var_sym(key))?
            .into_deref();
        shown
            .filter(|_| in_frame)
            .is_none_or(|shown| {
                !crate::vm::vm_method_dispatch::cheaply_unchanged(
                    &held,
                    &shown.clone().into_deref(),
                )
            })
            .then_some(held)
    }

    /// Assign `val` to the `our` container `name` that `code` means although a
    /// `my` of the name is around, its own or the caller's, and report whether
    /// there is one: the by-name stores would find that `my`.
    // Cost: O(m), m = the names the chunk records (none for most code); then as
    // `own_our_container_behind`, plus the copy of the elements.
    pub(super) fn our_container_write_over_my(
        &mut self,
        code: &CompiledCode,
        name: &str,
        sym: Symbol,
        val: &Value,
    ) -> bool {
        if !name.starts_with(['@', '%']) {
            return false;
        }
        let key = if code.our_over_my.contains(&sym) {
            self.our_package_container_key(name)
                .map(|key| Symbol::intern(&key))
        } else {
            self.own_our_container_behind(code, name, sym)
                .map(|(key, _)| key)
        };
        key.is_some_and(|key| self.refill_our_container(key, name, val))
    }

    /// Put the elements of `val` into the `our` container of `key` (the code
    /// names it `name`), which stays the same one for its other holders. False
    /// when either is no plain container of that kind.
    // Cost: O(1) for the container itself; else the copy of the elements.
    pub(super) fn refill_our_container(&mut self, key: Symbol, name: &str, val: &Value) -> bool {
        use crate::vm::vm_var_assign_ops::{
            array_inplace_reassign, cell_store_preserving_container_identity, hash_inplace_refill,
        };
        let Some(held) = self.get_our_var_sym(key) else {
            return false;
        };
        let stored = match (held.view(), val.view()) {
            (ValueView::ContainerRef(cell), _) => {
                cell_store_preserving_container_identity(name, &cell, val);
                return true;
            }
            (ValueView::Array(old, _), ValueView::Array(new, kind)) => {
                if crate::gc::Gc::ptr_eq(&old, &new) {
                    return true;
                }
                array_inplace_reassign(&old, &new, kind)
            }
            (ValueView::Hash(old), ValueView::Hash(new)) => {
                if crate::gc::Gc::ptr_eq(&old, &new) {
                    return true;
                }
                hash_inplace_refill(&old, val.clone())
            }
            _ => return false,
        };
        self.set_our_var(key.as_str().to_string(), stored);
        true
    }

    /// What `probe` finds for the bare container `name` under the first key
    /// it accepts ([`Self::our_package_var_entry`]).
    /// `sym` is the name's symbol when the caller already holds it.
    // Cost: O(1) gates, then as `our_package_var_entry`.
    fn our_package_container_entry<T>(
        &self,
        name: &str,
        sym: Option<Symbol>,
        probe: impl Fn(Symbol) -> Option<T>,
    ) -> Option<T> {
        // Cheap gates first: this runs on every container read.
        if self.lexicals.our_vars_is_empty() {
            return None;
        }
        if !(name.starts_with('@') || name.starts_with('%')) {
            return None;
        }
        // What a write to `@OUR::a` or `%P::h` made where no `our` declares it
        // is an entry of the stash only: the bare name means another variable.
        let positional = name.starts_with('@');
        let in_stash_only = |key: Symbol| {
            self.get_our_var_sym(key).is_some_and(|held| {
                held.with_deref(|held| match held.view() {
                    ValueView::Array(_, kind) => positional && kind.is_itemized(),
                    ValueView::Hash(_) => !positional && held.hash_is_itemized(),
                    _ => false,
                })
            })
        };
        self.our_package_var_entry(name, sym, |key| {
            if in_stash_only(key) {
                return None;
            }
            probe(key)
        })
    }

    /// The container of the `our` scalar `name` of the package that the running
    /// sub `code` is declared in, for a closure that captures it: the env may
    /// show the caller's variable of the name.
    // Cost: O(1) amortized, plus the names `code` records as another scope's.
    pub(super) fn package_routine_our(&self, code: &CompiledCode, name: Symbol) -> Option<Value> {
        if !code.is_routine
            || name.as_str().starts_with('&')
            || (code.is_routine_scoped_free(name) && !code.our_over_my.contains(&name))
            || code.my_over_our.contains(&name)
            || code.means_block_in_package_body(name)
            || self.topic_state.name_bound_by_loop_param(name.as_str())
        {
            return None;
        }
        let key = crate::vm::vm_env_helpers::package_qualified_candidate(
            name,
            self.current_package_sym(),
        )?;
        // An array or a hash is shared through its node, cell or no cell.
        let container = name.as_str().starts_with(['@', '%']);
        self.get_our_var(key.as_str())
            .filter(|held| container || held.is_container_ref())
    }

    /// The `our` variable `name` of the package, for a closure or a `gather`
    /// that the running `code` makes: a sub's as `package_routine_our` finds
    /// it, and what a method or a block in one reads itself when the env shows
    /// another variable of the name.
    // Cost: O(1) without an `our` variable of the name; else as
    // `package_routine_our` and `own_our_container_behind`.
    pub(super) fn our_variable_for_capture(
        &self,
        code: &CompiledCode,
        name: Symbol,
    ) -> Option<Value> {
        if let Some(ours) = self.package_routine_our(code, name) {
            return Some(ours);
        }
        if !self.lexicals.our_var_unqualified_exists_sym(name)
            || (code.is_routine && self.running_method_class().is_none())
            || code.is_routine_scoped_free(name)
            || code.means_block_in_package_body(name)
            || self.topic_state.name_bound_by_loop_param(name.as_str())
        {
            return None;
        }
        name.with_str(|bare| self.own_our_container_behind(code, bare, name))
            .map(|(_, held)| held)
    }

    /// Whether the array or hash `name` that code of a package stores is a
    /// variable of the package's body, and not the file's `our` one of the
    /// name: the code declares it (`declares`), the package has it, or the env
    /// shows another container than the `our` store of the file.
    // Cost: O(1) for a scalar and outside a package; else as
    // `package_body_has_nearer`.
    pub(super) fn container_of_package_body(&self, name: Symbol, declares: bool) -> bool {
        let text = name.as_str();
        if !text.starts_with(['@', '%'])
            || crate::qualified::is_global_package(self.current_package_sym())
            || crate::qualified::is_qualified(name)
        {
            return false;
        }
        let shows_another = || {
            let shown = self.env().get_sym(name).map(Value::deref_container);
            let ours = self
                .get_our_var_sym(name)
                .map(|held| held.deref_container());
            matches!((shown, ours), (Some(shown), Some(ours)) if !shown.same_binding(&ours))
        };
        declares || self.package_body_has_nearer(text) || shows_another()
    }

    /// Whether the running code means an enclosing `my` by `name`, although the
    /// package has a variable of the name (`CompiledCode::my_over_our`, #23622).
    // Cost: O(m), m = the names the chunk records (none for most units).
    pub(super) fn running_code_means_enclosing_my(&self, name: Symbol) -> bool {
        self.running_code()
            .is_some_and(|code| code.my_over_our.contains(&name))
    }

    /// Whether the running code means by `name` the variable of a block that
    /// stands in a class body, nearer than the body's own
    /// (`CompiledCode::body_block_free`).
    // Cost: O(f), f = the code's `body_block_free` (usually 0).
    pub(super) fn running_code_means_block_variable(&self, name: Symbol) -> bool {
        self.running_code()
            .is_some_and(|code| code.body_block_free.contains(&name))
    }

    /// The class of the running method, `None` while a block or a sub runs that
    /// the method called: that is no code of the class, its own package answers
    /// for its names.
    // Cost: O(1).
    pub(super) fn running_method_class(&self) -> Option<Symbol> {
        let other = |f: &crate::runtime::RoutineFrame| !f.is_method && f.def_file.is_some();
        self.types
            .method_class_stack_top_sym()
            .filter(|_| !self.routine_stack().last().is_some_and(other))
    }

    /// Sigil-agnostic core of [`Self::our_package_container_key`]: try the
    /// package-qualified `our_vars` keys of a bare name as seen from the
    /// running routine, innermost package first, and answer what `probe` finds
    /// under the first key it accepts. A caller that wants the variable's value
    /// reads it in `probe`: asking first whether the key exists would decide
    /// the key's visibility (`unmerged_our_var_key`) twice.
    /// Callers own the sigil gate, because the two sigil
    /// families reach this from different chokepoints with different
    /// pre-filters (see [`Self::our_package_scalar_cell`]).
    /// `sym` is the name's symbol when the caller already holds it.
    // Cost: O(d) probes as `our_package_var_entry_in`, plus one intern when
    // `sym` is None.
    fn our_package_var_entry<T>(
        &self,
        name: &str,
        sym: Option<Symbol>,
        probe: impl Fn(Symbol) -> Option<T>,
    ) -> Option<T> {
        // Anonymous containers are never package variables.
        if crate::runtime::utils::has_anon_marker(name) {
            return None;
        }
        // A twigil name (`@!attr`, read on every attribute access in a method
        // body) or another spelling no package can qualify yields no candidate
        // under any of the packages below, so the walk is skipped outright. The
        // name can still be in the unqualified index: `SetGlobal` mirrors every
        // global write, an attribute's included, into `our_vars`.
        let name_sym = sym.unwrap_or_else(|| Symbol::intern(name));
        if !crate::vm::vm_env_helpers::name_has_package_candidates(name_sym) {
            return None;
        }
        if self.running_frame_declares_local(name) {
            return None;
        }
        if self.running_code_means_enclosing_my(name_sym) {
            return None;
        }
        // Every candidate built below ends in this name's own `<sigil><bare>`
        // spelling, so a name no stored `our` variable carries under ANY package
        // cannot match one — skip the whole chain walk (#7571). The index is
        // append-only alongside `our_vars`, so a `false` here is authoritative.
        if !self.lexicals.our_var_unqualified_exists_sym(name_sym) {
            return None;
        }
        // The package off the interned mirror, not a `current_package()`
        // clone, and the enclosing chain off `package_ancestors` rather than
        // an `rsplit_once` per step — both are decided by text the source
        // fixed once (#8899).
        let cur_sym = self.current_package_sym();
        // An `EVAL` in a role's method runs under the class's package; the
        // variable of the role's body is nearer than the class's.
        if self.role_body_lexical_home(cur_sym, name).is_some() {
            return None;
        }
        let frame = self.routine_stack().last();
        // The class of a method declared in `package A { class B { … } }` is
        // nearer than `A`, which is its `lexical_package` (#25054). So is the
        // package of a sub: `unit module A; module B { our $n; our sub s { $n } }`.
        let nested_package = frame.and_then(|f| {
            let around = f.lexical_package?;
            (f.package != around
                && crate::qualified::package_ancestors(f.package).any(|p| p == around))
            .then_some(f.package)
        });
        // The code of a role's body does not see the variables of the class
        // that takes it, whose package the method's frame names.
        let composer = self
            .is_composition_scope(cur_sym)
            .then(|| composer_and_role(cur_sym))
            .flatten()
            .map(|(class, _)| class);
        let candidates = [
            nested_package,
            frame.and_then(|f| f.lexical_package),
            self.running_method_class().filter(|_| composer.is_none()),
            frame
                .map(|f| f.package)
                .filter(|pkg| !crate::qualified::is_global_package(*pkg)),
            Some(cur_sym),
        ];
        candidates
            .into_iter()
            .flatten()
            .filter(|candidate| composer != Some(*candidate))
            .find_map(|candidate| self.our_package_var_entry_in(name_sym, candidate, &probe))
    }

    // Cost: O(d) probes, d = nesting depth of the declaring package.
    fn our_package_var_entry_in<T>(
        &self,
        name: Symbol,
        owner: Symbol,
        probe: impl Fn(Symbol) -> Option<T>,
    ) -> Option<T> {
        for package in crate::qualified::package_ancestors(owner) {
            if crate::qualified::is_global_package(package)
                || crate::qualified::is_routine_scoped_package(package)
            {
                break;
            }
            if package != owner && !self.package_body_encloses(owner, package) {
                continue;
            }
            // The same exclusions and memoized key used by the VM's read
            // and write paths; no caller-frame names enter this lookup.
            if let Some(key) = crate::vm::vm_env_helpers::package_qualified_candidate(name, package)
            {
                // Its scope answers for it (#25029).
                if self.lexicals.our_table().is_repeated_term(key) {
                    continue;
                }
                // The package's code keeps a variable that was deleted from
                // its stash, whatever the stash holds since.
                let kept = self.lexicals.our_table().deleted_variable_key(key);
                if let Some(kept) = kept {
                    return probe(kept);
                }
                if let Some(found) = probe(key) {
                    return Some(found);
                }
            }
        }
        None
    }

    /// A scalar's canonical package cell for an entry that knows its own
    /// declaring package and has not opened a bytecode routine frame (TRIR).
    // Cost: O(d), d = nesting depth of the declaring package.
    pub(crate) fn our_package_scalar_binding_in(
        &self,
        name: Symbol,
        owner: Symbol,
    ) -> Option<Value> {
        if !self.lexicals.our_scalar_cell_names.contains(name.as_str()) {
            return None;
        }
        self.our_package_var_entry_in(name, owner, |key| self.get_our_var_sym(key))
            .filter(|value| value.is_container_ref())
    }

    /// The array or hash `name` that the package `owner` declares with `our`:
    /// the container twin of [`Self::our_package_scalar_binding_in`].
    // Cost: O(1) for a name no `our` variable has; else as
    // `our_package_scalar_binding_in`.
    pub(crate) fn our_package_container_binding_in(
        &self,
        name: &str,
        owner: Symbol,
    ) -> Option<Value> {
        if !name.starts_with(['@', '%']) || self.lexicals.our_vars_is_empty() {
            return None;
        }
        let sym = Symbol::intern(name);
        if !self.lexicals.our_var_unqualified_exists_sym(sym) {
            return None;
        }
        self.our_package_var_entry_in(sym, owner, |key| self.get_our_var_sym(key))
    }

    /// The shared cell backing a bare `our` SCALAR name, as seen from the
    /// routine that is running, together with the `our_vars` key it lives
    /// under.
    ///
    /// Why a scalar needs more than the container redirect: a container is one
    /// `Gc` node published under several names, so preferring the mirror on a
    /// READ is enough — every mutation writes through the node. A scalar write
    /// *replaces* a value, so the write chokepoint must reach the same storage
    /// the read did or the two halves disagree. `our $x` already has exactly
    /// that storage: `OpCode::DeclareOurScalar` installs ONE `ContainerRef`
    /// cell into the declaring slot, `env[bare]`, `env[qualified]` and
    /// `our_vars[qualified]`, so writing through the cell updates every alias
    /// at once and can never desynchronize them.
    ///
    /// Requiring the entry to BE a cell is the gate, not an optimization. It
    /// is what makes this a redirect to a variable's canonical home rather
    /// than a name-shaped guess: only a plain `our $x` declaration creates
    /// one, so a bareword, a type object, an `our constant`, or an
    /// `our`-scoped sub that happens to share the reconstructed key is never
    /// mistaken for a package scalar. The shapes `use_our_cell` excludes
    /// (`our constant`, `:=`-bound, sigil-less, traited) keep their existing
    /// two-independent-stores behaviour untouched.
    pub(crate) fn our_package_scalar_cell(
        &self,
        name: &str,
    ) -> Option<(Symbol, crate::gc::Gc<crate::value::ContainerCell>)> {
        self.our_package_scalar_cell_for(name, None)
    }

    /// [`Self::our_package_scalar_cell`] for a caller that may already hold
    /// the name's symbol.
    // Cost: as `our_package_scalar_cell`, without the intern when `sym` is given,
    // plus O(f), f = the running code's `body_block_free` (usually 0).
    fn our_package_scalar_cell_for(
        &self,
        name: &str,
        sym: Option<Symbol>,
    ) -> Option<(Symbol, crate::gc::Gc<crate::value::ContainerCell>)> {
        // Cheap pre-gate: empty for any program with no package `our` scalar,
        // so an ordinary variable read pays one hash-set check. It also keeps
        // the `current_package()` lock read and the `locals` scan below off the
        // hot path for every unrelated name.
        if self.lexicals.our_scalar_cell_names.is_empty()
            || !self.lexicals.our_scalar_cell_names.contains(name)
        {
            return None;
        }
        // A block of the class body declares it nearer than the class does:
        // `class M { our $z; if 1 { my $z; method f { $z } } }`.
        if self.running_code_means_block_variable(sym.unwrap_or_else(|| Symbol::intern(name))) {
            return None;
        }
        let (key, value) = self.our_package_var_entry(name, sym, |key| {
            self.get_our_var_sym(key).map(|value| (key, value))
        })?;
        match value.view() {
            ValueView::ContainerRef(cell) => Some((key, cell.clone())),
            _ => None,
        }
    }

    /// Read companion of [`Self::our_package_scalar_cell`]: the cell's current
    /// value. Consulted BEFORE `env`, because the bare env key belongs to
    /// whatever scope loaded the module — a consumer's own `my $s` overwrites
    /// it (and its redeclaration guard even replaces the module's cell with
    /// `Nil`), so `env` is not merely stale for this name, it is a different
    /// variable.
    /// `sym` is the name's symbol when the caller already holds it.
    // Cost: as `our_package_scalar_cell`.
    pub(crate) fn our_package_scalar_for(&self, name: &str, sym: Option<Symbol>) -> Option<Value> {
        let (_, cell) = self.our_package_scalar_cell_for(name, sym)?;
        let val = cell.load();
        Some(val)
    }

    /// Write companion of [`Self::our_package_scalar_cell`]: store `val` into
    /// the package scalar's canonical cell and report that the write is fully
    /// handled, so the caller SKIPS its bare-name `env` / `our_vars` /
    /// shared-var stores. Suppressing those is the point: the bare key is the
    /// loading scope's `my $s`, and writing it is what let a module's `our $s`
    /// assignment land on its consumer's lexical.
    ///
    /// Mirrors [`Interpreter::unit_scope_lexical_write`] (ADR-0039 slice 1)
    /// exactly, one store over: same "resolve to the cell, write through it,
    /// report handled" contract.
    pub(crate) fn our_package_scalar_write(&mut self, name: &str, val: &Value) -> bool {
        self.our_package_scalar_write_for(name, None, val)
    }

    /// [`Self::our_package_scalar_write`] for a caller that may already hold
    /// the name's symbol.
    // Cost: as `our_package_scalar_write`, plus `running_code_routine_scoped`.
    pub(crate) fn our_package_scalar_write_for(
        &mut self,
        name: &str,
        sym: Option<Symbol>,
        val: &Value,
    ) -> bool {
        // As the read: a `my` of the routine around is nearer. An `our` that
        // the routine declares is this very one.
        if self.running_code_routine_scoped(name, sym)
            && (self.env().get(name).is_some_and(Value::is_container_ref)
                || self.running_code().is_some_and(|code| {
                    let sym = sym.unwrap_or_else(|| crate::qualified::known_symbol(name));
                    code.my_over_our.contains(&sym) || code.hides_held.contains(&sym)
                }))
        {
            return false;
        }
        let Some((key, cell)) = self
            .our_package_scalar_cell_for(name, sym)
            .or_else(|| self.root_scalar_out_of_sight(name, sym))
        else {
            return self.package_alias_scalar_write(name, val);
        };
        crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
            key.as_str(),
            &cell,
            val,
        );
        true
    }

    /// The cell of the `our` scalar `name` of a file without a package, when a
    /// routine of the file runs and the env shows no variable of the name: a
    /// block or a routine that imported the file's variable has it in a slot
    /// only. A by-name store would leave a plain value in the `our` store, and
    /// the importer with the old container (#25995).
    // Cost: O(1).
    fn root_scalar_out_of_sight(
        &self,
        name: &str,
        sym: Option<Symbol>,
    ) -> Option<(Symbol, crate::gc::Gc<crate::value::ContainerCell>)> {
        if self.lexicals.our_vars_is_empty()
            || !crate::qualified::is_global_package(self.current_package_sym())
        {
            return None;
        }
        let sym = sym.unwrap_or_else(|| Symbol::intern(name));
        // The topic and its like are no package variables.
        if self.env().get_sym(sym).is_some()
            || !crate::vm::vm_env_helpers::name_has_package_candidates(sym)
            || self.running_frame_declares_local(name)
        {
            return None;
        }
        match self.get_our_var_sym(sym)?.view() {
            ValueView::ContainerRef(cell) => Some((sym, cell.clone())),
            _ => None,
        }
    }

    /// Put the container of the `our` variable `name` of a file without a
    /// package in the env of the running routine, when that shows none (see
    /// [`Self::root_scalar_out_of_sight`]): `temp` and `let` save what the
    /// name finds, and restore it there.
    // Cost: O(1).
    pub(super) fn show_root_variable(&mut self, name: &str) {
        let sym = Symbol::intern(name);
        if let Some((_, container)) = self.root_variable_out_of_sight(name, sym) {
            self.env_mut().insert_sym_noting(sym, container);
        }
    }

    /// The `our` variable `name` of a file without a package that the env does
    /// not show: its key in the `our` store and its container.
    // Cost: O(1).
    pub(super) fn root_variable_out_of_sight(
        &self,
        name: &str,
        sym: Symbol,
    ) -> Option<(Symbol, Value)> {
        if name.starts_with(['@', '%']) {
            return self
                .root_container_out_of_sight(name, sym)
                .then(|| self.get_our_var_sym(sym))
                .flatten()
                .map(|held| (sym, held));
        }
        if name.starts_with(['&', '!', '.', '*', '$', '\\']) {
            return None;
        }
        self.root_scalar_out_of_sight(name, Some(sym))
            .map(|(key, cell)| (key, Value::container_ref(cell)))
    }

    /// Whether the array or hash `name` may be an `our` variable of a file
    /// without a package that the env does not show.
    // Cost: O(1).
    fn root_container_out_of_sight(&self, name: &str, sym: Symbol) -> bool {
        name.starts_with(['@', '%'])
            && !self.lexicals.our_vars_is_empty()
            && crate::qualified::is_global_package(self.current_package_sym())
            && self.env().get_sym(sym).is_none()
            && crate::vm::vm_env_helpers::name_has_package_candidates(sym)
            && !self.running_frame_declares_local(name)
    }

    /// Fill the array or hash `name` of a file without a package with `val` in
    /// place, when a routine of the file assigns it and the env shows none:
    /// see [`Self::root_scalar_out_of_sight`].
    // Cost: O(1) when the env shows one or the code is of a package; else as
    // `refill_our_container`.
    pub(super) fn root_container_out_of_sight_write(
        &mut self,
        name: &str,
        sym: Symbol,
        val: &Value,
    ) -> bool {
        self.root_container_out_of_sight(name, sym) && self.refill_our_container(sym, name, val)
    }

    /// A scalar write through a `constant` alias of the variable's package
    /// (`$E::v = 1` with `constant E = A::B`, #11315) goes to the real name,
    /// and the written name is left alone. Not recursive: the real name is
    /// stored directly, so an alias whose target re-enters its own head
    /// (`constant E = E::F`) cannot loop.
    // Cost: O(1) for an unqualified name; else as `package_alias_var_name`
    // plus the stores of the real name.
    fn package_alias_scalar_write(&mut self, name: &str, val: &Value) -> bool {
        if name.starts_with(['@', '%', '&', '*', '!', '?']) {
            return false;
        }
        let Some(real) = self.package_alias_var_name(name) else {
            return false;
        };
        if let Some(ValueView::ContainerRef(cell)) =
            self.get_our_var(&real).as_ref().map(Value::view)
        {
            let cell = cell.clone();
            crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
                &real, &cell, val,
            );
        } else {
            self.set_env_with_main_alias(&real, val.clone());
            self.set_our_var(real, val.clone());
        }
        true
    }

    /// `$E::v` / `@E::a` / `%E::h` where `E` is a `constant` naming a package
    /// (`constant E = A::B`): the name the variable really has, `$A::B::v`
    /// (#11315). The sigil is kept; `None` unless the qualifier's head is
    /// such an alias.
    // Cost: O(n) in the length of `name`, plus one env lookup for the head.
    pub(crate) fn package_alias_var_name(&self, name: &str) -> Option<String> {
        // A term key (`\Graph::Cycle`, the sigilless `my \Graph::Cycle` a
        // block-scoped `use` of a `sub EXPORT` hook declares) names a term, not
        // a package variable. Its head `\Graph` is itself a term bound to the
        // package, so reading it as a `constant` alias of a package rewrote the
        // write to the plain `Graph::Cycle` and left the term key at its
        // declaration seed (#16283).
        if name.starts_with(crate::term_names::TERM_PREFIX) {
            return None;
        }
        let (sigil, rest) = match name.as_bytes().first() {
            Some(b'@' | b'%') => name.split_at(1),
            _ => ("", name),
        };
        // A `__mutsu_*` key is the interpreter's own metadata, never a user
        // package variable: its `__mutsu_sigilless_readonly::\type` shape
        // reads as a qualified name, and resolving its head as a package
        // alias cost ~24k Ir per write (#15688).
        if rest.starts_with("__mutsu_") || !crate::qualified::is_qualified_str(rest) {
            return None;
        }
        let real = self.resolve_package_alias_prefix(rest)?;
        Some(format!("{sigil}{real}"))
    }

    /// A miss-path read of a package variable through a `constant` alias of
    /// its package (see [`Self::package_alias_var_name`]). The last store
    /// consulted, so a variable really declared under the written name wins.
    // Cost: O(n) in the length of `name`, plus the env probes of the real name.
    pub(crate) fn package_alias_var_read(&self, name: &str) -> Option<Value> {
        let real = self.package_alias_var_name(name)?;
        self.get_env_with_main_alias(&real)
            .or_else(|| self.get_our_var(&real))
    }

    /// The persisted value of a package-qualified name (`$GLOBAL::n`,
    /// `$Pkg::x`) that the running frame's env no longer holds: the read twin of
    /// the `our_vars` write in [`Self::store_scalar_by_name_for`], and the same
    /// fallback `GetGlobal` takes. A read-modify-write that skipped it would
    /// start from zero on every call of a routine that creates the variable.
    // Cost: O(1) (the qualifier is decided once per symbol, then one hash probe).
    pub(crate) fn qualified_our_var_read(&self, name_sym: Symbol) -> Option<Value> {
        if !crate::qualified::is_qualified(name_sym) {
            return None;
        }
        self.get_our_var(name_sym.as_str())
    }

    /// The package whose stash `OUR::` is in the running code: the one the
    /// code is written in. A method, and a closure called elsewhere, can run
    /// while `current_package` is still the caller's.
    // Cost: O(n), n = length of the package names compared.
    pub(crate) fn our_stash_package(&self) -> Symbol {
        // A sub in a role's method runs in the scope of the role's body in the
        // class; its package is the role.
        let package = self.package_code_is_in();
        crate::runtime::registration_role_composition_scope::role_of_composition_scope(package)
            .unwrap_or(package)
    }

    /// The package the running code is written in, a role's body by the name
    /// of its scope.
    // Cost: O(n), n = length of the package names compared.
    fn package_code_is_in(&self) -> Symbol {
        let current = self.current_package_sym();
        let Some(code) = self.running_code().filter(|code| !code.declared_in_role) else {
            return current;
        };
        let written = code.package.filter(|&package| package != current);
        // An `EVAL` in a role's method and a parameter's default say the
        // package of the class or of the file.
        let role = self.frame_fixtures().and_then(|fixtures| fixtures.role);
        if let Some(role) = role.filter(|_| written.is_none() || self.in_eval_unit_code()) {
            return role;
        }
        let Some(written) = written else {
            return current;
        };
        // A lexical package is stored under a name of its own (`A\0<id>`).
        let stored = |package: &Symbol| {
            package
                .as_str()
                .split_once('\0')
                .is_some_and(|(name, _)| name == written.as_str())
        };
        [Some(current), self.running_method_class()]
            .into_iter()
            .flatten()
            .find(stored)
            .unwrap_or(written)
    }

    /// The stored container of a package-qualified `@P::a` / `%P::h`. What an
    /// `@OUR::a` means depends on the running package, so an entry under the
    /// written name may be another package's: the resolved key is asked.
    // Cost: O(n), n = name length.
    pub(super) fn package_aggregate_read(&self, name_sym: Symbol) -> Option<Value> {
        let name = name_sym.as_str();
        if name.get(1..).is_some_and(|rest| rest.starts_with("OUR::")) {
            return self.our_var_pseudo_unqualified(name);
        }
        self.qualified_our_var_read(name_sym)
            .or_else(|| self.our_var_pseudo_unqualified(name))
    }

    /// The by-name scalar write tail shared by the three read-modify-write ops
    /// (`++`, `--`, and the fused compound assignment `AtomicCompoundVar`):
    /// put `val` where the name's variable actually lives.
    ///
    /// These ops are a second by-name scalar write chokepoint alongside
    /// `SetGlobal`, and they leaked the same way: `$s ~= '+'` inside a module
    /// routine wrote the bare env key — the loading scope's `my $s`. When the
    /// name is a package `our` scalar the write goes through its canonical
    /// cell and the bare stores are skipped; otherwise the ordinary bare-name
    /// store applies, exactly as before.
    ///
    /// `name_sym` is `name`'s interned form when the caller holds it (the
    /// read-modify-write ops memoize one per chunk, [`CompiledCode::const_sym`]),
    /// so the `Symbol`-keyed env is not re-hashed on every `++`/`--`/`OP=`.
    pub(crate) fn store_scalar_by_name_for(
        &mut self,
        name: &str,
        name_sym: Option<Symbol>,
        val: &Value,
    ) {
        if self.our_package_scalar_write(name, val) {
            return;
        }
        self.set_env_with_main_alias_sym(name, name_sym, val.clone());
        // A package-qualified name (`$GLOBAL::n++`, `$Pkg::x--`) is a package
        // variable, and the write above reaches only the running frame's env.
        // When the write CREATES the variable (the auto-vivifying `++` of an
        // unset `$GLOBAL::n`) a frame or block exit that restores the env,
        // which keeps only the keys it held on entry, drops it again -- as it
        // would any local. `SetGlobal` persists the same write in `our_vars`
        // for that reason; do the same here, so `++`/`--` agree with `=`.
        // (`$OUR::n` was written into the running package just above.)
        if crate::qualified::is_qualified(name_sym.unwrap_or_else(|| Symbol::intern(name)))
            && self.our_pseudo_var_key(name).is_none()
        {
            self.set_our_var(name.to_string(), val.clone());
        }
        // A compound assign / inc-dec to a package-scope free variable (`our $X`
        // or a `package { my $X }` lexical) reached from inside a named sub uses
        // the bare name; mirror the value back into the canonical package store
        // so the mutation persists across calls (the env write above is only the
        // same-frame view). No-op for non-package-scope names.
        self.writeback_package_scope_var(name, val);
    }

    /// Read companion of [`Self::our_package_container_key`]: the mirror's
    /// current value, dereferenced. A container's `Gc` is shared with the
    /// stored mirror, so mutating what this returns in place mutates the
    /// package's own container.
    /// `sym` is the name's symbol when the caller already holds it.
    // Cost: O(1) gates, then as `our_package_var_entry`.
    pub(crate) fn our_package_container_for(
        &self,
        name: &str,
        sym: Option<Symbol>,
    ) -> Option<Value> {
        self.our_package_container_entry(name, sym, |key| self.get_our_var_sym(key))
            .map(Value::into_deref)
    }

    /// Write companion of [`Self::our_package_container_key`], for the
    /// container-mutation chokepoint [`Interpreter::env_root_descended_mut`].
    pub(crate) fn our_package_container_mut(&mut self, name: &str) -> Option<&mut Value> {
        let key = self.our_package_container_key(name)?;
        self.get_our_var_mut(&key)
    }

    /// The `our_vars` slot holding a bare `our` SCALAR's `ContainerRef` cell,
    /// for the same container-mutation chokepoint. This is the sigil-less twin
    /// of [`Self::our_package_container_mut`], and it exists for exactly the
    /// case [`Self::our_package_scalar_for`] covers on the read side: `our $a =
    /// [...]` in a module is a scalar-held container, so the module's own
    /// `$a.push(...)` reaches the chokepoint under the BARE, sigil-less name
    /// `a` — a key the container redirect above deliberately ignores (it gates
    /// on an `@`/`%` sigil). Without this arm the mutation fell through to
    /// `env["a"]`, i.e. the loading scope's own `my $a`. The caller descends
    /// the returned cell, so a mutation lands on the very node the read side
    /// hands out.
    pub(crate) fn our_package_scalar_mut(&mut self, name: &str) -> Option<&mut Value> {
        let (key, _) = self.our_package_scalar_cell(name)?;
        self.get_our_var_mut(key.as_str())
    }

    /// Store `val` into the `our` mirror at `key`, writing THROUGH the
    /// container node the mirror already holds rather than swapping it for a
    /// fresh one.
    ///
    /// `our @a` publishes one container under three names at declaration time
    /// (`Dup; SetLocalDecl(slot); SetGlobal("@Pkg::a")`), all sharing one `Gc`.
    /// A plain replace here would orphan the module mainline's own slot and the
    /// `env["@Pkg::a"]` entry on the first `:delete`. Same reasoning as
    /// [`crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity`], one
    /// indirection shallower — the mirror is a plain `Value`, not a cell.
    pub(crate) fn our_mirror_store_preserving_identity(&mut self, key: &str, val: &Value) {
        let Some(real) = self.our_var_mut_key(key) else {
            return;
        };
        // One table write (ADR-17216 slice 4b): the mirror is shared by every
        // thread, so it is never written through a reference held outside
        // the table's lock.
        self.lexicals.our_table_update(real, |slot| {
            let replacement = match (slot.view(), val.view()) {
                (ValueView::Hash(old_gc), ValueView::Hash(new_gc))
                    if !crate::gc::Gc::ptr_eq(&old_gc, &new_gc) =>
                {
                    Some(crate::vm::vm_var_assign_ops::hash_inplace_reassign(
                        &old_gc, &new_gc,
                    ))
                }
                (ValueView::Array(old_gc, _), ValueView::Array(new_gc, kind))
                    if !crate::gc::Gc::ptr_eq(&old_gc, &new_gc) =>
                {
                    Some(crate::vm::vm_var_assign_ops::array_inplace_reassign(
                        &old_gc, &new_gc, kind,
                    ))
                }
                _ => None,
            };
            // `hash_inplace_reassign` / `array_inplace_reassign` copy the new
            // contents INTO the old node and return a `Value` pointing at it,
            // so re-seating the slot on that result keeps the original `Gc`.
            Some(replacement.unwrap_or_else(|| val.clone()))
        });
    }

    /// Whether the bytecode frame currently executing declares `name` as one
    /// of its own locals — i.e. the bare name is a genuine lexical of this
    /// routine and must not be redirected to a package variable.
    ///
    /// Container locals keep their sigil in `CompiledCode::locals`
    /// (`locals: ["@arr", "%h", "s"]` for a `unit module` mainline), so the
    /// sigiled name is compared directly.
    fn running_frame_declares_local(&self, name: &str) -> bool {
        if self.current_code == 0 {
            return false;
        }
        // SAFETY: `current_code` is the address of the `CompiledCode` of the
        // bytecode frame currently executing in `exec_one` (set at the top of
        // every dispatch). It is an ancestor stack frame of this synchronous
        // call, and therefore alive. Same pattern as `builtins_atomic_shared`
        // and `builtins_dispatch_next`.
        let code = unsafe { &*(self.current_code as *const crate::opcode::CompiledCode) };
        if code.locals.iter().any(|n| n == name) {
            return self.local_in_scope(code, Symbol::intern(name));
        }
        // A closure body does not list the enclosing lexicals it captures in
        // its own `locals`, but `compute_upvalues` — run ONLY for
        // anonymous-closure bodies — allocated an upvalue slot for each one.
        // A name with such a slot is therefore a captured lexical of an
        // enclosing scope, and it must win over a same-named `our` of the
        // package the closure happens to be written in:
        //
        //     module M {
        //         our $x = 'our';
        //         sub f { my $x = 'lex'; sub { $x ~= '!' }(); $x }   # 'lex!'
        //     }
        //
        // Because `compute_upvalues` never runs for a named routine's body,
        // this cannot mask the case the redirect exists for — a module
        // routine's bare reference to its own package variable.
        //
        // A name the closure also assigns has a slot too since ADR-18244
        // stage B (`OpCode::SetUpvalue`), but the slot proves nothing about
        // it: the capture record below decides it, as before.
        if !self.upvalues.is_empty()
            && let Some(at) = code
                .upvalue_syms
                .iter()
                .position(|sym| !code.free_var_writes.contains(sym) && sym.with_str(|n| n == name))
        {
            return !self.upvalue_is_package_container(at, code.upvalue_syms[at]);
        }
        // `compute_upvalues` only rewrites *pure reads*, so a closure that
        // assigns its captured variable (`sub { $x ~= '!' }`) gets no upvalue
        // slot for it. The compile-time capture record covers that shape:
        // `free_var_parent_slots[i]` is `Some(slot)` exactly when the CREATING
        // frame declares free variable `i` as one of its own locals — i.e. the
        // name is a captured enclosing lexical. It is baked only for closure
        // bodies (`Compiler::add_closure_code_baked`), so a named routine's
        // body, which is where the redirect must fire, is untouched.
        code.free_var_syms
            .iter()
            .zip(code.free_var_parent_slots.iter())
            .any(|(sym, parent)| parent.is_some() && sym.with_str(|n| n == name))
    }

    /// Whether the running closure's upvalue `at`, of the variable `name`, is
    /// the container of the package's `our` of the name, which the routine that
    /// made the closure reads (`capture_upvalues`), and no lexical.
    // Cost: O(1).
    fn upvalue_is_package_container(&self, at: usize, name: Symbol) -> bool {
        let Some(Some(held)) = self.upvalues.get(at) else {
            return false;
        };
        name.as_str().starts_with(['@', '%'])
            && crate::vm::vm_env_helpers::package_qualified_candidate(
                name,
                self.current_package_sym(),
            )
            .and_then(|key| self.get_our_var_sym(key))
            .is_some_and(|ours| ours.same_binding(held))
    }
}
