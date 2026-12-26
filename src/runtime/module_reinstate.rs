//! Putting a loaded module's own state back after a scope rollback.
//!
//! A scope restore (block exit, `EVAL` rollback, import-scope pop) resets the
//! routine registry and `env` to a snapshot taken before the scope ran, but a
//! module first loaded inside that scope stays in `loaded_modules`, so a later
//! `use` of it is a no-op that cannot re-register anything. These helpers put
//! back what such a load owns.
use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    /// Put back the routines a module load introduced that `snapshot` predates.
    ///
    /// Restoring `registry.functions` to a snapshot taken before a `use` drops
    /// the used module's own routines, but NOT its entry in `loaded_modules` —
    /// so the module is left half-loaded: code that still holds one of its subs
    /// (a `&name` the scope returned, or an export hoisted into the caller) runs
    /// with the module's file-scoped helpers gone, and re-`use`ing it is a no-op
    /// that cannot restore them. `'use File::Temp; &tempfile'.EVAL` hits exactly
    /// this: the returned `&tempfile` then dies with `Unknown function:
    /// make-temp`.
    ///
    /// Only package-qualified keys are tracked (see `module_registered_functions`),
    /// so the importing scope's bare aliases still go out of scope normally.
    ///
    /// `include_global_aliases` decides whether the `GLOBAL::`-prefixed members of
    /// that set are put back too, and only the **`EVAL` rollback** passes `true`.
    /// The distinction is forced by a key collision the set cannot see through: a
    /// file with no `unit module` declaration runs its body at
    /// `current_package() == GLOBAL`, so its own `sub foo is export` registers
    /// `GLOBAL::foo` — the same shape as an alias installed *for the importing
    /// scope*. Reinstating those on an ordinary block exit made
    /// `{ require NoModule <&bar>; }` leak `&bar` past the block
    /// (`roast/S11-modules/require.t` test 10). An `EVAL` is the one caller that
    /// must reinstate them: it rolls the whole registry back while
    /// `loaded_modules` keeps the module recorded as loaded, so without this the
    /// module is left permanently unable to resolve its own imports.
    ///
    /// A `GLOBAL::` key whose routine name no loaded module exports is not
    /// subject to that collision -- no import could have installed it -- so it
    /// comes back on a block exit too. In practice that is a package-less
    /// module's own `my multi` family (`GLOBAL::build/<sig>`): unlike a single
    /// `my sub`, which [`Interpreter::seclude_private_toplevel_routines`] moves
    /// out of the registry for good, its candidates stay here, and dropping
    /// them when the block holding the module's first `use` exited left the
    /// module's own `sub EXPORT` and subs unable to see the family ever after
    /// (Identity::Utils' `use Identity::Utils 'build'` in a bare block).
    ///
    /// Takes the snapshot as the copy-on-write `Arc` the registry itself holds
    /// (see `Registry::functions`): the reinstatement is collected first and
    /// the map copied only if there is actually something to put back, so the
    /// common "nothing was declared" caller pays no copy at all.
    ///
    /// The usual answer is "nothing is missing", and a loop body that declares
    /// a routine restores the same map on every iteration. So the last map
    /// version every tracked key was found in is remembered with the tracked
    /// set itself (`Registry::module_functions_present`, #9170); a restore to
    /// that version under that set returns at once.
    // Cost: O(1) when the restored map is the last one every tracked key was
    // found in; otherwise O(m), m = routines module loads registered.
    pub(crate) fn reinstate_module_functions(
        &mut self,
        functions: &mut std::sync::Arc<crate::runtime::function_table::FunctionTable>,
        include_global_aliases: bool,
    ) {
        let current = std::sync::Arc::clone(&self.types.routines().functions);
        if current.has_pending() && functions.would_carry_pending_from(&current) {
            crate::runtime::cow_table_mut(functions).carry_pending_from(&current);
        }
        self.module.reinstate_materialized_aliases(functions, &current);
        if self.module.world.module_registered_functions.read().is_empty() {
            return;
        }
        let tracked = &std::sync::Arc::clone(&*self.module.world.module_registered_functions.read());
        if self
            .types.routines()
            .module_functions_present
            .as_ref()
            .is_some_and(|(set, version)| {
                std::sync::Arc::ptr_eq(set, tracked) && *version == functions.version()
            })
        {
            return;
        }
        if tracked.iter().all(|key| functions.materialized_contains(*key)) {
            // Holding the set keeps its address from naming another one.
            let present = (tracked.clone(), functions.version());
            self.types.routines_mut().module_functions_present = Some(present);
            return;
        }
        let mut missing: Vec<(Symbol, std::sync::Arc<FunctionDef>)> = Vec::new();
        // Base names the snapshot still has deferred but the scope being left
        // registered (ADR-21203): the registration is module-owned and
        // survives, so the snapshot's pending entries for it go.
        let mut revived: Vec<Symbol> = Vec::new();
        // Built on first need only: a key is missing from `functions` just
        // after a scope that loaded a module exits, not on an ordinary one.
        let mut exported: Option<std::collections::HashSet<String>> = None;
        let registry = self.types.routines();
        for key in self.module.world.module_registered_functions.read().iter() {
            if functions.materialized_contains(*key) {
                continue;
            }
            if functions.has_pending() {
                let base = crate::runtime::function_table_pending::pending_base_of(*key);
                if functions.has_pending_registration_base(base) {
                    if registry.functions.has_pending_registration_base(base)
                        || !registry.functions.materialized_contains(*key)
                    {
                        continue;
                    }
                    if !revived.contains(&base) {
                        revived.push(base);
                    }
                }
            }
            // A `GLOBAL::` key is normally left out unless the EVAL rollback
            // asked for it, because it may be an alias installed for the
            // importing scope. A PRELUDE splice is never that (see
            // `prelude_registered_functions`), so it comes back either way,
            // and neither does a routine no module exports (see above).
            let key_str = key.resolve();
            if !include_global_aliases
                && let Some(tail) = key_str.strip_prefix("GLOBAL::")
                && !self.module.world.prelude_registered_functions.read().contains(key)
            {
                let name = crate::runtime::dispatch_resolve::function_key_strip_arity_suffix(tail);
                let exported = exported.get_or_insert_with(|| self.module.exported_routine_names());
                if exported.contains(name) {
                    continue;
                }
            }
            if let Some(def) = registry.functions.get_materialized(*key) {
                missing.push((*key, def.clone()));
            }
        }
        drop(registry);
        if !missing.is_empty() || !revived.is_empty() {
            let table = crate::runtime::cow_table_mut(functions);
            for base in revived {
                table.take_pending_base(base);
            }
            table.map_mut().extend(missing);
        }
    }


    /// Put back any `our` package global of `module` that has gone missing from
    /// `env` since the module was loaded. See `module_package_globals`.
    pub(crate) fn reinstate_module_package_globals(&mut self, module: &str) {
        let module_package_globals_r = self.module.world.module_package_globals.read();
        let Some(globals) = module_package_globals_r.get(module) else {
            return;
        };
        let missing: Vec<(Symbol, Value)> = globals
            .iter()
            .filter(|(key, _)| self.env.get_sym(*key).is_none())
            .cloned()
            .collect();
        for (key, value) in missing {
            self.env.insert_sym(key, value);
        }
    }

    /// Record the package-qualified `proto sub`s a module load registered,
    /// the ones `before` (the proto table as the load began) lacks, in
    /// `module_registered_protos`. A `GLOBAL::` key is left out for the
    /// reason `module_registered_functions` leaves it out: it may be an alias
    /// installed for the importing scope.
    // Cost: O(p), p = registered protos.
    pub(crate) fn record_module_registered_protos(
        &mut self,
        before: &rustc_hash::FxHashMap<Symbol, std::sync::Arc<FunctionDef>>,
    ) {
        let new_keys: Vec<Symbol> = self
            .types.routines()
            .proto_functions
            .keys()
            .filter(|key| !before.contains_key(*key))
            .filter(|key| {
                key.with_str(|s| {
                    crate::qualified::is_qualified_str(s) && !s.starts_with("GLOBAL::")
                })
            })
            .copied()
            .collect();
        if !new_keys.is_empty() {
            crate::runtime::cow_table_mut(&mut self.module.world.module_registered_protos.write_guard())
                .extend(new_keys);
        }
    }

    /// The protos of a loaded module (`module_registered_protos`) that the
    /// proto table `snapshot` predates, as they are registered now: a scope
    /// restore that puts `snapshot` back puts these back after it, as
    /// [`Self::reinstate_module_functions`] does for the module's routines.
    /// Without them a module first loaded inside a bare block lost its
    /// `our proto sub`s when the block exited, while its candidates and
    /// `loaded_modules` entry stayed (#13877).
    // Cost: O(m), m = protos module loads registered.
    pub(crate) fn module_protos_missing_from(
        &self,
        snapshot: &rustc_hash::FxHashMap<Symbol, std::sync::Arc<FunctionDef>>,
    ) -> Vec<(Symbol, std::sync::Arc<FunctionDef>)> {
        if self.module.world.module_registered_protos.read().is_empty() {
            return Vec::new();
        }
        let registry = self.types.routines();
        self.module
            .world.module_registered_protos.read()
            .iter()
            .filter(|key| !snapshot.contains_key(*key))
            .filter_map(|key| registry.proto_functions.get(key).map(|def| (*key, def.clone())))
            .collect()
    }
}

impl crate::runtime::module_state::ModuleState {
    /// Keep the imports a pending alias installed while the scope being left
    /// ran (ADR-21203 §2.4): they are the importing program's. The
    /// snapshot's still-pending alias for such a base name goes, and the keys
    /// the replay installed come back from `current`.
    // Cost: O(1) when the snapshot has no pending alias; otherwise O(b + k),
    // b = its aliased base names, k = the keys their replays installed.
    fn reinstate_materialized_aliases(
        &mut self,
        functions: &mut std::sync::Arc<crate::runtime::function_table::FunctionTable>,
        current: &crate::runtime::function_table::FunctionTable,
    ) {
        if !functions.has_pending() || self.materialized_alias_keys.is_empty() {
            return;
        }
        let revived: Vec<Symbol> = self.materialized_alias_keys
            .keys()
            .copied()
            .filter(|base| functions.has_pending_alias_base(*base) && !current.has_pending_alias_base(*base))
            .collect();
        if revived.is_empty() {
            return;
        }
        let table = crate::runtime::cow_table_mut(functions);
        for base in revived {
            table.take_aliases_base(base);
            for key in &self.materialized_alias_keys[&base] {
                if let Some(def) = current.get_materialized(*key) {
                    table.map_mut().insert(*key, def.clone());
                }
            }
        }
    }
}
