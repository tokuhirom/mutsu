//! Compunit scoping for a loaded module's `multi`/`proto` families (#11004,
//! #12161).
//!
//! A `multi sub` or `proto sub` declared at the top level of a file with no
//! package of its own is, in Raku, a lexical of that compilation unit, exactly
//! like a plain `sub`. Its `is export` trait only puts it in the module's
//! `EXPORT` stash; it reaches another compunit only when that compunit
//! *imports* it (`use`). mutsu registers such candidates under the shared
//! `GLOBAL::name/<sig>` keys, and multi candidates are additive across
//! compunits by design (several modules contribute candidates to one
//! `multi trait_mod:<is>`), so neither the private-routine seclusion
//! (`runtime/unit_private_routines.rs`, one routine per name) nor the
//! top-level hide/restore can take them. Left alone, a
//! `CompUnit::Repository.need`, a `need` statement, or an unexported
//! `multi helper` made the whole family callable from every later scope.
//!
//! The candidates therefore stay where they are, and their *visibility* is
//! scoped instead, with the per-candidate gate imported operators already use
//! (`runtime/operator_scope.rs`, #9944): after the load, each package-less
//! family the module body declared gets a record keyed by its declaring unit
//! with no importers yet, so only the declaring unit sees it. An import
//! (`import_module`) then adds the importing unit, which is what `use` means.
//! Every candidate walk that filters with
//! [`Interpreter::retain_visible_operator_candidates`], and the name probes
//! (`has_proto`, `has_multi_candidates`, ...), then answer per executing unit.

use super::dispatch_resolve::function_key_base_sym;
use super::*;

/// A module's own package-less `multi`/`proto` candidates, by registry key.
#[derive(Clone, Default)]
pub(crate) struct OwnFamilies {
    functions: Vec<(Symbol, Arc<FunctionDef>)>,
    protos: Vec<(Symbol, Arc<FunctionDef>)>,
    /// The keys of `protos` that were also in the proto-name set.
    proto_subs: Vec<String>,
    /// The `GLOBAL::` candidates the module's body added on top of what it
    /// started with: what its own `use` statements imported (NativeLibs' `use
    /// NativeCall` brings the `trait_mod:<is>` candidates its `sub EXPORT`
    /// introspects). Only kept for a module with a `sub EXPORT`.
    imported: Vec<(Symbol, Arc<FunctionDef>)>,
}

impl OwnFamilies {
    /// Whether the module declares a `proto` named `name` (by its last
    /// segment: `infix:<div>`).
    // Cost: O(p), p = the module's protos.
    pub(crate) fn declares_proto(&self, name: &str) -> bool {
        self.protos
            .iter()
            .any(|(key, _)| crate::qualified::last_segment(*key).with_str(|s| s == name))
    }

    /// The compunit of the module's own candidates of the family `name`, if it
    /// has any.
    // Cost: O(f), f = the module's own candidates.
    pub(crate) fn declaring_unit_of(
        &self,
        io: &crate::runtime::io_state::IoState,
        name: &str,
    ) -> Option<Symbol> {
        self.functions
            .iter()
            .find(|(key, _)| function_key_base_sym(*key).with_str(|base| base == name))
            .map(|(_, def)| io.unit_of_source(def.source_file.as_deref()))
    }

    /// The module's own candidates of the family `name` (`infix:<->`).
    // Cost: O(f), f = the module's own candidates.
    pub(crate) fn family_defs(&self, name: &str) -> Vec<Arc<FunctionDef>> {
        self.functions
            .iter()
            .filter(|(key, _)| function_key_base_sym(*key).with_str(|base| base == name))
            .map(|(_, def)| def.clone())
            .collect()
    }
}

/// What [`Interpreter::reinstate_own_families`] added, to take out again.
#[derive(Default)]
pub(crate) struct ReinstatedFamilies {
    functions: Vec<Symbol>,
    protos: Vec<Symbol>,
    proto_subs: Vec<String>,
}

impl Interpreter {
    /// Remember the package-less families `module`'s body declared, once its
    /// load has scoped them ([`Self::scope_unit_multi_families`]).
    ///
    /// An import scope that ends (`{ use M <f> }`) drops every `GLOBAL::`
    /// candidate it did not snapshot, the module's own included, because an
    /// exported family's keys are the very keys its import aliases use. The
    /// module stays loaded, so its `sub EXPORT` re-runs on the next import
    /// and must see its own family again ([`Self::reinstate_own_families`]).
    // Cost: O(r + p), r = registered functions, p = registered protos; once per
    // module load.
    pub(crate) fn remember_own_families(
        &mut self,
        module: &str,
        source_path: &str,
        before_body: &Arc<crate::runtime::function_table::FunctionTable>,
    ) {
        let decl_unit = self.io.unit_of_source(Some(source_path));
        let mut own = OwnFamilies::default();
        {
            let registry = self.types.routines();
            // The hook of a module with a `sub EXPORT` reads its own imports
            // too, and the next importer's scope holds none of them.
            if !self.export_routine_candidates().is_empty() {
                own.imported = registry
                    .functions
                    .iter_materialized()
                    .filter(|(key, def)| {
                        key.as_str().starts_with("GLOBAL::")
                            && !crate::runtime::export_hook_routines::is_export_routine_key(key.as_str())
                            && !before_body.get(key).is_some_and(|old| Arc::ptr_eq(old, def))
                    })
                    .map(|(key, def)| (*key, def.clone()))
                    .collect();
            }
            let scoped = |base: Symbol| {
                self.module
                    .operator_import_units
                    .get(&base)
                    .is_some_and(|families| families.contains_key(&decl_unit))
            };
            for (key, def) in registry.functions.iter_materialized() {
                let ks = key.as_str();
                let base_sym = function_key_base_sym(*key);
                let base = base_sym.as_str();
                if ks
                    .strip_prefix("GLOBAL::")
                    .and_then(|tail| tail.strip_prefix(base))
                    .is_some_and(|rest| rest.starts_with('/'))
                    && crate::qualified::is_global_package(def.package)
                    && self.io.unit_of_source(def.source_file.as_deref()) == decl_unit
                    && scoped(base_sym)
                {
                    own.functions.push((*key, def.clone()));
                }
            }
            for (key, def) in registry.proto_functions.iter() {
                let ks = key.as_str();
                if crate::runtime::unit_private_routines::toplevel_global_routine_name(ks).is_some()
                    && self.io.unit_of_source(def.source_file.as_deref()) == decl_unit
                    && scoped(function_key_base_sym(*key))
                {
                    own.protos.push((*key, def.clone()));
                    if registry.proto_subs_contains(ks) {
                        own.proto_subs.push(ks.to_string());
                    }
                }
            }
        }
        if own.functions.is_empty() && own.protos.is_empty() && own.imported.is_empty() {
            return;
        }
        self.module.module_own_families.insert(module.to_string(), own);
    }

    /// Put `module`'s own remembered families back into the registry where an
    /// import-scope pop dropped them, so its `sub EXPORT` can read them
    /// through `UNIT::`. Returns what was added; hand it to
    /// [`Self::remove_reinstated_families`] once EXPORT has returned, so the
    /// block that is importing does not keep the module's lexicals.
    // Cost: O(f), f = the module's own candidates.
    pub(crate) fn reinstate_own_families(&mut self, module: &str) -> ReinstatedFamilies {
        let mut added = ReinstatedFamilies::default();
        let Some(own) = self.module.module_own_families.get(module).cloned() else {
            return added;
        };
        for (key, def) in own.functions {
            if !self.types.routines().functions.contains_key(&key) {
                self.types.routines_mut().functions_mut().insert(key, def);
                added.functions.push(key);
            }
        }
        for (key, def) in own.imported {
            if !self.types.routines().functions.contains_key(&key) {
                self.types.routines_mut().functions_mut().insert(key, def);
                added.functions.push(key);
            }
        }
        for (key, def) in own.protos {
            if !self.types.routines().proto_functions.contains_key(&key) {
                self.types.routines_mut().proto_functions_mut().insert(key, def);
                added.protos.push(key);
            }
        }
        for key in own.proto_subs {
            if !self.types.routines().proto_subs_contains(&key) {
                self.types.routines_mut().proto_subs_insert(key.clone());
                added.proto_subs.push(key);
            }
        }
        if !(added.functions.is_empty() && added.protos.is_empty()) {
            self.invalidate_fn_resolution();
        }
        added
    }

    /// Take out what [`Self::reinstate_own_families`] added.
    // Cost: O(f), f = the reinstated candidates.
    pub(crate) fn remove_reinstated_families(&mut self, added: ReinstatedFamilies) {
        if added.functions.is_empty() && added.protos.is_empty() {
            return;
        }
        for key in &added.functions {
            self.types.routines_mut().functions_mut().remove(key);
        }
        for key in &added.protos {
            self.types.routines_mut().proto_functions_mut().remove(key);
        }
        let gone: HashSet<&String> = added.proto_subs.iter().collect();
        self.types.routines_mut().proto_subs_retain(|key| !gone.contains(key));
        self.invalidate_fn_resolution();
    }

    /// Whether `def` is a package-less candidate whose visibility is recorded
    /// for the compunit that declares it ([`Self::scope_unit_multi_families`]).
    // Cost: O(1) hash probes.
    pub(crate) fn is_scoped_to_its_unit(&self, def: &FunctionDef) -> bool {
        crate::qualified::is_global_package(def.package)
            && self
                .module
                .operator_import_units
                .get(&def.name)
                .is_some_and(|families| {
                    families.contains_key(&self.io.unit_of_source(def.source_file.as_deref()))
                })
    }

    /// Scope the package-less `multi`/`proto` families the compunit at
    /// `source_path` declared to that compunit: from now on only its own
    /// code, and units that import the family, see them.
    ///
    /// Only families the unit itself declared are recorded (each candidate's
    /// `source_file` names it); an alias the body imported from another module
    /// belongs to that module's record. `MAIN` keeps its own handling
    /// (`remove_leaked_main_routines` / `promote_exported_main_to_global`), a
    /// prelude splice its own gate (`prelude_visible_here`), and an
    /// `our multi`/`our proto` is a real `GLOBAL` stash entry.
    // Cost: O(r + p), r = registered functions, p = registered protos; once per
    // module load.
    pub(crate) fn scope_unit_multi_families(&mut self, source_path: &str) {
        let decl_unit = self.io.unit_of_source(Some(source_path));
        self.scope_multi_families_of_unit(decl_unit, |_| true);
    }

    /// Scope the families the importing compunit `importer` has declared so
    /// far, right before it loads a module (#11310).
    ///
    /// A `multi` is hoisted to the start of its block, so a compunit's
    /// candidates are registered before the `use` statements in its body run.
    /// [`Self::scope_unit_multi_families`] only runs once a module's load
    /// finishes, so without this the loading module's candidates were visible
    /// to every module it loads in turn: a `multi trait_mod:<is>(Routine $r,
    /// :$symbol!)` in one module captured the `is array_type(...)` and
    /// `is export` traits of a module it merely `use`d (upstream
    /// `NativeCall.rakumod` over `NativeCall::Types`). In Raku the candidate is
    /// lexical to its compunit, and the loaded module never sees it.
    ///
    /// A module importer gets every family scoped, which is what its own load
    /// would do at its end anyway. The main script's families are left
    /// unscoped by default, since a scoped name bypasses the unit-blind
    /// dispatch caches (see [`Self::scope_main_family_if_contested`]); a
    /// valid module cannot call a script routine it never declared, so the
    /// leak only matters for a name the module uses *without* declaring it.
    /// Its traits are that name: a module applies `trait_mod:<is>` and kin to
    /// its own declarations while it loads, and the core candidates are what
    /// it means. So the script's `trait_mod:<...>` families are scoped here.
    // Cost: O(r + p), r = registered functions, p = registered protos; once per
    // module load.
    pub(crate) fn scope_importer_families_for_nested_load(&mut self, importer: Symbol) {
        if importer == crate::runtime::main_unit() {
            self.scope_multi_families_of_unit(importer, |name| name.starts_with("trait_mod:<"));
        } else {
            self.scope_multi_families_of_unit(importer, |_| true);
        }
    }

    /// The shared body of [`Self::scope_unit_multi_families`] and
    /// [`Self::scope_importer_families_for_nested_load`]: scope the
    /// package-less families `decl_unit` declared whose name passes `wanted`.
    // Cost: O(r + p), r = registered functions, p = registered protos.
    fn scope_multi_families_of_unit(&mut self, decl_unit: Symbol, wanted: impl Fn(&str) -> bool) {
        let mut names: HashSet<Symbol> = HashSet::new();
        let mut package_names: HashSet<Symbol> = HashSet::new();
        {
            let registry = self.types.routines();
            package_names.extend(
                registry
                    .functions
                    .pending_multi_families_of(decl_unit)
                    .map(crate::qualified::last_segment),
            );
            let routines = registry
                .functions
                .iter_materialized()
                .map(|(key, def)| (key, def, true))
                .chain(
                    registry
                        .proto_functions
                        .iter()
                        .map(|(key, def)| (key, def, false)),
                );
            for (key, def, is_candidate_map) in routines {
                if self.io.unit_of_source(def.source_file.as_deref()) != decl_unit {
                    continue;
                }
                let ks = key.as_str();
                let base_sym = function_key_base_sym(*key);
                let base = base_sym.as_str();
                let Some(tail) = ks.strip_prefix("GLOBAL::") else {
                    if is_candidate_map && ks.contains('/') {
                        package_names.insert(base_sym);
                    }
                    continue;
                };
                let package_less = if is_candidate_map {
                    // A package-less candidate key is `GLOBAL::<base>/<sig>`.
                    tail.strip_prefix(base)
                        .is_some_and(|rest| rest.starts_with('/'))
                        && crate::qualified::is_global_package(def.package)
                } else {
                    crate::runtime::unit_private_routines::toplevel_global_routine_name(ks).is_some()
                };
                if package_less {
                    names.insert(base_sym);
                }
            }
        }
        // The main script's own package-less candidates of a name this module
        // now scopes, declared before the load. See
        // [`Self::scope_main_family_if_contested`].
        let main = crate::runtime::main_unit();
        let mut contested_main: HashSet<Symbol> = HashSet::new();
        if decl_unit != main {
            let registry = self.types.routines();
            for (key, def) in registry.functions.iter_materialized() {
                let ks = key.as_str();
                let base_sym = function_key_base_sym(*key);
                let base = base_sym.as_str();
                if ks
                    .strip_prefix("GLOBAL::")
                    .and_then(|tail| tail.strip_prefix(base))
                    .is_some_and(|rest| rest.starts_with('/'))
                    && crate::qualified::is_global_package(def.package)
                    && self.io.unit_of_source(def.source_file.as_deref()) == main
                {
                    contested_main.insert(base_sym);
                }
            }
        }
        names.retain(|name| {
            let name_str = name.as_str();
            wanted(name_str)
                && name_str != "MAIN"
                && name_str != "EXPORT"
                && !self.module.world.prelude_sub_names.read().contains(name)
                && !self
                    .types
                    .our_scoped_routines
                    .contains(crate::qualified::qualified(crate::sym!("GLOBAL"), *name).as_str())
        });
        // A family in a package of the module's is out of the script's reach as
        // it is, but the package's own calls search `GLOBAL` too and would
        // rank the script's candidates with it (#23058).
        let mut contested_only: Vec<Symbol> = Vec::new();
        if decl_unit != main {
            package_names.retain(|name| {
                wanted(name.as_str())
                    && !matches!(name.as_str(), "MAIN" | "EXPORT")
                    && !self.module.world.prelude_sub_names.read().contains(name)
            });
            contested_only.extend(
                package_names.iter().filter(|name| contested_main.contains(name) && !names.contains(name)),
            );
            let known = |name: &Symbol| {
                self.module
                    .package_multi_names
                    .get(name)
                    .is_some_and(|units| units.contains(&decl_unit))
            };
            if !package_names.iter().all(known) {
                let table = crate::runtime::cow_table_mut(&mut self.module.package_multi_names);
                for name in &package_names {
                    table.entry(*name).or_default().insert(decl_unit);
                }
            }
        }
        let shared = self.families_sharing_names(decl_unit, names.iter().chain(&package_names));
        if names.is_empty() && contested_only.is_empty() && shared.is_empty() {
            return;
        }
        for name in contested_only {
            self.scope_main_family(name);
        }
        let table = crate::runtime::cow_table_mut(&mut self.module.operator_import_units);
        let own = names.iter().map(|name| (*name, decl_unit));
        for (name, unit) in own.chain(shared) {
            let families = table.entry(name).or_default();
            // Units that imported the family before it was scoped keep seeing it.
            let earlier = self
                .module
                .unscoped_import_units
                .get(&name)
                .and_then(|units| units.get(&unit));
            families
                .entry(unit)
                .or_default()
                .extend(earlier.into_iter().flatten().copied());
            if contested_main.contains(&name) {
                families.entry(main).or_default();
            }
        }
        self.module.operator_import_gen += 1;
        self.invalidate_fn_resolution();
    }

    /// The `(name, unit)` families, in a package of a module's own, that carry
    /// no record yet and share one of `names`, which `decl_unit` declares, with
    /// another module's family.
    ///
    /// An import registers a family's candidates under `GLOBAL` aliases, which
    /// a call in any package searches after its own, so a module's call ranked
    /// its candidates with the same-named ones the program imported from
    /// another module (#23082). A name only one module declares needs no
    /// record, and keeps the unit-blind dispatch caches. An operator or a trait
    /// is scoped by being imported instead (`operator_scope.rs`), and an
    /// import inside a module of one that is not leaves no record to see it by.
    // Cost: O(n * u), n = `names`, u = the units declaring one of them.
    fn families_sharing_names<'a>(
        &self,
        decl_unit: Symbol,
        names: impl Iterator<Item = &'a Symbol>,
    ) -> HashSet<(Symbol, Symbol)> {
        let main = crate::runtime::main_unit();
        let mut shared = HashSet::new();
        if decl_unit == main {
            return shared;
        }
        for name in names.filter(|name| !name.as_str().contains(":<")) {
            let Some(units) = self.module.package_multi_names.get(name) else {
                continue;
            };
            let scoped = self.module.operator_import_units.get(name);
            let foreign = units.iter().any(|unit| *unit != decl_unit)
                || scoped.is_some_and(|families| {
                    families.keys().any(|unit| *unit != decl_unit && *unit != main)
                });
            if foreign {
                shared.extend(
                    units
                        .iter()
                        .filter(|unit| scoped.is_none_or(|families| !families.contains_key(*unit)))
                        .map(|unit| (*name, *unit)),
                );
            }
        }
        shared
    }

    /// The candidates of the scoped family `name` that compunit `unit`
    /// imported from other compunits, by registry key. Its own are not
    /// included.
    // Cost: O(f), f = registered functions; O(1) unless `name` is scoped.
    pub(crate) fn imported_family_candidates(
        &self,
        unit: Symbol,
        name: &str,
    ) -> Vec<(Symbol, Arc<FunctionDef>)> {
        // An operator family is ranked per importer (`operator_candidate_visible`).
        if name.contains(":<") {
            return Vec::new();
        }
        let Some(name_sym) = Symbol::lookup(name) else {
            return Vec::new();
        };
        let Some(families) = self.module.operator_import_units.get(&name_sym) else {
            return Vec::new();
        };
        self.types.routines()
            .functions
            .iter_materialized()
            .filter(|(key, def)| {
                function_key_base_sym(**key).as_str() == name && {
                    let decl_unit = self.io.unit_of_source(def.source_file.as_deref());
                    decl_unit != unit
                        && families
                            .get(&decl_unit)
                            .is_some_and(|importers| importers.contains(&unit))
                }
            })
            .map(|(key, def)| (*key, def.clone()))
            .collect()
    }

    /// Narrow a positive multi-candidate probe for a scoped `name` (see
    /// [`crate::runtime::module_state::ModuleState::operator_has_import_scope`]) to the candidates the running code
    /// can see: a family only another compunit declared or imported leaves
    /// the name undeclared here, not declared-but-uncallable. `base_keys` is
    /// the base-name index answer when the caller has one, `None` for a full
    /// scan.
    // Cost: O(k * p * e), k = keys scanned, p = search packages, e = EVAL
    // nesting depth; only for a scoped name.
    pub(crate) fn any_visible_candidate_of(
        &self,
        base_keys: Option<&[Symbol]>,
        packages: &[Symbol],
        name: &str,
    ) -> bool {
        let name_sym = Symbol::intern(name);
        let registry = self.types.routines();
        let visible = |key: &Symbol, def: &Arc<FunctionDef>| {
            packages
                .iter()
                .any(|pkg| dispatch_key::key_is_candidate_of(key.as_str(), pkg.as_str(), name))
                && self.operator_candidate_visible(name_sym, def)
        };
        match base_keys {
            Some(keys) => keys.iter().any(|key| {
                registry
                    .functions
                    .get(key)
                    .is_some_and(|def| visible(key, def))
            }),
            None => registry
                .functions
                .iter_materialized()
                .any(|(key, def)| visible(key, def)),
        }
    }

    /// [`Self::any_visible_candidate_of`] over the running code's package
    /// context, remembered per bare-name context and deciding units while the
    /// functions map and the protos stay exactly as they were: a call of an
    /// imported multi probed every candidate's visibility on each call
    /// (#15786). `multi_fn` keeps the two probes that ask it apart.
    // Cost: O(1) on a hit; `any_visible_candidate_of` on a miss.
    pub(crate) fn scoped_family_visible(
        &mut self,
        name: &str,
        base_keys: Option<Arc<[Symbol]>>,
        multi_fn: bool,
    ) -> bool {
        let sym = Symbol::intern(name);
        let generation = (
            self.caches.fn_resolve_gen,
            self.types.routines().proto_generation(),
        );
        if self.caches.scoped_visible_memo_gen != generation {
            self.caches.scoped_visible_memo.clear();
            self.caches.scoped_visible_memo_gen = generation;
        }
        let key = (
            self.bare_name_ctx_key(sym),
            self.current_unit,
            self.executing_unit_sym(),
            self.module.operator_import_gen,
            multi_fn,
        );
        if let Some(&visible) = self.caches.scoped_visible_memo.get(&key) {
            return visible;
        }
        let keys = base_keys.unwrap_or_else(|| self.fn_keys_for_base(name));
        let packages = self.bare_name_packages_syms();
        let visible = self.any_visible_candidate_of(Some(&keys), &packages, name);
        self.caches.scoped_visible_memo.insert(key, visible);
        visible
    }

    /// Whether the `proto` of a scoped `name` that the bare-name search finds
    /// in `packages` is visible to the running code. The proto carries its
    /// declaring compunit like any candidate.
    // Cost: O(p * e), p = search packages, e = EVAL nesting depth.
    pub(crate) fn scoped_proto_visible(&self, packages: &[Symbol], name: &str) -> bool {
        let name_sym = Symbol::intern(name);
        let registry = self.types.routines();
        packages.iter().any(|pkg| {
            dispatch_key::qualified_lookup(pkg.as_str(), name)
                .and_then(|key| registry.proto_functions.get(&key))
                .is_some_and(|def| self.operator_candidate_visible(name_sym, def))
        })
    }

}
