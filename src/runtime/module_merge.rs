//! A module's GLOBAL merge is lexical to the scope that loaded it (ADR-11136).
//!
//! mutsu's type, package and `our` stores are process-global: a module load
//! publishes into them and keeps the entries for the life of the process,
//! because escaped instances, the module's own code and a no-op re-`use` all
//! need them. Rakudo instead merges a module's `GLOBALish` into the lexical
//! scope holding the `need`/`use`/`require`, so its declarations are visible
//! there and nowhere else -- not after the block, and not to whoever imports
//! the module that did the `use` (no transitivity).
//!
//! This module reconstructs that visibility on top of the global stores:
//!
//! - **provenance** -- [`crate::runtime::module_state::ModuleState::record_module_provenance`] attributes
//!   each bare name a module's own body published to that module;
//! - **merges** -- [`Interpreter::merge_module_into_importer`] records a
//!   `need`/`use` either in the innermost import scope's env tier (a block of
//!   the importing compunit, so it ends with the block and a closure keeps it)
//!   or, at a compunit's top level, in `unit_merged_modules`;
//! - **the gate** -- [`Interpreter::bare_name_visible_here`] and
//!   [`Interpreter::module_merged_here`], consulted by bareword resolution, the
//!   indirect `::('...')` lookup, the `EVAL` undeclared-name check and #7797's
//!   qualified gate.

use super::*;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;

/// The state that decides which module declarations resolve where (#7797,
/// ADR-11136): the package grants a `need`/`use` earns its importer, and which
/// module published each bare name, which modules each compunit merged at its
/// top level, and the reverse index from a granted package to its modules.
/// Every table is copy-on-write (`cow_table_mut`), so a thread clone shares
/// them until one side writes.
/// A bare name a module's top level declares into its GLOBAL merge
/// ([`crate::runtime::module_merge::module_scope_name_candidates`]).
#[derive(Debug, Clone, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub(crate) struct ScopeNameCandidate {
    pub(crate) name: Symbol,
    /// An `our` enum's key, which an existing enum value of that name also
    /// answers to.
    pub(crate) enum_key: bool,
}

#[derive(Default, Clone)]
pub(crate) struct ModuleVisibility {
    /// The attributed names that are a module's own `unit` package (`unit
    /// class OpenSSL;`). Gated as bare names, but #7797's qualified gate keeps
    /// its own rules for them: other compunits legitimately nest packages
    /// under that namespace (`OpenSSL::Version`).
    pub(crate) unit_package_names: std::sync::Arc<HashSet<Symbol>>,
    /// Every class/role registry key a module's own body registered, under
    /// any module. They stay registered: escaped instances and the module's
    /// own code need them, and whether their name resolves somewhere is the
    /// ADR-11136 gate's call, not the registry's.
    pub(crate) module_declared_types: std::sync::Arc<HashSet<String>>,
    /// #7797: for a compunit that successfully `use`d/`need`d/`require`d a
    /// module, the top-level package names (same first-segment granularity
    /// as `package_declaring_units`) it is therefore entitled to reference
    /// package-qualified — e.g. `use OuterConst;` grants `"OuterConst"`, but
    /// NOT `"InnerConst"` even though `OuterConst.rakumod` itself `use`d
    /// `InnerConst`: rakudo installs a `use`d package into the *importing*
    /// compunit's `MY::` only, so visibility does not transit through a
    /// second `use`. `Interpreter::qualified_name_visible_here` walks the
    /// `EVAL` parent chain (`eval_unit_parent`) from the executing unit
    /// consulting this table, exactly as `prelude_visible_here` does for
    /// prelude splices.
    pub(crate) compunit_visible_packages: std::sync::Arc<HashMap<Symbol, HashSet<String>>>,
    /// The package names one module's FIRST load granted to its importer
    /// (`compunit_visible_packages`), keyed by the module name — its own
    /// name, the `unit module`/`unit class` package it declares, every type
    /// it registered under that prefix, and each of their top-level
    /// `::`-segments.
    ///
    /// A re-`use` of an already-loaded module never re-runs that load, so it
    /// cannot recompute the set; without replaying it, the second importer
    /// only ever learns the module's own name. That is invisible while the
    /// declared package matches the file name, and fatal when it does not:
    /// `Acme/Cow.rakumod` says `unit module Cow;`, so a script whose first
    /// load came from an `EVAL` (`Test`'s `use-ok`) reached `Cow::cow` only
    /// through a grant its own `use Acme::Cow;` never made.
    pub(crate) module_granted_packages: std::sync::Arc<HashMap<String, HashSet<String>>>,
    /// The modules whose GLOBAL a module merged into its own at BEGIN time
    /// (`GLOBALish.WHO.merge-symbols($handle.globalish-package)`,
    /// CompUnit::Util's `steal-globalish`), keyed by that module: whoever
    /// merges the module merges these too.
    pub(crate) globalish_reexports: std::sync::Arc<HashMap<String, HashSet<String>>>,
    /// ADR-11136: the module whose load published each bare package-scope
    /// name (a class, role, enum, subset, package, `our` sub or term) its own
    /// body declared. A name the program or a module had published before
    /// is never attributed, so only a module's own GLOBAL merge is gated.
    pub(crate) module_name_providers: std::sync::Arc<rustc_hash::FxHashMap<Symbol, Symbol>>,
    /// The modules whose symbols a `merge-symbols` outside every module load
    /// put into the program's `GLOBAL`, whose stash lists them from then on.
    pub(crate) globalish_published: std::sync::Arc<rustc_hash::FxHashSet<Symbol>>,
    /// ADR-11136: the module whose load published each package-less
    /// `our sub` (`GLOBAL::name`), by bare name.
    pub(crate) module_routine_providers: std::sync::Arc<rustc_hash::FxHashMap<Symbol, Symbol>>,
    /// #17433: the core routine names the main program declared a routine of
    /// its own under (`sub item`); module code keeps the core one
    /// (`runtime::main_unit_routines`).
    pub(crate) main_shadowing_routines: std::sync::Arc<HashSet<Symbol>>,
    /// #17642: the bare names of the types the main program's lineage
    /// declared, which a REPL session's units do not see
    /// (`runtime::repl_session_scope`).
    pub(crate) main_declared_types: std::sync::Arc<HashSet<Symbol>>,
    /// ADR-11136: the compunit each loaded module's source is.
    pub(crate) module_units: std::sync::Arc<rustc_hash::FxHashMap<Symbol, Symbol>>,
    /// The values of `module_units`: the compunits of the modules whose body
    /// has run. A routine compiled from one of them links its frame to its
    /// own compunit, not to the program scope
    /// (`Interpreter::code_is_foreign_unit`, ADR-12529).
    pub(crate) loaded_unit_set: std::sync::Arc<rustc_hash::FxHashSet<Symbol>>,
    /// The `my` class / role a loaded compunit declared, by `(compunit, bare
    /// name)`, to its registry storage name (`Name\0<decl-id>`). The module's own
    /// routines and closures read the name through their compunit even when
    /// the load bound it in a tier their static link skips (a `use` run
    /// under an `EVAL`'s import region, #17129).
    pub(crate) unit_lexical_types: std::sync::Arc<rustc_hash::FxHashMap<(Symbol, Symbol), Symbol>>,
    /// ADR-11136: the modules a compunit merged at its top level. A
    /// block-level merge lives in the block's env tier instead
    /// (`MetaNs::ModuleMerge`).
    pub(crate) unit_merged_modules:
        std::sync::Arc<rustc_hash::FxHashMap<Symbol, rustc_hash::FxHashSet<Symbol>>>,
    /// ADR-11136: the modules whose load granted each package
    /// (`module_granted_packages` inverted), so the #7797 qualified gate
    /// can honour a block-level merge.
    pub(crate) package_granting_modules:
        std::sync::Arc<rustc_hash::FxHashMap<String, rustc_hash::FxHashSet<Symbol>>>,
    /// #11156: the compunit that declared each `my package` (by its
    /// declared name). The package is lexical to that compunit: another
    /// compunit's `$P::x` names a GLOBAL package of its own
    /// (`runtime::unmerged_package_vars`).
    pub(crate) lexical_package_units: std::sync::Arc<rustc_hash::FxHashMap<Symbol, Symbol>>,
    /// #11351: the error of a BEGIN-time preload whose
    /// module body died, by module name, for the in-place `use` to report
    /// (`runtime::module_preload_failure`).
    pub(crate) failed_preloads: std::sync::Arc<HashMap<String, crate::runtime::module_preload_failure::FailedPreload>>,
}

impl Interpreter {



    /// Attribute the package-less `our sub`s a module's own body published
    /// (their `GLOBAL::name` keys, by bare name) to it. Such a name resolves
    /// differently depending on where it is asked, so the name-keyed routine
    /// caches leave it alone (`is_unit_scoped_routine_name`).
    // Cost: O(n), n = routines published by the load.
    pub(crate) fn record_module_routine_provenance(
        &mut self,
        module: &str,
        names: impl IntoIterator<Item = Symbol>,
    ) {
        let mut names = names.into_iter().peekable();
        if names.peek().is_none() {
            return;
        }
        let module_sym = Symbol::intern(module);
        {
            let mut module_visibility_w = self.module.world.module_visibility.write_guard();
            let table = crate::runtime::cow_table_mut(
                &mut module_visibility_w.module_routine_providers,
            );
            for name in names {
                table.entry(name).or_insert(module_sym);
            }
        }
        self.invalidate_fn_resolution();
    }

    /// Whether the registry routine under `key` resolves from the code running
    /// right now: always, unless it is a module's own package-less `our sub`
    /// (`GLOBAL::name`) and that module is not merged here (ADR-11136).
    // Cost: O(1) when no module published an `our sub`; otherwise one
    // provenance probe plus `module_merged_here` for a published one.
    pub(crate) fn module_routine_visible_here(&self, key: Symbol) -> bool {
        if !self.main_routine_visible_here(key) {
            return false;
        }
        if self
            .module
            .world.module_visibility.read()
            .module_routine_providers
            .is_empty()
        {
            return true;
        }
        let Some(name) =
            key.with_str(|k| crate::runtime::unit_private_routines::toplevel_global_routine_name(k).and_then(Symbol::lookup))
        else {
            return true;
        };
        match self
            .module
            .world.module_visibility.read()
            .module_routine_providers
            .get(&name)
        {
            None => true,
            // An imported alias of the routine (`our sub f is export` is
            // imported under the very `GLOBAL::f` key) resolves wherever the
            // import is in scope.
            Some(&module) => {
                self.module_merged_here(module)
                    || name.with_str(|n| self.imported_routine_alias_in_scope(n))
            }
        }
    }



    /// The live half of [`crate::runtime::module_merge::module_scope_name_candidates`]: the
    /// candidates nothing in scope already answers to.
    // Cost: O(k), k = candidates (one `env` probe and one type lookup each).
    pub(crate) fn unknown_scope_names(&self, candidates: &[ScopeNameCandidate]) -> Vec<Symbol> {
        candidates
            .iter()
            .filter(|c| {
                c.name.with_str(|n| {
                    let known = self.binds_beyond_require_stub(n)
                        || (c.enum_key && self.enum_bare_value(n).is_some())
                        || self.has_type(n)
                        || Self::is_builtin_type(n);
                    !known
                })
            })
            .map(|c| c.name)
            .collect()
    }


    /// Record the modules `unit` merges at its top level before its body runs.
    ///
    /// A top-level `need`/`use` is a compile-time merge in Rakudo: the whole
    /// unit sees the module, including the CHECK-time checks mutsu runs ahead
    /// of the in-position statement, and including code that runs before the
    /// statement because the module was already loaded elsewhere. A
    /// conditional `use Foo:if(...)` is left to its in-position merge.
    // Cost: O(n), n = the unit's top-level statements.
    pub(crate) fn premerge_top_level_uses(&mut self, unit: Symbol, stmts: &[crate::ast::Stmt]) {
        self.module.premerge_modules(unit, top_level_use_modules(stmts));
    }



    /// Merge `module`'s GLOBAL into the scope running its `need`/`use`, and
    /// grant `importer` the packages the module's load granted (#7797).
    ///
    /// When the innermost import scope belongs to `importer` -- a block or
    /// routine body of the importing compunit -- the merge is block-level: a
    /// `MetaNs::ModuleMerge` env key that the scope's pop removes again. The
    /// package grant then stays off `compunit_visible_packages`, which is
    /// unit-wide, and the qualified gate finds the merge through
    /// `package_granting_modules` instead. Otherwise the `need`/`use` is at
    /// the compunit's top level and both are recorded for the whole unit.
    // Cost: O(g), g = packages the module granted.
    pub(crate) fn merge_module_into_importer(
        &mut self,
        importer: Symbol,
        module: &str,
        granted: &HashSet<String>,
    ) {
        let module_sym = Symbol::intern(module);
        {
            let mut module_visibility_w = self.module.world.module_visibility.write_guard();
            let inverse = crate::runtime::cow_table_mut(
                &mut module_visibility_w.package_granting_modules,
            );
            for package in granted {
                inverse
                    .entry(package.clone())
                    .or_default()
                    .insert(module_sym);
            }
        }
        // The BEGIN-time preload loads a block's module at the head of the
        // unit, inside a preload scope that keeps what it installs; the
        // in-position `need`/`use` replays the merge where it belongs. A
        // module loaded *by* that preload merges its own `use`s at its unit
        // level as usual: nothing replays those.
        if self
            .module
            .import_scope_stack
            .last()
            .is_some_and(|scope| !scope.scope_classes && scope.unit == importer)
        {
            return;
        }
        let block_level = self
            .module
            .import_scope_stack
            .last()
            .is_some_and(|scope| scope.unit == importer);
        if block_level {
            if let Some(scope) = self.module.import_scope_stack.last_mut() {
                scope.merged_modules.insert(module_sym);
            }
            self.env.insert_sym(MetaNs::ModuleMerge.key(module_sym), Value::TRUE);
            self.merge_globalish_reexports(importer, module);
            return;
        }
        crate::runtime::cow_table_mut(&mut self.module.world.module_visibility.write_guard().unit_merged_modules)
            .entry(importer)
            .or_default()
            .insert(module_sym);
        crate::runtime::cow_table_mut(&mut self.module.world.module_visibility.write_guard().compunit_visible_packages)
            .entry(importer)
            .or_default()
            .extend(granted.iter().cloned());
        self.merge_globalish_reexports(importer, module);
    }

    /// What a repository's `need` of `module` makes visible to `importer`.
    ///
    /// The unit it loads keeps its symbols in its own `GLOBALish` until
    /// something merges them (`merge-symbols`, a `use`, a `require`). A
    /// package it shares with `importer` is the exception: when both merged
    /// the module that declares `PluginLoad`, there is one `PluginLoad`, and
    /// the `class PluginLoad::Plugin` the unit adds to it is a member for
    /// both.
    // Cost: O(u * d + g), u = modules `module` merged, d as
    // `module_merged_here`, g = packages the module granted.
    pub(crate) fn merge_needed_module(
        &mut self,
        importer: Symbol,
        unit: Symbol,
        module: &str,
        granted: &HashSet<String>,
    ) {
        let used: Vec<Symbol> = {
            let visibility = self.module.world.module_visibility.read();
            visibility
                .unit_merged_modules
                .get(&unit)
                .into_iter()
                .flatten()
                .copied()
                .filter(|used| {
                    used.with_str(|name| visibility.module_granted_packages.get(name))
                        .is_some_and(|packages| {
                            packages.iter().any(|package| {
                                !crate::qualified::is_qualified_str(package)
                                    && granted.contains(package)
                            })
                        })
                })
                .collect()
        };
        if used.into_iter().any(|used| self.module_merged_here(used)) {
            self.merge_module_into_importer(importer, module, granted);
        }
    }

    /// Merge into `importer` the modules whose GLOBAL `module` merged into
    /// its own (`globalish_reexports`), each with the packages its first load
    /// granted, transitively.
    // Cost: O(m * g), m = modules reached, g = packages each granted.
    fn merge_globalish_reexports(&mut self, importer: Symbol, module: &str) {
        let Some(stolen) = self
            .module
            .world.module_visibility.read()
            .globalish_reexports
            .get(module)
            .cloned()
        else {
            return;
        };
        for source in stolen {
            if source == module || self.module_merged_here(Symbol::intern(&source)) {
                continue;
            }
            let mut grant = self
                .module
                .world.module_visibility.read()
                .module_granted_packages
                .get(&source)
                .cloned()
                .unwrap_or_default();
            grant.insert(source.clone());
            self.merge_module_into_importer(importer, &source, &grant);
        }
    }

    /// `GLOBALish.WHO.merge-symbols($handle.globalish-package)` with the
    /// GLOBAL of the loaded module `source`: the module being loaded now
    /// re-exports it to whoever merges it, and code outside every module load
    /// merges it into its own unit at once.
    // Cost: O(g), g = packages `source` granted.
    pub(crate) fn merge_module_globalish(&mut self, source: &str) {
        self.note_module_merged(source);
        match self.module.module_load_stack.last().cloned() {
            Some(loading) if loading != source => {
                crate::runtime::cow_table_mut(
                    &mut self.module.world.module_visibility.write_guard().globalish_reexports,
                )
                .entry(loading)
                .or_default()
                .insert(source.to_string());
            }
            Some(_) => {}
            None => {
                let mut grant = self
                    .module
                    .world.module_visibility.read()
                    .module_granted_packages
                    .get(source)
                    .cloned()
                    .unwrap_or_default();
                grant.insert(source.to_string());
                crate::runtime::cow_table_mut(
                    &mut self.module.world.module_visibility.write_guard().globalish_published,
                )
                .insert(Symbol::intern(source));
                let importer = self.executing_unit_sym_for_module_load();
                self.merge_module_into_importer(importer, source, &grant);
            }
        }
    }

    /// Whether `module`'s GLOBAL is merged into the code running right now:
    /// a block-level merge is live in the env, the running compunit (or an
    /// `EVAL` parent of it) merged it at its top level, or the running
    /// compunit is the module itself.
    // Cost: O(d), d = depth of the EVAL parent chain (bounded at 64), twice.
    pub(crate) fn module_merged_here(&self, module: Symbol) -> bool {
        if self.env.contains_key_sym(MetaNs::ModuleMerge.key(module)) {
            return true;
        }
        self.module_merged_in_anchor_units(module)
    }

    /// The table half of [`Self::module_merged_here`]: whether `module` is
    /// merged into the unit the running code belongs to, without the frame
    /// env's block-scoped merge marker. Its answer depends only on the two
    /// anchor units and the merge tables, which is what lets a resolution
    /// memo keyed by those units record it
    /// ([`Self::module_routine_visible_statically`]).
    // Cost: O(d), d = EVAL nesting of the anchor units (at most 64).
    pub(crate) fn module_merged_in_anchor_units(&self, module: Symbol) -> bool {
        self.module.module_merged_in_units(&self.merge_anchor_units(), module)
    }

    /// The units whose merge tables apply to the running code: the two anchors
    /// and every `EVAL` parent of each. The chain does not depend on the
    /// module asked about, so a caller testing many modules builds it once.
    ///
    /// Two anchors, as `prelude_visible_here` explains: `?FILE` is right while
    /// a module's mainline runs, `current_unit` names an EVAL unit whose
    /// `?FILE` a nested frame has moved on from.
    // Cost: O(d), d = EVAL nesting of the anchor units (at most 64 each); one `EVAL_UNIT_PARENTS` read per step.
    fn merge_anchor_units(&self) -> Vec<Symbol> {
        let mut units = Vec::with_capacity(4);
        for anchor in [self.executing_unit_sym_for_module_load(), self.current_unit] {
            let mut unit = Some(anchor);
            for _ in 0..64 {
                let Some(sym) = unit else { break };
                // A unit already collected brings its ancestors with it.
                if units.contains(&sym) {
                    break;
                }
                units.push(sym);
                unit = crate::runtime::eval_unit_parent(sym);
            }
        }
        units
    }


    /// Whether any of `modules` is merged into the code running right now:
    /// [`Self::module_merged_here`] over a set, with the anchor chain built
    /// once instead of once per module (a package granted by a hundred
    /// modules, such as `Red`, paid a hundred chain walks per variable read).
    ///
    /// The module that answered last is asked first: a program reads its
    /// `our` variables from the same merged module again and again, and a
    /// package granted by thirty modules (`Math`) probed fifteen of them per
    /// read before reaching it. The remembered module is only a starting
    /// point; it is tested like any other.
    // Cost: O(d) when the module that answered last is merged here too;
    // otherwise O(m + d), m = modules in the set, d = EVAL nesting of the
    // anchor units.
    pub(crate) fn any_module_merged_here(&self, modules: &rustc_hash::FxHashSet<Symbol>) -> bool {
        let units = self.merge_anchor_units();
        let merged = |module: Symbol| {
            self.env.contains_key_sym(MetaNs::ModuleMerge.key(module))
                || self.module.module_merged_in_units(&units, module)
        };
        let last = &self.caches.last_merged_granter;
        if let Some(module) = last.get()
            && modules.contains(&module)
            && merged(module)
        {
            return true;
        }
        let found = modules.iter().copied().find(|&module| merged(module));
        if found.is_some() {
            last.set(found);
        }
        found.is_some()
    }

    /// Whether [`Self::module_routine_visible_here`] holds for `key` for a
    /// reason that does not depend on the frame env or on a block-scoped
    /// import: no module published the name, or the publishing module is
    /// merged into the running code's unit by the merge tables. `false` means
    /// "maybe", never "invisible"; a resolution memo records a routine only
    /// when this is `true` (ADR-12529 phase 2).
    // Cost: O(1) when no module published the name; otherwise
    // `module_merged_in_anchor_units`.
    pub(crate) fn module_routine_visible_statically(&self, key: Symbol) -> bool {
        if self
            .module
            .world.module_visibility.read()
            .module_routine_providers
            .is_empty()
        {
            return true;
        }
        let Some(name) =
            key.with_str(|k| crate::runtime::unit_private_routines::toplevel_global_routine_name(k).and_then(Symbol::lookup))
        else {
            return true;
        };
        match self
            .module
            .world.module_visibility.read()
            .module_routine_providers
            .get(&name)
        {
            None => true,
            Some(&module) => self.module_merged_in_anchor_units(module),
        }
    }

    /// Whether the bare name `name` resolves from the code running right
    /// now: always, unless a module's own load published it and that module
    /// is not merged here (ADR-11136).
    // Cost: O(1) when no module published `name`; otherwise
    // `module_merged_here`.
    #[inline]
    pub(crate) fn bare_name_visible_here(&self, name: Symbol) -> bool {
        if self
            .module
            .world.module_visibility.read()
            .module_name_providers
            .is_empty()
        {
            return true;
        }
        match self
            .module
            .world.module_visibility.read()
            .module_name_providers
            .get(&name)
        {
            None => true,
            // A name imported explicitly into a live scope (an `is export`ed
            // type, `require M <Name>`) is visible however the module was
            // reached.
            //
            // So is one a merged module nests its own declarations under:
            // `use Monad::Maybe` merges the package `Monad` that
            // `role Monad::Maybe` lives in, and in that module `Monad` is the
            // class it `use`d -- the bare name resolves (verified against
            // rakudo), as the qualified gate already lets `Monad::Maybe` do.
            Some(&module) => {
                self.module_merged_here(module)
                    || self.env_key_imported_here(name)
                    // An imported sigilless term (`our constant Sym is export`)
                    // is recorded under its term key (`\Sym`), not the bare name.
                    || self.env_key_imported_here(Symbol::intern(&crate::term_names::term_key(
                        name.as_str(),
                    )))
                    || self.package_granted_here(name.as_str())
                    // A type an open block's `use` binds in its pad
                    // (ADR-8751): the import writes no env alias for it. A
                    // top-level routine the block calls does not see it.
                    || (self.module.open_block_binds_import(name)
                        && !self.env.frame_hides_unit_name(name))
            }
        }
    }


    /// Whether the bare name `name` is a module's own declaration that is not
    /// merged where the code is running -- and so must not resolve here
    /// (ADR-11136). A type nested in the running class or package that shares
    /// the spelling (`grammar Actions` inside `class Cro::Uri::HTTP`) is what
    /// the name means here, whatever another module published under it.
    // Cost: as `bare_name_visible_here`, plus a nested-type probe for a name
    // that is hidden.
    pub(crate) fn module_name_hidden_here(&self, name: &str) -> bool {
        if self
            .module
            .world.module_visibility.read()
            .module_name_providers
            .is_empty()
        {
            return false;
        }
        let Some(sym) = Symbol::lookup(name) else {
            return false;
        };
        // A type the CURRENT package declares under the same short name is
        // what the bareword means there, whatever module merely shares the
        // spelling: inside `unit module TAP`, `Test` is `TAP::Test`, even in a
        // program that also ran `use Test`.
        !self.bare_name_visible_here(sym)
            && self.resolve_suppressed_type(name).is_none()
            && self.resolve_type_in_current_package(name).is_none()
            // The running package itself, or one enclosing it: inside
            // `unit module Foo`, `Foo` is the module however it was loaded
            // (a `require` merges nothing).
            && !crate::qualified::package_ancestors(self.current_package_sym()).any(|p| p == sym)
            // A `constant` the running package declared in its own file scope
            // is what the bareword means there, even when a package-less
            // module published a same-named one (`unit module A` and a plain
            // `constant X` module both declaring `TRIM-BEFORE`).
            && {
                let key = crate::term_names::term_key(name);
                let pkg = self.current_package_sym();
                (pkg.as_str().is_empty() || crate::qualified::is_global_package(pkg))
                    || (self.module_scope_lexical(&key).is_none()
                    // During its load, a module's own constant is live but has
                    // not yet entered module_scope_lexicals. Its owner-keyed
                    // declaration marker distinguishes it from a caller term.
                    && !(self.toplevel_constant_marker(&key) && self.term_value(name).is_some())
                    && self
                        .package_chain_var_fallback(crate::symbol::Symbol::intern(&key))
                        .is_none()
                    && !self.has_our_var(&key))
            }
            // `GLOBAL::<Name> := Name` publishes the type to every scope.
            // Last: it builds GLOBAL's stash.
            // `name` is sigil-less: only a type or term entry answers.
            && Self::stash_lookup_term(&self.package_stash_value_ref_for_type("GLOBAL"), name)
                .is_none()
    }

    /// Whether a block-level merge live here granted the package `top`
    /// (`package_granting_modules`) -- the block-scoped half of #7797's
    /// qualified gate, whose unit-wide half is `compunit_visible_packages`.
    // Cost: O(m), m = modules that granted `top`.
    pub(crate) fn package_merged_here(&self, top: &str) -> bool {
        self.module
            .world.module_visibility.read()
            .package_granting_modules
            .get(top)
            .is_some_and(|modules| {
                modules
                    .iter()
                    .any(|&module| self.env.contains_key_sym(MetaNs::ModuleMerge.key(module)))
            })
    }
}

/// The package-scope names a package-less module declares at its own top
/// level -- classes and grammars (not `my class`), roles, `package`/`module`
/// blocks, enums, subsets and `our` constants -- in source order. This is
/// the AST half, recorded with a precompiled unit (ADR-12026 §2.1);
/// [`crate::runtime::Interpreter::unknown_scope_names`] keeps those nothing in scope already
/// answers to, so attributing them to the module never hides a name the
/// loading program declared itself. Both run before the module body.
// Cost: O(n) over the unit's top-level statements.
pub(crate) fn module_scope_name_candidates(stmts: &[crate::ast::Stmt]) -> Vec<ScopeNameCandidate> {
    use crate::ast::Stmt;
    let mut names: Vec<ScopeNameCandidate> = Vec::new();
    for stmt in crate::ast::scope_members(stmts) {
        // An `our` enum's keys are bare package-scope names of the module
        // too (`enum Settings <SA SB>` -> `SA`), whatever the enum's own
        // spelling: `enum Pkg::LC <New Sto>` is qualified, its keys are
        // not. A `my enum` stays lexical to the module.
        if let Stmt::EnumDecl {
            variants,
            is_my: false,
            ..
        } = stmt
        {
            for (key, _) in variants {
                if key.is_empty() || crate::qualified::is_qualified_str(key) {
                    continue;
                }
                names.push(ScopeNameCandidate {
                    name: Symbol::intern(key),
                    enum_key: true,
                });
            }
        }
        let name = match stmt {
            // Only an `our` constant (the `constant` default) is part of the
            // merge; a `my constant` is lexical to the module.
            Stmt::VarDecl {
                name,
                custom_traits,
                constant,
                is_our,
                marks,
                ..
            } if constant.is_some()
                && (*is_our || marks.in_package_too)
                && name.starts_with(|c: char| c.is_alphabetic() || c == '_') =>
            {
                Symbol::intern(name)
            }
            Stmt::Package {
                name,
                is_unit: false,
                ..
            }
            | Stmt::ClassDecl {
                name,
                is_lexical: false,
                is_unit: false,
                ..
            }
            | Stmt::EnumDecl { name, .. }
            | Stmt::SubsetDecl { name, .. } => *name,
            // A `my role` is lexical to the module, like a `my class`: two
            // modules may each declare their own `my role Type` without
            // either becoming the provider of the bare name.
            Stmt::RoleDecl {
                name,
                is_lexical: false,
                ..
            } => *name,
            _ => continue,
        };
        if crate::qualified::is_qualified(name) {
            continue;
        }
        names.push(ScopeNameCandidate {
            name,
            enum_key: false,
        });
    }
    names
}

/// The package-less, non-exported `our sub`s a module declares at its own
/// top level -- the routine half of its GLOBAL merge (ADR-11136). Read
/// from the source rather than from the registry delta, which also holds
/// the `GLOBAL::` import aliases the module's own `use`s installed. An
/// exported one reaches its importers through their import alias, so it
/// is left to that.
// Cost: O(n), n = the unit's top-level statements.
pub(crate) fn module_our_routine_names(stmts: &[crate::ast::Stmt]) -> Vec<Symbol> {
    use crate::ast::Stmt;
    crate::ast::scope_members(stmts)
        .filter_map(|stmt| match stmt {
            Stmt::SubDecl {
                name,
                is_export: false,
                multi: false,
                scope: crate::ast::SubScope::Our,
                ..
            } if !crate::qualified::is_qualified(*name) =>
            {
                Some(*name)
            }
            _ => None,
        })
        .collect()
}

/// The AST half of [`crate::runtime::Interpreter::premerge_top_level_uses`]: the modules the
/// unit's top level unconditionally `use`s or `need`s.
// Cost: O(n), n = the unit's top-level statements.
pub(crate) fn top_level_use_modules(stmts: &[crate::ast::Stmt]) -> Vec<Symbol> {
    use crate::ast::Stmt;
    crate::ast::scope_members(stmts)
        .through_unit_package()
        .filter_map(|stmt| match stmt {
            Stmt::Use {
                module,
                condition: None,
                ..
            }
            | Stmt::Need { module } => Some(Symbol::intern(module)),
            _ => None,
        })
        .collect()
}

impl crate::runtime::module_state::ModuleState {
    /// Attribute the bare names a module's own body just published to it, and
    /// remember the module's compunit. A name already attributed keeps its
    /// owner: a nested load finishes first and claims its own declarations.
    // Cost: O(n), n = names published by the load.
    pub(crate) fn record_module_provenance(
        &mut self,
        module: &str,
        unit: Symbol,
        names: impl IntoIterator<Item = Symbol>,
    ) {
        let module_sym = Symbol::intern(module);
        crate::runtime::cow_table_mut(&mut self.world.module_visibility.write_guard().module_units)
            .insert(module_sym, unit);
        if !self.world.module_visibility.read().loaded_unit_set.contains(&unit) {
            crate::runtime::cow_table_mut(&mut self.world.module_visibility.write_guard().loaded_unit_set)
                .insert(unit);
        }
        let mut names = names.into_iter().peekable();
        if names.peek().is_none() {
            return;
        }
        let mut module_visibility_w = self.world.module_visibility.write_guard();
        let table =
            crate::runtime::cow_table_mut(&mut module_visibility_w.module_name_providers);
        for name in names {
            table.entry(name).or_insert(module_sym);
        }
    }

    /// Remember the lexical types (`Name\0<decl-id>` registry keys) a module's
    /// body declared, under its compunit `unit`.
    // Cost: O(n), n = keys given.
    pub(crate) fn record_unit_lexical_types<'a>(
        &mut self,
        unit: Symbol,
        keys: impl IntoIterator<Item = &'a String>,
    ) {
        for key in keys {
            let Some((bare, site)) = key.split_once('\u{0}') else {
                continue;
            };
            if bare.is_empty() {
                continue;
            }
            if crate::qualified::is_qualified_str(bare) {
                // `my enum Pk::Endian` is a lexical of that whole name.
                // In a `unit module M` its key is `M::Pk::Endian`; the code
                // writes the declared name.
                if !crate::qualified::is_qualified_str(site) {
                    let declared = crate::value::enum_display_name(key)
                        .filter(|name| crate::qualified::is_qualified_str(name));
                    let mut module_visibility_w = self.world.module_visibility.write_guard();
                    crate::runtime::cow_table_mut(&mut module_visibility_w.unit_lexical_types)
                        .insert(
                            (unit, Symbol::intern(declared.as_deref().unwrap_or(bare))),
                            Symbol::intern(key),
                        );
                }
                continue;
            }
            // The head's own storage name: a type nested in a lexical package
            // or class (`Enums\0<id>::Status`) records `Enums\0<id>`, the
            // binding `Enums` had in the module's scope.
            let storage = crate::qualified::segments(Symbol::intern(key))[0];
            let mut module_visibility_w = self.world.module_visibility.write_guard();
            let table = crate::runtime::cow_table_mut(
                &mut module_visibility_w.unit_lexical_types,
            );
            table.insert((unit, Symbol::intern(bare)), storage);
        }
    }

    /// The registry storage name of the lexical type `name` that the compunit
    /// `unit` declared, if it is a loaded module.
    // Cost: O(1).
    pub(crate) fn unit_lexical_type(&self, unit: Symbol, name: Symbol) -> Option<Symbol> {
        self.world.module_visibility.read()
            .unit_lexical_types
            .get(&(unit, name))
            .copied()
    }

    /// A declaration of `name` by some other code than the module it is
    /// attributed to -- the program's own `package Foo { }` after a preloaded
    /// module published a `class Foo` -- makes the name that code's too, so it
    /// is no longer one module's private merge.
    // Cost: O(1) when `name` is unattributed or declared by its own module;
    // otherwise a copy-on-write removal from the provenance table.
    pub(crate) fn release_foreign_provenance(&mut self, name: &str) {
        if self.world.module_visibility.read()
            .module_name_providers
            .is_empty()
        {
            return;
        }
        let Some(sym) = Symbol::lookup(name) else {
            return;
        };
        let Some(&provider) = self.world.module_visibility.read()
            .module_name_providers
            .get(&sym)
        else {
            return;
        };
        let declaring_module = self.module_load_stack
            .last()
            .map(|m| Symbol::intern(m));
        if declaring_module != Some(provider) {
            crate::runtime::cow_table_mut(&mut self.world.module_visibility.write_guard().module_name_providers)
                .remove(&sym);
        }
    }

    /// Record `modules` as merged into `unit` (the live half of
    /// [`Interpreter::premerge_top_level_uses`]).
    // Cost: O(m), m = modules.
    pub(crate) fn premerge_modules(&mut self, unit: Symbol, modules: Vec<Symbol>) {
        if modules.is_empty() {
            return;
        }
        crate::runtime::cow_table_mut(&mut self.world.module_visibility.write_guard().unit_merged_modules)
            .entry(unit)
            .or_default()
            .extend(modules);
    }

    /// [`Interpreter::module_merged_in_anchor_units`] over a chain from
    /// [`Interpreter::merge_anchor_units`].
    // Cost: O(u), u = units in the chain, one table probe each.
    fn module_merged_in_units(&self, units: &[Symbol], module: Symbol) -> bool {
        let visibility = &self.world.module_visibility.read();
        let own_unit = visibility.module_units.get(&module).copied();
        units.iter().any(|&unit| {
            Some(unit) == own_unit
                || visibility
                    .unit_merged_modules
                    .get(&unit)
                    .is_some_and(|merged| merged.contains(&module))
        })
    }

    /// Whether the `use` of an open import scope's block binds `name` in the
    /// block's pad ([`ImportScopeSnapshot::block_bound_keys`]).
    // Cost: O(s), s = open import scopes.
    pub(crate) fn open_block_binds_import(&self, name: Symbol) -> bool {
        self.import_scope_stack
            .iter()
            .any(|scope| scope.block_bound_keys.contains(&name))
    }
}
