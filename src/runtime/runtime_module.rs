use super::*;

#[derive(Clone, Default)]
pub(crate) struct ModuleOwnedTypes {
    pub(crate) declared: HashSet<String>,
    pub(crate) exported: HashSet<String>,
}

impl Interpreter {
    /// Attribute a type declaration to the module whose body is currently
    /// running. Nested module loads push their own name, so the outer module
    /// does not accidentally claim a dependency's declarations.
    pub(crate) fn record_module_owned_type(&mut self, name: &str) {
        self.module.release_foreign_provenance(name);
        let Some(module) = self.module.module_load_stack.last().cloned() else {
            return;
        };
        // A type nested under the loading module's own name is that module's
        // package from its declaration on, not only once the load finishes: the
        // module's own top-level code (a `constant` initialised from it) can
        // run before then, and a sibling `unit module` sharing the first
        // `::`-segment must not make it look foreign (#16506). Later
        // registration after the load uses the same `or_insert`.
        if name.starts_with(&format!("{module}::")) {
            let unit = self.executing_unit_sym_for_module_load();
            crate::runtime::cow_table_mut(
                &mut self.module.world.package_declaring_units.write_guard(),
            )
            .entry(name.to_string())
            .or_insert(unit);
        }
        crate::runtime::cow_table_mut(
            &mut self
                .module
                .world
                .module_visibility
                .write_guard()
                .module_declared_types,
        )
        .insert(name.to_string());
        crate::runtime::cow_table_mut(&mut self.module.world.module_owned_types.write_guard())
            .entry(module)
            .or_default()
            .declared
            .insert(name.to_string());
    }







    /// Save current function/class/proto keys for lexical import scoping.
    pub(crate) fn push_import_scope(&mut self) {
        self.push_import_scope_scoping_classes(true);
    }

    /// The scope the BEGIN-time module preload runs its load inside.
    ///
    /// Same rollback as an import scope for the routine and proto registries —
    /// mutsu's sub hoisting installs every exported routine under `GLOBAL::`
    /// while a module body loads, and those aliases belong to whoever wrote the
    /// `use`, not to the whole file — but the class registry is left alone: a
    /// package the module declares is exactly what the preload hoists the load
    /// in order to publish, and raku installs it into GLOBAL at load time too.
    pub(crate) fn push_preload_scope(&mut self) {
        self.push_import_scope_scoping_classes(false);
    }

    // Cost: O(1) plus one clone of the importer-alias handle.
    fn push_import_scope_scoping_classes(&mut self, scope_classes: bool) {
        let snapshot = {
            crate::runtime::ImportScopeSnapshot {
                import_writes: Vec::new(),
                decl_order_at_open: crate::runtime::resolution::peek_decl_order(),
                shadowed_proto_names: HashSet::new(),
                import_layer: 0,
                merged_modules: Default::default(),
                block_bound_keys: Default::default(),
                imported_routine_aliases: self.module.imported_routine_aliases.clone(),
                own_routine_imports: Default::default(),
                imported_protos: self.module.imported_protos.clone(),
                newline_mode: self.io.newline_mode,
                strict_mode: self.module.strict_mode,
                fatal_mode: self.module.fatal_mode,
                lexical_fatal_mode: self.module.lexical_fatal_mode,
                monkey_typing: self.module.monkey_typing,
                scope_classes,
                unit_env_imports: self.module.unit_env_imports.clone(),
                leave_phasers: Vec::new(),
                block_end: None,
                lexical_sets: Vec::new(),
                region: None,
                routine_depth: self.routine_stack().len(),
                unit: self.executing_unit_sym_for_module_load(),
                importer_type_aliases: (
                    self.import_target_package_for_load(),
                    std::sync::Arc::clone(&self.types.package_type_aliases),
                ),
            }
        };
        self.module.import_scope_stack.push(snapshot);
    }

    /// The package a module load or import running now imports into: the
    /// explicit import target, else the module whose body is loading, else
    /// the current package. Its `package_type_aliases` entry is where an
    /// import records the exported types' short names.
    // Cost: O(|package|), one clone.
    pub(crate) fn import_target_package_for_load(&self) -> String {
        self.module
            .import_target_package
            .clone()
            .or_else(|| self.module.unit_module_loading_stack.last().cloned())
            .unwrap_or_else(|| self.current_package())
    }



    /// Record the unit-level facts of an imported `env` name (`key`): the
    /// `&name` the lexical import capture sees and the unit's import table
    /// the pseudo-stash and the bare-name gates read.
    pub(crate) fn note_import_env_key(&mut self, key: Symbol) {
        self.note_lexical_import_env_key(key);
        self.note_unit_env_import(key);
    }

    /// The import layer an import running now binds into: the innermost open
    /// import scope's, when it belongs to the importing compunit. Only that
    /// compunit's own scope owns an import (see [`crate::runtime::runtime_module::importing_scope_mut`]).
    // Cost: O(1).
    pub(super) fn importing_layer(&self) -> Option<u32> {
        let unit = self.executing_unit_sym_for_module_load();
        self.module
            .import_scope_stack
            .last()
            .filter(|top| top.unit == unit && top.import_layer != 0)
            .map(|top| top.import_layer)
    }

    /// Bind `key` as an imported alias: in the import layer of the open
    /// import scope that owns the import, else (a top-level `use`, a BEGIN
    /// preload, a block with no `use` of its own) in the `env` itself, where
    /// it is meant to persist. An import over a name an enclosing scope
    /// bound shadows it, and the scope's exit takes the layer away
    /// (`use M :t; { use M } t` still sees the outer `t`).
    // Cost: O(d), d = env chain depth, plus a copy-on-write of the shared tiers above the layer.
    pub(crate) fn import_env_insert(&mut self, key: &str, value: Value) {
        let sym = Symbol::intern(key);
        self.note_imported_core_type_name(key, &value);
        self.note_import_env_key(sym);
        if let Some(id) = self.importing_layer()
            && self.env.insert_import_sym(id, sym, value.clone())
        {
            return;
        }
        self.env.insert_sym(sym, value);
    }

    /// Bind `key` in the innermost open import scope's layer, with no import
    /// bookkeeping (a lexical stub rather than an import), or in the `env`
    /// itself when no scope owns one.
    // Cost: as `import_env_insert`.
    pub(crate) fn bind_in_open_import_layer(&mut self, key: &str, value: Value) {
        let sym = Symbol::intern(key);
        if let Some(top) = self.module.import_scope_stack.last()
            && top.scope_classes
            && top.import_layer != 0
            && self
                .env
                .insert_import_sym(top.import_layer, sym, value.clone())
        {
            return;
        }
        self.env.insert_sym(sym, value);
    }

    /// Record a routine name imported into `package`. A later local
    /// declaration may replace this alias, while another declaration after
    /// that replacement remains a genuine redeclaration.
    pub(crate) fn record_imported_routine_alias(&mut self, package: &str, name: &str) {
        self.note_lexical_import_routine(package, name);
        let alias = Symbol::intern(crate::qualified::qualified_text(package, name).as_str());
        let importer = self.executing_unit_sym_for_module_load();
        if let Some(top) = importing_scope_mut(&mut self.module.import_scope_stack, importer)
        {
            std::sync::Arc::make_mut(&mut top.own_routine_imports).insert(alias);
        }
        std::sync::Arc::make_mut(&mut self.module.imported_routine_aliases).insert(alias);
        // The body of a `module K { use M }` sees what it imports; `K` has no
        // such member. One that `K` declares itself stays its member.
        if Symbol::intern(package) != crate::symbol::wk::global_package()
            && !self.types.routines().functions.contains_key_or_pending(alias)
        {
            crate::runtime::cow_table_mut(&mut self.module.module_body_import_aliases)
                .insert(alias);
        }
    }


    /// Whether `name` is an imported routine alias of any package a bare name
    /// resolves through here (`bare_name_packages_syms`).
    // Cost: O(p), p = enclosing packages; O(1) when nothing was imported.
    pub(crate) fn imported_routine_alias_in_scope(&self, name: &str) -> bool {
        if self.module.imported_routine_aliases.is_empty() {
            return false;
        }
        let name_sym = Symbol::intern(name);
        self.bare_name_packages_syms().iter().any(|&package| {
            self.module
                .imported_routine_aliases
                .contains(&crate::qualified::qualified(package, name_sym))
        })
    }




    /// Run `body` (a role's deferred-body `use`/`need` statement) and persist
    /// any package-qualified function keys it installed into
    /// `module_registered_functions`, exactly as a genuine module's own
    /// top-level declarations are tracked.
    ///
    /// A role's own `use` statement runs exactly once, memoized by role
    /// composition (`Registry::composed_role_bodies`) — semantically it is
    /// the role's compunit doing its own one-time import, indistinguishable
    /// from an ordinary module body's `use`. But nothing calls it from a
    /// module-load context: it runs from `run_role_body_for_composition` /
    /// `run_composed_role_deferred_body`, invoked lazily wherever the role
    /// happens to be composed for the first time — often deep inside an
    /// ordinary bare `{ ... }` block several calls down the stack. That block
    /// compiles to `OpCode::BlockScope`, which unconditionally snapshots and
    /// restores the routine registry around its body
    /// (`Interpreter::restore_routine_registry`) — a mechanism completely
    /// separate from the `use`-triggered `ImportScope`
    /// bracket, and blind to the fact that the import it is rolling back was
    /// never lexically scoped to begin with. Without this, the imported
    /// operator/routine was reachable only for the remainder of whichever
    /// block first triggered composition and silently vanished (`Unknown
    /// function`/`Two terms in a row`) the next time the role's own methods
    /// tried to call it from a different call stack (#8646).
    pub(crate) fn run_role_deferred_use_stmt(
        &mut self,
        ops: &[crate::opcode::DeferredBodyOp],
        body: impl FnOnce(&mut Self) -> Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        // The caller has already set `current_package` to the role/class this
        // `use`/`need` statement belongs to (`type_owner`/`base_role_name`).
        let owner_sym = self.current_package_sym();
        let before: HashSet<Symbol> = self.types.routines().functions.keys_materialized().copied().collect();
        let bound: Vec<Symbol> = ops
            .iter()
            .flat_map(|op| crate::ast::scope_members(std::slice::from_ref(&op.raw)))
            .filter_map(|stmt| match stmt {
                crate::ast::Stmt::VarDecl { name, marks, .. } if marks.imported_from.is_some() && !marks.imported_by_hook =>
                {
                    Some(match marks.sigilless_decl {
                        true => crate::runtime::term_names::term_key_sym(Symbol::intern(name)),
                        false => Symbol::intern(name),
                    })
                }
                _ => None,
            })
            .collect();
        let importer = self.executing_unit_sym_for_module_load();
        let outer = self.module.role_body_bound_imports.replace((importer, bound));
        let result = body(self);
        self.module.role_body_bound_imports = outer;
        let new_keys: Vec<Symbol> = self
            .types.routines()
            .functions
            .keys_materialized()
            .filter(|k| !before.contains(*k))
            .filter(|k| {
                let s = k.resolve();
                crate::qualified::is_qualified_str(&s) && !s.starts_with("GLOBAL::")
            })
            .copied()
            .collect();
        if !new_keys.is_empty() {
            let mut module_registered_functions_w =
                self.module.world.module_registered_functions.write_guard();
            let table = crate::runtime::cow_table_mut(&mut module_registered_functions_w);
            for key in new_keys {
                table.insert(key);
            }
            crate::runtime::cow_table_mut(
                &mut self
                    .module
                    .world
                    .packages_with_deferred_use_imports
                    .write_guard(),
            )
            .insert(owner_sym);
        }
        result
    }


    /// Record a routine-registry write an import is about to make, with the
    /// value it replaces, on the innermost open import scope when it is the
    /// importing unit's own. A top-level import persists, and so does one a
    /// module makes for itself while it loads inside the block: the module
    /// stays loaded (`importing_scope_mut`).
    // Cost: O(1) amortized.
    pub(crate) fn log_import_write(&mut self, write: crate::runtime::ImportWrite) {
        let importer = self.executing_unit_sym_for_module_load();
        if let Some(scope) =
            importing_scope_mut(&mut self.module.import_scope_stack, importer)
        {
            scope.import_writes.push(write);
        }
    }

    /// Put back what `writes` replaced, newest first. Returns the function
    /// keys whose presence changed.
    // Cost: O(w), w = writes.
    fn undo_import_writes(&mut self, writes: Vec<crate::runtime::ImportWrite>) -> Vec<Symbol> {
        use crate::runtime::ImportWrite;
        let mut changed = Vec::new();
        for write in writes.into_iter().rev() {
            match write {
                ImportWrite::Function(key, prior) => {
                    let mut registry = self.types.routines_mut();
                    let functions = registry.functions_mut();
                    match prior {
                        Some(def) => {
                            functions.insert(key, def);
                        }
                        None => {
                            functions.remove(&key);
                        }
                    }
                    changed.push(key);
                }
                ImportWrite::Proto(key, prior) => {
                    let mut registry = self.types.routines_mut();
                    let protos = registry.proto_functions_mut();
                    match prior {
                        Some(def) => {
                            protos.insert(key, def);
                        }
                        None => {
                            protos.remove(&key);
                        }
                    }
                }
                ImportWrite::ProtoSub(name, was_present) => {
                    let mut registry = self.types.routines_mut();
                    if was_present {
                        registry.proto_subs_insert(name);
                    } else {
                        registry.proto_subs_retain(|key| key != name.as_str());
                    }
                }
                ImportWrite::FamilyGrant(name, unit, importer) => {
                    self.module.revoke_scoped_family_import(name, unit, importer);
                }
                ImportWrite::TokenDefs(key, prior) => {
                    let mut registry = self.types.routines_mut();
                    let tokens = std::sync::Arc::make_mut(&mut registry.token_defs);
                    match prior {
                        Some(defs) => {
                            tokens.insert(key, defs);
                        }
                        None => {
                            tokens.remove(&key);
                        }
                    }
                    drop(registry);
                    crate::runtime::regex_parse::TOKEN_DEFS_GEN
                        .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                    crate::runtime::token_scope_stamps::note_unscoped_change();
                }
            }
        }
        changed
    }

    // Cost: O(1) when the scope's block imported no `GLOBAL::MAIN` candidate
    // (the foreign-`MAIN` check is memoised per routine-table version), else
    // O(k), k = interned `GLOBAL::MAIN/...` names, plus O(w), w = registry
    // writes the scope's registry-path imports logged. The routine tables are
    // not rolled back wholesale: a routine an import binds lives in the block's
    // lexical import set (ADR-8751), and only the writes of an import that
    // keeps the registry are undone. A class an import registered is the
    // module's own. Rakudo: O(1) -- see #22227.
    pub(crate) fn pop_import_scope(&mut self) {
        if let Some(snapshot) = self.module.import_scope_stack.pop() {
            let crate::runtime::ImportScopeSnapshot {
                import_writes,
                decl_order_at_open: _,
                shadowed_proto_names: _,
                import_layer: _,
                merged_modules: _,
                block_bound_keys: _,
                unit_env_imports,
                imported_routine_aliases,
                own_routine_imports: _,
                imported_protos,
                newline_mode,
                strict_mode,
                fatal_mode,
                lexical_fatal_mode,
                monkey_typing,
                scope_classes: _,
                leave_phasers: _,
                block_end: _,
                lexical_sets: _,
                region: _,
                routine_depth: _,
                unit: _,
                importer_type_aliases,
            } = snapshot;
            self.types.restore_importer_type_aliases(importer_type_aliases);
            // A `GLOBAL::MAIN` candidate a module declared is lexical to the
            // import scope that loaded the module, even when a parse-time
            // `use` registered it before the scope opened: only the program's
            // own `MAIN` stays.
            let program_path = self.io.program_path_sym;
            let mut changed_keys = self.undo_import_writes(import_writes);
            changed_keys.extend(self.drop_foreign_global_main_candidates(program_path));
            changed_keys.extend(self.types.drop_foreign_global_main_proto(program_path));
            self.io.newline_mode = newline_mode;
            self.module.strict_mode = strict_mode;
            self.module.fatal_mode = fatal_mode;
            self.module.lexical_fatal_mode = lexical_fatal_mode;
            self.module.monkey_typing = monkey_typing;
            self.module.imported_routine_aliases = imported_routine_aliases;
            self.module.imported_protos = imported_protos;
            self.module.unit_env_imports = unit_env_imports;
            // Dropping a foreign `MAIN` candidate must invalidate the name-keyed
            // function-resolution caches, base names only.
            if !changed_keys.is_empty() {
                self.invalidate_fn_resolution_changing_keys(changed_keys);
            }
        }
    }


    pub fn use_module(&mut self, module: &str) -> Result<(), RuntimeError> {
        self.use_module_with_tags(module, &[])
    }

    /// Split `Name:auth<zef:foo>:ver<0.0.20+>` into the bare module name and
    /// its distribution selectors. The parser only appends the dist adverbs
    /// (`ver`/`auth`/`api`) in this literal angle form, so the split is
    /// unambiguous: a `::`-qualified name never contains a lone `:`.
    ///
    /// `:v<…>` is Raku's short spelling of `:ver<…>` and normalizes to it. The
    /// two never collide: the trailing `<` makes `:v<` and `:ver<` distinct
    /// patterns.
    pub(crate) fn split_dist_selectors(module: &str) -> (&str, Vec<(String, String)>) {
        let mut selectors = Vec::new();
        let mut bare_end = module.len();
        for (key, canonical) in [
            ("ver", "ver"),
            ("v", "ver"),
            ("auth", "auth"),
            ("api", "api"),
        ] {
            let pat = format!(":{}<", key);
            if let Some(pos) = module.find(&pat) {
                bare_end = bare_end.min(pos);
                let after = &module[pos + pat.len()..];
                if let Some(end) = after.find('>') {
                    selectors.push((canonical.to_string(), after[..end].to_string()));
                }
            }
        }
        (&module[..bare_end], selectors)
    }

    /// Load a module the way `use` does — registering its exports, package
    /// globals and types — but *without* importing anything into the current
    /// lexical scope.
    ///
    /// This is the BEGIN-time half of `use` (see
    /// [`crate::opcode::OpCode::PreloadModule`]): Raku loads every `use`d
    /// compunit before the importing unit's mainline runs, so its packages are
    /// visible everywhere, while the import itself stays lexical to the scope
    /// holding the `use`. `need_module` is not a substitute — it skips the
    /// `use`-only work (export-hook re-runs, the import itself).
    pub(crate) fn preload_module(&mut self, module: &str) -> Result<(), RuntimeError> {
        self.use_module_with_tags_scoped(module, &[], false)
    }

    pub fn use_module_with_tags(
        &mut self,
        module: &str,
        tags: &[String],
    ) -> Result<(), RuntimeError> {
        self.use_module_with_tags_scoped(module, tags, true)
    }

    /// `import`: whether the module's exports are installed into the current
    /// lexical scope. False only for the BEGIN-time preload above.
    fn use_module_with_tags_scoped(
        &mut self,
        module: &str,
        tags: &[String],
        import: bool,
    ) -> Result<(), RuntimeError> {
        // The parser rides dist selectors on the module name
        // (`JSON::Class:auth<zef:jonathanstowe>:api<1.0>`). Split them off here
        // so every registry/loaded_modules key below uses the bare name, and
        // only distribution resolution sees the constraints. Save/restore
        // around the load: a transitive `use` inside the module body must
        // resolve with ITS OWN (usually absent) selectors, not the outer ones.
        let (module, dist_selectors) = Self::split_dist_selectors(module);
        // Another thread loading the same module finishes first, and this
        // `use` then takes the already-loaded path (ADR-17216).
        let _claim = self.claim_module_load(module);
        let saved = std::mem::replace(&mut self.module.pending_dist_selectors, dist_selectors);
        // `$*REPO`'s chain is asked first, even for a module loaded already:
        // a user repository on it may refuse the module (ADR-20604). The
        // compile-time loader asked it for this statement already.
        if let Err(err) = self.consult_repo_chain_once(module) {
            self.module.pending_dist_selectors = saved;
            return Err(err);
        }
        // A unit a user repository built over a stash has no registry
        // entries to import: its exports are its export package's (#21291).
        if import && self.import_stash_unit_exports(module, tags) {
            self.module.pending_dist_selectors = saved;
            return Ok(());
        }
        // `suppress_exports` is set for the whole duration of an enclosing
        // `CompUnit::Repository.need` load (see `load_module_from_path`), so
        // its own compunit's `is export` subs never get registered as
        // importable. But an explicit `use` nested inside that compunit's
        // body (e.g. a needed `CT.rakumod` that itself says `use Test;`) must
        // still register and import Test's exports normally -- otherwise CT's own methods can
        // never resolve `diag` via `module_imported_lexical_names`, even
        // though CT's own mainline genuinely imported it (#7805). `use`
        // always wants ordinary export semantics regardless of an ambient
        // `need`, so suspend the flag for exactly this nested load.
        let saved_suppress_exports = std::mem::replace(&mut self.module.suppress_exports, false);
        let saved_no_import = std::mem::replace(&mut self.module.loading_without_import, false);
        // A module never sees its importer's parse-time imports (ADR-17558
        // §7.19).
        let result = self.with_parse_time_imports_hidden(|interp| {
            interp.use_module_with_tags_inner(module, tags, import)
        });
        self.module.loading_without_import = saved_no_import;
        self.module.suppress_exports = saved_suppress_exports;
        self.module.pending_dist_selectors = saved;
        // `load_module` consumes `pending_use_export_args`; clear any residue
        // here so a native/pragma/already-loaded path (which never reaches
        // `load_module`) cannot leak this `use`'s args into a later one.
        self.module.pending_use_export_args = None;
        result
    }

    fn use_module_with_tags_inner(
        &mut self,
        module: &str,
        tags: &[String],
        import: bool,
    ) -> Result<(), RuntimeError> {
        // With positional arguments, the EXPORT hook supplies the imports
        // alongside MANDATORY and any explicit tags. An empty tag list
        // otherwise selects DEFAULT, even though no default was requested.
        let mandatory_only = import
            && tags.is_empty()
            && self
                .module
                .pending_use_export_args
                .as_ref()
                .is_some_and(|args| args.iter().any(|value| !value.is_string_pair_value()));
        let mandatory = mandatory_only.then(|| ["MANDATORY".to_string()]);
        let tags = mandatory.as_ref().map_or(tags, |tags| tags.as_slice());
        if self.module.world.loaded_modules.read().contains(module) {
            self.note_module_merged(module);
            if module == "strict" {
                self.module.strict_mode = true;
                self.mark_strict_pragma(true);
            } else if module == "fatal" {
                self.module.fatal_mode = true;
                self.module.lexical_fatal_mode = true;
            } else if module == "MONKEY-TYPING" || module == "MONKEY" {
                self.module.monkey_typing = true;
            }
            // The module stays loaded, so this `use` is a no-op — but a scope
            // that restored `env` wholesale since the load (a sub call around a
            // `require`, a block, an `EVAL`) may have taken its `our` globals
            // with it. Put them back, or this no-op leaves the caller unable to
            // reach a symbol the module really does define.
            self.reinstate_module_package_globals(module);
            // Propagate package declarations from the already-loaded module
            // into the current chain so that chain_has_package_decl checks
            // correctly detect namespace contributions from transitive deps.
            if let Some(pkgs) = self
                .module
                .world
                .module_packages
                .read()
                .get(module)
                .cloned()
            {
                crate::runtime::cow_table_mut(&mut self.module.chain_declared_packages)
                    .extend(pkgs);
            }
            // Its types are part of what the loading module's load makes
            // visible, as they were when its first load registered them.
            if !self.module.module_load_stack.is_empty()
                && let Some(types) = self
                    .module
                    .world
                    .module_registered_types
                    .read()
                    .get(module)
                    .filter(|types| !types.is_empty())
                    .cloned()
            {
                crate::runtime::cow_table_mut(&mut self.module.chain_reused_types).extend(types);
            }
            // When a module that declares a class/role matching its own name
            // is directly `use`d at the top level, un-hide it and its related
            // classes from the package stash. This handles the case where the
            // module was first loaded transitively by a non-contributing module.
            if self.module.module_load_stack.is_empty()
                && crate::qualified::is_qualified_str(module)
            {
                let is_contributor = {
                    let registry = self.types.registry();
                    registry.classes.contains_key(module) || registry.roles.contains_key(module)
                };
                if is_contributor {
                    crate::runtime::cow_table_mut(&mut self.types.package_stash_hidden)
                        .remove(module);
                }
            }
            let importer_package = self.import_target_package_for_load();
            self.copy_published_outer_packages(module, &importer_package);
            // #7797: same gap as the aliasing copy just above, for package-
            // qualified-name visibility instead of bare short-name aliasing.
            self.replay_module_visibility_grant(module);
            // A module with a `sub EXPORT` runs it on every import — its map
            // may depend on the `use` arguments (the Slangify pattern) — even
            // though the module body itself is not re-run.
            if !import {
                return Ok(());
            }
            // A re-`use` of an already-loaded module skips `load_module_inner`,
            // so give this importer the bare names of the types the `use`'s
            // tags select here (#19906) -- e.g. `DBDish::Pg`'s own `use
            // DBDish::Pg::Native;` must see `PGconn` bare even though
            // `DBDish::Pg::ErrorHandling` loaded it first.
            let alias_tags = if self.module.module_export_defs.contains_key(module) {
                export_hook_ordinary_tags(tags)
            } else {
                tags.to_vec()
            };
            self.import_exported_type_aliases(module, &alias_tags);
            self.rerun_module_export(module)?;
            // A module-defined EXPORT receives the positional use arguments
            // itself (`use JSON::Fast <immutable !pretty>`); its returned map
            // is combined with the ordinary `is export` declarations the
            // colonpair tags select (see `export_hook_ordinary_tags`).
            if self.module.module_export_defs.contains_key(module) {
                let ordinary_tags = export_hook_ordinary_tags(tags);
                return match self.import_module(module, &ordinary_tags) {
                    Ok(()) => Ok(()),
                    Err(err) if err.message.starts_with("No exports found for module:") => Ok(()),
                    Err(err) => Err(err),
                };
            }
            return match self.import_module(module, tags) {
                Ok(()) => Ok(()),
                Err(err) if err.message.starts_with("No exports found for module:") => Ok(()),
                Err(err) => Err(err),
            };
        }
        if self.module.module_load_stack.iter().any(|m| m == module) {
            let mut chain = self.module.module_load_stack.clone();
            chain.push(module.to_string());
            return Err(RuntimeError::new(format!(
                "circular module dependency detected: {}",
                chain.join(" -> ")
            )));
        }
        // At the top level (no modules currently loading), save and clear
        // the chain-scoped package declarations so each top-level `use` gets
        // a fresh chain. Nested uses inherit the parent's chain.
        let is_top_level_use = self.module.module_load_stack.is_empty();
        let saved_chain_pkgs = if is_top_level_use {
            std::mem::take(&mut self.module.chain_declared_packages)
        } else {
            Default::default()
        };
        self.module.module_load_stack.push(module.to_string());
        let outer_reused_types = std::mem::take(&mut self.module.chain_reused_types);
        // Copies of the type tables (reference-count bumps) to diff against
        // after the load; copying their names cost ~1,000 `String`s per `use`.
        let class_snapshot = self.types.registry().classes.clone();
        let role_snapshot = self.types.registry().roles.clone();
        let enum_snapshot = self.types.registry().enum_types.clone();
        let subset_snapshot = self.types.registry().subsets.clone();
        let env_snapshot: rustc_hash::FxHashSet<Symbol> = self.env.keys().copied().collect();
        let package_symbols_before = self.module.module_toplevel.package_symbols.clone();
        let func_keys_before: rustc_hash::FxHashSet<Symbol> =
            self.types.routines().functions.keys_materialized().copied().collect();
        let proto_keys_before = std::sync::Arc::clone(&self.types.routines().proto_functions);

        // `Test` and `NativeCall` load rakudo's own `.rakumod` (#7566, #11203),
        // which run their own `is export` declarations.
        let result = if matches!(
            module,
            "strict"
                    | "warnings"
                    | "MONKEY-SEE-NO-EVAL"
                    | "MONKEY-TYPING"
                    // `use MONKEY-GUTS` only lifts the ban on `nqp::` ops in
                    // user code, which mutsu does not enforce; recognizing it is
                    // enough. It is a core pragma (roast's Test::Util uses it),
                    // and failing the `use` aborted the rest of that module's
                    // mainline — every declaration after it silently vanished.
                    | "MONKEY-GUTS"
                    | "nqp"
                    | "MONKEY"
                    | "newline"
                    | "soft"
                    // `use worries`: a parse-time warning toggle (see the parser).
                    | "worries"
                    // `use trace`: the parser emits `Stmt::Trace` hooks; nothing
                    // is left to do when the `use` itself runs.
                    | "trace"
                    | "fatal"
                    | "oo"
                    | "class"
        ) {
            // Track MONKEY-TYPING pragma
            if module == "MONKEY-TYPING" || module == "MONKEY" {
                self.module.monkey_typing = true;
            }
            if module == "MONKEY-SEE-NO-EVAL" || module == "MONKEY" {
                self.set_monkey_see_no_eval(true);
            }
            Ok(())
        } else if module.starts_with("Test::") && !self.module.require_propagates_missing_module {
            // Load Test:: submodules from source as regular modules.
            // Parse errors should propagate like other `use` failures.
            // Missing helper modules remain non-fatal for compatibility —
            // except under `require`, whose whole contract is that a missing
            // module is a catchable X::CompUnit::UnsatisfiedDependency
            // (HTTP::UserAgent's `t/001-meta` skips itself that way).
            match self.load_module(module) {
                Ok(()) => Ok(()),
                Err(err) if err.is_unsatisfied_dependency() => {
                    // Still non-fatal (real raku hard-errors here, but mutsu
                    // deliberately tolerates a missing Test::* helper for
                    // compatibility — see the comment above), but a fully
                    // silent no-op can mask a genuinely missing dependency
                    // (a typo, not a deliberately-unvendored helper) behind
                    // a test file that quietly runs zero assertions. A
                    // stderr note at least leaves a trace in a CI log.
                    self.write_warn_to_stderr(&format!(
                        "WARNING: could not find module {module} to use, ignoring"
                    ));
                    Ok(())
                }
                Err(err) => Err(err),
            }
        } else {
            self.load_module(module)
        };

        self.module.module_load_stack.pop();
        // The types its load reached through already-loaded modules, merged
        // back so that the module loading it reached them too.
        let reused_types = std::mem::replace(&mut self.module.chain_reused_types, outer_reused_types);
        if !reused_types.is_empty() {
            crate::runtime::cow_table_mut(&mut self.module.chain_reused_types)
                .extend(reused_types.iter().cloned());
        }
        if result.is_ok() {
            let module_short = if let Some((_, short)) =
                crate::qualified::split_qualified(crate::qualified::known_symbol(module))
                    .map(|(head, tail)| (head.as_str(), tail.as_str()))
            {
                short
            } else {
                module
            };
            let class_names: Vec<String> = self
                .types.registry()
                .classes
                .keys_added_since(&class_snapshot)
                .cloned()
                .collect();
            for class_name in &class_names {
                let class_short =
                    crate::qualified::last_segment(crate::qualified::known_symbol(class_name))
                        .as_str();
                if class_short != module_short {
                    crate::runtime::cow_table_mut(
                        &mut self.module.world.need_hidden_classes.write_guard(),
                    )
                    .insert(class_name.clone());
                    crate::runtime::cow_table_mut(
                        &mut self.module.world.need_hidden_classes.write_guard(),
                    )
                    .insert(class_short.to_string());
                }
            }
            // A module's top-level package-qualified symbols live off the env
            // (ADR-0084 §2 group 2), so the new ones are scanned alongside.
            let new_package_symbols = self
                .module
                .module_toplevel
                .package_symbols
                .keys()
                .filter(|k| !package_symbols_before.contains_key(*k));
            for key in self.env.keys().chain(new_package_symbols) {
                if env_snapshot.contains(key) {
                    continue;
                }
                if key.starts_with("$")
                    || key.starts_with("@")
                    || key.starts_with("%")
                    || key.starts_with("&")
                {
                    continue;
                }
                let key_s = key.resolve();
                let key_short = crate::qualified::last_segment(*key).as_str();
                if !key_short
                    .chars()
                    .next()
                    .is_some_and(|c| c.is_ascii_uppercase())
                {
                    continue;
                }
                if key_short != module_short {
                    crate::runtime::cow_table_mut(
                        &mut self.module.world.need_hidden_classes.write_guard(),
                    )
                    .insert(key_s.clone());
                    crate::runtime::cow_table_mut(
                        &mut self.module.world.need_hidden_classes.write_guard(),
                    )
                    .insert(key_short.to_string());
                }
            }
            // Determine if new classes/roles from this module should be
            // hidden from the parent namespace's package stash. This prevents
            // transitive dependencies from leaking into namespace stash lookups
            // (e.g. `Example2::.keys` should not show classes loaded only as
            // transitive deps of a module that doesn't contribute to the namespace).
            //
            // A module "contributes" to namespace X if either:
            //   (a) it registered a class/role matching its own FQ name (e.g.
            //       `use Example2::F` and `class Example2::F` was registered), or
            //   (b) its dependency chain includes a `package X {}` declaration
            //       (tracked in `chain_declared_packages` which is scoped to this load).
            // If neither condition holds, new classes/roles are hidden from X's stash.
            if let Some((namespace, _)) =
                crate::qualified::split_qualified(crate::qualified::known_symbol(module))
                    .map(|(head, tail)| (head.as_str(), tail.as_str()))
            {
                let module_declares_own_class = {
                    let registry = self.types.registry();
                    registry.classes.contains_key(module) || registry.roles.contains_key(module)
                };
                let chain_has_package_decl =
                    self.module.chain_declared_packages.contains(namespace);
                if !module_declares_own_class && !chain_has_package_decl {
                    // Hide newly registered classes/roles from the namespace
                    // stash -- except the ones this module's own file declares
                    // (`class Foo::p {}` inside `Foo::Tags`): those are its
                    // direct contribution to the namespace, only a dependency's
                    // are transitive.
                    let transitive = |name: &String| {
                        self.module
                            .world
                            .module_registered_types
                            .read()
                            .iter()
                            .any(|(m, types)| m != module && types.contains(name))
                    };
                    let hide: Vec<String> = {
                        let registry = self.types.registry();
                        registry
                            .classes
                            .keys_added_since(&class_snapshot)
                            .chain(
                                registry
                                    .roles
                                    .keys()
                                    .filter(|n| !role_snapshot.contains_key(n.as_str())),
                            )
                            .filter(|n| {
                                n.starts_with(namespace)
                                    && n.get(namespace.len()..namespace.len() + 2) == Some("::")
                                    && transitive(n)
                            })
                            .cloned()
                            .collect()
                    };
                    for name in hide {
                        crate::runtime::cow_table_mut(&mut self.types.package_stash_hidden)
                            .insert(name);
                    }
                }
            }
            let registered: HashSet<String> = {
                let registry = self.types.registry();
                registry
                    .classes
                    .keys_added_since(&class_snapshot)
                    .chain(
                        registry
                            .roles
                            .keys()
                            .filter(|n| !role_snapshot.contains_key(n.as_str())),
                    )
                    .chain(
                        registry
                            .enum_types
                            .keys()
                            .filter(|n| !enum_snapshot.contains_key(n.as_str())),
                    )
                    .chain(
                        registry
                            .subsets
                            .keys()
                            .filter(|n| !subset_snapshot.contains_key(n.as_str())),
                    )
                    .cloned()
                    .chain(reused_types.iter().cloned())
                    .collect()
            };
            crate::runtime::cow_table_mut(
                &mut self.module.world.module_registered_types.write_guard(),
            )
            .insert(module.to_string(), registered);
            // Record which packages were declared during this module's chain
            // so they can be propagated when the module is re-used.
            if !self.module.chain_declared_packages.is_empty() {
                let chain = (*self.module.chain_declared_packages).clone();
                crate::runtime::cow_table_mut(&mut self.module.world.module_packages.write_guard())
                    .insert(module.to_string(), chain);
            }
            // Restore the chain-scoped package declarations (top-level only)
            if is_top_level_use {
                self.module.chain_declared_packages = saved_chain_pkgs;
            }

            if module == "strict" {
                self.module.strict_mode = true;
                self.mark_strict_pragma(true);
            } else if module == "fatal" {
                self.module.fatal_mode = true;
                self.module.lexical_fatal_mode = true;
            }
            // Remove GLOBAL:: function aliases for non-DEFAULT/non-MANDATORY
            // exports that were created by sub hoisting during module loading.
            // The hoisting registers ALL exported subs under GLOBAL:: before
            // export tag filtering can occur. We use the exported_subs table
            // to identify which functions should NOT be globally accessible.
            let requested_tags: HashSet<String> = if tags.is_empty() {
                ["DEFAULT".to_string()].into_iter().collect()
            } else {
                tags.iter().cloned().collect()
            };
            let want_all = requested_tags.contains("ALL");
            // Collect the exports THIS module owns: everything it registered
            // while loading (attributed via `module_owned_exports`) plus any
            // exports registered directly under its package name. Deliberately
            // does NOT consult the blanket `exported_subs["GLOBAL"]`, which also
            // pools exports pulled in by transitive `use`s inside this module
            // (e.g. a nested `use Other :tag`). Those are legitimately imported
            // into the inner module and its methods must still resolve them, so
            // hiding them here would break the inner module.
            let mut owned_exports: rustc_hash::FxHashMap<String, rustc_hash::FxHashSet<String>> =
                self.module
                    .world
                    .module_owned_exports
                    .read()
                    .get(module)
                    .cloned()
                    .unwrap_or_default();
            if let Some(pkg_subs) = self.module.world.exported_subs.read().get(module) {
                for (name, symbol_tags) in pkg_subs {
                    owned_exports
                        .entry(name.clone())
                        .or_default()
                        .extend(symbol_tags.iter().cloned());
                }
            }
            // Every key the renames below move, for one keyed invalidation
            // after the loop (#12026).
            let mut renamed_keys: Vec<Symbol> = Vec::new();
            for (name, symbol_tags) in &owned_exports {
                let is_mandatory = symbol_tags.contains("MANDATORY");
                if !want_all
                    && !is_mandatory
                    && !symbol_tags.iter().any(|tag| requested_tags.contains(tag))
                {
                    // This export should NOT be imported under the current tags —
                    // hide it from GLOBAL. Rather than DELETE it (which would lose
                    // the definition and make a later `use MOD :tag` unable to
                    // restore it — a bare-file module registers exports only under
                    // GLOBAL::), RENAME it to a module-qualified `MOD::name` key.
                    // That keeps it out of the unqualified namespace while leaving
                    // `import_module` able to re-alias it on a subsequent tagged
                    // `use` (its source lookup is `MOD::name`). See T-042
                    // (Math::Arrow `use ... :constants` after a plain `use`).
                    let global_key = Symbol::intern(&format!("GLOBAL::{}", name));
                    if !func_keys_before.contains(&global_key) {
                        let removed = self.types.routines_mut().functions_mut().remove(&global_key);
                        if let Some(def) = removed {
                            let qualified = Symbol::intern(
                                crate::qualified::qualified_text(module, name).as_str(),
                            );
                            renamed_keys.extend([global_key, qualified]);
                            self.types.routines_mut()
                                .functions_mut()
                                .entry(qualified)
                                .or_insert(def);
                        }
                    }
                    // Also rename multi-dispatch variants (`GLOBAL::name/sig`).
                    let prefix = format!("GLOBAL::{}/", name);
                    let multi_keys: Vec<Symbol> = self
                        .types.routines()
                        .functions
                        .keys_materialized()
                        .filter(|k| {
                            let ks = k.resolve();
                            ks.starts_with(&prefix) && !func_keys_before.contains(k)
                        })
                        .copied()
                        .collect();
                    for mk in multi_keys {
                        let removed = self.types.routines_mut().functions_mut().remove(&mk);
                        if let Some(def) = removed {
                            let suffix = mk.as_str().strip_prefix("GLOBAL::").unwrap().to_string();
                            let qualified = Symbol::intern(
                                crate::qualified::qualified_text(module, &suffix).as_str(),
                            );
                            renamed_keys.extend([mk, qualified]);
                            self.types.routines_mut()
                                .functions_mut()
                                .entry(qualified)
                                .or_insert(def);
                        }
                    }
                }
            }
            if !renamed_keys.is_empty() {
                // Invalidate name-keyed resolution caches (keys renamed).
                self.invalidate_fn_resolution_changing_keys(renamed_keys);
            }

            // Remove GLOBAL:: operator sub entries (infix/prefix/postfix/circumfix)
            // that were added by sub hoisting during module loading but are NOT
            // exported. This prevents non-exported operators from leaking into
            // the caller's namespace while preserving regular function hoisting.
            // A package-less `multi` of the module stays: its own code calls it,
            // and `scope_unit_multi_families` hides it from everyone else.
            let mut exported_op_names: HashSet<String> = HashSet::new();
            for source in ["GLOBAL", module] {
                if let Some(subs) = self.module.world.exported_subs.read().get(source) {
                    for name in subs.keys() {
                        if name.contains(":<") {
                            exported_op_names.insert(name.clone());
                        }
                    }
                }
            }
            if let Some(subs) = self
                .module
                .world
                .unit_module_exported_subs
                .read()
                .get(module)
            {
                for name in subs.keys() {
                    if name.contains(":<") {
                        exported_op_names.insert(name.clone());
                    }
                }
            }
            let non_exported_op_globals: Vec<Symbol> = self
                .types.routines()
                .functions
                .iter_materialized()
                .filter(|(k, def)| {
                    if func_keys_before.contains(k) {
                        return false;
                    }
                    let ks = k.resolve();
                    if let Some(name) = ks.strip_prefix("GLOBAL::") {
                        // The arity suffix, NOT the first `/`: `infix:</>` carries
                        // a `/` of its own, and splitting at it spelled the name
                        // `infix:<`, which no `exported_op_names` entry can match —
                        // so an exported `multi infix:</>` was reaped here right
                        // after declaring it (Math::Vector's `$vector / $scalar`).
                        let base =
                            crate::runtime::dispatch_resolve::function_key_strip_arity_suffix(name);
                        // Only remove operator subs (infix:<...>, prefix:<...>, etc.)
                        // An OUR-bound code alias is package-owned too, even when
                        // the source routine was not marked `is export` here.
                        base.contains(":<")
                            && !exported_op_names.contains(base)
                            && !self.types.routines().our_scoped_functions.contains_key(k)
                            && !(base.len() < name.len() && self.is_scoped_to_its_unit(def))
                    } else {
                        false
                    }
                })
                .map(|(k, _)| *k)
                .collect();
            for &k in &non_exported_op_globals {
                self.types.routines_mut().functions_mut().remove(&k);
            }
            // Invalidate name-keyed resolution caches.
            self.invalidate_fn_resolution_changing_keys(non_exported_op_globals);

            // Remove GLOBAL:: sub aliases that were leaked by sub hoisting during
            // this module load, are NOT exported, and shadow a core builtin.
            // A `unit module X` declares `our sub foo` under `X::foo`, but mutsu's
            // hoist pre-pass registers the body under `GLOBAL::foo` (the runtime
            // package is not switched by the compile-time `unit` declaration). For
            // a non-exported sub whose name matches a core builtin, that GLOBAL
            // alias wrongly masks the builtin in the caller's scope (e.g.
            // Test::Util's non-exported `our sub run` was hiding the core `run`
            // Proc spawner). Such a sub is reachable from the caller only as a bare
            // name — which Raku does not allow for a non-exported `our sub` — so we
            // drop the leaked alias. Gating on builtin collision keeps the change
            // safe: non-colliding helpers stay in GLOBAL so the module's own
            // (GLOBAL-package) bodies can still call them.
            {
                let mut exported_names: HashSet<String> = HashSet::new();
                for source in ["GLOBAL", module] {
                    if let Some(subs) = self.module.world.exported_subs.read().get(source) {
                        for name in subs.keys() {
                            exported_names.insert(name.clone());
                        }
                    }
                }
                if let Some(subs) = self
                    .module
                    .world
                    .unit_module_exported_subs
                    .read()
                    .get(module)
                {
                    for name in subs.keys() {
                        exported_names.insert(name.clone());
                    }
                }
                let leaked_globals: Vec<Symbol> = self
                    .types.routines()
                    .functions
                    .keys_materialized()
                    .filter(|k| {
                        if func_keys_before.contains(k) {
                            return false;
                        }
                        let ks = k.resolve();
                        let Some(name) = ks.strip_prefix("GLOBAL::") else {
                            return false;
                        };
                        let base =
                            crate::runtime::dispatch_resolve::function_key_strip_arity_suffix(name);
                        !exported_names.contains(base) && Self::is_builtin_function(base)
                    })
                    .copied()
                    .collect();
                for &k in &leaked_globals {
                    self.types.routines_mut().functions_mut().remove(&k);
                }
                // Invalidate name-keyed resolution caches.
                self.invalidate_fn_resolution_changing_keys(leaked_globals);
            }

            crate::runtime::cow_table_mut(&mut self.module.world.loaded_modules.write_guard())
                .insert(module.to_string());
            // Record the routines this module load registered, so a later
            // registry restore cannot drop them while `loaded_modules` still
            // claims the module is loaded.
            //
            // The delta is taken BEFORE `import_module`, and that timing is what
            // separates the two kinds of `GLOBAL::` alias:
            //
            //  - one installed while the module's OWN body ran (its `use
            //    NativeCall`, its `use Inner`) is in the delta. It is lexical to
            //    *this module*, which stays loaded, so it has to survive any
            //    scope the load happened to sit inside. Dropping it left a module
            //    first loaded inside an `EVAL` -- `Test`'s `use-ok` is
            //    `EVAL ( "use $code" )` -- unable to resolve its own imports ever
            //    after, because `loaded_modules` still claimed it was loaded and
            //    the later real `use` short-circuited. Measured against rakudo:
            //    after `EVAL 'use Outer; 1'`, an outer `use Outer; outer-probe()`
            //    works, so the module and its imports persist.
            //  - one `import_module` installs for the IMPORTING scope is added
            //    after this delta and so is excluded, keeping it lexical to that
            //    scope: `{ use Foo } EVAL('foo()')` still dies
            //    (roast S11-modules/lexical.t).
            let module_funcs: Vec<Symbol> = self
                .types.routines()
                .functions
                .keys_materialized()
                .filter(|k| !func_keys_before.contains(k))
                .filter(|k| crate::qualified::is_qualified_str(k.as_str()))
                .copied()
                .collect();
            crate::runtime::cow_table_mut(
                &mut self.module.world.module_registered_functions.write_guard(),
            )
            .extend(module_funcs);
            self.record_module_registered_protos(&proto_keys_before);
            // Same for the module's `our` package variables, which live in `env`
            // rather than the routine registry. Collected BEFORE `import_module`
            // so the bare aliases it installs — lexical to the importing scope —
            // are excluded, exactly as for the routines above.
            //
            // Also keep the module's OWN bare package-name binding (e.g. a
            // `unit module Foo;` binds bare "Foo" in env): a `::`-only filter
            // dropped it, so a module first loaded from inside a nested scope
            // that discards its env overlay on return (a sub call wrapping an
            // `EVAL`, e.g. `Test`'s `use-ok`) came back with `loaded_modules`
            // still claiming it loaded but its own name unresolvable ever
            // after, since a later re-`use` is a no-op that only reinstates
            // what THIS set records (#7806).
            let package_globals: Vec<(Symbol, Value)> = self
                .env
                .keys()
                .filter(|k| {
                    !env_snapshot.contains(k)
                        && (crate::qualified::is_qualified_str(k.as_str()) || k.as_str() == module)
                })
                .filter_map(|k| self.env.get_sym(*k).map(|v| (*k, v.clone())))
                .collect();
            self.module.record_bound_exporthow_declares(module, &package_globals);
            if !package_globals.is_empty() {
                crate::runtime::cow_table_mut(
                    &mut self.module.world.module_package_globals.write_guard(),
                )
                .entry(module.to_string())
                .or_default()
                .extend(package_globals);
            }
            let import_tags = if self.module.module_export_defs.contains_key(module) {
                export_hook_ordinary_tags(tags)
            } else {
                tags.to_vec()
            };
            // The module body ran in the loading scope's env, and its `is
            // export` sigil-less constants are left there for `import_module`
            // (`collect_unit_package_scope_names` skips them). A BEGIN-time
            // preload imports nothing, so those term bindings would otherwise
            // be visible to the whole mainline ahead of the nested `use` that
            // asked for them — and, as a live term binding, shadow a
            // same-named type there (#9963). The in-position `use` installs
            // them from the export tables. So are the names of its exported
            // lexical types (`my class Range is export`), which would hide the
            // core type of the name from the whole mainline (#23551). A
            // `require` puts the module's packages where its caller finds them,
            // and a package with a core type's name is one of those types.
            if !import {
                let requiring = self.module.require_propagates_missing_module;
                let leaked_terms: Vec<Symbol> = self
                    .env
                    .iter()
                    .filter(|(k, v)| {
                        !env_snapshot.contains(k)
                            && (crate::runtime::term_names::term_spelling(k.as_str()).is_some()
                                // A qualified key is a package's own symbol
                                // (`EXPORTHOW.WHO.<class> = MyHOW`).
                                || !crate::qualified::is_qualified(**k)
                                    && matches!(v.view(), ValueView::Package(target)
                                    if target.as_str().contains('\u{0}')
                                        && !(requiring
                                            && crate::ast::core_named_type::is_core_type_name(
                                                k.as_str(),
                                            ))))
                    })
                    .map(|(k, _)| *k)
                    .collect();
                for key in leaked_terms {
                    self.env.remove_sym(key);
                }
            }
            if import {
                self.import_exported_type_aliases(module, &import_tags);
            }
            if import
                && let Err(err) = self.import_module(module, &import_tags)
                && !err.message.starts_with("No exports found for module:")
            {
                return Err(err);
            }
        }
        result
    }
}

/// The innermost open import scope, when it belongs to `importer`'s
/// compunit. Only the importing compunit's own scope owns an import: a
/// module loaded while the importer's block is open imports its own `use`s
/// for itself, and recording them on the block's scope would hand them to
/// the block's pad and let the block shadow the module's private copy of
/// a routine (`Cro::Iri`'s `decode-percents`).
// Cost: O(1).
pub(super) fn importing_scope_mut(
    stack: &mut [crate::runtime::ImportScopeSnapshot],
    importer: Symbol,
) -> Option<&mut crate::runtime::ImportScopeSnapshot> {
    stack.last_mut().filter(|top| top.unit == importer)
}

/// The ordinary export tags a `use` of a module with a `sub EXPORT` hook
/// still imports. The hook receives the positional `use` arguments, but a
/// colonpair tag (`use M :u`) keeps selecting the module's `is export(:u)`
/// symbols -- and an undeclared one is still `X::Import::NoSuchTag` -- as
/// in rakudo (#9389). `:ALL` requests the whole surface.
// Cost: O(t), t = tags.
fn export_hook_ordinary_tags(tags: &[String]) -> Vec<String> {
    if tags.iter().any(|tag| tag.eq_ignore_ascii_case("all")) {
        return vec!["ALL".to_string()];
    }
    tags.to_vec()
}

impl crate::runtime::module_state::ModuleState {
    /// Remember which of a module's own type aliases may cross an import.
    pub(crate) fn record_module_exported_type_alias(&mut self, module: &str, name: &str) {
        let mut module_owned_types_w = self.world.module_owned_types.write_guard();
        let owned = crate::runtime::cow_table_mut(&mut module_owned_types_w)
            .entry(module.to_string())
            .or_default();
        if owned.declared.contains(name) {
            owned.exported.insert(name.to_string());
        }
    }

    pub(crate) fn module_load_in_progress(&self) -> bool {
        !self.module_load_stack.is_empty()
    }

    /// Whether `use <module>` has already been executed in this process.
    ///
    /// Read by declaration-time pre-passes that validate names a module is
    /// expected to supply: a module still unloaded cannot be asked what it
    /// exports, so the pre-pass must defer rather than reject.
    pub(crate) fn is_module_loaded(&self, module: &str) -> bool {
        self.world.loaded_modules.read().contains(module)
    }

    /// True while some module compunit's mainline is currently running
    /// (`load_module`'s `run_block` is on the Rust call stack, tracked by
    /// `module_load_stack` for the whole nested chain, not just the outermost
    /// `use`). A `use`d module's own top-level named subs register under
    /// `GLOBAL` at `block_scope_depth() == 0` too, exactly like the host
    /// program's mainline — this distinguishes the two so ADR-0024's mainline
    /// lexical capture (`exec_register_sub_op`) does not treat a module's subs
    /// as the host program's mainline subs.
    pub(crate) fn module_load_active(&self) -> bool {
        !self.module_load_stack.is_empty()
    }

    /// The open import scopes, outermost first: one per running block that
    /// holds a `use`/`import`/`no` of its own.
    pub(crate) fn import_scopes(&self) -> &[crate::runtime::ImportScopeSnapshot] {
        &self.import_scope_stack
    }

    /// What the lexical import set `id` binds, by routine name.
    // Cost: O(1).
    pub(crate) fn module_lexical_import_set(
        &self,
        id: Symbol,
    ) -> Option<std::sync::Arc<rustc_hash::FxHashMap<Symbol, crate::runtime::lexical_imports::LexicalImport>>>
    {
        self.lexical_imports.read().sets.get(&id).cloned()
    }

    pub(crate) fn remove_imported_routine_alias(&mut self, package: &str, name: &str) {
        let alias = Symbol::intern(crate::qualified::qualified_text(package, name).as_str());
        std::sync::Arc::make_mut(&mut self.imported_routine_aliases).remove(&alias);
        if self.module_body_import_aliases.contains(&alias) {
            crate::runtime::cow_table_mut(&mut self.module_body_import_aliases).remove(&alias);
        }
    }

    /// Whether `class_name`'s own package received a routine import from a
    /// role's deferred `use`/`need` body statement — see
    /// `run_role_deferred_use_stmt`. Consulted by method dispatch as an extra
    /// reason to anchor `current_package` to a FLAT (non-namespaced)
    /// receiver class, which owns no `::` for the existing checks to key off
    /// (#8646 shape 1).
    ///
    /// `class_name` here is the *receiver's* class, which for a parameterised
    /// role-pun carries its type argument in brackets (`FlatHolder[FlatComparable]`)
    /// — the deferred body ran, and was recorded, against the role's own bare
    /// name (`FlatHolder`; see `run_role_body_for_composition`'s `type_owner`).
    /// Strip the bracket suffix before looking up, exactly like
    /// `compute_bare_name_packages` does for the same reason.
    // Cost: O(1) when no package received a deferred import (the common case).
    pub(crate) fn package_has_deferred_use_imports(&self, class_name: &str) -> bool {
        if self.world
            .packages_with_deferred_use_imports
            .read()
            .is_empty()
        {
            return false;
        }
        let base = class_name.split('[').next().unwrap_or(class_name);
        Symbol::lookup(base).is_some_and(|sym| {
            self.world
                .packages_with_deferred_use_imports
                .read()
                .contains(&sym)
        })
    }
}

impl crate::runtime::type_state::TypeState {
    /// Put back the short type-name aliases an import scope's importer package
    /// held when the scope opened ([`ImportScopeSnapshot::importer_type_aliases`]).
    // Cost: O(1) when the scope wrote no alias; otherwise one table write (a
    // copy-on-write clone of the table while the snapshot or a thread shares
    // it).
    pub(crate) fn restore_importer_type_aliases(
        &mut self,
        (importer, before): (
            String,
            std::sync::Arc<crate::runtime::package_keyed::PackageKeyed<String>>,
        ),
    ) {
        if std::sync::Arc::ptr_eq(&before, &self.package_type_aliases) {
            return;
        }
        let aliases = before.get(&importer);
        if self.package_type_aliases.get(&importer) == aliases {
            return;
        }
        // When the importer's entry is all that changed (the module itself
        // was loaded before the scope opened), put the very `before` table
        // back: a replayed block `use` finds its tables by identity
        // (`lexical_import_replay`).
        let current = &self.package_type_aliases;
        let others = |table: &crate::runtime::package_keyed::PackageKeyed<String>| {
            table.len() - usize::from(table.contains_key(&importer))
        };
        if others(current) == others(&before)
            && current
                .iter()
                .filter(|(pkg, _)| **pkg != importer)
                .all(|(pkg, entries)| before.get(pkg) == Some(entries))
        {
            self.package_type_aliases = before;
            return;
        }
        let aliases = aliases.cloned();
        let table = crate::runtime::cow_table_mut(&mut self.package_type_aliases);
        match aliases {
            Some(aliases) => {
                table.insert(importer, aliases);
            }
            None => {
                table.remove(&importer);
            }
        }
    }
}

impl crate::runtime::module_state::ModuleState {
    pub(crate) fn imported_routine_alias(&self, package: &str, name: &str) -> bool {
        self
            .imported_routine_aliases
            .contains(&Symbol::intern(
                crate::qualified::qualified_text(package, name).as_str(),
            ))
    }
}
