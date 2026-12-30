//! A block-scoped `use` that runs again replays its first run's effects
//! instead of importing again (ADR-8751 stage 1 exit, #13906).
//!
//! A `use` in a routine body runs on every call of the routine: its
//! `UseModule` fills the block's lexical import set and its `ImportScope`
//! rolls the dynamic part of the import back on exit. In rakudo the import is
//! compile time only. For a module that exports plain routines alone, the
//! import's whole effect is the set it fills (already there after the first
//! run), the routine aliases it notes for the scope's redeclaration checks
//! and the module-merge key that grants `M::name` inside the block; none of
//! it outlives the scope. Re-importing paid the full `import_module` walk and,
//! through the scope's pop, a flush of every name-keyed call cache, per call.
//!
//! The first run of such a `use` is checked for "nothing else": the routine,
//! proto, class and type-alias tables, the pragmas and the env aliases are as
//! they were, every binding of the set is a plain routine or the dispatcher of
//! an imported multi family (a `sub EXPORT` hook's code value may differ per
//! run, so a set a hook contributed to is never replayed), and the only env
//! keys it wrote are module-merge grants. Then what it wrote is recorded, and a
//! later run of a `use` filling the same set writes exactly that and skips the
//! import.
//!
//! A family dispatcher is a pure function of the candidates the module's
//! registration produced, which are fixed once the module is loaded: the run
//! that built it captured the importing frame's env, and a later run reuses
//! that value rather than capturing its own frame. The candidates are module
//! code, so nothing in them can name a lexical of the importing frame, and
//! dynamic variables resolve through the live call chain, not the capture
//! (`t/tooling/use-in-block-replays-family-dispatchers.t`).

use super::*;
use crate::runtime::lexical_imports::LexicalImport;
use std::sync::Arc;

/// `ModuleState::unit_env_imports`.
type EnvAliases = crate::runtime::unit_env_imports::UnitEnvImports;

/// `TypeState::package_type_aliases`.
type TypeAliases = Arc<crate::runtime::package_keyed::PackageKeyed<String>>;

/// What a block-scoped `use` wrote that its scope's exit removes again.
pub(crate) struct LexicalImportReplay {
    /// The module-merge env keys, the values the import bound them to and
    /// whether `note_import_env_key` noted them as the unit's imports.
    env_keys: Vec<(Symbol, Value, bool)>,
    /// The modules whose packages the `use` merged into the block.
    merged: Vec<Symbol>,
    /// The routine aliases it noted (`GLOBAL::name`).
    routine_aliases: Vec<Symbol>,
    /// The registry functions the import wrote and the definitions it left
    /// there: a multi candidate the registry keeps (an exported
    /// `trait_mod:<is>`), which the scope's exit takes out again. The replay
    /// puts them back and logs them for that exit.
    function_writes: Vec<(Symbol, Arc<crate::ast::FunctionDef>)>,
    /// Those of them the scope lists as its own imports (`MY::`).
    own_routine_imports: Arc<rustc_hash::FxHashSet<Symbol>>,
    /// The names the run hid from routines written outside the block
    /// (`note_block_bound_import`): a `sub EXPORT` hook's terms.
    block_bound: Vec<Symbol>,
    /// The routine-alias set before and after the first run. The scope's
    /// exit puts the very `before` table back, so a later run that finds it
    /// installs `after` instead of copying the set to extend it.
    aliases_memo: (Arc<HashSet<Symbol>>, Arc<HashSet<Symbol>>),
    /// The same for the env-alias display names.
    env_aliases_memo: (EnvAliases, EnvAliases),
    /// The same for the package type aliases an imported type name adds
    /// (`Foo` -> `M::Foo` for the importing package). A replay that finds
    /// any other table imports for real instead.
    type_aliases_memo: (TypeAliases, TypeAliases),
}

/// The state a block-scoped `use` must leave unchanged to be replayable.
pub(crate) struct ImportEffectProbe {
    functions: usize,
    proto_functions: usize,
    proto_subs: usize,
    classes_shared: crate::runtime::registry::ClassTable,
    env_aliases: EnvAliases,
    type_aliases: TypeAliases,
    pragmas: (bool, bool, bool, bool),
    aliases_before: Arc<HashSet<Symbol>>,
    env_keys_before: rustc_hash::FxHashSet<Symbol>,
    own_imports_before: Arc<rustc_hash::FxHashSet<Symbol>>,
    merged_before: rustc_hash::FxHashSet<Symbol>,
    block_bound_before: rustc_hash::FxHashSet<Symbol>,
    had_export_args: bool,
    /// How many registry writes the open scope had logged
    /// (`ImportScopeSnapshot::import_writes`).
    import_writes_before: usize,
}

impl Interpreter {
    /// Snapshot what [`Self::record_lexical_import_replay`] compares against.
    // Cost: O(k), k = env keys the open import scope recorded (a clone);
    // `Arc` clones and lengths otherwise.
    pub(crate) fn import_effect_probe(&self) -> ImportEffectProbe {
        let reg = self.types.registry();
        let routines = self.types.routines();
        ImportEffectProbe {
            functions: routines.functions.len_materialized(),
            proto_functions: std::sync::Arc::as_ptr(&routines.proto_functions) as usize,
            proto_subs: std::sync::Arc::as_ptr(&routines.proto_subs_snapshot()) as usize,
            classes_shared: reg.classes.clone(),
            env_aliases: Arc::clone(&self.module.unit_env_imports),
            type_aliases: Arc::clone(&self.types.package_type_aliases),
            pragmas: (
                self.module.strict_mode,
                self.module.fatal_mode,
                self.module.lexical_fatal_mode,
                self.module.monkey_typing,
            ),
            aliases_before: self.module.imported_routine_aliases.clone(),
            env_keys_before: self
                .module
                .import_scope_stack
                .last()
                .and_then(|top| self.env.import_layer_keys(top.import_layer))
                .unwrap_or_default()
                .into_iter()
                .collect(),
            own_imports_before: self
                .module
                .import_scope_stack
                .last()
                .map(|top| top.own_routine_imports.clone())
                .unwrap_or_default(),
            merged_before: self
                .module
                .import_scope_stack
                .last()
                .map(|top| top.merged_modules.clone())
                .unwrap_or_default(),
            block_bound_before: self
                .module
                .import_scope_stack
                .last()
                .map(|top| top.block_bound_keys.clone())
                .unwrap_or_default(),
            had_export_args: self.module.pending_use_export_args.is_some(),
            import_writes_before: self
                .module
                .import_scope_stack
                .last()
                .map_or(0, |top| top.import_writes.len()),
        }
    }

    /// After the first successful run of the `use` filling set `id`: record
    /// its effects for [`Self::replay_lexical_import`] when they are all the
    /// scope's exit removes again, else forget any earlier record.
    // Cost: O(k + a + b), k = env keys the scope recorded, a = routine
    // aliases, b = the set's bindings; once per run that is not replayed.
    pub(crate) fn record_lexical_import_replay(&mut self, id: Symbol, probe: ImportEffectProbe) {
        let replay = self.replayable_effects(id, &probe);
        let table = crate::runtime::cow_table_mut(&mut self.module.lexical_import_replays);
        match replay {
            Some(replay) => {
                table.insert(id, Arc::new(replay));
            }
            None => {
                table.remove(&id);
            }
        }
    }

    fn replayable_effects(&self, id: Symbol, probe: &ImportEffectProbe) -> Option<LexicalImportReplay> {
        // An `EVAL`'s set: each `EVAL` is a compilation of its own. A set
        // a `sub EXPORT` hook filled is replayed like any other (#19102):
        // rakudo runs the hook once, at compile time, so the values its first
        // run bound -- kept in the set's `hook_values` -- are the ones every
        // later run of the block sees, and the names that run hid from the
        // block's callees are recorded below. A `use` with arguments for the
        // hook is never replayed (`had_export_args`).
        let text = id.resolve();
        if text.contains(crate::runtime::lexical_imports::EVAL_UNIT_MARK)
            || text.contains(crate::runtime::lexical_imports::MODULE_UNIT_MARK)
        {
            return None;
        }
        let reg = self.types.registry();
        let routines = self.types.routines();
        // The registry functions the import wrote -- a multi candidate the
        // registry keeps -- are the whole growth of the function table; any
        // other registry write (a proto, a `proto_subs` marker) is not replayed.
        let mut function_writes: Vec<(Symbol, Arc<crate::ast::FunctionDef>)> = Vec::new();
        let mut added = 0usize;
        let mut only_function_writes = true;
        if let Some(top) = self.module.import_scope_stack.last() {
            for write in top.import_writes.iter().skip(probe.import_writes_before) {
                match write {
                    crate::runtime::ImportWrite::Function(key, prior) => {
                        let Some(def) = routines.functions.get(key) else {
                            only_function_writes = false;
                            break;
                        };
                        added += usize::from(prior.is_none());
                        function_writes.push((*key, Arc::clone(def)));
                    }
                    _ => {
                        only_function_writes = false;
                        break;
                    }
                }
            }
        }
        let routines_same = !probe.had_export_args
            && only_function_writes
            && routines.functions.len_materialized() == probe.functions + added
            && std::sync::Arc::as_ptr(&routines.proto_functions) as usize == probe.proto_functions
            && std::sync::Arc::as_ptr(&routines.proto_subs_snapshot()) as usize == probe.proto_subs;
        let classes_same = probe.classes_shared.shares_with(&reg.classes);
        let pragmas_same = probe.pragmas
            == (
                self.module.strict_mode,
                self.module.fatal_mode,
                self.module.lexical_fatal_mode,
                self.module.monkey_typing,
            );
        // The env-alias and type-alias tables may change: the scope's exit
        // puts the very `before` tables back, and the replay installs the
        // `after` ones (`env_aliases_memo`, `type_aliases_memo`).
        let unchanged = routines_same && classes_same && pragmas_same;
        if !unchanged {
            return None;
        }
        let set = self.module.lexical_imports.read().sets.get(&id).cloned()?;
        if !set
            .values()
            .all(|b| matches!(b, LexicalImport::Routine(_) | LexicalImport::Code(_)))
        {
            return None;
        }
        let top = self.module.import_scope_stack.last()?;
        let mut env_keys = Vec::new();
        for (key, value) in self.env.import_layer_entries(top.import_layer).unwrap_or_default() {
            if probe.env_keys_before.contains(&key) {
                continue;
            }
            // An imported type name or enum value is the same object on every
            // run. Any other env alias the import wrote (an exported variable,
            // a term, a `&name` hook value) is not replayed.
            if !replayable_import_value(&value) {
                return None;
            }
            let noted = self.env_key_imported_here(key);
            env_keys.push((key, value, noted));
        }
        let routine_aliases = self
            .module
            .imported_routine_aliases
            .difference(&probe.aliases_before)
            .copied()
            .collect();
        let own_routine_imports = if probe.own_imports_before.is_empty() {
            Arc::clone(&top.own_routine_imports)
        } else {
            Arc::new(
                top.own_routine_imports
                    .difference(&probe.own_imports_before)
                    .copied()
                    .collect(),
            )
        };
        let merged = top
            .merged_modules
            .difference(&probe.merged_before)
            .copied()
            .collect();
        let block_bound = top
            .block_bound_keys
            .difference(&probe.block_bound_before)
            .copied()
            .collect();
        Some(LexicalImportReplay {
            env_keys,
            merged,
            routine_aliases,
            function_writes,
            own_routine_imports,
            block_bound,
            aliases_memo: (
                Arc::clone(&probe.aliases_before),
                Arc::clone(&self.module.imported_routine_aliases),
            ),
            env_aliases_memo: (
                Arc::clone(&probe.env_aliases),
                Arc::clone(&self.module.unit_env_imports),
            ),
            type_aliases_memo: (
                Arc::clone(&probe.type_aliases),
                Arc::clone(&self.types.package_type_aliases),
            ),
        })
    }


    /// Replay the recorded effects of the `use` filling set `id` instead of
    /// importing again. `false`, having done nothing, without a record or
    /// before the set was filled.
    // Cost: O(k + f), k = recorded env keys, f = registry functions the import
    // wrote (re-inserted, then the name-keyed caches are flushed), while the alias tables are the ones
    // the first run started from (the scope's exit restores them); O(k + a)
    // otherwise, a = alias-table entries (one copy-on-write clone).
    pub(crate) fn replay_lexical_import(&mut self, id: Symbol) -> bool {
        if !self.module.lexical_imports.read().sets.contains_key(&id) {
            return false;
        }
        let Some(replay) = self.module.lexical_import_replays.get(&id).map(Arc::clone) else {
            return false;
        };
        let (types_before, types_after) = &replay.type_aliases_memo;
        if !Arc::ptr_eq(types_before, types_after) {
            if !Arc::ptr_eq(&self.types.package_type_aliases, types_before) {
                return false;
            }
            self.types.package_type_aliases = Arc::clone(types_after);
        }
        if !replay.function_writes.is_empty() {
            let mut keys = Vec::with_capacity(replay.function_writes.len());
            for (key, def) in &replay.function_writes {
                let prior = self.types.routines().functions.get(key).cloned();
                self.log_import_write(crate::runtime::ImportWrite::Function(*key, prior));
                self.types.routines_mut()
                    .functions_mut()
                    .insert(*key, Arc::clone(def));
                keys.push(*key);
            }
            self.invalidate_fn_resolution_changing_keys(keys);
        }
        let layer = self.module.import_scope_stack.last().map_or(0, |top| top.import_layer);
        if let Some(top) = self.module.import_scope_stack.last_mut() {
            // The usual scope holds this `use` alone and takes its set as it is.
            if top.own_routine_imports.is_empty() {
                top.own_routine_imports = Arc::clone(&replay.own_routine_imports);
            } else if !replay.own_routine_imports.is_empty() {
                Arc::make_mut(&mut top.own_routine_imports)
                    .extend(replay.own_routine_imports.iter().copied());
            }
            top.merged_modules.extend(replay.merged.iter().copied());
        }
        for module in &replay.merged {
            self.env
                .insert_sym(crate::meta_ns::MetaNs::ModuleMerge.key(*module), Value::TRUE);
        }
        for (key, value, _) in &replay.env_keys {
            if layer == 0 || !self.env.insert_import_sym(layer, *key, value.clone()) {
                self.env.insert_sym(*key, value.clone());
            }
        }
        let (before, after) = &replay.env_aliases_memo;
        if Arc::ptr_eq(&self.module.unit_env_imports, before) {
            self.module.unit_env_imports = Arc::clone(after);
        } else {
            for (key, _, noted) in &replay.env_keys {
                if *noted {
                    self.note_unit_env_import(*key);
                }
            }
        }
        let (before, after) = &replay.aliases_memo;
        if Arc::ptr_eq(&self.module.imported_routine_aliases, before) {
            self.module.imported_routine_aliases = Arc::clone(after);
        } else if !replay.routine_aliases.is_empty() {
            let aliases = Arc::make_mut(&mut self.module.imported_routine_aliases);
            aliases.extend(replay.routine_aliases.iter().copied());
        }
        // The names the block binds itself stay hidden from a routine
        // written outside it, as on the first run.
        let id_text = id.resolve();
        for name in crate::runtime::lexical_imports::id_section(
            &id_text,
            crate::runtime::lexical_imports::BLOCK_VARS_MARK,
        ) {
            self.note_block_bound_import(name.as_str());
        }
        if !replay.block_bound.is_empty()
            && let Some(top) = self.module.import_scope_stack.last_mut()
        {
            top.block_bound_keys
                .extend(replay.block_bound.iter().copied());
        }
        true
    }
}

/// Whether an imported env binding to `value` is the same on every run
/// of the `use`: a type object (a class, role, subset or package), a
/// parametric role or an enum value.
// Cost: O(1).
fn replayable_import_value(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Package(_) | ValueView::Enum { .. } | ValueView::ParametricRole { .. }
    )
}
