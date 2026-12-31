//! Recording and replaying pending import aliases (ADR-21203 §2.4).
//!
//! See `runtime::function_table_aliases` for the data. An alias is recorded
//! only where the import step provably writes nothing but the function
//! table's own entries for the family: a program's top-level `use` (no
//! enclosing load, block, routine, import scope or lexical import capture) of
//! a qualified, non-operator family with no proto, no token definitions and
//! no trait-modified routine value. Its replay re-creates that context and
//! runs the import step (`import_routine_family`) unchanged.

use super::*;
use crate::runtime::function_table_aliases::{PendingImportAlias, PendingImportContext};
use crate::runtime::function_table_pending::pending_base_of;
use crate::runtime::runtime_module_import_family::RoutineImportContext;

impl Interpreter {
    /// Record the import of `name` from `ctx.module` into `target_pkg` as a
    /// pending alias instead of running it, when the family is deferred and
    /// the import is one a replay reproduces exactly (see the module docs).
    /// Returns whether it was recorded. `shared` holds the context every
    /// alias of this `import_module` call shares, built on first use.
    // Cost: O(k), k = interned names spelled like a candidate of the source
    // or target family.
    pub(crate) fn try_defer_import_alias(
        &mut self,
        ctx: &RoutineImportContext<'_>,
        name: &str,
        symbol_tags: &rustc_hash::FxHashSet<String>,
        is_operator: bool,
        target_pkg: &str,
        shared: &mut Option<Arc<PendingImportContext>>,
    ) -> bool {
        if crate::runtime::function_table_pending::eager_registration()
            || is_operator
            || name.contains(':')
            || name == "MAIN"
            || Self::is_monkey_see_no_eval_routine(name)
            || ctx.bare_file_module
            // The importing unit is the program itself (no load is running,
            // or only the load of the very module imported), or a module
            // mainline the cache served, whose registrations defer too
            // (ADR-21203 amendment A2.1).
            || !(self.module.import_is_programs(ctx.module)
                || self.module.registration_deferral.is_some())
            || !self.module.import_scope_stack.is_empty()
            || self.module.lexical_import_capture.is_some()
            || self.module.import_target_package.is_some()
            || !self.at_unit_top_level_for_deferral()
        {
            return false;
        }
        let name_sym = Symbol::intern(name);
        let source_key = crate::qualified::qualified_text(ctx.module, name);
        let base = pending_base_of(source_key);
        let target_key = crate::qualified::qualified_text(target_pkg, name);
        {
            let routines = self.types.routines();
            let functions = &routines.functions;
            if !functions.has_pending_registration_base(base) {
                return false;
            }
            // The import reads the module's proto, which the alias would not
            // carry, and installs the importer's.
            let global_proto =
                crate::qualified::qualified(crate::symbol::wk::global_package(), name_sym);
            if routines.proto_functions.contains_key(&source_key)
                || routines.proto_functions.contains_key(&global_proto)
                || ctx.declared_unit_package.is_some_and(|package| {
                    routines
                        .proto_functions
                        .contains_key(&crate::qualified::qualified(package, name_sym))
                })
            {
                return false;
            }
            // The whole source family is deferred, and the importer has no
            // entry of its own to merge with.
            let materialized_in = |family: Symbol| {
                functions.materialized_contains(family)
                    || crate::qualified_tail_index::names_in_family(family.as_str())
                        .into_iter()
                        .any(|key| {
                            key.as_str()
                                .strip_prefix(family.as_str())
                                .is_some_and(|rest| rest.starts_with('/'))
                                && functions.materialized_contains(key)
                        })
            };
            if materialized_in(source_key)
                || materialized_in(target_key)
                || functions.has_pending_alias_for(target_key)
            {
                return false;
            }
        }
        let world = &self.module.world;
        if world
            .exported_token_defs
            .read()
            .get(ctx.module)
            .is_some_and(|m| m.contains_key(name))
            || world
                .exported_sub_values
                .read()
                .get(ctx.module)
                .is_some_and(|m| m.contains_key(name))
        {
            return false;
        }
        let Some(multi) = self.types.pending_family_is_multi(base, source_key) else {
            return false;
        };
        let import = shared
            .get_or_insert_with(|| {
                Arc::new(PendingImportContext {
                    module: ctx.module.to_string(),
                    declared_unit_package: ctx.declared_unit_package,
                    unit_global_subs: ctx.unit_global_subs.clone(),
                    package: self.current_package_sym(),
                    unit: self.current_unit,
                    module_load_stack: self.module.module_load_stack.clone(),
                    in_module_load: !self.module.import_is_programs(ctx.module),
                })
            })
            .clone();
        let mut routines = self.types.routines_mut();
        crate::runtime::cow_table_mut(&mut routines.functions).push_alias(PendingImportAlias {
            import,
            name: name.to_string(),
            symbol_tags: symbol_tags.clone(),
            target_pkg: target_pkg.to_string(),
            target_key,
            multi,
        });
        drop(routines);
        self.invalidate_fn_resolution_for_keys([target_key]);
        true
    }

    /// Run a pending import: register the source family, then run the import
    /// step in the context the import was recorded in.
    // Cost: the family's registration plus its import step.
    pub(crate) fn replay_import_alias(&mut self, alias: PendingImportAlias) {
        let base = pending_base_of(alias.target_key);
        self.materialize_pending_base(base);
        let before = self.types.alias_installed_keys(alias.target_key);
        let saved_package = self.current_package_sym();
        let saved_unit = self.current_unit;
        self.set_current_package_sym(alias.import.package);
        self.current_unit = alias.import.unit;
        let saved_context = self.enter_replay_context(base);
        let saved_load_stack = std::mem::replace(
            &mut self.module.module_load_stack,
            alias.import.module_load_stack.clone(),
        );
        let saved_scopes = std::mem::take(&mut self.module.import_scope_stack);
        let saved_capture = self.module.lexical_import_capture.take();
        let saved_target = self.module.import_target_package.take();
        let ctx = RoutineImportContext {
            module: &alias.import.module,
            declared_unit_package: alias.import.declared_unit_package,
            unit_global_subs: &alias.import.unit_global_subs,
            bare_file_module: false,
            imported_before: false,
        };
        let monkey = self.import_routine_family(
            &ctx,
            &alias.name,
            &alias.symbol_tags,
            false,
            &alias.target_pkg,
        );
        debug_assert!(monkey.is_none(), "a deferred import of {}", alias.name);
        self.module.import_target_package = saved_target;
        self.module.lexical_import_capture = saved_capture;
        self.module.import_scope_stack = saved_scopes;
        self.module.module_load_stack = saved_load_stack;
        self.leave_replay_context(saved_context);
        self.current_unit = saved_unit;
        self.set_current_package_sym(saved_package);
        // A scope restore must not revert what the import installed: it is
        // the importing program's, not the scope's (ADR-21203). A file the
        // scope loaded may have imported the same routines first; they are
        // the program's all the same, so the scope's record of that import
        // goes (#24344).
        let imported = self
            .types
            .family_definitions(crate::qualified::qualified_text(
                &alias.import.module,
                &alias.name,
            ));
        let installed: Vec<Symbol> = self
            .types
            .alias_installed_keys(alias.target_key)
            .into_iter()
            .filter(|key| {
                !before.contains(key)
                    || self
                        .types
                        .routines()
                        .functions
                        .get_materialized(*key)
                        .is_some_and(|def| imported.iter().any(|own| Arc::ptr_eq(own, def)))
            })
            .collect();
        for scope in &mut self.module.import_scope_stack {
            scope.import_writes.retain(|write| {
                !matches!(write, crate::runtime::ImportWrite::Function(key, _) if installed.contains(key))
            });
        }
        // An import inside a module load: its keys are the importing
        // module's routines, which every later scope restore puts back
        // (`reinstate_module_functions`), as the load epilogue records an
        // eager import's (ADR-21203 amendment A2.1).
        if alias.import.in_module_load && !installed.is_empty() {
            let mut registered = self.module.world.module_registered_functions.write_guard();
            crate::runtime::cow_table_mut(&mut registered).extend(installed.iter().copied());
        }
        if !installed.is_empty() {
            self.module
                .materialized_alias_keys
                .entry(base)
                .or_default()
                .extend(installed);
        }
    }
}

impl crate::runtime::module_state::ModuleState {
    /// Whether an import running now is the program's own: no load is
    /// running, or only the load of the module being imported.
    // Cost: O(1).
    fn import_is_programs(&self, module: &str) -> bool {
        match self.module_load_stack.as_slice() {
            [] => true,
            [loading] => loading == module,
            _ => false,
        }
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether the registrations pending under `base` for `key` are all
    /// `multi` candidates (`Some(true)`), a plain routine (`Some(false)`), or
    /// none is pending for `key` (`None`).
    // Cost: O(e), e = registrations pending under `base`.
    fn pending_family_is_multi(&self, base: Symbol, key: Symbol) -> Option<bool> {
        let routines = self.routines();
        let entries = routines.functions.pending_registrations_for(base, key);
        if entries.is_empty() {
            return None;
        }
        let multi = entries.iter().all(|multi| *multi);
        (multi || entries.len() == 1).then_some(multi)
    }

    /// The materialized definitions of the family `key`: a plain routine's or
    /// each candidate's.
    // Cost: O(k), k = interned names spelled like a candidate of the family.
    fn family_definitions(&self, key: Symbol) -> Vec<Arc<crate::ast::FunctionDef>> {
        let keys = self.alias_installed_keys(key);
        let routines = self.routines();
        keys.iter()
            .filter_map(|key| routines.functions.get_materialized(*key).cloned())
            .collect()
    }

    /// The materialized importer keys of `target_key`: the key itself and
    /// its candidate keys.
    // Cost: O(k), k = interned names spelled like a candidate of the family.
    fn alias_installed_keys(&self, target_key: Symbol) -> Vec<Symbol> {
        let functions = &self.routines().functions;
        let family = target_key.as_str();
        let mut keys: Vec<Symbol> = crate::qualified_tail_index::names_in_family(family)
            .into_iter()
            .filter(|key| {
                key.as_str()
                    .strip_prefix(family)
                    .is_some_and(|rest| rest.starts_with('/'))
                    && functions.materialized_contains(*key)
            })
            .collect();
        if functions.materialized_contains(target_key) {
            keys.push(target_key);
        }
        keys
    }
}
