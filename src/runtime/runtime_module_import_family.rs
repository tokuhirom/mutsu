//! One exported routine family's import step, split out of
//! `import_module` so a pending import alias (ADR-21203 §2.4) runs the very
//! same step when its name is first looked up.

use super::*;

/// What `import_module` knows about the module it imports from, which one
/// family's import step reads.
pub(crate) struct RoutineImportContext<'a> {
    pub(crate) module: &'a str,
    pub(crate) declared_unit_package: Option<Symbol>,
    pub(crate) unit_global_subs: &'a rustc_hash::FxHashMap<String, rustc_hash::FxHashSet<String>>,
    pub(crate) bare_file_module: bool,
    /// The importing unit has imported a routine of the name before: the
    /// candidates of two modules' `multi`s are one family.
    pub(crate) imported_before: bool,
}

impl Interpreter {
    /// Import the exported routine family `name` (exported under
    /// `symbol_tags`) of `ctx.module` into `target_pkg`: alias its
    /// candidates and proto under the importer's keys, or bind them in the
    /// importing block's lexical import set. Returns the definition of a
    /// `MONKEY-SEE-NO-EVAL` routine, which the caller applies.
    // Cost: O(c + t), c = the family's candidates, t = the exported names
    // interned like them (the family index).
    pub(crate) fn import_routine_family(
        &mut self,
        ctx: &RoutineImportContext<'_>,
        name: &str,
        symbol_tags: &rustc_hash::FxHashSet<String>,
        is_operator: bool,
        target_pkg: &str,
    ) -> Option<Arc<FunctionDef>> {
        let RoutineImportContext {
            module,
            declared_unit_package,
            unit_global_subs,
            bare_file_module,
            imported_before,
        } = *ctx;
        let mut monkey_see_no_eval_def: Option<Arc<FunctionDef>> = None;
        let source_single_sym = crate::qualified::qualified_text(module, name);
        // The file's `unit module` may have a different name from the
        // requested module. Its proto belongs to that declared package,
        // even though the export table is keyed by the requested name.
        let proto_source_sym = declared_unit_package
            .map(|package| crate::qualified::qualified(package, Symbol::intern(name)))
            .filter(|key| self.types.routines().proto_functions.contains_key(key))
            .unwrap_or(source_single_sym);
        let source_single = source_single_sym.as_str();
        let target_single = crate::qualified::qualified_text(target_pkg, name)
            .as_str()
            .to_string();
        // Each family below is listed through `FunctionTable::family_keys`,
        // not by scanning every registry key once per exported name
        // (#11756).
        let source_family = self.types.routines().functions.family_keys(source_single);
        // An exported method is represented by synthetic arity-qualified
        // candidates.  A class may also contain a same-named plain sub;
        // that plain sub occupies `source_single` but is not the method's
        // export.  Prefer the method candidates when rebuilding the
        // importing scope, otherwise the exact plain sub steals the
        // export simply because it sorts first in this lookup.
        let exported_method_candidates =
            self.types.routines()
                .functions
                .get(&source_single_sym)
                .is_some_and(|def| def.declarator != crate::ast::RoutineDeclarator::Method)
                && source_family.iter().any(|key| {
                    self.types.routines().functions.get(key).is_some_and(|def| {
                        def.declarator == crate::ast::RoutineDeclarator::Method
                    })
                });
        let bare_file_multi = bare_file_module
            && !self
                .types.routines()
                .functions
                .family_keys(&format!("{module}::EXPORT::ALL::{name}"))
                .is_empty();
        let global_single = format!("GLOBAL::{name}");
        // Whether the source declared a real `proto` (as opposed to a bare
        // file whose `is export` multis merely form a family). A bare
        // file's own `proto` is registered under `GLOBAL::name`, and its
        // load recorded it among the module's own families.
        let bare_file_proto = bare_file_multi
            && self
                .module
                .module_own_families
                .get(module)
                .is_some_and(|own| own.declares_proto(name));
        let imported_real_proto = bare_file_proto
            || self
                .types.routines()
                .proto_functions
                .contains_key(&proto_source_sym)
            || (unit_global_subs.contains_key(name)
                && self
                    .types.routines()
                    .proto_functions
                    .contains_key(&Symbol::intern(&global_single)));
        let imported_proto = imported_real_proto || bare_file_multi;
        let global_family_present = bare_file_module
            && !self
                .types.routines()
                .functions
                .family_keys(&global_single)
                .is_empty();
        // A top-level package-block import such as Zef::CLI's exported
        // `proto MAIN` has no target family to hide: the module's own
        // promoted GLOBAL candidates are the family we are importing.
        // Shadow an imported proto in a lexical scope, or a preloaded
        // GLOBAL family for a bare-file module, but do not shadow a
        // package-qualified proto merely because the source has one.
        let mut function_entries: Vec<(Symbol, Arc<FunctionDef>)> = Vec::new();
        // `MOD::name` can also be a routine the export is not: a `sub name`
        // in the body of a class named like the module (IConv's `class
        // IConv { sub iconv(...) is native }` beside the unit's exported
        // `sub iconv`). The export's own `MOD::EXPORT::ALL::name` alias names
        // the exported routine; when it names another one, import that.
        let export_alias = self
            .types.routines()
            .functions
            .get(&Symbol::intern(&format!("{module}::EXPORT::ALL::{name}")))
            .cloned();
        if !exported_method_candidates
            && let Some(def) = self.types.routines().functions.get(&source_single_sym)
        {
            let def = match &export_alias {
                Some(exported)
                    if !Arc::ptr_eq(exported, def)
                        && def.package.as_str() == module
                        && exported.package != def.package =>
                {
                    exported.clone()
                }
                _ => def.clone(),
            };
            function_entries.push((Symbol::intern(&target_single), def));
        }
        self.types.rebase_family_entries(
            source_single,
            &source_family,
            &target_single,
            &mut function_entries,
        );
        // A unit module's top-level multi candidates are registered under
        // GLOBAL::name/<arity>, while the unit-module export table records
        // the public name under the module. The ordinary exact-key lookup
        // above therefore finds nothing (and the EXPORT::ALL fallback can
        // only recover a single candidate). Reuse the global candidate
        // family when this is a unit export so every dispatch alternative
        // is imported.
        if function_entries.is_empty() && unit_global_subs.contains_key(name) {
            if let Some(def) = self
                .types.routines()
                .functions
                .get(&Symbol::intern(&global_single))
            {
                function_entries.push((Symbol::intern(&target_single), def.clone()));
            }
            let global_family = self.types.routines().functions.family_keys(&global_single);
            self.types.rebase_family_entries(
                &global_single,
                &global_family,
                &target_single,
                &mut function_entries,
            );
            // `GLOBAL::name` is also where the importer's own routine of
            // the name lives: an export with no routine of its own (a
            // candidate-less proto, which lives in the proto table) must
            // not pick that one up as the unit module's (#13994).
            let importer = self.executing_unit_sym_for_module_load();
            function_entries.retain(|(_, def)| {
                def.source_file.as_deref().is_none_or(|file| {
                    self.io.unit_of_source_sym(Some(Symbol::intern(file))) != importer
                })
            });
            // The `GLOBAL::name` family holds this module's candidates only
            // until another compunit's candidates of the same name shared
            // it (a `unit module Core` file loaded as `Pkg::Core` registers
            // under GLOBAL, and its load-time cleanup removes what it put
            // there). The module's own `{module}::EXPORT::ALL::name` alias
            // family is the stable copy: add the candidates the global
            // family no longer carries (`use Test; use Pkg::Core;` lost
            // Core's `trait_mod:<is>` candidate, so `is aliased-by` was an
            // unknown trait).
            let own_alias = format!("{module}::EXPORT::ALL::{name}");
            let own_family = self.types.routines().functions.family_keys(&own_alias);
            let mut own_entries: Vec<(Symbol, Arc<FunctionDef>)> = Vec::new();
            self.types.rebase_family_entries(
                &own_alias,
                &own_family,
                &target_single,
                &mut own_entries,
            );
            for (key, def) in own_entries {
                if !function_entries
                    .iter()
                    .any(|(_, have)| Arc::ptr_eq(have, &def))
                {
                    function_entries.push((key, def));
                }
            }
        }
        // Fallback for a re-import (`use Foo; use Foo :tag`) of a `unit
        // module Foo` sub: the sub is registered under `GLOBAL::name`, not
        // `Foo::name`, and an earlier default `use Foo` already stripped the
        // `GLOBAL::name` alias for a non-DEFAULT export. Restore it from the
        // stable `EXPORT::ALL::name` alias (registered for every non-ALL
        // export) so the tagged re-import makes the sub callable again.
        if function_entries.is_empty() {
            for alias in [
                format!("{module}::EXPORT::ALL::{name}"),
                format!("GLOBAL::EXPORT::ALL::{name}"),
                format!("EXPORT::ALL::{name}"),
            ] {
                if let Some(def) = self
                    .types.routines()
                    .functions
                    .get(&Symbol::intern(&alias))
                    .cloned()
                {
                    function_entries.push((Symbol::intern(&target_single), def));
                }
                let alias_family = self.types.routines().functions.family_keys(&alias);
                self.types.rebase_family_entries(
                    &alias,
                    &alias_family,
                    &target_single,
                    &mut function_entries,
                );
                if !function_entries.is_empty() {
                    break;
                }
            }
        }
        // A bare file's family shares `GLOBAL::name` with the candidates other
        // files keep to themselves: those are no part of this export.
        if let Some(own_unit) = self
            .module
            .module_own_families
            .get(module)
            .and_then(|own| own.declaring_unit_of(&self.io, name))
        {
            function_entries
                .retain(|(_, def)| self.family_visible_to_unit(def.name, def, own_unit));
        }
        let proto_def = self
            .types.routines()
            .proto_functions
            .get(&proto_source_sym)
            .cloned()
            .or_else(|| {
                (unit_global_subs.contains_key(name) || bare_file_module)
                    .then(|| {
                        self.types.routines()
                            .proto_functions
                            .get(&Symbol::intern(&global_single))
                            .cloned()
                    })
                    .flatten()
            });
        if let Some(proto) = self
            .family_proto_of(proto_def.as_ref().filter(|_| imported_real_proto), &function_entries)
        {
            self.add_joined_candidates(name, &proto, &target_single, &mut function_entries);
            self.module.record_imported_proto(target_pkg, name, module, proto, symbol_tags);
        }
        // A proto with no candidates whose body answers the call itself is
        // an ordinary routine (#10696): it imports as one (#13994).
        let bodied_proto = function_entries.is_empty()
            && proto_def.as_ref().is_some_and(|proto| {
                !crate::runtime::lexical_imports::proto_body_only_dispatches(&proto.body)
            });
        if bodied_proto && let Some(proto) = &proto_def {
            function_entries.push((Symbol::intern(&target_single), Arc::clone(proto)));
        }
        if Self::is_monkey_see_no_eval_routine(name)
            && let [(_, def)] = function_entries.as_slice()
        {
            monkey_see_no_eval_def = Some(Arc::clone(def));
        }
        // A block-scoped `use` binds a plain routine in the block's lexical
        // import set instead of aliasing it into the registry (ADR-8751
        // stage 1): code written outside the block, called from inside it,
        // must not see it. A user operator that is no built-in one binds
        // the same way (stage 2, `lexically_bindable_operator`); a proto, a
        // candidate of a built-in operator and `postcircumfix` keep the alias.
        let mut bound_plain_routine = false;
        // A plain `sub infix:<+>` replaces the built-in operator in the
        // importing block (rakudo: the import is a pad declaration that
        // hides CORE's). Its uses all read the set, so it binds as a
        // one-candidate family that shadows the built-in (#17767).
        let mut plain_operator_bound = false;
        if name.contains(":<")
            && crate::lexical_builtin_op::binds_lexically(name)
            && !imported_proto
            && !exported_method_candidates
            && let [(key, def)] = function_entries.as_slice()
            && key.as_str() == target_single
            && self.bind_plain_builtin_operator_lexically(name, &def.clone())
        {
            function_entries.clear();
            plain_operator_bound = true;
        }
        if !plain_operator_bound
            && (!name.contains(":<") || crate::runtime::lexical_imports::lexically_bindable_operator(name))
            && (!imported_proto || bodied_proto)
            && !exported_method_candidates
            && let [(key, def)] = function_entries.as_slice()
            && key.as_str() == target_single
            && self.bind_routine_lexically(name, &def.clone())
        {
            function_entries.clear();
            bound_plain_routine = true;
        }
        // A multi family likewise binds as its dispatcher value (stage 2),
        // when its proto only dispatches. An operator family keeps the
        // alias, except user candidates of a built-in operator whose every
        // use in the block reads the set (`crate::lexical_builtin_op`).
        // (A plain routine bound just above is the whole import: the
        // `GLOBAL::name` proto a bare-file module's family left behind is
        // another file's, not this export's.)
        let family_bound_lexically = if plain_operator_bound {
            true
        } else if bound_plain_routine {
            // The routine is bound; the proto a bare-file module left under
            // `GLOBAL::name` only keeps the family's own handling off.
            proto_def.is_some()
        } else if crate::runtime::lexical_imports::is_trait_mod_family(name) {
            // A trait family a block imports binds in the block's set too
            // (ADR-8751 stage 2), as a dispatcher trait application asks
            // first; a unit's top-level import keeps the registry path.
            !exported_method_candidates
                && self.bind_trait_family_lexically(
                    name,
                    &function_entries,
                    proto_def.as_deref(),
                )
        } else {
            // A user operator that is no built-in one binds as a family
            // too when a block imports it, as its plain `sub` form already
            // does: every use of it is a by-name call that reads the set
            // (#8751). A unit's top-level import keeps the registry path,
            // which a module re-exports from and the parser's chained
            // (`is assoc<list>`) infix reads.
            ((!is_operator && !name.contains(":<"))
                || crate::lexical_builtin_op::binds_lexically(name)
                || (crate::runtime::lexical_imports::lexically_bindable_operator(name)
                    && self.import_runs_in_open_block()))
                && !exported_method_candidates
                && self.bind_family_lexically(name, &function_entries, proto_def.as_deref())
        };
        if family_bound_lexically {
            // A module unit's own top-level `use` is the unit's, whole: the
            // candidates stay visible to it, and a `multi` it declares
            // extends the family in what it exports (#15619). An operator
            // family keeps its own scoping: it is ranked per importer.
            if !name.contains(":<") && self.lexical_import_is_module_unit() {
                self.record_operator_import(
                    name,
                    function_entries.iter().map(|(_, def)| def).chain(&proto_def),
                    false,
                );
            }
            function_entries.clear();
        }
        // An imported `only` sub (no multi candidates) is a single lexical
        // symbol: inside a nested scope it hides every outer candidate of
        // the name, exactly as a locally declared `sub` would. Without
        // this, `{ use Green :harness; ok ... }` merged Green's `ok` next to
        // Test's outer `multi ok` and dispatch picked Test's.
        let imports_only_sub = !function_entries.is_empty()
            && function_entries
                .iter()
                .all(|(key, _)| !key.as_str().contains('/'));
        // The protos this import installs, read before the shadowing below:
        // a bare-file module's own proto lives under the very
        // `GLOBAL::name` key it shadows (the importer's when the import
        // runs at parse time, ADR-17558 §7.19), and read after it the
        // import lost the proto, so the family stopped shadowing a
        // built-in operator (#20131).
        // Interned once, not per `proto_functions` entry: that table grows
        // as this loop imports each export (in hash order), so a per-entry
        // intern also made the import's cost vary from run to run.
        let global_proto_key = (unit_global_subs.contains_key(name) || bare_file_module)
            .then(|| Symbol::intern(&format!("GLOBAL::{name}")));
        let proto_entries: Vec<(Symbol, Arc<FunctionDef>)> =
            [Some(proto_source_sym), global_proto_key]
                .into_iter()
                .flatten()
                .filter(|_| !family_bound_lexically)
                .filter_map(|k| self.types.routines().proto_functions.get(&k).cloned())
                .map(|v| (Symbol::intern(&target_single), v))
                .collect();
        let extends_import = imported_before && !imported_real_proto && !imports_only_sub;
        if !family_bound_lexically
            && !extends_import
            && (((imported_proto || imports_only_sub)
                && !self.module.import_scope_stack.is_empty())
                || global_family_present)
        {
            self.shadow_imported_proto_family(&target_single);
        }
        // An operator family becomes scoped by being imported (#9944); any
        // other family only when its declaring compunit already scoped it
        // (`scope_unit_multi_families`, #11004) -- this import is then what
        // makes it visible here. A module may export the `proto` alone, whose
        // candidates then come with it (#23071).
        let imported_protos = if is_operator { &[][..] } else { &proto_entries[..] };
        self.record_operator_import(
            name,
            function_entries.iter().chain(imported_protos).map(|(_, def)| def),
            is_operator,
        );
        let mut installed_keys: Vec<Symbol> = Vec::with_capacity(function_entries.len());
        for (k, v) in function_entries {
            let ks = k.resolve();
            if ks.contains('/') {
                // A multi candidate. Two modules exporting candidates of the
                // same multi (JSON::OptIn / JSON::Name / JSON::Class each
                // export a `trait_mod:<is>`) land on the SAME target key
                // (`GLOBAL::trait_mod:<is>/2`), so a plain insert would let
                // the last `use` overwrite every earlier module's
                // candidates. Chain into the first free `__mN` slot
                // instead, and skip candidates already installed (a
                // re-import of the same module must stay idempotent).
                self.note_lexical_import_candidate(name, &v);
                let (key, inserted) = self.types.import_multi_candidate_merged(&ks, v);
                if inserted {
                    self.log_import_write(crate::runtime::ImportWrite::Function(key, None));
                }
                installed_keys.push(key);
            } else {
                let prior = self.types.routines().functions.get(&k).cloned();
                self.log_import_write(crate::runtime::ImportWrite::Function(k, prior));
                self.types.routines_mut().functions_mut().insert(k, v);
                installed_keys.push(k);
            }
        }
        // Function set changed: invalidate the name-keyed resolution caches
        // (multi_candidates_cache), and evict the installed keys' base
        // names from `fn_keys_by_base` (#9170).
        self.invalidate_fn_resolution_changing_keys(installed_keys);

        for (k, v) in proto_entries {
            let prior = self.types.routines().proto_functions.get(&k).cloned();
            self.log_import_write(crate::runtime::ImportWrite::Proto(k, prior));
            self.types.routines_mut().proto_functions_mut().insert(k, v);
        }
        // `has_proto` consults the `proto_subs` name set, not just
        // `proto_functions`, so an imported proto has to be recorded there
        // under the importing package too. (Before unit-module routines
        // registered under their own package, a module's proto was already
        // in `proto_subs` as `GLOBAL::name` and this was invisible.)
        // A bare file's exported `multi infix:<op>` candidates are NOT a
        // `proto`: recording the name in `proto_subs` made the operator
        // look shadowed, so a core candidate never competed with them
        // (Color's `infix:<*>` made CSS::Units' own `($v * $n)` recurse).
        let records_proto_name =
            imported_real_proto || (bare_file_multi && !name.starts_with("infix:<"));
        if records_proto_name && !family_bound_lexically {
            let was_present = self.types.routines().proto_subs_contains(&target_single);
            if !was_present {
                self.log_import_write(crate::runtime::ImportWrite::ProtoSub(
                    target_single.clone(),
                    false,
                ));
            }
            self.types.routines_mut().proto_subs_insert(target_single.clone());
        }

        // A `token`/`rule`/`regex` marked `is export` lives in
        // `Registry::token_defs`, not `functions`, and a lexical one is
        // dropped when the module's scope exits — so it is re-installed
        // here from the defs captured at declaration time. Registering it
        // under the importing package is what makes `&name` (a lazy
        // by-name Routine) and `<name>` inside the importer's own regexes
        // both resolve.
        let exported_token = self
            .module
            .world
            .exported_token_defs
            .read()
            .get(module)
            .and_then(|m| m.get(name))
            .cloned();
        if let Some(defs) = exported_token {
            let key = Symbol::intern(&target_single);
            let prior = std::sync::Arc::make_mut(&mut self.types.routines_mut().token_defs)
                .insert(key, defs);
            // A `use` in a block imports the token for that block only
            // (#21409): its scope's pop restores what this replaced.
            self.log_import_write(crate::runtime::ImportWrite::TokenDefs(key, prior));
            crate::runtime::regex_parse::TOKEN_DEFS_GEN
                .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            crate::runtime::token_scope_stamps::note_unscoped_change();
        }

        // If this exported sub carried a trait-modified value (e.g. a role
        // mixed in via a custom `is` trait), restore it as the `&name` env
        // binding so `&name ~~ Role` works after import.
        let exported_value = self
            .module
            .world
            .exported_sub_values
            .read()
            .get(module)
            .and_then(|m| m.get(name))
            .cloned();
        if let Some(val) = exported_value {
            let bare_key = format!("&{name}");
            self.import_env_insert(&bare_key, val);
        }
        monkey_see_no_eval_def
    }
}
