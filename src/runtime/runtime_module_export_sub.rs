//! Custom module export via `sub EXPORT`.
//!
//! A module may define `sub EXPORT(...)` which Raku calls with the `use`
//! arguments and whose return `Map` (or list of `Map`s) names the symbols to
//! install into the importing scope. mutsu calls it at module-load time (see
//! `load_module`), after the module body has run and its subs are registered.
use super::*;
use crate::value::ValueView;

/// A module's EXPORT, remembered across the first load so a re-`use` of the
/// already-loaded module can run it again with the new import's arguments
/// (Raku runs `sub EXPORT` on every import, not once per process).
#[derive(Clone)]
pub(crate) enum ModuleExportDef {
    /// The module's own `sub EXPORT`, together with the module-scope env it
    /// was first called in. Raku's `EXPORT` is a closure over its own
    /// compunit, so a re-`use` of an already-loaded module has to run it there
    /// too: the new importer's scope holds none of the module's lexicals, and
    /// `NativeLibs`' `Map.new('NativeCall' => NativeCall, ...)` quietly
    /// degraded to the *bareword string* `"NativeCall"` when re-run against it
    /// -- which then shadowed the real package for the importer.
    ///
    /// Every registered `EXPORT` candidate is kept, not just the one the first
    /// import dispatched to: a `multi sub EXPORT` picks its candidate by the
    /// `use` arguments, and a later import may pass different ones
    /// (FINALIZER's `use FINALIZER <class-only>` in a helper module, then a
    /// plain `use FINALIZER;` in the test).
    Sub(
        Vec<(crate::symbol::Symbol, Arc<FunctionDef>)>,
        crate::env::Env,
    ),
    /// An `&EXPORT` the module imported from another module's EXPORT map
    /// (the Slangify pattern).
    Value(Value),
}

impl Interpreter {
    /// Bind `$*LANG` for the duration of a `sub EXPORT` call.
    ///
    /// In Rakudo `EXPORT` runs at *compile* time of the importing unit, where
    /// `$*LANG` is the live language object; a module that adds a slang reads
    /// it there (`$*LANG.define_slang`, `$*LANG.set_how`). mutsu runs `EXPORT`
    /// at module-load time instead, so nothing would otherwise bind it and the
    /// whole registration died on `Nil`. Bind the same minimal `CompLang`
    /// handle the parse-time activation sub-interpreter uses (ADR-0026 §4), so
    /// one EXPORT body works in both. Only ever *adds* the binding: an
    /// activation run has already put its own there.
    fn bind_compile_time_lang(&mut self) {
        if self.env.get("*LANG").is_none() {
            self.env.insert(
                "*LANG".to_string(),
                crate::runtime::slang_activation::comp_lang_instance(),
            );
        }
    }

    /// Put `caller_env` back as the current env after module code ran in
    /// `self.env`, but keep that code's writes to dynamic variables the
    /// caller already owned.
    ///
    /// A `$*x` belongs to the dynamic scope that *declared* it, not to the
    /// module that assigns it, so a `sub EXPORT { $*PACKAGE_LOADED++ }` has to
    /// leave the importer's counter incremented — that is how a module reports
    /// a load-time fact, and how `modules/if/`'s own suite counts loads
    /// (#8229). The wholesale restore this replaces dropped those writes along
    /// with EXPORT's params and locals, which is the only thing it is actually
    /// there to drop (see `apply_module_export`).
    ///
    /// Only keys the caller already had are carried over, so a dynamic the
    /// module declared for itself still dies with the load.
    /// Register the importer's env for the hook call about to be made at the
    /// current call depth (see `ModuleState::export_hook_importer_envs`).
    // Cost: O(1).
    fn push_hook_importer_env(&mut self, env: crate::env::Env) {
        let depth = self.call_frames.len();
        self.module.export_hook_importer_envs.push((depth, env));
    }

    /// The importer's env after the hook returned or died, with any write an
    /// inline `CATCH` of the importer made while the hook was running.
    // Cost: O(1).
    fn pop_hook_importer_env(&mut self) -> crate::env::Env {
        self.module
            .export_hook_importer_envs
            .pop()
            .map(|(_, env)| env)
            .unwrap_or_else(|| self.env.clone())
    }

    fn restore_caller_env_keeping_dynamics(&mut self, mut caller_env: crate::env::Env) {
        for (key, value) in &self.env {
            if key.is_dynamic_var_env_key()
                && caller_env.contains_key_sym(*key)
                && caller_env.get_sym(*key) != Some(value)
            {
                caller_env.insert_sym(*key, value.clone());
            }
        }
        self.env = caller_env;
    }


    /// If the just-loaded module defined `sub EXPORT`, call it with the `use`
    /// arguments and install the symbols from its returned `Map`(s) into the
    /// caller's scope. `EXPORT` itself is special (never an export), so it is
    /// removed from the registry afterwards to avoid leaking as a callable.
    ///
    /// `module_env` is a snapshot of `self.env` taken right after the module's
    /// own body finished running, before the load's env restoration (dropping
    /// the module's transitively-`use`d packages that don't belong to the
    /// importer, restoring the loading scope's own plain bindings, etc.)
    /// stripped it back down. `sub EXPORT` is part of the module's own
    /// closure, so it must see everything the mainline could see while it
    /// runs -- e.g. NativeLibs' `Map.new('NativeCall' => NativeCall, ...)`
    /// needs `NativeCall` still bound to its package, not gone the way
    /// `leaked_packages` (`run_modules.rs`) already dropped it by the time
    /// this is called. Running EXPORT against the (already-restored) current
    /// `self.env` instead degrades that bareword to the plain string
    /// `"NativeCall"`, which then shadows the real package for every importer
    /// (#7806).
    pub(super) fn apply_module_export(
        &mut self,
        export_args: Vec<Value>,
        module_env: crate::env::Env,
    ) -> Result<(), RuntimeError> {
        // An `&EXPORT` this module imported from another module's EXPORT map
        // (the Slangify pattern) becomes this module's own EXPORT. Consume the
        // record either way so it cannot go stale; the module's own
        // `sub EXPORT` wins when both exist.
        let inherited = self
            .module
            .module_load_stack
            .last()
            .cloned()
            .and_then(|m| self.module.pending_inner_export_subs.remove(&m));
        // This module's exports go to the importer *below* it on the load
        // stack (None when a user script is the importer).
        let importer = self.module.module_load_stack.iter().rev().nth(1).cloned();
        // The module body runs under GLOBAL, so `sub EXPORT` registers as
        // `GLOBAL::EXPORT`. Only participate when it is actually present.
        // A custom EXPORT hook may be a multi, whose candidates are stored
        // under arity-suffixed keys rather than the bare name. Dispatch on the
        // actual `use` arguments first (Red's `multi EXPORT(+@experimentals)`,
        // FINALIZER's `multi EXPORT()` / `multi EXPORT('class-only')`), then
        // fall back to the ordinary hook.
        // Candidate selection runs the candidates' `where` clauses, and an
        // EXPORT multi may ask the language (`$*LANG.know_how: $^how`) there.
        let lang_was_bound = self.env.get("*LANG").is_some();
        self.bind_compile_time_lang();
        let hook = self.resolve_export_hook(&export_args);
        if !lang_was_bound {
            self.env.remove("*LANG");
        }
        let Some(def) = hook else {
            if let Some(export_sub) = inherited {
                // Same env discipline as the compiled path below: the imported
                // EXPORT's effects are its return value, not caller-env writes.
                let caller_env = self.env.clone();
                self.env = module_env;
                self.bind_compile_time_lang();
                self.bind_compile_time_resolver();
                self.push_hook_importer_env(caller_env);
                let hook_args = export_args.clone();
                let result = self.call_sub_value(export_sub.clone(), export_args);
                let caller_env = self.pop_hook_importer_env();
                // The caller's env comes back whether the hook returned or died:
                // a `die` must not leave the importer running in the module's env.
                self.restore_caller_env_keeping_dynamics(caller_env);
                let result = result?;
                let recorded = self
                    .module
                    .module_load_stack
                    .last()
                    .cloned()
                    .is_some_and(|m| self.record_parse_time_hook_result(&m, &hook_args, &result));
                if !recorded {
                    self.install_hook_result(&result, importer.as_deref());
                }
                if let Some(m) = self.module.module_load_stack.last().cloned() {
                    self.module
                        .module_export_defs
                        .insert(m, ModuleExportDef::Value(export_sub));
                }
            }
            return Ok(());
        };
        // Run EXPORT through the compiled call path (not the tree-walk
        // `call_function` slow path): its params become real local slots, so a
        // sub the EXPORT returns can capture a use-argument (`sub EXPORT($x)
        // { Map.new: '&f' => sub { ...$x... } }`).
        //
        // Snapshot the CALLER's env (not the module's) so it can be restored
        // after the call: the call's scalar return-merge writes EXPORT's own
        // params/locals (`$x`, a `my $y`) back into whatever `self.env` is at
        // return time as their post-return values. A sub EXPORT returns that
        // closes over such a lexical carries the correct captured value, but a
        // later bareword call of it merges the caller env with `merge_all`
        // (keep-existing) semantics — so the leaked stale entry would shadow
        // the capture. Dropping EXPORT's env writes keeps the caller env
        // clean; EXPORT's real effects are its return value and control flow
        // (die/note/exit), not caller-env mutation.
        let empty_fns = crate::opcode::CompiledFns::default();
        let caller_env = self.env.clone();
        self.env = module_env.clone();
        self.bind_compile_time_lang();
        self.bind_compile_time_resolver();
        // Anchor the call to the module's own compunit. `EXPORT` is the
        // module's code, so a prelude splice made into the module's unit (the
        // NativeCall `trait_mod:<is>` candidates `NativeLibs` introspects) has
        // to be visible while it runs -- `prelude_visible_here` otherwise hides
        // it as soon as the importer's frames are what the unit walk reaches.
        let saved_unit = self.current_unit;
        self.current_unit = self.io.unit_of_declaring_file(def.source_file.as_deref());
        let hook_args = export_args.clone();
        self.push_hook_importer_env(caller_env);
        let result = self.call_export_hook_def(&def, export_args, &empty_fns);
        let caller_env = self.pop_hook_importer_env();
        self.current_unit = saved_unit;
        // The caller's env comes back whether the hook returned or died (a hook
        // that `die`s on a bad `use` argument must not leave the importer
        // running in the module's env, #16968).
        self.restore_caller_env_keeping_dynamics(caller_env);
        let result = result?;
        // `EXPORT` must not itself become a callable in (or leak from) the
        // module; drop every registered `EXPORT` routine now that it has run,
        // keeping the candidates for a later import's re-run.
        let candidates = self.export_routine_candidates();
        self.remove_export_routine();
        let mut recorded = false;
        if let Some(m) = self.module.module_load_stack.last().cloned() {
            self.record_eval_hook_result(&m, &hook_args, &result);
            recorded = self.record_parse_time_hook_result(&m, &hook_args, &result);
        }
        if !recorded {
            self.install_hook_result(&result, importer.as_deref());
        }
        if let Some(m) = self.module.module_load_stack.last().cloned() {
            // `module_env` is the module's own scope: a re-`use` of an
            // already-loaded module re-runs EXPORT there too (see
            // `rerun_module_export`), since the new importer's own scope
            // holds none of the module's lexicals.
            self.module
                .module_export_defs
                .insert(m, ModuleExportDef::Sub(candidates, module_env));
        }
        Ok(())
    }

    /// Call a module's `sub EXPORT` hook in the package it was written in.
    ///
    /// The hook is declared at its file's top level, so its body runs in that
    /// file's package (GLOBAL), not in the importer's: a `class Graph::Grid` it
    /// declares must not be nested under whatever package the `use` sits in
    /// (`unit module Graph::RandomMaze`, which would otherwise own a
    /// `Graph::RandomMaze::Graph::Grid` that its own routines cannot name). The
    /// def was registered while the importing package was current, so its
    /// declaring package is rewritten for the call.
    // Cost: O(|def|) when the def's package is not GLOBAL (a def clone), else O(1).
    fn call_export_hook_def(
        &mut self,
        def: &Arc<FunctionDef>,
        export_args: Vec<Value>,
        fns: &crate::opcode::CompiledFns,
    ) -> Result<Value, RuntimeError> {
        let global = crate::symbol::wk::global_package();
        let saved_package = self.current_package_sym();
        self.set_current_package_sym(global);
        let result = if def.package == global {
            self.compile_and_call_function_def(def, export_args, fns)
        } else {
            let mut at_top_level = (**def).clone();
            at_top_level.package = global;
            self.compile_and_call_function_def(&Arc::new(at_top_level), export_args, fns)
        };
        self.set_current_package_sym(saved_package);
        result
    }

    /// Re-run an already-loaded module's remembered EXPORT for a new import
    /// (its returned map may depend on the `use` arguments). No-op for modules
    /// without one.
    pub(super) fn rerun_module_export(&mut self, module: &str) -> Result<(), RuntimeError> {
        let Some(def) = self.module.module_export_defs.get(module).cloned() else {
            return Ok(());
        };
        // The block's `use` runs at compile time in rakudo: its hook sees the
        // importing unit as `$*CU` (#15371).
        let _compile_phase = crate::unit_source_text::ReopenCompilePhaseGuard::enter();
        let export_args = self
            .module
            .pending_use_export_args
            .take()
            .unwrap_or_default();
        // The parse already ran this `use`'s hook, when it loaded the module
        // at compile time (ADR-17558): install that map.
        let site = std::mem::take(&mut self.module.pending_use_site);
        // A run for the parse (`run_export_hook_for_parse`) is the one that
        // records a map; it installs none.
        let for_parse = std::mem::take(&mut self.module.export_hook_run_for_parse);
        if !for_parse
            && let Some((result, generated)) =
                self.take_parse_time_hook_result(module, &export_args, site)
        {
            let importer = self.module.module_load_stack.last().cloned();
            self.module.pending_generated_lexicals = generated;
            // An `EVAL` pre-run that meets it keeps it for the `use` it lifts.
            self.record_eval_hook_result(module, &export_args, &result);
            self.install_hook_result(&result, importer.as_deref());
            return Ok(());
        }
        // The `EVAL` pre-run already ran this `use`'s hook: install its map.
        // A pre-run itself always runs the hook: every `use` runs it at BEGIN
        // time, a repeated `use M; use M` twice.
        if !self.module.eval_hook_recording
            && let Some((result, generated)) = self.replay_eval_hook_result(module, &export_args)
        {
            let importer = self.module.module_load_stack.last().cloned();
            self.module.pending_generated_lexicals = generated;
            self.install_hook_result(&result, importer.as_deref());
            return Ok(());
        }
        let hook_args = export_args.clone();
        let mut saved_env = self.env.clone();
        let result = match def {
            ModuleExportDef::Sub(candidates, mut module_env) => {
                // Re-dispatch among the remembered candidates with THIS
                // import's arguments. They are installed only for the lookup:
                // whatever `EXPORT` the importer itself declares is hidden
                // meanwhile and put back afterwards.
                let hidden = self.hide_export_routines();
                self.restore_export_routines(candidates);
                let d = self.resolve_export_hook(&export_args);
                self.remove_export_routine();
                let Some(d) = d else {
                    self.restore_export_routines(hidden);
                    return Ok(());
                };
                let empty_fns = crate::opcode::CompiledFns::default();
                overlay_caller_dynamics(&mut module_env, &saved_env);
                self.env = module_env;
                self.bind_compile_time_lang();
                self.bind_compile_time_resolver();
                // Same compunit anchoring as the first-load path above.
                let saved_unit = self.current_unit;
                self.current_unit = self.io.unit_of_declaring_file(d.source_file.as_deref());
                // The module's own multi/proto families may have been dropped
                // with an earlier importing block's scope; EXPORT reads them
                // through `UNIT::` (#11246).
                let reinstated = self.reinstate_own_families(module);
                self.module.module_scope_runs += 1;
                self.push_hook_importer_env(saved_env.clone());
                let r = self.call_export_hook_def(&d, export_args, &empty_fns);
                saved_env = self.pop_hook_importer_env();
                self.module.module_scope_runs -= 1;
                self.remove_reinstated_families(reinstated);
                self.current_unit = saved_unit;
                // Calling the hook registers it again: drop it, as the first
                // load's call does, before the importer's own hooks come back.
                self.remove_export_routine();
                self.restore_export_routines(hidden);
                r
            }
            ModuleExportDef::Value(v) => {
                self.bind_compile_time_lang();
                self.bind_compile_time_resolver();
                self.push_hook_importer_env(saved_env.clone());
                let r = self.call_sub_value(v, export_args);
                saved_env = self.pop_hook_importer_env();
                r
            }
        };
        // The importer's env comes back whether the hook returned or died.
        // (`?` before this left the importer in the module's env, so a closure's
        // by-name `@`/`%` captures read `Nil` after a failed `use`, #16968.)
        // Same discipline as the first-load path: EXPORT's own lexicals go,
        // the importer's dynamics keep whatever EXPORT wrote (#8229). Raku
        // runs `sub EXPORT` on every import, so a re-`use` must report its
        // load the same way the first one did.
        self.restore_caller_env_keeping_dynamics(saved_env);
        let result = result?;
        let importer = self.module.module_load_stack.last().cloned();
        self.record_eval_hook_result(module, &hook_args, &result);
        // A parse that runs the hook for its `use` (`run_export_hook_for_parse`)
        // keeps the map for the `use`'s import in position.
        if for_parse && self.record_parse_time_hook_result(module, &hook_args, &result) {
            return Ok(());
        }
        self.install_hook_result(&result, importer.as_deref());
        Ok(())
    }

    /// Run the `sub EXPORT` of `module`, which an earlier `use` loaded, for the
    /// `use` the parser has reached (ADR-17558): the hook runs once, now, and
    /// its map is kept for the statement's import in position
    /// (`take_parse_time_hook_result`), as for a first load.
    // Cost: the hook's own run.
    pub(crate) fn run_export_hook_for_parse(&mut self, module: &str) -> Result<(), RuntimeError> {
        // The hook's importer sits one load deeper than the parse, as when
        // the module's own load runs it (`parse_time_hook_depth`).
        self.module.module_load_stack.push(module.to_string());
        self.module.export_hook_run_for_parse = true;
        let result = self.rerun_module_export(module);
        self.module.export_hook_run_for_parse = false;
        self.module.module_load_stack.pop();
        result
    }



    /// Keep `result`, the map the hook of `module` returned for `args`, when
    /// an `EVAL` pre-run is running it.
    // Cost: O(1) when not recording; else one key build and table write.
    fn record_eval_hook_result(&mut self, module: &str, args: &[Value], result: &Value) {
        if self.module.eval_hook_recording {
            let key = hook_replay_key(module, args);
            let generated = self.module.pending_generated_lexicals.clone();
            self.module
                .eval_hook_results
                .insert(key, (result.clone(), generated));
        }
    }

    /// Keep `result`, the map the hook of `module` returned for `args`, when
    /// a parse-time load of the unit's `use` is running it: the hook's
    /// importer is the unit (`parse_time_hook_depth`), not a module the load
    /// pulls in. The map, and the declarations the hook merged into its
    /// importer, are then installed by the `use`'s import in position, inside
    /// the scope (block, `EVAL` region) it imports into, not here. Returns
    /// whether the parse-time run is done with them: kept, or dropped for a
    /// hook the import must run again.
    // Cost: O(1) when not recording; else one key build and queue push.
    fn record_parse_time_hook_result(
        &mut self,
        module: &str,
        args: &[Value],
        result: &Value,
    ) -> bool {
        if self.module.parse_time_hook_depth != Some(self.module.module_load_stack.len()) {
            return false;
        }
        let reached_importer = crate::runtime::compile_time_use::take_hook_reached_importer();
        let site = self.module.parse_time_hook_site;
        let key = parse_time_hook_key(module, args, site);
        let mut generated = std::mem::take(&mut self.module.pending_generated_lexicals);
        // A `use` inside a block loads under a preload scope: a declaration
        // the hook merged into the unit (`set-unit`) belongs to the unit, not
        // to the block, so it is bound now, past the scope's rollback, as the
        // BEGIN-time preload binds it (`install_unit_generated_lexical`).
        if self.module.in_preload_scope() {
            let (unit, block): (Vec<_>, Vec<_>) =
                generated.into_iter().partition(|(into_block, _, _)| !*into_block);
            for (_, name, value) in unit {
                self.install_unit_generated_lexical(name, value, None);
            }
            generated = block;
        }
        // The loaded facts read what the hook binds whether or not the map is
        // kept for the import.
        self.module
            .parse_time_hook_fact_maps
            .entry(key.clone())
            .or_default()
            .push(result.clone());
        // A hook that attached a phaser through `$*R` runs again at the
        // import, where the attach takes effect; its map is that run's. A
        // `Str.AST` parse's hook runs keep nothing: the `EVAL` of the tree
        // compiles its `use`s again (`compile_time_use::parse_is_for_ast`).
        if reached_importer || crate::runtime::compile_time_use::parse_is_for_ast() {
            return true;
        }
        self.module
            .parse_time_hook_results
            .entry(key)
            .or_default()
            .push_back((site, result.clone(), generated));
        true
    }

    /// Whether a map the hook of `module` returned at parse time, still to be
    /// installed, binds `&MAIN`: the module hands its `MAIN` over to the
    /// unit, so the load keeps the candidates (`remove_leaked_main_routines`).
    // Cost: O(r * m), r = recorded maps of `module`, m = their entries.
    pub(super) fn parse_time_hook_exports_main(&self, module: &str) -> bool {
        self.module
            .parse_time_hook_results
            .iter()
            .filter(|(key, _)| {
                key.strip_prefix(module).is_some_and(|rest| {
                    rest.is_empty() || rest.starts_with(['\u{1f}', '\u{1e}'])
                })
            })
            .flat_map(|(_, queue)| queue.iter())
            .any(|(_, map, _)| export_map_binds(map, "&MAIN"))
    }


    /// The map a parse-time load got from the hook of `module` for `args`
    /// for the `use` statement at parse site `site`. Every run of that
    /// statement (a block entered again, a routine called again) installs the
    /// same map, as rakudo runs the hook once, when it compiles the `use`.
    /// An import with no site (`0`: its `use` was not loaded at parse time)
    /// takes only a map recorded without one, once: a map recorded for
    /// another statement is that statement's.
    // Cost: O(1) when nothing was recorded; else one key build and lookup,
    // plus O(q) to find the site, q = the maps recorded for the key.
    fn take_parse_time_hook_result(
        &mut self,
        module: &str,
        args: &[Value],
        site: u32,
    ) -> Option<(Value, Vec<crate::runtime::module_state::GeneratedLexical>)> {
        if self.module.parse_time_hook_results.is_empty() {
            return None;
        }
        let key = parse_time_hook_key(module, args, site);
        let queue = self.module.parse_time_hook_results.get_mut(&key)?;
        if site != 0 {
            return queue
                .iter()
                .find(|(recorded, _, _)| *recorded == site)
                .map(|(_, map, generated)| (map.clone(), generated.clone()));
        }
        let entry = queue
            .iter()
            .position(|(recorded, _, _)| *recorded == 0)
            .and_then(|at| queue.remove(at));
        if queue.is_empty() {
            self.module.parse_time_hook_results.remove(&key);
        }
        entry.map(|(_, map, generated)| (map, generated))
    }

    /// The map a pre-run already got from the hook of `module` for `args`.
    // Cost: O(1) when nothing was recorded; else one key build and lookup.
    fn replay_eval_hook_result(
        &self,
        module: &str,
        args: &[Value],
    ) -> Option<(Value, Vec<crate::runtime::module_state::GeneratedLexical>)> {
        if self.module.eval_hook_results.is_empty() {
            return None;
        }
        self.module
            .eval_hook_results
            .get(&hook_replay_key(module, args))
            .cloned()
    }

    /// Install what a `sub EXPORT` produced for its importer: the map it
    /// returned, then the declarations it merged into the importer's scope
    /// while it ran (`pending_generated_lexicals`).
    // Cost: O(s), s = symbols installed.
    fn install_hook_result(&mut self, result: &Value, importer: Option<&str>) {
        self.install_export_map(result, importer);
        let generated = std::mem::take(&mut self.module.pending_generated_lexicals);
        for (into_block, name, value) in generated {
            if into_block {
                self.install_export_symbol(name, value, importer);
            } else {
                self.install_unit_generated_lexical(name, value, importer);
            }
        }
    }


    /// Install a declaration a `sub EXPORT` merged into its importing unit
    /// (`set-unit`). At the unit's top level that is where an export goes
    /// anyway. A `use` inside a block runs its hook twice: in the BEGIN-time
    /// preload at the head of the unit (`push_preload_scope`), whose installs
    /// are otherwise dropped, and again where the block's `use` stands. The
    /// unit's declaration belongs to the first: it is bound in the unit's env
    /// there, past the preload scope's rollback, so it outlives the block.
    // Cost: as `install_export_symbol`.
    fn install_unit_generated_lexical(&mut self, key: String, value: Value, importer: Option<&str>) {
        if importer.is_some() || !self.module.in_preload_scope() {
            self.install_export_symbol(key, value, importer);
            return;
        }
        let value = if key.starts_with(['$', '@', '%']) {
            value
        } else {
            value.into_deref()
        };
        match key.chars().next() {
            Some('$') => {
                self.env.insert_sym(Symbol::intern(&key[1..]), value);
            }
            Some('&' | '@' | '%') => {
                self.env.insert_sym(Symbol::intern(&key), value);
            }
            _ => {
                self.module
                    .export_term_override_names
                    .insert(Symbol::intern(&key));
                let term_key = crate::runtime::term_names::term_key(&key);
                self.env.insert_sym(Symbol::intern(&term_key), value.clone());
                self.env.insert_sym(Symbol::intern(&key), value);
            }
        }
    }

    /// Install the symbols named by an `EXPORT` return value. Accepts a single
    /// `Map`/`Hash` (`'&name' => sub {...}`, `'$name' => value`) or a list of
    /// them (recursing), matching `sub EXPORT { Map.new: ... }` and the
    /// multi-tag `%(...)` form.
    fn install_export_map(&mut self, val: &Value, inner_export_importer: Option<&str>) {
        match val.view() {
            ValueView::Hash(gc) => {
                let pairs: Vec<(String, Value)> =
                    gc.map.iter().map(|(k, v)| (k.clone(), v.clone())).collect();
                for (key, value) in pairs {
                    self.install_export_symbol(key, value, inner_export_importer);
                }
            }
            ValueView::Array(items, ..) => {
                let items: Vec<Value> = items.iter().cloned().collect();
                for item in items {
                    self.install_export_map(&item, inner_export_importer);
                }
            }
            // A stash is a Map of its symbols (`sub EXPORT { Mod::EXPORT::ALL:: }`).
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if crate::value::types::is_stash_class_name(class_name.as_str()) => {
                let symbols = attributes.as_map().get(crate::sym!("symbols")).cloned();
                if let Some(symbols) = symbols {
                    self.install_export_map(&symbols, inner_export_importer);
                }
            }
            _ => {}
        }
    }

    /// Install one exported symbol under its sigilled name (`&greet`, `$foo`,
    /// `@bar`, `%baz`) into the current (caller's) scope. An exported operator
    /// sub is also registered with the parser so runtime-parsed code (EVAL)
    /// recognizes the new operator symbol.
    fn install_export_symbol(
        &mut self,
        key: String,
        value: Value,
        inner_export_importer: Option<&str>,
    ) {
        // A `&name` binds the routine itself. An EXPORT map built from `:p`
        // pairs (`UNIT::{"&$_"}:p`, String::Utils' selective import) carries
        // each value in the stash element's container, and a bare call of the
        // imported name would otherwise try to invoke that Scalar. A
        // sigilless key (a type or term, `UNIT::{$_}:p` for `my class`) binds
        // the value itself just the same: a type object is never held in a
        // Scalar, and the wrapped one hid the class from call-position
        // resolution (`LicenseId("0BSD")` in SBOM::CycloneDX).
        let value = if key.starts_with('&') || !key.starts_with(['$', '@', '%']) {
            value.into_deref()
        } else {
            value
        };
        self.note_imported_core_type_name(&key, &value);
        // An exported `&EXPORT` imported *by a module being loaded* becomes
        // that module's own EXPORT for its importers (the Slangify pattern),
        // not an env-visible callable — EXPORT is special and never leaks.
        if key == "&EXPORT"
            && let Some(importer) = inner_export_importer
        {
            self.module
                .pending_inner_export_subs
                .insert(importer.to_string(), value);
            return;
        }
        // The BEGIN-time preload of a module a nested block `use`s
        // (`push_preload_scope`) only loads it: the block's own `use` re-runs
        // the hook where the import belongs (`rerun_module_export`). A value
        // it installed here would stay in the unit's env for good, visible
        // after the block (`{ use M }; EVAL '$x'`, `hf()`). Only the user
        // program's preload: a module's own nested block keeps the hook's
        // routines, which a sub hoisted to the head of that block calls
        // before the block's `use` runs (#8564).
        if inner_export_importer.is_none()
            && self
                .module
                .import_scope_stack
                .last()
                .is_some_and(|scope| !scope.scope_classes)
        {
            return;
        }
        let sigil = key.chars().next();
        // A package-qualified term handed to a module (`'Graph::Grid' =>
        // Graph::Grid`) belongs to the importing module's scope, not to the
        // hook module whose load is innermost here: file it for the importer,
        // which folds it into its own scope when its load finishes. An
        // unqualified term reaches the importer's routines through its lexical
        // import set instead.
        if let Some(importer) = inner_export_importer
            && sigil.is_none_or(|c| c.is_alphanumeric() || c == '_')
            && crate::qualified::is_qualified_str(&key)
        {
            // Under its term key as well: a routine reads the name through it.
            let term_key = crate::runtime::term_names::term_key(&key);
            for k in [term_key, key.clone()] {
                self.module.importer_export_terms.push((
                    importer.to_string(),
                    k,
                    value.clone(),
                ));
            }
        }
        // A hook that hands out the candidates of a built-in operator adds to
        // the operator, as an `is export` import does: a call none of them
        // accepts (`!` of a Failure, with only `Red::AST` candidates) is the
        // operator's own.
        let value = match sigil {
            Some('&')
                if crate::runtime::lexical_imports::extends_builtin_operator(&key[1..])
                    && matches!(value.view(), ValueView::Sub(data)
                        if data.env.get_sym(crate::symbol::wk::multi_dispatch_candidates()).is_some()
                            && data.env.get_sym(crate::symbol::wk::multi_dispatch_builtin_fallback()).is_none()) =>
            {
                Self::with_builtin_operator_fallback(value)
            }
            _ => value,
        };
        if let Some('&') = sigil {
            let op = &key[1..];
            // A bareword call of this name must keep re-checking `env` for
            // this installed value instead of caching straight through to a
            // same-named package sub (#8746) — see the field's doc comment.
            self.module
                .export_amp_override_names
                .insert(crate::symbol::Symbol::intern(op));
            if op.starts_with("postcircumfix") {
                self.module.export_amp_overrides_subscript = true;
            }
            if let Some(file) = self.executing_source_file_for_module_load() {
                self.module.unit_imported_callables.insert(
                    (
                        crate::symbol::Symbol::intern(&file),
                        crate::symbol::Symbol::intern(op),
                    ),
                    value.clone(),
                );
            }
            let normalized_op = crate::runtime::accessors::normalize_categorical_operator_name(op);
            if matches!(
                op.split_once(":<").map(|(c, _)| c),
                Some("prefix" | "postfix" | "infix" | "circumfix" | "postcircumfix")
            ) {
                crate::runtime::cow_table_mut(&mut self.module.imported_operator_names)
                    .insert(op.to_string());
                if normalized_op != op {
                    crate::runtime::cow_table_mut(&mut self.module.imported_operator_names)
                        .insert(normalized_op.clone());
                }
            }
            // Exported: visible in the importing unit, and only there (#9944).
            self.record_infix_import_gate(&normalized_op);
            if normalized_op.starts_with("infix:<") {
                // A value of any signature, and none of its candidates is
                // known to have been declared under the operator's name.
                self.note_infix_decl(&normalized_op, false, &[]);
            }
            // A compunit-scoped family the value belongs to becomes visible
            // to the importing unit, as an `is export` import makes it (#11004).
            self.grant_scoped_family_import(&normalized_op, &value);
        }
        // The importing block declares the name itself (ADR-8751): the hook's
        // value goes to that binding, not into env.
        if sigil != Some('&') && self.bind_hook_export_lexically(&key, &value) {
            return;
        }
        if sigil.is_none_or(|c| c.is_alphanumeric() || c == '_')
            && self.bind_hook_term_lexically(&key, &value)
        {
            return;
        }
        // Install into env under the key the reader looks up. A `$scalar` read
        // compiles to a bare (sigil-stripped) `GetGlobal` — the same key an
        // `our $x` module global lands under — so the sigil must be dropped for
        // scalars. Arrays/hashes/subs are read under their sigilled name.
        self.types.unsuppress_name(&key);
        let env_key = match sigil {
            Some('$') => key[1..].to_string(),
            _ => key,
        };
        let normalized_env_key = if sigil == Some('&') {
            let op = &env_key[1..];
            let normalized_op = crate::runtime::accessors::normalize_categorical_operator_name(op);
            format!("&{normalized_op}")
        } else {
            env_key.clone()
        };
        self.types.unsuppress_name(&normalized_env_key);
        if sigil == Some('&') {
            let package = self.current_package();
            self.record_imported_routine_alias(&package, &env_key[1..]);
            if normalized_env_key != env_key {
                self.record_imported_routine_alias(&package, &normalized_env_key[1..]);
            }
            // A plain routine a block-scoped `use` binds in its lexical import
            // set needs no env alias (ADR-8751): every call site in the block
            // reads the set.
            if self.bind_hook_routine_lexically(&env_key[1..], &value) {
                return;
            }
            self.note_unit_hook_routine(&env_key[1..], &value);
        }
        // Record the alias the same way the tag-based `is export` path does
        // (`import_module` in `runtime_module_exports.rs`), so the MY::/LEXICAL
        // pseudo-stash (`exec_get_lexical_stash_op`, which is built from the
        // compiler's static scope chain plus this alias table -- not from a
        // dynamic env scan) sees a symbol a custom `sub EXPORT` installed, not
        // just one an `is export` tag installed (#8564).
        // A sigilless import can shadow a CORE term keyword (`True`, `False`,
        // ...) for the importing compunit — `Logic::Ternary` replaces all of
        // `True`/`Unknown`/`False` with three-valued-logic objects this way.
        // The parser emits `OpCode::GetShadowableTerm` for those keywords in a
        // compunit that imported through an EXPORT hook, and this set is what
        // tells that opcode the env key it is about to read really came from
        // such an import (#9047).
        if sigil.is_none_or(|c| c.is_alphanumeric() || c == '_') {
            self.module
                .export_term_override_names
                .insert(crate::symbol::Symbol::intern(&env_key));
            // The term also lives in the term namespace: the plain `env_key`
            // is shared with a same-named `$scalar` (a caller's `my $t`
            // inherited into an attribute default), which would answer the
            // term read in place of the export (`t.bright-white` on an Int).
            // Recorded like the plain key, so a scope that undoes its imports
            // (an EVAL) drops this entry with it.
            let term_key = crate::runtime::term_names::term_key(&env_key);
            self.import_env_insert(&term_key, value.clone());
        }
        // A sigilless term is also part of the LOADING module's own scope, so
        // that module's routines still find it once a re-`use` of an
        // already-loaded hook module (`rerun_module_export`) has installed it
        // into an env the load then discards (#9389). It is recorded apart from
        // `module_imported_names`: its env key is shared with a same-named
        // `$scalar`, and an imported alias there would beat that scalar
        // (Log::Async's `method remove-tap(Tap $t)` read Terminal::ANSI::OO's
        // `t`). `module_export_terms` only feeds the last-resort
        // `module_scope_lexicals`.
        if sigil.is_none_or(|c| c.is_alphanumeric() || c == '_')
            && !self.module.module_load_stack.is_empty()
        {
            self.module
                .module_export_terms
                .push((env_key.clone(), value.clone()));
        }
        // `&term:<today>` makes the bareword `today` a call to the routine,
        // exactly as binding `my &term:<today>` does (`exec_set_local_op`
        // stores the bare symbol too) -- the Today dist exports its term this
        // way from `sub EXPORT`.
        if let Some(symbol) = Interpreter::term_symbol_from_name(&env_key) {
            self.import_env_insert(symbol, value.clone());
        }
        // A module body's own import is part of the LOADING module's scope,
        // not of the scope that loads it: the load's restore takes the env
        // key back out of its loader's env, and the module's routines find it
        // in the module's scope tables (`module_imported_names`), as an
        // `is export` variable's (#14140). Left in the env, a hook routine a
        // module imported for itself was callable from the program that
        // `use`d the module. A sigilless term is kept out: its key is shared
        // with a same-named `$scalar` (see `module_export_terms` above).
        let sigiled = sigil.is_some_and(|c| matches!(c, '$' | '@' | '%' | '&'));
        for key in [&env_key, &normalized_env_key] {
            if sigiled && !self.module.module_load_stack.is_empty() {
                let previous = self.env.get(key).cloned();
                if !self.module.module_imported_names.iter().any(|(k, ..)| k == key) {
                    self.module.module_imported_names.push((
                        key.clone(),
                        value.clone(),
                        previous,
                    ));
                }
            }
            if key == &normalized_env_key && normalized_env_key == env_key {
                break;
            }
        }
        self.import_env_insert(&env_key, value.clone());
        if normalized_env_key != env_key {
            self.import_env_insert(&normalized_env_key, value);
        }
        self.invalidate_fn_resolution();
    }
}

/// Overlay the importer's live dynamic variables onto a remembered
/// module-scope env, before `sub EXPORT` is re-run in it.
///
/// [`ModuleExportDef::Sub`] carries the module's own scope as it stood at
/// its FIRST load, so a re-`use` would otherwise run EXPORT against that
/// load's `$*x` values. A `$*PACKAGE_LOADED` already incremented to 1 then
/// reads as 0, increments back to 1, and
/// [`Interpreter::restore_caller_env_keeping_dynamics`] sees no change to
/// carry back — the second load goes uncounted (#8229). Dynamics are
/// dynamic-scope: the live binding belongs to whoever is importing now,
/// not to the scope that happened to load the module first.
fn overlay_caller_dynamics(env: &mut crate::env::Env, caller_env: &crate::env::Env) {
    // The caller's env may be a tier (an import region, a block): its own
    // iterator lists only that tier's writes, not the dynamics an outer
    // frame declared.
    let visible = caller_env.flattened();
    for (key, value) in &visible {
        if key.is_dynamic_var_env_key() {
            env.insert_sym(*key, value.clone());
        }
    }
}

/// The key an `EVAL` pre-run's hook result is kept under.
// Cost: O(|module| + total length of the arguments).
fn hook_replay_key(module: &str, args: &[Value]) -> String {
    let mut key = module.to_string();
    for arg in args {
        key.push('\u{1f}');
        key.push_str(&arg.to_string_value());
    }
    key
}

/// A parse-time `use` has a unique site even when its argument's run-time
/// value differs from the value a preceding `BEGIN` left at parse time.
// Cost: O(|module| + log(site)) for a site, else O(|module| + arguments).
pub(super) fn parse_time_hook_key(module: &str, args: &[Value], site: u32) -> String {
    if site == 0 {
        return hook_replay_key(module, args);
    }
    format!("{module}\u{1e}{site}")
}

/// Whether the export map `val` (as [`crate::runtime::Interpreter::install_export_map`] reads
/// it) binds `name`.
// Cost: O(m), m = entries of the map.
fn export_map_binds(val: &Value, name: &str) -> bool {
    match val.view() {
        ValueView::Hash(gc) => gc.map.contains_key(name),
        ValueView::Array(items, ..) => items.iter().any(|item| export_map_binds(item, name)),
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if crate::value::types::is_stash_class_name(class_name.as_str()) => attributes
            .as_map()
            .get(crate::sym!("symbols"))
            .is_some_and(|symbols| export_map_binds(symbols, name)),
        _ => false,
    }
}

impl crate::runtime::module_state::ModuleState {
    /// Whether the innermost import scope is a preload's (`push_preload_scope`),
    /// whose installs are rolled back when it closes.
    // Cost: O(1).
    fn in_preload_scope(&self) -> bool {
        self.import_scope_stack
            .last()
            .is_some_and(|scope| !scope.scope_classes)
    }
}
