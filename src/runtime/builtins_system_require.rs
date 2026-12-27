use super::*;
use crate::value::ValueView;

/// What [`Interpreter::hide_toplevel_global_routines`] set aside, to be
/// handed back to [`Interpreter::restore_toplevel_global_routines`] once the
/// loaded compunit's own body has finished running.
pub(crate) struct HiddenToplevelRoutines {
    functions: Vec<(Symbol, std::sync::Arc<FunctionDef>)>,
    amp_env: Vec<(String, Value)>,
    /// The loading program's pending import aliases (ADR-21203 §2.4): its
    /// imports, hidden like its materialized ones.
    aliases: Option<std::sync::Arc<crate::runtime::function_table_aliases::AliasMap>>,
    /// How many routine-registry writes each open import scope had noted.
    scope_writes: Vec<usize>,
}

impl Interpreter {



    fn resolve_require_file_path(&self, file: &str) -> Option<PathBuf> {
        let direct = PathBuf::from(file);
        if direct.exists() {
            return Some(direct);
        }
        for base in self.repo_chain_specs().iter() {
            let candidate = Path::new(base).join(file);
            if candidate.exists() {
                return Some(candidate);
            }
            let candidate = Path::new(base).join("lib").join(file);
            if candidate.exists() {
                return Some(candidate);
            }
        }
        if let Some(cwd) = self.get_dynamic_string("$*CWD") {
            let candidate = Path::new(&cwd).join(file);
            if candidate.exists() {
                return Some(candidate);
            }
        }
        None
    }

    /// Parse a source file for require, returning the merged AST together with
    /// the parser state the parse left behind (see `precomp::ParseEffects`), so
    /// the cache can replay it on a later hit.
    fn parse_require_source(
        &mut self,
        file: &str,
        path: &std::path::Path,
    ) -> Result<(Vec<crate::ast::Stmt>, crate::precomp::ParseEffects, bool), RuntimeError> {
        let code = std::fs::read_to_string(path)
            .map_err(|e| RuntimeError::new(format!("Failed to read module {}: {}", file, e)))?;
        let preprocessed = crate::runtime::run_roast_preprocess::maybe_preprocess_roast_directives(&code);
        self.set_parser_lib_paths_for_parse();
        crate::parser::set_parser_program_path(self.io.program_path.clone());
        // `$?FILE` inside the required file is its own file, not the
        // requirer's — mirrors `run_modules::parse_module_source`.
        let saved_source_file =
            crate::parser::set_parser_source_file(Some(path.to_string_lossy().to_string()));
        // Like a module's, the required file's own `use`s load in its prologue
        // (see `parse_module_source_in`).
        let saved_module_unit = crate::parser::set_parser_module_unit(true);
        // Its `use`s load as the parser reaches them, with the file as their
        // importing compunit, as a module's own compile does
        // (`parse_module_source_in`, ADR-17558): a slang such a `use`
        // activates applies to the rest of the file (#22188).
        // The parse's unit is the file: a slang action reads the statement
        // it is offered from this source (`unit_source_text`).
        let unit_text = crate::unit_source_text::UnitSourceTextGuard::enter(&preprocessed);
        crate::unit_source_text::mark_module_unit();
        let unit_parse = crate::unit_source_text::UnitParseGuard::enter_module(&preprocessed);
        let own_unit = self.io.unit_of_source(Some(&path.to_string_lossy()));
        self.module
            .module_loading_unit_stack
            .push((own_unit, self.routine_stack_len()));
        let (result, parse_effects) = crate::compile_time_loader::with_parse_effects(|| {
            self.parse_module_with_loader(|| parse_dispatch::parse_compilation_unit_of(&preprocessed))
        });
        self.module.module_loading_unit_stack.pop();
        drop(unit_parse);
        drop(unit_text);
        crate::parser::set_parser_module_unit(saved_module_unit);
        crate::parser::set_parser_source_file(saved_source_file);
        crate::parser::clear_parser_lib_paths();
        // See the parallel comment in `run_modules::parse_module_source`:
        // warnings are emitted now and not cached (#22945).
        let tagged_warnings = crate::parser::take_parse_warnings();
        let (type_names, enum_type_names, enum_value_names) = crate::parser::cached_type_names();
        let effects = crate::precomp::ParseEffects {
            language_version: crate::parser::current_language_version(),
            type_names,
            enum_type_names,
            enum_value_names,
            decl_docs: crate::parser::decl_doc::take_unit_docs(),
            layout: crate::parser::unit_layout::known(&preprocessed),
            parse_session: None,
        };
        self.emit_parse_warnings(tagged_warnings);
        let stmts = result.map(|(stmts, _)| stmts).map_err(|mut err| {
            err.message = format!("Failed to parse module '{}': {}", file, err.message).into();
            super::run_modules::name_the_module_file(&err, file);
            err.set_source_file_text(path.to_string_lossy().to_string(), preprocessed.to_string());
            err
        })?;
        // `unit class`/`unit role`/`unit grammar` bodies are already merged at
        // parse time (see `parser::stmt::stmtlist` unit-capture), so the parsed
        // statements need no post-parse surgery.
        Ok((stmts, effects, parse_effects))
    }

    fn require_load_from_file(
        &mut self,
        file: &str,
        package_hint: Option<&str>,
    ) -> Result<(), RuntimeError> {
        // `require 'file'` is `$*REPO.load($file.IO)`: a repository class of
        // the program at the head of the chain answers it itself (it may read
        // the file from an archive), passing what it does not hold down the
        // chain.
        if let Some(super::repo_chain::RepoLink::User(repo)) =
            self.repo_chain_links().into_iter().next()
        {
            let io_path = self.make_io_path_instance(file);
            self.call_method_with_values(repo, "load", vec![io_path])?;
            return Ok(());
        }
        let path = self
            .resolve_require_file_path(file)
            .ok_or_else(|| self.module_not_found(file))?;

        // Try loading from precompilation cache. A hit skips the parse, so replay
        // the parser state it would have produced (see `precomp::ParseEffects`).
        let mut stmts = if self.module.precomp_enabled {
            if let Some(unit) = crate::precomp::load_cached_unit(&path, None) {
                crate::parser::set_current_language_version(&unit.effects.language_version);
                crate::parser::replay_cached_type_names(
                    &unit.effects.type_names,
                    &unit.effects.enum_type_names,
                    &unit.effects.enum_value_names,
                );
                unit.stmts
            } else {
                let (parsed, effects, parse_effects) = self.parse_require_source(file, &path)?;
                // A parse with an effect a cache hit would skip (a slang
                // action that merged a lexical) is not cached (ADR-19959
                // §2.6, ADR-21813 §2.5).
                if !parse_effects {
                    crate::precomp::save_cached_unit(&path, &parsed, &effects);
                }
                parsed
            }
        } else {
            self.parse_require_source(file, &path)?.0
        };
        // Each module `BEGIN` that ran at the parse with an effect the cache
        // cannot record: its replay after this parse, its body as written
        // from the cached tree (ADR-21056 A2).
        super::module_begin_effects::settle_begins_ran_at_parse(&mut stmts);
        // A required file is its own compilation unit: rakudo rejects a call
        // to a routine declared nowhere in it at CHECK time
        // (X::Undeclared::Symbols), before the module body runs -- the same
        // check the top-level program's own mainline gets (`run()`). Checked
        // before any state below is touched, so an error here leaves nothing
        // to unwind.
        self.check_undeclared_routines_mainline(&stmts)?;
        let saved_package = self.current_package();
        let before_function_keys: std::collections::HashSet<Symbol> =
            self.types.routines().functions.keys_materialized().copied().collect();
        let before_env_keys: std::collections::HashSet<Symbol> = self.env.keys().copied().collect();
        let before_class_keys: std::collections::HashSet<String> =
            self.types.registry().classes.keys().cloned().collect();
        let before_role_keys: std::collections::HashSet<String> =
            self.types.registry().roles.keys().cloned().collect();
        let before_enum_keys: std::collections::HashSet<String> =
            self.types.registry().enum_types.keys().cloned().collect();
        // A required file is a fresh compilation unit, not a continuation of the
        // requiring scope: its top-level declarations must not be qualified with
        // the caller's package (a `require` issued from inside a module's sub —
        // e.g. Test::Compile's `$repo.need` — would otherwise register the
        // required file's `package Pod { class Ber {} }` as
        // `Test::Compile::Pod::Ber`). Mirrors `load_module`.
        //
        // The file's top level runs in GLOBAL, whatever the package hint names:
        // Rakudo declares a package-less file's types under their own names, as
        // the first `use`/`need` of the same file does (#14336). The hint only
        // adds the `pkg::name` function/env aliases below.
        self.set_current_package("GLOBAL".to_string());
        // See `hide_toplevel_global_routines`: a package-less top-level routine
        // in the required file (e.g. its own `sub MAIN`) must not collide with
        // -- or silently overwrite -- a same-named one the requiring scope
        // already declared.
        let hidden_toplevel = self.hide_toplevel_global_routines();
        let run_result = self.run_block(&stmts);
        self.set_current_package(saved_package);
        if run_result.is_ok() {
            // A `sub MAIN` defined in a required module is NOT the program's MAIN
            // and must not be auto-dispatched at program end -- unless the module
            // *exported* MAIN (`proto MAIN(|) is export`, as zef does), in which
            // case it becomes the importer's MAIN. Remove only non-exported
            // leaked MAINs.
            self.promote_exported_main_to_global(&before_function_keys);
            let main_exported = self
                .module
                .world.exported_subs.read()
                .values()
                .any(|m| m.contains_key("MAIN"));
            remove_leaked_main_routines(
                self.types.routines_mut().functions_mut(),
                &before_function_keys,
                main_exported,
            );
            // A package-less top-level routine the required file declared but
            // did not export is lexical to that file's compunit, not a shared
            // global. Move it out of the registry before the loading scope's
            // own entries come back. See `runtime/unit_private_routines.rs`.
            self.seclude_private_toplevel_routines(&path.to_string_lossy(), None);
            self.scope_unit_multi_families(&path.to_string_lossy());
        }
        self.restore_toplevel_global_routines(hidden_toplevel);
        // Invalidate name-keyed resolution caches.
        self.invalidate_fn_resolution();
        run_result?;

        // Record every class/role/enum this required file newly registered
        // (#8683): `require` installs its symbols into the CURRENT LEXICAL
        // SCOPE of the `require` statement, not the enclosing package, so a
        // type it loads must not be resurrected by the registry-backed
        // fallback `resolve_indirect_type_name` uses to let a PLAIN
        // `class`/`role`/`enum` declaration survive a returned call frame.
        // See `require_loaded_type_names`'s doc comment.
        let new_type_names: Vec<String> = self
            .types.registry()
            .classes
            .keys()
            .filter(|k| !before_class_keys.contains(*k))
            .chain(
                self.types.registry()
                    .roles
                    .keys()
                    .filter(|k| !before_role_keys.contains(*k)),
            )
            .chain(
                self.types.registry()
                    .enum_types
                    .keys()
                    .filter(|k| !before_enum_keys.contains(*k)),
            )
            .cloned()
            .collect();
        for name in new_type_names {
            self.module.mark_require_loaded_type_name(name);
        }

        if let Some(pkg) = package_hint
            && !pkg.is_empty()
        {
            let pkg_sym = Symbol::intern(pkg);
            let mut fn_aliases: Vec<(Symbol, std::sync::Arc<FunctionDef>)> = Vec::new();
            for (name, def) in self.types.routines().functions.iter_materialized() {
                if before_function_keys.contains(name) {
                    continue;
                }
                // The file's top level runs in GLOBAL: a routine of another
                // package under a GLOBAL key is one a `use` in the file
                // imported, not one the file declares (#24344).
                if crate::qualified::split_qualified(*name)
                    .is_some_and(|(package, _)| package == crate::sym!("GLOBAL"))
                    && def.package != crate::sym!("GLOBAL")
                {
                    continue;
                }
                let tail = crate::qualified::last_segment(*name);
                if tail.as_str().contains('/') || tail.as_str().contains(':') {
                    continue;
                }
                let alias_sym = crate::qualified::qualified(pkg_sym, tail);
                fn_aliases.push((alias_sym, def.clone()));
            }
            for (alias, def) in fn_aliases {
                if self.types.routines().functions.contains_key_or_pending(alias) {
                    continue;
                }
                self.types.routines_mut().functions_mut().insert(alias, def);
            }
            // Invalidate name-keyed resolution caches.
            self.invalidate_fn_resolution();

            let mut env_aliases: Vec<(String, Value)> = Vec::new();
            for (name, value) in &self.env {
                if before_env_keys.contains(name) {
                    continue;
                }
                if name.starts_with("$") || name.starts_with("@") || name.starts_with("%") {
                    continue;
                }
                let alias =
                    crate::qualified::qualified(pkg_sym, crate::qualified::last_segment(*name))
                        .as_str();
                if !self.env.contains_key(alias) {
                    env_aliases.push((alias.to_string(), value.clone()));
                }
            }
            for (alias, value) in env_aliases {
                self.env.insert(alias, value);
            }

            let mut class_aliases: Vec<(String, String, ClassDef)> = Vec::new();
            for (name, class_def) in &self.types.registry().classes {
                if before_class_keys.contains(name) {
                    continue;
                }
                let alias = crate::qualified::qualified(
                    pkg_sym,
                    crate::qualified::last_segment(Symbol::intern(name)),
                )
                .as_str();
                if !self.types.registry().classes.contains_key(alias) {
                    class_aliases.push((name.clone(), alias.to_string(), class_def.clone().into_value()));
                }
            }
            for (name, alias, class_def) in class_aliases {
                self.types.registry_mut().classes.insert(alias.clone(), class_def.into());
                // ADR-0019 F4c-9b: the aliased class's method rows must also
                // land in the registry's canonical `method_entries` table
                // under the alias name -- there is no `ClassDef::methods`
                // left for a `sync_user_method_entries`-style re-derive to
                // copy from, so copy the rows directly instead.
                let name_owner = crate::symbol::Symbol::intern(&name);
                let alias_owner = crate::symbol::Symbol::intern(&alias);
                let rows = self.types.registry().user_method_rows_for_owner(name_owner);
                self.types.registry_mut()
                    .restore_user_method_rows(alias_owner, rows);
                self.types.registry_mut().sync_accessor_entries(alias_owner);
            }
        }

        Ok(())
    }

    /// Remove top-level `MAIN` routines that were registered while loading a
    /// module (via `require`/`use`). A `sub MAIN` declared in a loaded module
    /// is not the program's MAIN and must not be auto-dispatched at program
    /// end. `before_keys` is the set of function-registry keys that existed
    /// before the module body ran; only newly-added MAIN keys are removed.
    /// Promote an *exported* `MAIN` defined in a non-GLOBAL package (e.g. zef's
    /// `package Zef::CLI { proto MAIN(|) is export … }`) to the dispatchable
    /// `GLOBAL::MAIN` slot, so the importing program's auto-MAIN dispatch finds
    /// it. Exported MAIN in a `unit module` already lands under GLOBAL; a MAIN in
    /// a nested `package` block lands under `Pkg::MAIN` and would otherwise be
    /// invisible to dispatch (and dropped as a leak). Only candidates added by
    /// this load may be promoted: an earlier `need` may have registered an
    /// exported MAIN that an unrelated later `use` must not import.
    pub(crate) fn promote_exported_main_to_global(
        &mut self,
        before_function_keys: &std::collections::HashSet<Symbol>,
    ) {
        let pkgs_with_main: Vec<String> = self
            .module
            .world.exported_subs.read()
            .iter()
            .filter(|(p, m)| {
                Symbol::intern(p) != crate::symbol::wk::global_package() && m.contains_key("MAIN")
            })
            .map(|(p, _)| p.clone())
            .collect();
        if pkgs_with_main.is_empty() {
            return;
        }
        for pkg in pkgs_with_main {
            let prefix = format!("{pkg}::MAIN");
            // Collect `Pkg::MAIN`, `Pkg::MAIN/<arity>`, `Pkg::MAIN/<...>:<sig>`.
            let to_promote: Vec<(String, std::sync::Arc<FunctionDef>)> = self
                .types.routines()
                .functions
                .iter_materialized()
                .filter(|(k, _)| {
                    let ks = k.resolve();
                    (ks == prefix || ks.starts_with(&format!("{prefix}/")))
                        && !before_function_keys.contains(k)
                })
                .map(|(k, v)| (k.resolve(), v.clone()))
                .collect();
            for (key, def) in to_promote {
                let global_key = key.replacen(&format!("{pkg}::"), "GLOBAL::", 1);
                let gsym = Symbol::intern(&global_key);
                self.types.routines_mut()
                    .functions_mut()
                    .entry(gsym)
                    .or_insert(def);
            }
        }
    }


    /// Temporarily remove every already-registered package-less top-level
    /// routine (and its bare `&name` env binding, if any) before a
    /// `require`d/`use`d compunit's own body runs. Pair with
    /// [`Self::restore_toplevel_global_routines`] once that body finishes.
    ///
    /// Raku scopes a package-less top-level `sub name {...}` lexically to its
    /// own compilation unit -- it is NOT installed as a shared `GLOBAL::name`
    /// stash entry the way an `our sub`/package-scoped routine is, even
    /// though mutsu currently registers it that way (both here and in the
    /// calling script). Two independent compunits that happen to declare a
    /// same-named top-level routine -- a script and a module it requires both
    /// declaring `sub MAIN`, or two sibling modules each with a private `sub
    /// helper` -- must not collide with each other, and the loaded compunit's
    /// own routines must not silently overwrite the calling scope's. Hiding
    /// the calling scope's entries while the loaded compunit's own body runs
    /// (so its own registrations land on a clean slate, without erroring) and
    /// restoring them afterward achieves both at once.
    pub(crate) fn hide_toplevel_global_routines(&mut self) -> HiddenToplevelRoutines {
        let keys: Vec<Symbol> = self
            .types.routines()
            .functions
            .keys_materialized()
            .filter(|k| {
                is_toplevel_global_routine_key(k.as_str())
                    // A nested module must continue to see the package-less
                    // aliases installed by a dependency that is already
                    // loaded. They are module-owned registrations, not the
                    // enclosing compunit's private top-level routines. In
                    // particular, a unit module may `use` a dependency before
                    // its `unit module` declaration; a later nested load must
                    // still resolve that dependency's helpers while its own
                    // body runs.
                    && !self.module.world.module_registered_functions.read().contains(k)
            })
            .copied()
            .collect();
        let mut functions = Vec::with_capacity(keys.len());
        for k in keys {
            if let Some(v) = self.types.routines_mut().functions_mut().remove(&k) {
                functions.push((k, v));
            }
        }
        let amp_keys: Vec<String> = self
            .env
            .keys()
            .map(|k| k.resolve())
            .filter(|k| {
                k.strip_prefix('&').is_some_and(|name| {
                    !name.is_empty()
                        && is_toplevel_global_routine_key(&format!("GLOBAL::{name}"))
                        && !self
                            .module
                            .world.module_registered_functions.read()
                            .contains(&Symbol::intern(&format!("GLOBAL::{name}")))
                })
            })
            .collect();
        let mut amp_env = Vec::with_capacity(amp_keys.len());
        for k in amp_keys {
            if let Some(v) = self.env.remove(&k) {
                amp_env.push((k, v));
            }
        }
        let aliases = if self.types.routines().functions.has_pending() {
            crate::runtime::cow_table_mut(&mut self.types.routines_mut().functions).take_alias_map()
        } else {
            None
        };
        if !functions.is_empty() || !amp_env.is_empty() || aliases.is_some() {
            self.invalidate_fn_resolution();
        }
        let scope_writes = self
            .module
            .import_scope_stack
            .iter()
            .map(|scope| scope.import_writes.len())
            .collect();
        HiddenToplevelRoutines {
            functions,
            amp_env,
            aliases,
            scope_writes,
        }
    }

    /// Restore what [`Self::hide_toplevel_global_routines`] hid, undoing any
    /// same-keyed registration the loaded compunit's own body made -- its own
    /// top-level routines are private to it. An `is export`ed one reaches the
    /// caller through the separate `register_exported_sub`/
    /// `apply_module_export` path (and, for the `MAIN`-dispatch case,
    /// `promote_exported_main_to_global`), independent of this restore.
    pub(crate) fn restore_toplevel_global_routines(&mut self, hidden: HiddenToplevelRoutines) {
        let HiddenToplevelRoutines {
            functions,
            amp_env,
            aliases,
            scope_writes,
        } = hidden;
        if aliases.is_some() {
            crate::runtime::cow_table_mut(&mut self.types.routines_mut().functions)
                .restore_alias_map(aliases);
            self.invalidate_fn_resolution();
        }
        if !functions.is_empty() {
            // The body may have imported a routine under a hidden key. An open
            // import scope noted that nothing was there, and would remove the
            // entry put back here when it closes (#24344).
            for (scope, start) in self.module.import_scope_stack.iter_mut().zip(scope_writes) {
                let mut index = 0;
                scope.import_writes.retain(|write| {
                    index += 1;
                    index <= start
                        || !matches!(write, crate::runtime::ImportWrite::Function(key, _)
                            if functions.iter().any(|(hidden, _)| hidden == key))
                });
            }
            for (k, v) in functions {
                self.types.routines_mut().functions_mut().insert(k, v);
            }
            self.invalidate_fn_resolution();
        }
        for (k, v) in amp_env {
            self.env.insert(k, v);
        }
    }


    /// The value of the symbol `symbol` a `require` of `module` lists, and how
    /// an import into the env spells it, or `None` when the module does not
    /// provide it. Nothing is written: a scope that binds the symbol
    /// lexically takes the value alone (`require_scoped_symbols`).
    // Cost: O(|symbol|) plus a few table probes; a routine's code object is
    // resolved by name.
    fn required_symbol_materialized(
        &mut self,
        module: &str,
        symbol: &str,
    ) -> Option<(Value, RequiredKey)> {
        // A listed routine is read by name: register what the module deferred
        // under it first (ADR-21203).
        if let Some(name) = symbol.strip_prefix('&') {
            self.materialize_pending_base(Symbol::intern(
                crate::runtime::dispatch_resolve::function_key_base_name(name),
            ));
        }
        self.required_symbol(module, symbol)
    }

    /// See [`Self::required_symbol_materialized`], which registers a listed
    /// routine's deferred registrations before this `&self` read.
    // Cost: O(|symbol|) plus a few table probes; a routine's code object is
    // resolved by name.
    fn required_symbol(&self, module: &str, symbol: &str) -> Option<(Value, RequiredKey)> {
        if symbol.is_empty() {
            return Some((Value::NIL, RequiredKey::None));
        }
        if module == "Test" {
            // TODO: compile listed `require` imports into lexical bindings.
            // Test's listed routines currently rely on the load-time import.
            let value = match symbol.strip_prefix('&') {
                Some(name) => self.resolve_code_var(name),
                None => self.env.get(symbol).cloned().unwrap_or(Value::NIL),
            };
            return Some((value, RequiredKey::None));
        }
        // A unit a user repository built over a stash exports what its
        // `export-package<DEFAULT>` holds, as rakudo's `require` reads it.
        if let Some(value) = self.stash_unit_export(module, symbol) {
            let key = if symbol.starts_with(['&', '$', '@', '%']) {
                RequiredKey::Var
            } else {
                RequiredKey::Term
            };
            return Some((value, key));
        }
        if let Some(name) = symbol.strip_prefix('&') {
            let source =
                crate::qualified::qualified(Symbol::intern(module), Symbol::intern(name));
            let value = self.resolve_code_var(source.as_str());
            if value.truthy() {
                return Some((value, RequiredKey::Routine));
            }
            // A module that exports only `multi` candidates has no single
            // `Module::name` entry; its candidates are keyed `Module::name/<sig>`
            // (`multi crypt(...) is export` of Crypt::Libcrypt).
            let candidate_prefix = format!("{}/", source.as_str());
            if self
                .types.routines()
                .functions
                .keys_materialized()
                .any(|k| k.as_str().starts_with(&candidate_prefix))
            {
                // The listed name denotes the whole family: bind a dispatcher
                // over its candidates, not the (absent) single routine.
                let candidates: Vec<_> = self
                    .types.routines()
                    .functions
                    .iter_materialized()
                    .filter(|(k, _)| k.as_str().starts_with(&candidate_prefix))
                    .map(|(_, def)| def.clone())
                    .collect();
                let value = if candidates.is_empty() {
                    value
                } else {
                    self.sub_value_from_multi_candidates(name, candidates)
                };
                return Some((value, RequiredKey::Routine));
            }
            // A unit `CompUnit::Loader.load-source` ran keeps its lexical
            // `is export` routines only in its export package, where rakudo's
            // `require` reads them.
            if let Some(value) = Self::stash_entries(
                &self.package_stash_value_ref(&format!("{module}::EXPORT::DEFAULT")),
            )
            .into_iter()
            .find_map(|(key, value)| (key == symbol).then_some(value))
            {
                return Some((value, RequiredKey::Routine));
            }
            // A package-less module declares its routines in GLOBAL.
            let global = Symbol::intern(&format!("GLOBAL::{name}"));
            return self
                .types.routines()
                .functions
                .contains_key(&global)
                .then(|| (self.resolve_code_var(name), RequiredKey::Routine));
        }
        if let Some(sigil) = symbol.chars().next()
            && matches!(sigil, '$' | '@' | '%')
        {
            if let Some(value) = self.required_export_value(module, symbol) {
                return Some((value, RequiredKey::Var));
            }
            let bare = &symbol[1..];
            let candidates = [
                format!("{sigil}{module}::{bare}"),
                format!("{sigil}{bare}"),
                crate::qualified::qualified(Symbol::intern(module), Symbol::intern(bare))
                    .as_str()
                    .to_string(),
                bare.to_string(),
            ];
            return candidates
                .iter()
                .find_map(|source| self.env.get(source).cloned())
                // A package-less module's `our` variable lives in GLOBAL; its
                // bare alias goes with the scope that loaded the module, so a
                // later `require` of the loaded module reads it from there.
                .or_else(|| {
                    let global =
                        crate::qualified::qualified(crate::symbol::wk::global_package(), Symbol::intern(bare));
                    self.lexicals.our_table()
                        .get(global.as_str())
                        .cloned()
                        .or_else(|| self.env.get_sym(global).cloned())
                })
                .map(|value| (value, RequiredKey::Var));
        }

        let source_single =
            crate::qualified::qualified(Symbol::intern(module), Symbol::intern(symbol));
        if self.types.has_class(source_single.as_str()) || self.types.is_role(source_single.as_str()) {
            return Some((Value::package(source_single), RequiredKey::Term));
        }
        if self.types.has_class(symbol) || self.types.is_role(symbol) {
            return Some((Value::package(Symbol::intern(symbol)), RequiredKey::Term));
        }
        // An exported enum key (`enum HashAlgorithm is export (ARGON2I13 => ..)`)
        // is in the module's export table like any `use`-imported symbol, and
        // goes into the enum-key namespace exactly as `use` puts it there (see
        // `runtime::enum_bare_names`).
        if !crate::qualified::is_qualified_str(symbol)
            && let Some(value) = self.required_export_value(module, symbol)
            && matches!(value.view(), ValueView::Enum { .. })
        {
            return Some((value, RequiredKey::EnumKey));
        }
        if let Some(value) = self.env.get_sym(source_single).cloned() {
            if self.types.routines().functions.contains_key(&source_single)
                && matches!(value.view(), ValueView::Int(_))
            {
                return None;
            }
            return Some((value, RequiredKey::Term));
        }
        // A sigil-less constant the module declared is a term (#9962): it is
        // imported as one, under its term key.
        let term = crate::runtime::term_names::term_key(symbol);
        if let Some(value) = self.required_export_value(module, &term) {
            return Some((value, RequiredKey::TermKey(term)));
        }
        if let Some(value) = self.env.get(&term).cloned() {
            return (!value.is_nil()).then_some((value, RequiredKey::TermKey(term)));
        }
        let value = self.env.get(symbol).cloned()?;
        (!value.is_nil()).then_some((value, RequiredKey::Term))
    }

    /// Import the symbol `symbol` a top-level `require` of `module` lists
    /// ([`Self::required_symbol`]) under its env spelling, and return its
    /// value. A routine is installed in the function registry under its
    /// `GLOBAL::` name.
    // TODO: compile to a lexical binding (`Compiler::compile_block_require`)
    // for a `require` whose module the compiler cannot name either; this
    // run-time alias is rolled back only by the enclosing import scope.
    fn import_single_require_symbol(&mut self, module: &str, symbol: &str) -> Option<Value> {
        let (value, key) = self.required_symbol_materialized(module, symbol)?;
        match key {
            RequiredKey::None => {}
            RequiredKey::Routine => self.install_required_routine(module, &symbol[1..]),
            RequiredKey::Var => {
                self.import_env_insert(symbol, value.clone());
            }
            RequiredKey::Term => {
                self.import_env_insert(symbol, value.clone());
                self.env
                    .insert_sym_noting(crate::runtime::sigilless_readonly_key(symbol), Value::TRUE);
            }
            RequiredKey::EnumKey => {
                let key = crate::runtime::enum_bare_names::enum_bare_key_for_insert(symbol);
                self.types.unsuppress_name(symbol);
                self.import_env_insert(&key, value.clone());
            }
            RequiredKey::TermKey(term) => {
                self.import_env_insert(&term, value.clone());
            }
        }
        Some(value)
    }

    /// Install `module`'s routine `name` (each multi candidate too) under
    /// its `GLOBAL::` name.
    // Cost: O(r), r = registry routines (scanned for the candidates).
    fn install_required_routine(&mut self, module: &str, name: &str) {
        let source_single =
            crate::qualified::qualified(Symbol::intern(module), Symbol::intern(name)).as_str();
        let source_prefix = format!("{source_single}/");
        let target_single = format!("GLOBAL::{name}");
        let target_prefix = format!("GLOBAL::{name}/");
        let function_entries: Vec<(Symbol, std::sync::Arc<FunctionDef>)> = self
            .types.routines()
            .functions
            .iter_materialized()
            .filter_map(|(k, v)| {
                let ks = k.resolve();
                if ks == source_single {
                    Some((Symbol::intern(&target_single), v.clone()))
                } else if ks.starts_with(&source_prefix) {
                    Some((
                        Symbol::intern(&ks.replacen(&source_prefix, &target_prefix, 1)),
                        v.clone(),
                    ))
                } else {
                    None
                }
            })
            .collect();
        if crate::compiler::Compiler::is_operator_routine_name(name) {
            // The importing unit sees the operator's candidates, as after a
            // `use` that imports them (`record_operator_import`), and its
            // arithmetic ops consult them (`user_infix_override`).
            // A package-less module's candidates are already `GLOBAL::` ones,
            // scoped to the module's unit until an import names the importer.
            let own: Vec<Arc<FunctionDef>> = if function_entries.is_empty() {
                self.module
                    .module_own_families
                    .get(module)
                    .map(|own| own.family_defs(name))
                    .unwrap_or_default()
            } else {
                function_entries.iter().map(|(_, def)| def.clone()).collect()
            };
            self.record_operator_import(name, own.iter(), true);
            self.record_infix_import_gate(name);
        }
        for (k, v) in function_entries {
            self.types.routines_mut().functions_mut().insert(k, v);
        }
        // Invalidate name-keyed resolution caches.
        self.invalidate_fn_resolution();
    }

    /// The value of the variable or constant `module` exports under `name`
    /// (`$x`, or a constant's term key). `require` loads a module without
    /// importing its exports, so a listed one is read from the export table,
    /// not from an alias in the env.
    // Cost: O(|name|) plus the export-value lookup's few table probes.
    fn required_export_value(&self, module: &str, name: &str) -> Option<Value> {
        self.module
            .world.exported_vars.read()
            .get(module)
            .is_some_and(|vars| vars.contains_key(name))
            .then(|| self.exported_var_value(module, name))
            .flatten()
    }

    /// The values a `require` below the unit's top level imports, recorded
    /// under their listed spellings in the hook-value set `set` its scope's
    /// bindings read (`OpCode::GetHookExport`, #14140). A routine is read
    /// from the module's own registry entry and is never installed in the
    /// registry as a `GLOBAL::` name, which every routine called while the
    /// scope runs would see; the scope binds `&f` instead. A variable or a
    /// term is imported as before (the scope's import snapshot rolls its env
    /// alias back) and its value read from the env.
    // Cost: O(s * r), s = listed symbols, r = registry routines (a
    // non-routine symbol's import scans them, as a top-level `require`'s).
    fn require_scoped_symbols(
        &mut self,
        module: &str,
        from: &str,
        imports: &[String],
        set: Symbol,
    ) -> Result<(), RuntimeError> {
        let mut values = rustc_hash::FxHashMap::default();
        let mut missing = Vec::new();
        for symbol in imports {
            if !self.require_may_import(module, symbol) {
                missing.push(symbol.clone());
                continue;
            }
            // An operator's candidates join the operator's dispatch, as a
            // top-level `require` installs them; the scope binds no lexical
            // for it (`Compiler::is_required_operator`).
            if crate::compiler::Compiler::is_required_operator(symbol) {
                if self.import_single_require_symbol(module, symbol).is_none() {
                    missing.push(symbol.clone());
                }
                continue;
            }
            match self.required_symbol_materialized(module, symbol) {
                Some((value, key)) => {
                    // A bare type or term name a module provides is visible
                    // only where it is imported (`bare_name_visible_here`):
                    // the scope records the import, though it binds the name
                    // itself.
                    match &key {
                        RequiredKey::Term => self.note_import_env_key(Symbol::intern(symbol)),
                        RequiredKey::TermKey(term) => self.note_import_env_key(Symbol::intern(term)),
                        _ => {}
                    }
                    values.insert(Symbol::intern(symbol), value);
                }
                None => missing.push(symbol.clone()),
            }
        }
        self.module.lexical_imports.write(|tables| {
            tables.hook_values.insert(set, std::sync::Arc::new(values));
        });
        if missing.is_empty() {
            Ok(())
        } else {
            Err(missing_symbols_error(from, &missing))
        }
    }

    /// Whether a `require` of `module` that lists `symbol` finds it: only
    /// what the module exports by default counts, not every routine or
    /// variable it declares.
    // Cost: O(e), e = the module's default exports.
    fn require_may_import(&mut self, module: &str, symbol: &str) -> bool {
        // The exports of a unit a user repository built over a stash are its
        // export package's (#21291).
        if self.stash_unit_export(module, symbol).is_some() {
            return true;
        }
        let exports =
            Self::stash_entries(&self.package_stash_value(&format!("{module}::EXPORT::DEFAULT")));
        if exports.iter().any(|(key, _)| key == symbol) {
            return true;
        }
        // A type of a file with no `unit` package is not told apart from one
        // the loading program sees already.
        !symbol.starts_with(['&', '$', '@', '%'])
            && !self.types.has_class(crate::qualified::qualified_text(module, symbol).as_str())
    }

    fn require_import_symbols(
        &mut self,
        module: &str,
        from: &str,
        imports: &[String],
    ) -> Result<(), RuntimeError> {
        let mut missing = Vec::new();
        for symbol in imports {
            if !self.require_may_import(module, symbol)
                || self.import_single_require_symbol(module, symbol).is_none()
            {
                missing.push(symbol.clone());
            }
        }
        if missing.is_empty() {
            Ok(())
        } else {
            Err(missing_symbols_error(from, &missing))
        }
    }

    /// The registry keys of the routines called `MAIN` (a superset: any key
    /// that spells it).
    // Cost: O(r), r = registry routines.
    fn main_routine_keys(&self) -> std::collections::HashSet<Symbol> {
        self.types
            .routines()
            .functions
            .keys_materialized()
            .filter(|key| key.as_str().contains("MAIN"))
            .copied()
            .collect()
    }

    pub(super) fn builtin_require(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let mut module_value: Option<Value> = None;
        let mut file_target: Option<String> = None;
        let mut dist_selectors = String::new();
        let mut imports: Vec<String> = Vec::new();
        let mut require_set: Option<Symbol> = None;
        for arg in args {
            match arg.view() {
                ValueView::Pair(key, value) if key == "__mutsu_require_file" => {
                    file_target = Some(value.to_string_value());
                }
                // `require Foo:ver<1.2>:auth<zef:bar>` — the selectors refine
                // which installed distribution is loaded, exactly as they do on
                // `use`, but they are not part of the module's name: the stub
                // installed below and the package this returns stay bare.
                ValueView::Pair(key, value) if key == "__mutsu_require_dist_selectors" => {
                    dist_selectors = value.to_string_value();
                }
                // A `require` below the unit's top level: the set its scope's
                // bindings of the listed symbols read
                // (`Compiler::compile_block_require`).
                ValueView::Pair(key, value) if key == "__mutsu_require_set" => {
                    require_set = Some(Symbol::intern(&value.to_string_value()));
                }
                ValueView::Array(items, ..) => {
                    imports.extend(items.iter().map(|v| v.to_string_value()));
                }
                _ => {
                    if module_value.is_none() {
                        module_value = Some(arg.clone());
                    } else {
                        imports.push(arg.to_string_value());
                    }
                }
            }
        }
        let module_value =
            module_value.ok_or_else(|| RuntimeError::new("require expects a module"))?;
        let module_string = match module_value.view() {
            // A type of a module loaded before is stored under its own name.
            ValueView::Package(name) => {
                crate::value::user_facing_type_name(name.as_str()).into_owned()
            }
            ValueView::Str(name) => name.to_string(),
            ValueView::Instance { .. } => missing_symbol_name_from_failure(&module_value)
                .unwrap_or_else(|| module_value.to_string_value()),
            _ => module_value.to_string_value(),
        };
        let return_is_str = matches!(module_value.view(), ValueView::Str(_));
        let mut module_name = if module_string.is_empty() {
            None
        } else {
            Some(module_string.clone())
        };

        // Another thread loading the same module (or file) finishes first,
        // and this `require` then takes the already-loaded path (ADR-17216).
        let _claim = file_target
            .as_deref()
            .or(module_name.as_deref())
            .map(|key| self.claim_module_load(key));
        let load_from_file = file_target.is_some()
            || module_name
                .as_ref()
                .is_some_and(|m| require_target_is_path_like(m));
        // `require` imports only what it lists, so an exported `MAIN` it does
        // not list is not the program's (Rakudo).
        let main_keys_before = (!imports.iter().any(|symbol| symbol == "&MAIN")
            && (load_from_file
                || module_name
                    .as_ref()
                    .is_some_and(|m| !self.module.world.loaded_modules.read().contains(m))))
        .then(|| self.main_routine_keys());
        if load_from_file {
            let file = file_target
                .clone()
                .or_else(|| module_name.clone())
                .ok_or_else(|| RuntimeError::new("require expects a file"))?;
            if file_target.is_none() {
                module_name = require_guess_module_name_from_path(&file);
            }
            self.require_load_from_file(&file, module_name.as_deref())?;
            if let Some(module) = module_name.as_ref() {
                crate::runtime::cow_table_mut(&mut self.module.world.loaded_modules.write_guard())
                    .insert(module.clone());
            }
        } else if let Some(module) = module_name.as_ref() {
            // For `require`, force a full reload if the module was previously loaded
            // but its functions were cleaned up by pop_import_scope (e.g. when
            // a previous `require` happened inside a block that has since exited).
            // A module that defines only types (a role, a class: `Monad::Maybe`)
            // has no `Module::`-prefixed routine, yet it is plainly still
            // loaded while its package is known; judging by routines alone
            // re-parsed and re-ran it on every `require` (~14 ms each, #17228).
            if self.module.world.loaded_modules.read().contains(module) && !self.module_still_registered(module)
            {
                crate::runtime::cow_table_mut(&mut self.module.world.loaded_modules.write_guard()).remove(module);
            }
            let saved = std::mem::replace(&mut self.module.require_propagates_missing_module, true);
            // `require` loads the module without importing its exports: only
            // the symbols it lists are imported (below), as Rakudo does.
            let target = format!("{module}{dist_selectors}");
            // TODO: compile listed `require Test` imports into lexical
            // bindings, then this case can use the ordinary preload too.
            let result = if module == "Test" && !imports.is_empty() {
                self.use_module(&target)
            } else {
                self.preload_module(&target)
            };
            self.module.require_propagates_missing_module = saved;
            result?;
        } else {
            return Err(RuntimeError::new("require expects a module name"));
        }
        if let Some(before) = main_keys_before {
            remove_leaked_main_routines(
                self.types.routines_mut().functions_mut(),
                &before,
                false,
            );
            self.invalidate_fn_resolution();
        }

        // `require ::($name)` of a name nothing had declared yet: rakudo's
        // value is the symbol looked up AFTER the load, so a module that does
        // not declare it leaves `No such symbol` (X::NoSuchSymbol), and no
        // package of that name appears. DB::Xoos's `(try require ::($n)) ===
        // Nil` probe depends on it (#22572).
        if let Some(module) = module_name.as_ref()
            && imports.is_empty()
            && missing_symbol_name_from_failure(&module_value).is_some()
            && missing_symbol_name_from_failure(&self.resolve_indirect_type_name(module))
                .is_some()
        {
            return Ok(module_value);
        }

        let from = file_target.as_deref().unwrap_or(&module_string).to_string();
        let in_method_context = !self.types.method_class_stack.is_empty();
        let should_install_stub = !return_is_str || !in_method_context;
        if let Some(module) = module_name.as_ref()
            && should_install_stub
        {
            // A unit a repository built over a stash merged its own package
            // into `GLOBAL` under this name (#21291): that package, not a
            // stub of the same spelling, is what the name means.
            let package = self
                .get_our_var(module)
                .or_else(|| self.env.get(module).cloned())
                .map(|bound| bound.deref_container())
                .filter(|bound| matches!(bound.view(), ValueView::Package(_)))
                .unwrap_or_else(|| Value::package(Symbol::intern(module)));
            self.env.insert(module.clone(), package);
            if !imports.is_empty() {
                match require_set {
                    Some(set) => self.require_scoped_symbols(module, &from, &imports, set)?,
                    None => self.require_import_symbols(module, &from, &imports)?,
                }
            }
        } else if let Some(module) = module_name.as_ref()
            && !imports.is_empty()
        {
            match require_set {
                Some(set) => self.require_scoped_symbols(module, &from, &imports, set)?,
                None => self.require_import_symbols(module, &from, &imports)?,
            }
        }

        if return_is_str {
            Ok(Value::str(module_string))
        } else {
            let name = module_name.unwrap_or(module_string);
            Ok(Value::package(Symbol::intern(&name)))
        }
    }
}

fn missing_symbol_name_from_failure(value: &Value) -> Option<String> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = value.view()
    else {
        return None;
    };
    if !crate::value::failure_class::is_failure_class(class_name) {
        return None;
    }
    let map = attributes.as_map();
    let exception = map.get("exception")?;
    let ValueView::Instance {
        attributes: ex_attrs,
        ..
    } = exception.view()
    else {
        return None;
    };
    let message = ex_attrs.as_map().get(crate::sym!("message"))?.to_string_value();
    let prefix = "No such symbol '";
    let rest = message.strip_prefix(prefix)?;
    let symbol = rest.strip_suffix('\'')?;
    if symbol.is_empty() {
        None
    } else {
        Some(symbol.to_string())
    }
}

fn require_target_is_path_like(target: &str) -> bool {
    target.ends_with(".rakumod")
        || target.ends_with(".pm6")
        || target.contains('/')
        || target.contains('\\')
}

fn require_guess_module_name_from_path(path: &str) -> Option<String> {
    let p = Path::new(path);
    let stem = p.file_stem()?.to_string_lossy().to_string();
    if stem.is_empty() { None } else { Some(stem) }
}

/// True when `key` is a bare, package-less **single** (non-multi)
/// top-level routine's registry key: `GLOBAL::<name>`, with no further
/// `::` and no multi-candidate `/<sig>` suffix in `<name>`.
///
/// Deliberately excludes two shapes: a `package Foo { ... }`-scoped
/// routine (`GLOBAL::Foo::bar`, or one declared directly under a named
/// package) is a real, shared global stash entry, not the package-less
/// declaration this machinery targets. And a **multi** candidate slot
/// (`GLOBAL::<name>/<sig>`) is deliberately additive across compunits --
/// unlike a plain `sub`, several independent modules contributing a
/// candidate to the same package-less multi (e.g. a custom
/// `multi trait_mod:<is>(...) is export` from one module alongside
/// another module's own candidates of the same name) is the intended,
/// legitimate pattern, not a collision to guard against. Hiding a
/// multi's existing candidates before a module's own body registers a
/// new one -- then blindly restoring the old ones by key afterward --
/// would silently overwrite the new candidate whenever it lands on the
/// same derived slot key as an old one (`roast/integration/advent2011-day14.t`'s
/// `Advent::MetaBoundaryAspect` fixture, whose own `multi trait_mod:<is>`
/// candidate was getting clobbered by Test.rakumod's own candidates this
/// way). So multi routines are left alone entirely: only a genuinely
/// `!multi` package-less top-level `sub` is ever hidden/restored/reaped.
///
/// Also excludes `EXPORT`: a `sub EXPORT {...}` always registers as
/// `GLOBAL::EXPORT` regardless of the module's own package (see
/// `Interpreter::apply_module_export`), but it is a transient, per-load
/// magic name that `apply_module_export` calls and then immediately
/// deletes via `remove_export_routine`, entirely *after* this module's
/// own `run_block` (and this hide/restore) has already finished. Hiding
/// it like an ordinary top-level sub, for a nested `use` reached from
/// inside another module's own `EXPORT` call, restored an *outer*
/// module's stale `GLOBAL::EXPORT` over the inner module's fresh one
/// before `apply_module_export` got to read it, silently breaking every
/// `is export`/`sub EXPORT` symbol in that shape (`t/sub-export.t`).
/// `EXPORT` still needs per-compunit scoping -- it just needs a restore
/// point on the far side of `apply_module_export`, which
/// [`Interpreter::hide_export_routines`] provides (#7947).
pub(crate) fn is_toplevel_global_routine_key(key: &str) -> bool {
    crate::runtime::unit_private_routines::toplevel_global_routine_name(key).is_some()
}

/// Remove top-level `MAIN` routines that were registered while loading a
/// module (via `require`/`use`). A `sub MAIN` declared in a loaded module
/// is not the program's MAIN and must not be auto-dispatched at program
/// end. `before_keys` is the set of function-registry keys that existed
/// before the module body ran; only newly-added MAIN keys are removed.
///
/// Deliberately scoped to `MAIN` only. A leaked `MAIN` must be *removed*,
/// not merely made private: an un-exported one left at the dispatchable
/// `GLOBAL::MAIN` key would be auto-dispatched at program end. Every OTHER
/// package-less top-level routine a loaded compunit declares is handled by
/// [`crate::runtime::Interpreter::seclude_private_toplevel_routines`] instead, which moves it into
/// that compunit's private table rather than deleting it -- deleting it
/// breaks the module's own bodies, which reach their private helpers
/// through the same registry key the importer does. See
/// `runtime/unit_private_routines.rs`.
pub(crate) fn remove_leaked_main_routines(
    functions: &mut rustc_hash::FxHashMap<Symbol, std::sync::Arc<FunctionDef>>,
    before_keys: &std::collections::HashSet<Symbol>,
    main_exported: bool,
) {
    // A module's *exported* `proto/sub MAIN is export` IS meant to become the
    // importing program's MAIN (e.g. zef's `proto MAIN(|) is export`); its
    // candidates land under the dispatchable `GLOBAL::MAIN`. When the loaded
    // module exported MAIN, keep those; otherwise drop every leaked MAIN (a
    // non-exported `sub MAIN` in a used module is not the program's MAIN).
    let leaked: Vec<Symbol> = functions
        .keys()
        .filter(|k| {
            // A key whose text never spells `MAIN` cannot name one: a
            // substring test is far cheaper than the segment split below,
            // and almost every key fails it.
            let ks = k.as_str();
            if !ks.contains("MAIN") || before_keys.contains(*k) {
                return false;
            }
            // A `MAIN` keyed under a named package (`unit module Foo;
            // multi sub MAIN` -> `Foo::MAIN/..`) is that package's routine,
            // reached as `Foo::MAIN(...)`; it can never become the
            // program's MAIN, so only package-less / `GLOBAL::` keys leak.
            let head = ks.split('/').next().unwrap_or(ks);
            if crate::qualified::is_qualified_str(
                head.strip_prefix("GLOBAL::").unwrap_or(head),
            ) {
                return false;
            }
            let after_pkg = crate::qualified::last_segment(**k).as_str();
            let short = after_pkg.split(['/', ':']).next().unwrap_or(after_pkg);
            if short != "MAIN" {
                return false;
            }
            // Keep the exported, dispatchable GLOBAL::MAIN candidates.
            !(main_exported && ks.starts_with("GLOBAL::"))
        })
        .copied()
        .collect();

    for k in leaked {
        functions.remove(&k);
    }
    // NOTE: callers must bump `fn_resolve_gen` after this (no `self` here).
}

/// How a top-level `require`'s import spells a listed symbol in the env
/// (`Interpreter::import_single_require_symbol`).
enum RequiredKey {
    /// Nothing to bind (an empty name, or Test's load-time import).
    None,
    /// `&f`: the routine is installed under its `GLOBAL::` name.
    Routine,
    /// `$x`, `@a`, `%h`: under the symbol.
    Var,
    /// A type or a sigil-less value: under the symbol, read-only.
    Term,
    /// An enum key: in the enum-key namespace.
    EnumKey,
    /// A sigil-less constant: under its term key.
    TermKey(String),
}

/// The error of a `require` from `from` that lists symbols it does not export.
// Cost: O(m), m = missing symbols.
fn missing_symbols_error(from: &str, missing: &[String]) -> RuntimeError {
    let mut attrs = crate::value::ValueMap::default();
    attrs.insert("from".to_string(), Value::str(from.to_string()));
    attrs.insert(
        "missing".to_string(),
        Value::real_array(missing.iter().cloned().map(Value::str).collect()),
    );
    attrs.insert(
        "message".to_string(),
        Value::str(format!(
            "Trying to import from '{from}', but the following symbols are missing: {}",
            missing.join(", ")
        )),
    );
    RuntimeError::typed("X::Import::MissingSymbols", attrs)
}
