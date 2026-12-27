//! The interpreter's side of the compile-time loader seam (ADR-17558): a `use`
//! loads its module when the parser reaches it, in the interpreter that will
//! run the unit, and the unit's run-time `use` then only imports.
//!
//! The load is the BEGIN-time preload the prologue performs for a nested `use`
//! (`OpCode::PreloadModule`, `Interpreter::preload_module`), moved to the
//! moment the parser finishes the statement: the module's packages, types and
//! routines are registered and its mainline runs, nothing is imported. The
//! `use` that later runs in position finds the module in `loaded_modules` and
//! takes the import-only path. A module's `sub EXPORT` hook (its own, or the
//! `&EXPORT` it imported, the Slangify pattern) is only recorded by the load:
//! the import runs it, once per `use`, as rakudo does.

use crate::value::LiteralValueExt;
use super::*;

mod hook_flags;
pub(crate) use hook_flags::{
    note_hook_reached_importer, parse_decl_order, parse_scope_depth, parse_scope_order, parse_is_for_ast, parsing_for_ast,
    take_hook_reached_importer,
};
use crate::compile_time_loader::{
    CompileTimeLoader, LoadOutcome, LoadedDeclarator, LoadedExport, LoadedFacts, LoaderGuard,
    UseRequest,
};

impl Interpreter {
    /// The compile-time load of a `use` (`CompileTimeLoader::load_use`), once
    /// `$*REPO`'s chain was asked for its module.
    // Cost: as `load_use`.
    pub(super) fn load_use_taken(&mut self, request: &UseRequest<'_>) -> LoadOutcome {
        // The same `use`s the prologue preloads: not a pragma, `Test`, a
        // `:from<...>` compunit, a `:if` load or one whose arguments feed a
        // `sub EXPORT`.
        let Some(module) = crate::compiler::begin_use::preloadable_use_shape(
            request.module,
            request.tags,
            request.has_condition,
            request.has_arg && request.literal_args.is_none(),
        ) else {
            self.reserve_module_end_slot(request);
            return LoadOutcome::NotTaken;
        };
        let (bare, selectors) = Self::split_dist_selectors(module);
        // Another thread loading the same module finishes first (ADR-17216).
        let _claim = self.claim_module_load(bare);

        // A module loaded already (by an earlier `use`) does not load again,
        // but its `sub EXPORT` runs for this `use` too, now, as rakudo runs it
        // once per `use` statement at compile time.
        let already_loaded = self.module.world.loaded_modules.read().contains(bare);
        // A slang module loaded already activates again for a `use` whose
        // arguments no parse-time activation was recorded for (an `EVAL`'s
        // `use M 'x'` after the program's `use M <x y>`): its hook runs for
        // this `use` below, as rakudo runs it once per `use` statement, so
        // the parse reads the slang from here rather than from the activation
        // interpreter (ADR-17558 §7.10).
        let literal_args: Option<Vec<Value>> = request
            .literal_args
            .as_ref()
            .map(|args| args.iter().map(crate::ast::Literal::to_value).collect());
        let args_key = super::compile_time_slang::slang_use_args_key(literal_args.as_deref());
        let activation_recorded = request.activates_slang
            && match &args_key {
                Some(args) => self.parse_time_slang_activation(bare, args.as_deref()).is_some(),
                // Arguments the activation key cannot spell: nothing to look
                // up, as before.
                None => true,
            };
        // A module with a `sub EXPORT` runs it for this `use` too, a slang
        // module's included: what it returns is what this `use` imports, and
        // the parse reads the names (and a slang action their values) from it.
        let has_export_hook = self.module.module_export_defs.contains_key(bare);
        if already_loaded
            && (request.empty_import
                || (activation_recorded && !has_export_hook)
                || (!request.activates_slang && !has_export_hook))
        {
            return LoadOutcome::Loaded;
        }
        // The unit's parse-time `use lib` additions are BEGIN-time effects that
        // precede this `use`: the module resolves through them, prepended as a
        // `use lib` prepends. They are on the chain only for this load; the
        // BEGIN-time prologue registers them for good (and in `$*REPO`), at
        // their own positions.
        let known: Vec<String> = self
            .parser_scan_lib_paths()
            .iter()
            .map(|path| crate::runtime::repo_chain::canonical_repo_spec(path))
            .collect();
        let saved_repo_head = self.repo_chain_head();
        let used_repositories_before = self.module.used_repositories.len();
        for path in request.lib_paths.iter() {
            let spec = Self::strip_file_repo_spec(path.clone());
            if !known.contains(&crate::runtime::repo_chain::canonical_repo_spec(&spec)) {
                self.chain_repo_in_front(&spec);
            }
        }
        // The module's own compile is a parse of its own: the importer's parse
        // is suspended around it and resumes exactly where it was.
        let suspended = crate::parser::unit_state::suspend();
        // A module that imports through a `sub EXPORT` hook runs it now, once
        // for this `use`, as rakudo does at compile time; the map it returns
        // is kept for the `use`'s import in position, which installs it
        // instead of running the hook again (`rerun_module_export`).
        // A literal argument list goes to the hook as the run-time `use`
        // would hand it over, so the import finds the map under the same key.
        let saved_export_args = std::mem::replace(
            &mut self.module.pending_use_export_args,
            literal_args.clone(),
        );
        // A `use` in a module's own compile imports into the module's package,
        // as it does from the module's prologue (`import_target_package_for_load`
        // reads the `unit module` name there): the type aliases its load
        // records belong to the module, not to the unit that loads it.
        let in_module_compile = self
            .module
            .module_loading_unit_stack
            .last()
            .is_some_and(|&(_, depth)| depth == self.routine_stack_len());
        let replaced_import_target = match (&request.package, in_module_compile) {
            (Some(package), true) => Some(
                self.module
                    .import_target_package
                    .replace(package.clone()),
            ),
            _ => None,
        };
        let saved_hook_depth = self
            .module
            .parse_time_hook_depth
            .replace(self.module.module_load_stack.len() + 1);
        let saved_hook_site =
            std::mem::replace(&mut self.module.parse_time_hook_site, request.site);
        take_hook_reached_importer();
        if request.site != 0 {
            let key = crate::runtime::runtime_module_export_sub::parse_time_hook_key(bare, &[], request.site);
            self.module.parse_time_hook_fact_maps.remove(&key);
        }
        let nested = request.nested;
        let empty_import = request.empty_import;
        let load = move |interp: &mut Self| {
            if empty_import {
                let saved = std::mem::replace(&mut interp.module.pending_dist_selectors, selectors);
                let result = interp.need_module(bare);
                interp.module.pending_dist_selectors = saved;
                result
            } else if already_loaded {
                interp.run_export_hook_for_parse(bare)
            } else {
                interp.without_use_attach_depth(|interp| interp.preload_module(module))
            }
        };
        let preload = move |interp: &mut Self| {
            if nested || empty_import {
                // A `use` inside a block keeps its load's lexical changes in
                // that block. An empty import keeps none of them in the
                // importer, including a module's exported `&MAIN`.
                interp.push_preload_scope();
                let result = load(interp);
                interp.pop_import_scope();
                result
            } else {
                load(interp)
            }
        };
        // A slang module registers its slang for this parse while it loads
        // (its `EXPORT` hook calls `$*LANG.define_slang`), as on rakudo; the
        // parser reads what it registered (ADR-17558 slice 4).
        // The module's own load does not see its importer's parse-time imports.
        let hidden_imports = self.hide_parse_time_imports();
        // A `CATCH` around the unit being compiled does not see what the load
        // throws at its throw site: the failure becomes the unit's compile
        // error first (`use_error_as_compile_time`), as rakudo's compiler
        // catches it before any handler of the code that asked to compile.
        let result = self.with_catch_marker(|interp| {
            if request.activates_slang {
                interp.load_activating_slang(bare, args_key, preload)
            } else {
                preload(interp)
            }
        });
        self.restore_parse_time_imports(hidden_imports);
        self.module.parse_time_hook_depth = saved_hook_depth;
        self.module.parse_time_hook_site = saved_hook_site;
        if let Some(saved) = replaced_import_target {
            self.module.import_target_package = saved;
        }
        self.module.pending_use_export_args = saved_export_args;
        drop(suspended);
        if let Some(head) = saved_repo_head {
            self.set_repo_chain_head(head);
        }
        // A `use-repository` the load ran (a module's `sub EXPORT`, as
        // FindBin::libs does) changed `$*REPO` for good, not just for the load.
        let added: Vec<Value> = self
            .module
            .used_repositories
            .get(used_repositories_before..)
            .map(<[Value]>::to_vec)
            .unwrap_or_default();
        for repo in added {
            self.chain_repo_object_in_front(repo);
        }
        match result {
            // An import tag the module does not declare is a compile-time
            // error, as on rakudo; a module with a `sub EXPORT` hands its
            // tags to the hook, which the in-position import runs.
            Ok(()) if !self.module.module_export_defs.contains_key(bare) => {
                match self.module.unknown_import_tag(bare, request.tags) {
                    Some(tag) => LoadOutcome::Failed(crate::runtime::import_tags::no_such_import_tag(bare, &tag).into()),
                    None => LoadOutcome::Loaded,
                }
            }
            Ok(()) => LoadOutcome::Loaded,
            // A module the chain cannot find now may still be found when the
            // unit runs (a `use lib` the parser could not fold, a repository a
            // BEGIN registers): the in-position `use` loads it, or reports it.
            // One that was found but misses a dependency has declared things
            // already, so a second failure is reported as this one (#23205).
            Err(err) if err.is_unsatisfied_dependency() => {
                self.module.note_failed_preload(module, &err);
                LoadOutcome::NotTaken
            }
            Err(err) => LoadOutcome::Failed(self.use_error_as_compile_time(err).into()),
        }
    }
}

impl CompileTimeLoader for Interpreter {
    // Cost: O(p) for a module already loaded or not taken, p = search path
    // entries; the module's own load otherwise.
    fn load_use(&mut self, request: &UseRequest<'_>) -> LoadOutcome {
        // `$*REPO`'s chain is asked first (ADR-20604), then `load_use_taken`.
        self.load_use_consulting_repo_chain(request)
    }

    // Cost: O(s + v + m + k), s = exported subs of `module`, v = its exported
    // symbols, m = keys of its hook maps for `site`, k = registered
    // candidates of its exported operators.
    fn loaded_facts(
        &mut self,
        module: &str,
        import_tags: Option<&[String]>,
        site: u32,
    ) -> LoadedFacts {
        let (bare, _) = Self::split_dist_selectors(module);
        let mut names = self.module_exported_routine_names(bare, import_tags);
        // What a `sub EXPORT` returned for this `use` binds, a name it
        // computed included (#21118).
        for name in self.parse_time_hook_routine_names(bare, site) {
            if !names.contains(&name) {
                names.push(name);
            }
        }
        let exports = names
            .into_iter()
            .map(|name| {
                // The routine a `sub EXPORT` bound is the one imported; a
                // registry lookup by name is for a trait-exported one.
                let op_prec = self
                    .parse_time_hook_op_prec(bare, site, &name)
                    .or_else(|| self.declared_op_prec_of_name(&name));
                LoadedExport { name, op_prec }
            })
            .collect();
        // The `EXPORTHOW` declarators the load recorded for the module, a
        // BEGIN-time merge included (#17557), each with what its HOW object
        // builds (slice 3).
        let recorded = self
            .module
            .world
            .exporthow_declares
            .read()
            .get(bare)
            .cloned()
            .unwrap_or_default();
        let declarators = recorded
            .into_iter()
            .map(|(directive, keyword)| {
                let is_role = directive == "DECLARE"
                    && self
                        .declarator_how_type(&keyword)
                        .is_some_and(|how| self.types.how_builds_parametric_role(&how));
                LoadedDeclarator {
                    directive,
                    keyword,
                    is_role,
                }
            })
            .collect();
        let mut types = self.loaded_type_names(bare, import_tags);
        let (exported_types, mut vars) = self.loaded_symbol_names(bare, import_tags, site);
        types.extend(exported_types);
        types.sort();
        types.dedup();
        // An exported lexical type (`my class T is export`) has no registry
        // name of its own, only the bare name its export gives it.
        vars.retain(|name| types.binary_search(name).is_err());
        let (table_vars, hook_vars) = self.loaded_var_entries(bare, site, &types);
        LoadedFacts {
            exports,
            declarators,
            types,
            vars,
            table_vars,
            hook_vars,
            hook_keys: self.parse_time_hook_keys(bare, site),
        }
    }

    // Cost: O(a), a = slangs activated at parse time so far.
    fn slang_activation(
        &mut self,
        module: &str,
        args: Option<&[crate::slang_link::SlangUseArg]>,
    ) -> Option<crate::slang_link::SlangActivation> {
        self.parse_time_slang_activation(module, args)
    }

    // Cost: O(n) for the analysis, n = size of the phaser's body; the
    // phaser's own run otherwise.
    fn run_begin(
        &mut self,
        begin: &Stmt,
        unit: &crate::compile_time_loader::UnitAtParse<'_>,
    ) -> crate::compile_time_loader::BeginOutcome {
        self.run_parse_time_begin(begin, unit)
    }

    // Cost: the production.
    fn run_slang_hook(
        &mut self,
        request: crate::slang_link::HookRequest,
        back_call: &mut crate::slang_link::BackCall<'_>,
    ) -> crate::slang_link::HostAnswer {
        self.run_in_process_slang_hook(request, back_call)
    }

    // Cost: O(p), p = `paths`, plus each registration.
    fn apply_use_lib(&mut self, paths: &[String]) -> bool {
        self.apply_parse_time_use_lib(paths)
    }

    // Cost: O(n) for the analysis, n = size of the declaration; its install
    // otherwise.
    fn install_sub(&mut self, decl: &Stmt) -> bool {
        self.install_parse_time_sub(decl)
    }

    // Cost: the import.
    fn import_use(&mut self, use_stmt: &Stmt) -> Result<(), crate::ast::parse_failure::ParseFailure> {
        self.import_parse_time_use(use_stmt).map_err(Into::into)
    }

    // Cost: the package's registration.
    fn compose_package(
        &mut self,
        decl: &Stmt,
        uses: &[Stmt],
        declarative: bool,
        role_index: usize,
    ) -> bool {
        self.compose_parse_time_package(decl, uses, declarative, role_index)
    }

    // Cost: one table write.
    fn set_type_metadata(&mut self, type_name: &str, key: &str, value: &crate::ast::Literal) {
        self.types.type_metadata_mut(type_name)
            .insert(key.to_string(), value.to_value().clone());
    }

    // Cost: O(1).
    fn parse_time_routine(&mut self, name: &str) -> Option<crate::ast::Literal> {
        self.parse_time_routine_value(name).map(crate::ast::Literal::hosted)
    }

    // Cost: the routine's analysis and compile.
    fn scope_sub_value(&mut self, decl: &Stmt) -> Option<crate::ast::Literal> {
        self.parse_time_scope_sub_value(decl).map(crate::ast::Literal::hosted)
    }

    // Cost: O(r), r = the roles the parse composed.
    fn forget_composed_package(&mut self, name: &str) {
        self.dispatch
            .parse_composed_packages
            .remove(&crate::symbol::Symbol::intern(name));
        // A role's declaration adopts it by its declaration site.
        if let Some(role_id) = self.types.get_role_def(name).map(|role| role.role_id) {
            self.dispatch
                .parse_composed_role_decls
                .retain(|_, (composed, _)| *composed != role_id);
        }
    }

    // Cost: O(v), v = the enum's variants.
    fn register_lexical_enum(&mut self, decl: &Stmt) -> Option<String> {
        self.types.register_parse_lexical_enum(decl)
    }

    // Cost: O(1).
    fn composed_package(&mut self, name: &str) -> bool {
        self.dispatch
            .parse_composed_packages
            .contains(&crate::symbol::Symbol::intern(name))
    }

    // Cost: O(1).
    fn reserve_decl_order(&mut self) -> Option<u64> {
        crate::runtime::compile_time_begin::is_program_parse()
            .then(crate::runtime::resolution::next_decl_order)
    }

    // Cost: O(1).
    fn installs_at_parse(&mut self) -> bool {
        crate::runtime::compile_time_begin::is_program_parse()
    }

    fn runs_value_begins_at_parse(&mut self) -> bool {
        crate::runtime::compile_time_begin::is_unit_own_parse()
    }
}

impl Interpreter {
    /// Reserve the END install position of a main-unit `use` this loader
    /// leaves to run time (#18183): its ENDs then run where rakudo, which
    /// installs every `use` at compile time, runs them -- before those of the
    /// modules an earlier `use` loaded, after those of a later one's.
    ///
    /// Only the main unit's own `use`s reserve: a module's `use`s run during
    /// that module's load, which is already in order. A module loaded once
    /// keeps its first reservation.
    // Cost: O(|module|).
    fn reserve_module_end_slot(&mut self, request: &UseRequest<'_>) {
        if !self.control.module_load_order.is_empty()
            || request.tags.iter().any(|t| t == "from")
        {
            return;
        }
        self.reserve_module_end_slot_name(request.module);
    }

    /// Give a module use its compile-time END position before its body loads.
    // Cost: O(|module|).
    pub(crate) fn reserve_module_end_slot_name(&mut self, module: &str) {
        let (bare, _) = Self::split_dist_selectors(module);
        if self.module.world.loaded_modules.read().contains(bare)
            || self.control.reserved_module_end_slots.contains_key(bare)
        {
            return;
        }
        let seq = self.control.end_phaser_seq;
        self.control.end_phaser_seq += 1;
        self.control
            .reserved_module_end_slots
            .insert(bare.to_string(), seq);
    }

    /// Run `parse`, the parse of an `EVAL`'s code this interpreter is about to
    /// run, with this interpreter as its compile-time loader. A parse that failed because
    /// a `use` failed to load reports the load's error.
    // Cost: O(1) besides `parse`.
    pub(crate) fn parse_with_loader<T, E: Into<RuntimeError>>(
        &mut self,
        parse: impl FnOnce() -> Result<T, E>,
    ) -> (Result<T, RuntimeError>, usize) {
        crate::runtime::compile_time_begin::with_parse_kind(
            crate::runtime::compile_time_begin::ParseKind::Eval,
            || {
                let result = self.parse_unit_with_loader(parse);
                (result, crate::runtime::compile_time_begin::eval_begin_runs())
            },
        )
    }

    /// [`Interpreter::parse_with_loader`] for a module's own compile, whose
    /// packages compose when the parser closes them if a declarator slang
    /// action ran in their body (ADR-19959 slice 4).
    // Cost: O(1) besides `parse`.
    pub(crate) fn parse_module_with_loader<T, E: Into<RuntimeError>>(
        &mut self,
        parse: impl FnOnce() -> Result<T, E>,
    ) -> Result<T, RuntimeError> {
        crate::runtime::compile_time_begin::with_parse_kind(
            crate::runtime::compile_time_begin::ParseKind::Module,
            || self.parse_unit_with_loader(parse),
        )
    }

    /// [`Interpreter::parse_with_loader`] for a `Str.AST` unit, whose
    /// unit-level `BEGIN`s run at parse time on this interpreter and stay in
    /// the tree marked as run (ADR-18342 D1, D3).
    // Cost: O(1) besides `parse`.
    pub(crate) fn parse_ast_unit_with_loader<T, E: Into<RuntimeError>>(
        &mut self,
        parse: impl FnOnce() -> Result<T, E>,
    ) -> Result<T, RuntimeError> {
        crate::runtime::compile_time_begin::with_ast_unit_parse(|| {
            self.parse_unit_with_loader(parse)
        })
    }

    /// [`Interpreter::parse_with_loader`] for the program's own unit, whose
    /// unit-level `BEGIN`s may also run at parse time (ADR-17558 slice 5).
    // Cost: O(1) besides `parse`.
    pub(crate) fn parse_program_with_loader<T, E: Into<RuntimeError>>(
        &mut self,
        parse: impl FnOnce() -> Result<T, E>,
    ) -> Result<T, RuntimeError> {
        let result = crate::runtime::compile_time_begin::with_parse_kind(
            crate::runtime::compile_time_begin::ParseKind::Program,
            || self.parse_unit_with_loader(parse),
        );
        // The run imports each `use` into the mainline scope itself.
        self.drop_parse_time_imports();
        result
    }

    // Cost: O(1) besides `parse`.
    fn parse_unit_with_loader<T, E: Into<RuntimeError>>(
        &mut self,
        parse: impl FnOnce() -> Result<T, E>,
    ) -> Result<T, RuntimeError> {
        let loader: *mut dyn CompileTimeLoader = self as *mut Self;
        crate::compile_time_loader::take_failure();
        // SAFETY: `loader` comes from the live `&mut self`, which this function
        // holds for the guard's whole lifetime and does not use until the
        // guard is dropped: `parse` cannot capture `self` (it is mutably
        // borrowed by this call), so only `compile_time_loader::load_use`
        // re-borrows the interpreter while the guard lives.
        crate::value::install_host_factory();
        let guard = unsafe { LoaderGuard::push(loader) };
        let result = parse().map_err(Into::into);
        drop(guard);
        let failure = crate::compile_time_loader::take_failure();
        match (result, failure) {
            (Err(_), Some(failure)) => Err(failure.into()),
            (result, _) => result,
        }
    }
}

impl Interpreter {
    /// The `Routine.prec` hash declared on the operator routine `name`, found
    /// through the registry's candidates for that name.
    // Cost: O(k), k = registered candidates of `name`.
    pub(crate) fn declared_op_prec_of_name(&mut self, name: &str) -> Option<crate::op_prec::OpPrec> {
        crate::op_prec::split_op_name(name)?;
        let keys = self.fn_keys_for_base(name);
        keys.iter().find_map(|key| {
            self.types.routines()
                .functions
                .get(key)
                .and_then(|def| def.op_prec.clone())
        })
    }

    /// The type names a `use` of `module` with `import_tags` (`None`: every
    /// tag) makes visible to its importer: the global types the load
    /// registered -- the module's own body's (`module_owned_types`), the
    /// classes, roles, enums and subsets registered while it loaded, its dependencies'
    /// included (`module_registered_types`), and the packages its chain
    /// declared (`module_packages`) -- and the bare names of the types it
    /// exports under those tags. A lexical type (its key holds a NUL) and an
    /// anonymous one have no global name. Sorted and deduplicated.
    // Cost: O(t + a * k), t = the types the load registered, a and k as
    // [`Interpreter::exported_type_aliases`].
    fn loaded_type_names(&self, module: &str, import_tags: Option<&[String]>) -> Vec<String> {
        let world = &self.module.world;
        let mut types: Vec<String> = world
            .module_owned_types
            .read()
            .get(module)
            .map(|owned| owned.declared.iter().cloned().collect())
            .unwrap_or_default();
        for table in [&world.module_registered_types, &world.module_packages] {
            if let Some(names) = table.read().get(module) {
                types.extend(names.iter().cloned());
            }
        }
        types.retain(|name| !name.contains('\u{0}') && !name.contains("__ANON_"));
        // A qualified declaration whose head names a package that already
        // exists outside the module (`class X::Imported::Boom` in `unit module
        // M`, `X` being CORE's) is installed into that package, as rakudo
        // does: the importer writes it as `X::Imported::Boom`. The package the
        // file declares need not be the one it was loaded as (`unit module V`
        // in `V/X.rakumod`, Vikna's `Vikna::X`), so both prefixes are tried.
        let module_sym = crate::symbol::Symbol::intern(module);
        let mut prefixes = vec![format!("{module}::")];
        for table in [
            &world.module_declared_unit_packages,
            &world.module_block_packages,
        ] {
            if let Some(pkg) = table.read().get(&module_sym) {
                let prefix = format!("{}::", pkg.as_str());
                if !prefixes.contains(&prefix) {
                    prefixes.push(prefix);
                }
            }
        }
        let global_installs: Vec<String> = types
            .iter()
            .flat_map(|name| {
                prefixes
                    .iter()
                    .filter_map(move |prefix| name.strip_prefix(prefix.as_str()))
            })
            .filter(|rest| {
                use crate::qualified::{known_symbol, package_ancestors, package_parent};
                package_parent(known_symbol(rest))
                    .and_then(|parent| package_ancestors(parent).last())
                    .is_some_and(|head| self.names_outer_package(head.as_str()))
            })
            .map(str::to_string)
            .collect();
        types.extend(global_installs);
        let all = ["ALL".to_string()];
        let tags = import_tags.unwrap_or(&all);
        types.extend(
            self.exported_type_aliases(module, tags)
                .into_iter()
                .map(|(short, _)| short),
        );
        types.sort();
        types.dedup();
        types
    }

    /// Whether the bare package name `head` names a package that exists
    /// outside any module: one of CORE's exception namespaces (`X`, `CX`), a
    /// global type, or a global package stub. The stub counts because rakudo
    /// installs into whatever the first segment resolves to: in `unit module
    /// GraphQL::Types`, `class GraphQL::Enum` goes into the `GraphQL` stub the
    /// module's own name created, and the importer writes `GraphQL::Enum`.
    // Cost: O(1) expected: two registry probes.
    fn names_outer_package(&self, head: &str) -> bool {
        matches!(head, "X" | "CX")
            || self.has_type_direct(head)
            || self.types.registry().package_kinds.contains_key(head)
    }


    /// The sigil-less and variable symbols a `use` of `module` with
    /// `import_tags` (`None`: every tag) at parse site `site` imports,
    /// besides its routines: what its export table lists under those tags,
    /// and the keys of the map its `sub EXPORT` returned for that site. A
    /// symbol naming a type goes to the first list (its export name: a
    /// `my enum E is export` is `E`), every other one to the second, spelled
    /// as a module's export scan spells it: a scalar without its sigil (`x`),
    /// an array or hash with it (`@list`), a constant or other term as
    /// written (`K`). Code (`&name`) is a routine, left out. Sorted.
    // Cost: O(v + k), v = the module's exported symbols, k = the hook map's
    // keys.
    fn loaded_symbol_names(
        &self,
        module: &str,
        import_tags: Option<&[String]>,
        site: u32,
    ) -> (Vec<String>, Vec<String>) {
        let mut symbols: Vec<String> = self
            .module
            .world
            .exported_vars
            .read()
            .get(module)
            .map(|vars| {
                vars.iter()
                    .filter(|(_, tags)| import_admits(import_tags, &|tag| tags.contains(tag)))
                    .map(|(name, _)| name.clone())
                    .collect()
            })
            .unwrap_or_default();
        for key in self.parse_time_hook_keys(module, site) {
            symbols.push(match key.strip_prefix('$') {
                Some(scalar) => scalar.to_string(),
                None => key,
            });
        }
        let (mut types, mut vars) = (Vec::new(), Vec::new());
        for symbol in symbols {
            if symbol.starts_with('&') || symbol.is_empty() {
                continue;
            }
            // A re-exported constant keeps the term key it was exported
            // under (`\name`).
            let symbol = symbol.strip_prefix('\\').map(str::to_string).unwrap_or(symbol);
            if self.types.names_type_of(module, &symbol) || self.exports_type_object(module, &symbol) {
                types.push(symbol);
            } else {
                vars.push(symbol);
            }
        }
        for list in [&mut types, &mut vars] {
            list.sort();
            list.dedup();
        }
        (types, vars)
    }

    /// The entries of every variable and constant `module`'s export table
    /// lists, under any tag (the export key and its tags), and the keys of
    /// the map its `sub EXPORT` returned for parse site `site`, leaving out
    /// the names that are types (`types`, sorted, or a type object the
    /// module exports): those bind as types (ADR-17558 §7.28).
    // Cost: O(v log t + k), v = table entries, t = types, k = hook keys.
    fn loaded_var_entries(
        &self,
        module: &str,
        site: u32,
        types: &[String],
    ) -> (Vec<(String, Vec<String>)>, Vec<String>) {
        let is_type = |symbol: &str| {
            let bare = symbol.strip_prefix('\\').unwrap_or(symbol);
            types.binary_search_by(|t| t.as_str().cmp(bare)).is_ok()
                || self.types.names_type_of(module, bare)
                || self.exports_type_object(module, bare)
        };
        let mut table: Vec<(String, Vec<String>)> = self
            .module
            .world
            .exported_vars
            .read()
            .get(module)
            .map(|vars| {
                vars.iter()
                    .filter(|(name, _)| !name.is_empty() && !name.starts_with('&'))
                    .map(|(name, tags)| {
                        let mut tags: Vec<String> = tags.iter().cloned().collect();
                        tags.sort();
                        (name.clone(), tags)
                    })
                    .collect()
            })
            .unwrap_or_default();
        table.retain(|(name, _)| !is_type(name));
        // An exported enum's values are listed under their bare names, like a
        // scalar `$x` (`x`); they are terms of the importer, so they get the
        // term key a sigil-less constant is listed under (`\K`).
        for (name, _) in &mut table {
            let bare = !name.starts_with(['$', '@', '%', '\\']);
            if bare
                && self
                    .exported_var_value(module, name)
                    .is_some_and(|value| matches!(value.view(), ValueView::Enum { .. }))
            {
                *name = crate::term_names::term_key(name);
            }
        }
        table.sort();
        let mut hook: Vec<String> = self
            .parse_time_hook_keys(module, site)
            .into_iter()
            .filter(|key| !key.is_empty() && !key.starts_with('&'))
            .filter(|key| !is_type(key.strip_prefix('$').unwrap_or(key)))
            .collect();
        hook.sort();
        hook.dedup();
        (table, hook)
    }

    /// Whether a loaded module exports a type as `name` (`enum Day is export`),
    /// as opposed to declaring `Q::Day` beside an exported routine `Day`.
    // Cost: O(m) hash probes, m = modules with exports.
    pub(crate) fn module_exports_type_named(&self, name: &str) -> bool {
        let modules: Vec<String> = self
            .module
            .world
            .exported_vars
            .read()
            .iter()
            .filter(|(_, symbols)| symbols.contains_key(name))
            .map(|(module, _)| module.clone())
            .collect();
        modules.iter().any(|module| {
            self.types.names_type_of(module, name) || self.exports_type_object(module, name)
        })
    }

    /// Whether the value `module` exports under the sigil-less `name` is a
    /// type object: an export stash entry bound to a type (NativeLibs
    /// re-binding NativeCall's `CArray`, `long`), a lexical class's export.
    /// Those are types the importer sees, not variables.
    // Cost: O(1) expected, plus one export value lookup.
    fn exports_type_object(&self, module: &str, name: &str) -> bool {
        if name.starts_with(['$', '@', '%', '&']) {
            return false;
        }
        self.exported_var_value(module, name)
            .is_some_and(|value| matches!(value.view(), ValueView::Package(_)))
    }


    /// Every routine name `module` exports under a tag `import_tags` imports
    /// (`None`: every tag): its exported subs (those a package-less compunit
    /// declared included), plus the `&`-sigiled entries of
    /// its exported symbols (a closure bound into an export stash is recorded
    /// as an exported `&name` variable). A `use` with no tags imports
    /// `DEFAULT`, one with tags imports those; `MANDATORY` always comes, and
    /// `:ALL` takes everything. Sorted and deduplicated.
    // Cost: O(s + v), s = exported subs of `module`, v = its exported symbols.
    pub(crate) fn module_exported_routine_names(
        &self,
        module: &str,
        import_tags: Option<&[String]>,
    ) -> Vec<String> {
        let admits = |tags: &dyn Fn(&str) -> bool| import_admits(import_tags, tags);
        let mut names: Vec<String> = Vec::new();
        // A package-less compunit's exports are recorded under its package,
        // `GLOBAL`; the module the load attributed them to still names them
        // (`module_owned_exports`), as `CompUnit::Handle.export-package` reads
        // them (#17558 plan A.2).
        let world = &self.module.world;
        for table in [&world.exported_subs, &world.module_owned_exports] {
            if let Some(subs) = table.read().get(module) {
                names.extend(
                    subs.iter()
                        .filter(|(_, tags)| admits(&|tag| tags.contains(tag)))
                        .map(|(name, _)| name.clone()),
                );
            }
        }
        if let Some(vars) = self.module.world.exported_vars.read().get(module) {
            names.extend(
                vars.iter()
                    .filter(|(_, tags)| admits(&|tag| tags.contains(tag)))
                    .filter_map(|(name, _)| name.strip_prefix('&'))
                    .filter(|name| !name.is_empty())
                    .map(str::to_string),
            );
        }
        names.sort();
        names.dedup();
        names
    }
}

/// Whether a `use` importing `import_tags` (`None`: every tag) imports an
/// export whose tags `tags` answers membership of: a `use` with no tags
/// imports `DEFAULT`, one with tags imports those, `MANDATORY` always
/// comes, and `:ALL` takes everything.
// Cost: O(i), i = the import's tags.
fn import_admits(import_tags: Option<&[String]>, tags: &dyn Fn(&str) -> bool) -> bool {
    match import_tags {
        None => true,
        Some(requested) if requested.iter().any(|tag| tag == "ALL") => true,
        Some([]) => tags("DEFAULT") || tags("MANDATORY"),
        Some(requested) => tags("MANDATORY") || requested.iter().any(|tag| tags(tag)),
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether `name`, a symbol `module` exports, names a type the load
    /// registered (a class, role, enum or subset), by itself or under the
    /// module's package.
    // Cost: O(1) expected: eight hash probes.
    fn names_type_of(&self, module: &str, name: &str) -> bool {
        let registry = self.registry();
        let registered = |name: &str| {
            registry.classes.contains_key(name)
                || registry.roles.contains_key(name)
                || registry.enum_types.contains_key(name)
                || registry.subsets.contains_key(name)
        };
        registered(name)
            || registered(
                crate::qualified::qualified(Symbol::intern(module), Symbol::intern(name)).as_str(),
            )
    }
}
