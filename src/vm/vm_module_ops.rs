//! Module ops: `use`/`import`/`need`/`no` and `use lib`/var-export.
use super::*;

impl Interpreter {
    pub(super) fn exec_use_module_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        tags_idx: Option<u32>,
        arg_count: u16,
        lexical_set_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        let module = crate::vm::vm_value_helpers::const_str(code, name_idx);
        // Pop the `use`-argument values pushed by the compiler (in source
        // order) and stash them for the module's `sub EXPORT`. Cleared by
        // `use_module_with_tags` even when the load takes a native/early-return
        // path, so they can never leak into a later `use`.
        if arg_count > 0 {
            let n = arg_count as usize;
            let split = self.stack.len().saturating_sub(n);
            let args: Vec<Value> = self.stack.split_off(split);
            self.module.pending_use_export_args = Some(args);
        } else {
            self.module.pending_use_export_args = None;
        }
        let tags: Vec<String> = tags_idx
            .and_then(|idx| code.constants.get(idx as usize))
            .and_then(|v| match v.view() {
                ValueView::Array(items, ..) => Some(
                    items
                        .iter()
                        .map(|v| v.to_string_value())
                        .collect::<Vec<String>>(),
                ),
                _ => None,
            })
            .unwrap_or_default();
        // `use experimental` is a pragma, not a module to load.
        if module == "experimental" {
            crate::runtime::experimental_pragma::enable(self.executing_source_file_sym(), &tags);
            return Ok(());
        }
        // ADR-0019 Phase F box F5 cutover: a module load can install classes
        // and subs, but each such installation already invalidates dispatch
        // caches at its OWN registration site (`exec_register_class_op`
        // bumps `Registry::method_generation` unconditionally on every real
        // change; `exec_register_sub_op` calls
        // `invalidate_method_dispatch_caches()`, including its unconditional
        // `fn_resolve_gen` bump, on every actual install). This USED to be
        // reinforced by a second, redundant `invalidate_method_dispatch_caches()`
        // call right here, after the module finished loading. Verified via the
        // `MUTSU_VM_STATS`-gated shadow check below across the full `t/` suite
        // (4049 checks, 164 generation bumps) and the roast whitelist (2479
        // checks, 89 bumps): every bump traces to a module that genuinely
        // installs a class (`use`/`need`), and no bump was ever needed for a
        // module with nothing to install. See the box's progress notes in
        // `docs/adr/0019-compiled-declarations-and-unified-method-dispatch.md`.
        let f5_gen_before = self.types.registry().method_generation;
        // ADR-8751 stage 1: a block-scoped `use` also binds what it imports
        // into its lexical import set, for the call sites the block encloses.
        let lexical_set = lexical_set_idx.map(|idx| code.const_sym(idx));
        // A run after the first of a `use` whose import only filled its set:
        // replay what it wrote instead of importing again (#13906).
        if let Some(id) = lexical_set
            && self.module.pending_use_export_args.is_none()
            && self.replay_lexical_import(id)
        {
            self.note_active_lexical_import_set(id);
            return Ok(());
        }
        let probe = lexical_set.map(|_| self.import_effect_probe());
        let outer = lexical_set.map(|id| self.begin_lexical_import_capture(id));
        // What the load throws is the `use`'s compile error
        // (`use_error_as_compile_time`) before any `CATCH` outside sees it.
        let loaded = self.with_catch_marker(|vm| {
            vm.with_use_attach_depth(|vm| vm.vm_use_module_with_tags(module, &tags))
        });
        if let (Some(id), Some(outer)) = (lexical_set, outer) {
            if loaded.is_ok() {
                self.finish_lexical_import_capture(id, outer);
                self.note_active_lexical_import_set(id);
                if let Some(probe) = probe {
                    self.record_lexical_import_replay(id, probe);
                }
            } else {
                self.module.lexical_import_capture = outer;
            }
        }
        if let Err(mut err) = loaded {
            // Every `use` loads at compile time in rakudo, so a module the
            // repository chain cannot find is a compile error of the `use`'s
            // unit: `===SORRY!=== Error while compiling`, pointing at its line.
            let missing = err.is_unsatisfied_dependency() && err.code().is_none();
            err = self.use_error_as_compile_time(err);
            if missing {
                err.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
                err.set_line(self.current_source_line().map(|line| line as usize));
            }
            return Err(self.module.in_place_use_error(module, err));
        }
        // Shadow-only: confirms the claim above holds; does not affect
        // dispatch (see `record_module_reg_gen_shadow_check`'s doc comment).
        {
            let f5_gen_after = self.types.registry().method_generation;
            crate::vm::vm_stats::record_module_reg_gen_shadow_check(
                f5_gen_after != f5_gen_before,
                || format!("use module={module}"),
            );
        }
        // A module load writes imported symbols into env by name; flag the env so
        // the next GetLocal barrier reconciles them into locals. (An eager
        // sync_locals_from_env here is unsafe: it can clobber a fresh in-place
        // cell mutation of a local that env does not yet reflect -- see the
        // cyclic-`:=`-bind regression in t/element-bind-cell.t. Only the
        // flag-deferred barrier pull, which runs once env is fresh, is correct.)
        Ok(())
    }

    /// `OpCode::GetImportedVar`: the module's own container of an exported
    /// `our` variable, as a block's import declaration binds it (ADR-8751).
    /// The raw container, not a `VarRef`: the binding needs no source name,
    /// whose by-name resolution can reach a same-named lexical of a caller.
    /// A variable the module does not export after all binds a fresh `Any`.
    // Cost: O(p): one exported-variable lookup, p = the noted names.
    pub(super) fn exec_get_imported_var_op(
        &mut self,
        code: &CompiledCode,
        module_idx: u32,
        name_idx: u32,
    ) {
        let module = crate::vm::vm_value_helpers::const_str(code, module_idx);
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        // The import noted that the env holds the slot's new value. The
        // declaration binds the slot now, and may take the env entry away: a
        // later drain would put what is left there over the variable.
        self.coherence
            .pending_rw_writeback_sources
            .retain(|source| source != name);
        let hook_value = crate::symbol::Symbol::lookup(name)
            .and_then(|sym| self.module.body_hook_values.remove(&sym));
        let value = hook_value
            .or_else(|| self.block_imported_var_value(module, name))
            // An exported type the module declared outside any package.
            .or_else(|| {
                if name.starts_with(['$', '@', '%', '&', '\\']) {
                    return None;
                }
                // The type's own name; else the module that is the type
                // (`unit role A::B::R is export` in `A/B/R.rakumod`) or one
                // it declares inside its package.
                let in_module = crate::qualified::qualified_text(module, name);
                [name, module, in_module.as_str()]
                    .into_iter()
                    .filter(|candidate| {
                        *candidate == name || candidate.rsplit("::").next() == Some(name)
                    })
                    .find(|candidate| self.has_type_or_package_kind(candidate))
                    .map(|candidate| Value::package(crate::symbol::Symbol::intern(candidate)))
            })
            .unwrap_or_else(|| Value::package(crate::symbol::wk::any()));
        self.stack.push(value);
    }

    /// `OpCode::GetHookExport`: the value a `sub EXPORT` hook returned for
    /// the literal key `name_idx`, as the `use` filling lexical import set
    /// `set_idx` stored it, for the block's binding of it (ADR-8751). A key
    /// the hook did not return binds a fresh `Any`.
    // Cost: O(1): two hashed lookups.
    pub(super) fn exec_get_hook_export_op(
        &mut self,
        code: &CompiledCode,
        set_idx: u32,
        name_idx: u32,
    ) {
        let set = code.const_sym(set_idx);
        let name = code.const_sym(name_idx);
        // As in `exec_get_imported_var_op`.
        self.coherence
            .pending_rw_writeback_sources
            .retain(|source| source != name.as_str());
        let value = self
            .module
            .lexical_import_hook_value(set, name)
            .unwrap_or_else(|| Value::package(crate::symbol::wk::any()));
        self.stack.push(value);
    }

    /// The qualified name of the package the bare `spelled` names in scope
    /// (`Note` declared inside `package P` is `P::Note`), when that package
    /// exports something under its qualified name and nothing is exported
    /// under `spelled` itself: a bound package value first, else the nearest
    /// enclosing package that holds `spelled`.
    // Cost: O(d * n), d = package nesting depth, n = length of the name.
    fn imported_package_in_scope(&self, spelled: &str) -> Option<String> {
        let world = &self.module.world;
        let exports_under = |name: &str| {
            world.exported_subs.read().contains_key(name)
                || world.exported_vars.read().contains_key(name)
        };
        if exports_under(spelled) {
            return None;
        }
        if let Some(value) = self.env().get(spelled)
            && let ValueView::Package(pkg) = value.view()
        {
            let qualified = pkg.resolve();
            if qualified != spelled && exports_under(&qualified) {
                return Some(qualified);
            }
        }
        let current = self.current_package();
        if crate::qualified::is_global_name(&current) {
            return None;
        }
        crate::qualified::package_ancestors(Symbol::intern(&current))
            .map(|pkg| crate::qualified::qualified_text(pkg, spelled).resolve())
            .find(|qualified| exports_under(qualified))
    }

    pub(super) fn exec_import_module_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        tags_idx: Option<u32>,
        names_only: bool,
    ) -> Result<(), RuntimeError> {
        // `import Foo` of a lexical `my module Foo` names that declaration,
        // stored under its own name (`Foo\0<decl_id>`, #17477).
        let spelled = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let lexical = self.env().get(spelled).and_then(|v| match v.view() {
            ValueView::Package(pkg) if pkg.with_str(|p| p.contains('\u{0}')) => Some(pkg.resolve()),
            _ => None,
        });
        // `import Note` of a class declared in the enclosing package names
        // that package's `P::Note`, which its exports are registered under
        // (#21786).
        let lexical = lexical.or_else(|| self.imported_package_in_scope(spelled));
        let module = lexical.as_deref().unwrap_or(spelled);
        // `import M <&f>`: positional arguments select nothing.
        let known = self.types.is_known_package(module)
            || crate::compile_shared::is_pseudo_package_name(module);
        if names_only && known {
            return Ok(());
        }
        let tags = tags_idx
            .and_then(|idx| code.constants.get(idx as usize))
            .and_then(|v| match v.view() {
                ValueView::Array(items, ..) => Some(
                    items
                        .iter()
                        .map(|v| v.to_string_value())
                        .collect::<Vec<String>>(),
                ),
                _ => None,
            })
            .unwrap_or_default();
        // ADR-0019 Phase F box F5 cutover: see `exec_use_module_op`'s comment.
        let f5_gen_before = self.types.registry().method_generation;
        match loan_env!(self, import_module(module, &tags)) {
            Ok(()) => {}
            // `import Foo` of a package this unit declared itself and that
            // exports nothing is a no-op, not an error (an unknown name stays one).
            Err(err) if err.message.starts_with("No exports found for module:") && known => {}
            Err(err) => return Err(err),
        }
        {
            let f5_gen_after = self.types.registry().method_generation;
            crate::vm::vm_stats::record_module_reg_gen_shadow_check(
                f5_gen_after != f5_gen_before,
                || format!("import module={module}"),
            );
        }
        // Slice F: write imported symbols through to the caller's local slots
        // (import_module recorded their names); keeps an imported `constant c`
        // coherent without the reverse pull. This op holds the outer `code`.
        if !self.module.module_load_in_progress() {
            self.apply_pending_rw_writeback(code);
        }
        // A module load writes imported symbols into env by name; flag the env so
        // the next GetLocal barrier reconciles them into locals. (An eager
        // sync_locals_from_env here is unsafe: it can clobber a fresh in-place
        // cell mutation of a local that env does not yet reflect -- see the
        // cyclic-`:=`-bind regression in t/element-bind-cell.t. Only the
        // flag-deferred barrier pull, which runs once env is fresh, is correct.)
        Ok(())
    }

    pub(super) fn exec_no_module_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Result<(), RuntimeError> {
        let module = crate::vm::vm_value_helpers::const_str(code, name_idx);
        // ADR-0019 Phase F box F5 cutover: see `exec_use_module_op`'s comment.
        let f5_gen_before = self.types.registry().method_generation;
        self.no_module(module)?;
        {
            let f5_gen_after = self.types.registry().method_generation;
            crate::vm::vm_stats::record_module_reg_gen_shadow_check(
                f5_gen_after != f5_gen_before,
                || format!("no module={module}"),
            );
        }
        // A module load writes imported symbols into env by name; flag the env so
        // the next GetLocal barrier reconciles them into locals. (An eager
        // sync_locals_from_env here is unsafe: it can clobber a fresh in-place
        // cell mutation of a local that env does not yet reflect -- see the
        // cyclic-`:=`-bind regression in t/element-bind-cell.t. Only the
        // flag-deferred barrier pull, which runs once env is fresh, is correct.)
        Ok(())
    }

    /// BEGIN-time preload emitted at the head of a unit for a module `use`d
    /// inside a nested block (see [`crate::opcode::OpCode::PreloadModule`]).
    ///
    /// Performs the load half of `use` only, so the packages the module installs
    /// are reachable from statements that run before the block is entered, while
    /// the lexical import stays at the `use`'s own position. A module that cannot
    /// be found refuses the unit if it is `required`. Other errors are
    /// discarded: the in-position `UseModule` reports them if reached.
    pub(super) fn exec_preload_module_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        required: bool,
    ) -> Result<(), RuntimeError> {
        let module = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        // The load runs inside a preload scope, which contains the
        // `GLOBAL::`-prefixed routine and proto aliases mutsu's sub hoisting
        // installs while a module body loads. Those are lexical to whoever asked
        // for the module, and until now they were contained by the import scope
        // of the very block holding the `use`. Hoisting the load out of that
        // block would otherwise leave an exported `proto sub head(|)` shadowing
        // the core listop for the whole file, where raku keeps the import lexical
        // to the block (`t/modules/import-export/use-in-do-block-is-scoped.t`).
        // The pop keeps every `::`-qualified definition the module owns, and the
        // classes it declares — which is the whole point of the preload — and the
        // in-position `use` re-aliases from those.
        self.push_preload_scope();
        let loaded = self.without_use_attach_depth(|vm| vm.preload_module(&module));
        self.pop_import_scope();
        if let Err(mut err) = loaded {
            if required && err.is_missing_module(&module) {
                if err.code().is_none() {
                    err.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
                }
                return Err(err);
            }
            self.module.note_failed_preload(&module, &err);
        }
        Ok(())
    }

    pub(super) fn exec_need_module_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Result<(), RuntimeError> {
        let module = crate::vm::vm_value_helpers::const_str(code, name_idx);
        // ADR-0019 Phase F box F5 cutover: see `exec_use_module_op`'s comment.
        let f5_gen_before = self.types.registry().method_generation;
        if let Err(mut err) = self.need_module(module) {
            // A module that cannot be found is a compile error of the unit.
            if err.is_unsatisfied_dependency() && err.code().is_none() {
                err.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
            }
            return Err(err);
        }
        {
            let f5_gen_after = self.types.registry().method_generation;
            crate::vm::vm_stats::record_module_reg_gen_shadow_check(
                f5_gen_after != f5_gen_before,
                || format!("need module={module}"),
            );
        }
        // A module load writes imported symbols into env by name; flag the env so
        // the next GetLocal barrier reconciles them into locals. (An eager
        // sync_locals_from_env here is unsafe: it can clobber a fresh in-place
        // cell mutation of a local that env does not yet reflect -- see the
        // cyclic-`:=`-bind regression in t/element-bind-cell.t. Only the
        // flag-deferred barrier pull, which runs once env is fresh, is correct.)
        Ok(())
    }

    pub(super) fn exec_use_lib_path_op(
        &mut self,
        _code: &CompiledCode,
    ) -> Result<(), RuntimeError> {
        let value = self.stack.pop().unwrap_or(Value::NIL);
        self.add_lib_paths(&value)
    }

    /// Register the repository specs `value` names, as `use lib VALUE` does.
    // Cost: O(p), p = repository specs added to the search path.
    pub(crate) fn add_lib_paths(&mut self, value: &Value) -> Result<(), RuntimeError> {
        // `use lib` takes a *list* of repository specs (`use lib <a b>`,
        // `use lib "a", "b"`, `use lib @paths`); each element is its own spec,
        // so never stringify the list as a whole.
        let specs: Vec<Value> = match value.view() {
            ValueView::Array(items, ..) => items.iter().cloned().collect(),
            ValueView::Seq(items) => items.iter().cloned().collect(),
            ValueView::Slip(items) => items.iter().cloned().collect(),
            _ => vec![value.clone()],
        };
        for spec in specs {
            // An undefined spec is the empty string `Str` makes of a type
            // object: `my $d; use lib $d` reads `$d` at BEGIN time, before it
            // holds anything, and fails as X::LibEmpty (#20016).
            let path = if crate::runtime::types::value_is_defined(&spec) {
                spec.to_string_value()
            } else {
                String::new()
            };
            self.add_one_lib_path(path)?;
        }
        Ok(())
    }

    /// Register `paths`, the folded paths of the program's top-level `use
    /// lib` its parse just reached, in `$*REPO` now (ADR-20414 A2), and note
    /// them for the unit's own run of the statement. Whether it did: only the
    /// program's parse registers one.
    // Cost: O(p), p = `paths`, plus each registration.
    pub(crate) fn apply_parse_time_use_lib(&mut self, paths: &[String]) -> bool {
        if !crate::runtime::compile_time_begin::is_program_parse() {
            return false;
        }
        // An empty spec fails the unit's own run of the statement
        // (X::LibEmpty), which this leaves to it.
        if paths.iter().any(String::is_empty) {
            return false;
        }
        // A spec naming a repository class the program defines is built by
        // calling that class's `new`, which the unit's own run does.
        if paths.iter().any(|path| UserRepoSpec::parse(path).is_some()) {
            return false;
        }
        for path in paths {
            let spec = self.absolute_lib_spec(Self::strip_file_repo_spec(path.clone()));
            self.register_lib_spec(spec.clone());
            self.module.parse_time_lib_specs.push_back(spec);
        }
        true
    }

    /// Register a single `use lib` repository spec.
    fn add_one_lib_path(&mut self, path: String) -> Result<(), RuntimeError> {
        if path.is_empty() {
            return Err(RuntimeError::new(
                "X::LibEmpty: Repository specification can not be an empty string.  Did you mean 'use lib \".\"' ?",
            ));
        }
        if self.types.user_repo_spec(&path).is_some() {
            return self.use_user_repo_spec(&path);
        }
        // Re-prepending the path that is already at the front of the chain
        // changes nothing, so skip it. That is what makes the BEGIN-time preload
        // prologue's replay of this unit's literal `use lib` specs invisible:
        // the prologue put the spec at the head so a hoisted load could resolve,
        // and this in-position `use lib` recognizes its own work instead of
        // doubling the entry and chaining `$*REPO` twice. A path merely present
        // deeper in the chain is still promoted — `use lib` outranks `-I` and
        // `MUTSULIB`.
        let path = self.absolute_lib_spec(Self::strip_file_repo_spec(path));
        // The program's parse registered this spec already, when it reached
        // the `use lib` (ADR-20414 A2): this is the unit's own run of it.
        if self.module.parse_time_lib_specs.front() == Some(&path) {
            self.module.parse_time_lib_specs.pop_front();
            return Ok(());
        }
        self.register_lib_spec(path);
        Ok(())
    }

    /// Put the absolute repository spec `path` at the front of the search
    /// chain and `$*REPO`, unless it is there already.
    // Cost: O(c), c = the chain's length.
    fn register_lib_spec(&mut self, path: String) {
        if self.lib_path_is_front(&path) {
            return;
        }
        // At the head: a `use lib` path takes precedence over `-I`, `MUTSULIB`
        // and the installed repositories.
        self.chain_repo_in_front(&path);
    }

    /// A relative `use lib` directory, made absolute against `$*CWD` as
    /// rakudo's `CompUnit::RepositoryRegistry.repository-for-spec` does
    /// (`use lib "lib"` puts `file#$*CWD/lib` on the chain). Left relative, the
    /// directory named both ways -- `-I /abs/lib` on the command line and `use
    /// lib 'lib'` in the test, the common distribution layout -- resolved one
    /// module file under two paths: a slang activation, which searches the
    /// command-line chain, and the unit itself loaded it twice, and the two
    /// loads overwrote each other's precompiled entry on every run (Qwiratry,
    /// #17690). A spec naming a repository kind (`inst#...`) and a path under
    /// a `chroot` are kept as written.
    // Cost: O(n), n = length of the path.
    pub(crate) fn absolute_lib_spec(&self, path: String) -> String {
        let pb = std::path::Path::new(&path);
        if path.contains('#') || pb.is_absolute() || self.io.chroot_root.is_some() {
            return path;
        }
        let joined = self.get_cwd_path().join(pb);
        // `./lib` and `lib/` name the directory `lib` does.
        let clean: std::path::PathBuf = joined
            .components()
            .filter(|c| !matches!(c, std::path::Component::CurDir))
            .collect();
        clean.to_string_lossy().into_owned()
    }

    /// `use lib "CLASS#opt(v)#PATH"`: build the repository as rakudo's
    /// `CompUnit::RepositoryRegistry.repository-for-spec` does,
    /// `CLASS.new(:prefix(PATH), |%options)`, and put it at the head of
    /// `$*REPO` as `use-repository` does (#21942).
    // Cost: as the repository's constructor.
    fn use_user_repo_spec(&mut self, spec: &str) -> Result<(), RuntimeError> {
        let repo = self.repo_registry_for_spec(spec)?;
        self.repo_registry_use_repository(repo)?;
        Ok(())
    }

    /// A `file#PATH` repository spec names the same CompUnit::Repository::FileSystem
    /// as the bare `PATH` (Rakudo's `-I`, `RAKULIB` and `use lib` all accept
    /// both, and `$*REPO.repo-chain.map(*.path-spec)` prints the prefixed form,
    /// which is how a test forwards its own include path to a child process).
    // Cost: O(1).
    pub fn strip_file_repo_spec(spec: String) -> String {
        match spec.strip_prefix("file#") {
            Some(path) if !path.is_empty() => path.to_string(),
            _ => spec,
        }
    }

    /// The repository specs a `RAKULIB` value names, in listed order. As in
    /// Rakudo the list is comma-separated (not colon-separated like
    /// `MUTSULIB`) and each entry is normalized by [`Interpreter::repo_spec`];
    /// an entry it rejects, and an empty one, is ignored.
    // Cost: O(n), n = length of the value.
    pub fn rakulib_specs(value: &str) -> Vec<String> {
        value
            .split(',')
            .map(str::trim)
            .filter(|spec| !spec.is_empty())
            .filter_map(Self::repo_spec)
            .collect()
    }

    /// One repository spec as `-I` and `RAKULIB` accept it: `inst#PATH`,
    /// `file#PATH` or a bare path stay as they are. A repository class spelled
    /// out (`CompUnit::Repository::Staging#name(site)#PATH`, which is what a
    /// staging repository's `path-spec` prints, and what zef and Pakku hand
    /// their test children on `-I` / `RAKULIB`) is an installation at `PATH`,
    /// since `Staging` is an `Installation` that only differs in how it
    /// deploys; it is normalized to `inst#PATH`. Any other `scheme#` prefix is
    /// `None`.
    // Cost: O(n), n = length of the spec.
    pub fn repo_spec(spec: &str) -> Option<String> {
        match spec.split_once('#') {
            None => Some(spec.to_string()),
            Some(("inst" | "file", _)) => Some(spec.to_string()),
            Some((
                "CompUnit::Repository::Installation" | "CompUnit::Repository::Staging",
                rest,
            )) => {
                // `CLASS#name(NAME)#PATH`: the path is the last segment.
                let path = rest.rsplit_once('#').map_or(rest, |(_, path)| path);
                (!path.is_empty()).then(|| format!("inst#{path}"))
            }
            Some(("CompUnit::Repository::FileSystem", rest)) => {
                let path = rest.rsplit_once('#').map_or(rest, |(_, path)| path);
                (!path.is_empty()).then(|| path.to_string())
            }
            Some(_) => None,
        }
    }

    pub(super) fn exec_register_var_export_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        tags_idx: Option<u32>,
        scalar: bool,
    ) -> Result<(), RuntimeError> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        let tags = tags_idx
            .and_then(|idx| code.constants.get(idx as usize))
            .and_then(|v| match v.view() {
                ValueView::Array(items, ..) => Some(
                    items
                        .iter()
                        .map(|v| v.to_string_value())
                        .collect::<Vec<String>>(),
                ),
                _ => None,
            })
            .unwrap_or_else(|| vec!["DEFAULT".to_string()]);
        if scalar {
            self.module
                .register_exported_scalar_name(self.current_package(), &name);
        }
        self.register_exported_var(self.current_package(), name, tags);
        Ok(())
    }

    /// `our @A = 0, 1, {...} ... *`: flag the raw lazy initializer as the
    /// array's list once, before it is duplicated for the local slot and the
    /// package store, so the two stores share one lazy list (#17035).
    ///
    /// A `Seq` initializer is taken the same way: the first of the two stores
    /// would consume it (#23081), so the elements move to a `Seq` that keeps
    /// them for both.
    // Cost: O(1) (one lazy-list clone); a Seq held elsewhere too costs its pull.
    pub(super) fn exec_share_lazy_array_init_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Result<(), RuntimeError> {
        if self.stack.last().is_some_and(Value::is_seq_value) {
            let sigil = crate::vm::vm_value_helpers::const_str(code, name_idx)
                .chars()
                .next();
            return self.keep_stack_top_seq_for_stores(sigil.unwrap_or('@'));
        }
        let Some(top) = self.stack.last().cloned() else {
            return Ok(());
        };
        if let ValueView::LazyList(list) = top.view()
            && !list.is_itemized()
            && !list.is_cached_no_sink()
            // Only a list the array keeps lazy becomes its tail; any other
            // is stored eagerly by the assignment itself (ADR-19760).
            && list.preserve_lazy_on_array_assign()
        {
            let flagged = self.lazy_array_value(
                &list,
                crate::vm::vm_value_helpers::const_str(code, name_idx),
            );
            if let Some(slot) = self.stack.last_mut() {
                *slot = flagged;
            }
        }
        Ok(())
    }

    /// `package EXPORT::<tag> { our &f = ...; our $v = ... }` -- the manual
    /// export-stash idiom (`Cro::Uri` re-exports `decode-percents` this way).
    /// The stash's `our` symbols ARE the module's export list for `<tag>`, so
    /// publish the just-stored value the same way an `OUR::{'&f'} := ...`
    /// binding in that stash is published.
    // Cost: O(m), m = modules on the load stack (the export mirrors in `register_exported_var`).
    pub(super) fn exec_publish_export_stash_var_op(&mut self, code: &CompiledCode, name_idx: u32) {
        let package = self.current_package();
        if Self::export_stash_tag(&package).is_none() {
            return;
        }
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        let (sigil, bare) = match name.as_bytes().first() {
            Some(b'$' | b'&' | b'@' | b'%') => (&name[..1], &name[1..]),
            _ => ("", name.as_str()),
        };
        // A nested name is rejected by `publish_our_pseudo_stash_symbol`.
        if bare.is_empty() {
            return;
        }
        let qualified = format!("{sigil}{package}::{bare}");
        let Some(value) = self
            .env()
            .get(&qualified)
            .cloned()
            .or_else(|| self.get_our_var(&qualified))
        else {
            return;
        };
        // `publish_our_pseudo_stash_symbol` takes the compiler's pseudo-var
        // spelling: a scalar sigil-less, every other sigil leading.
        let sigil = if sigil == "$" { "" } else { sigil };
        self.publish_our_pseudo_stash_symbol(&format!("{sigil}OUR::{bare}"), &value);
    }
}

/// A repository spec naming a repository class by its full name, with
/// options: `CompUnit::Repository::Lib#name(site)#/path` (rakudo's
/// `CompUnit::Repository::Spec`). The built-in short ids (`file`, `inst`) and
/// the built-in classes [`Interpreter::repo_spec`] maps are not one.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct UserRepoSpec {
    pub(crate) class: String,
    pub(crate) options: Vec<(String, String)>,
    pub(crate) path: String,
}

impl UserRepoSpec {
    // Cost: O(n), n = length of the spec.
    pub(crate) fn parse(spec: &str) -> Option<Self> {
        let (class, rest) = spec.split_once('#')?;
        if matches!(
            class,
            "file"
                | "inst"
                | "CompUnit::Repository::FileSystem"
                | "CompUnit::Repository::Installation"
                | "CompUnit::Repository::Staging"
        ) || class.is_empty()
            // A type name's characters only: a path (`/`, `.`) is not one;
            // whether the class exists is the caller's question.
            || !class
                .chars()
                .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | ':'))
        {
            return None;
        }
        let mut options = Vec::new();
        let mut rest = rest;
        // `NAME(VALUE)#` / `NAME<VALUE>#` / `NAME[VALUE]#` options before the path.
        while let Some((head, tail)) = rest.split_once('#') {
            let Some(open) = head.find(['(', '<', '[']) else {
                break;
            };
            let close = match head.as_bytes()[open] {
                b'(' => ')',
                b'<' => '>',
                _ => ']',
            };
            let (key, value) = head.split_at(open);
            let Some(value) = value[1..].strip_suffix(close) else {
                break;
            };
            if key.is_empty()
                || !key
                    .chars()
                    .all(|c| c.is_alphanumeric() || c == '_' || c == '-')
            {
                break;
            }
            options.push((key.to_string(), value.to_string()));
            rest = tail;
        }
        if rest.is_empty() {
            return None;
        }
        Some(Self {
            class: class.to_string(),
            options,
            path: rest.to_string(),
        })
    }
}

impl crate::runtime::type_state::TypeState {
    /// The [`UserRepoSpec`] `spec` spells, when its class is one the program
    /// knows.
    // Cost: O(n), n = length of the spec.
    pub(crate) fn user_repo_spec(&self, spec: &str) -> Option<UserRepoSpec> {
        UserRepoSpec::parse(spec).filter(|spec| self.has_class(&spec.class))
    }
}
