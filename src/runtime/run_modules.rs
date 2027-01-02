use super::*;
use crate::runtime::deferred_body_imports::NameOrigin;
use crate::value::ValueMap;

/// A resolved module: its source file, the dist JSON of the Installation
/// that holds it, and the distribution root of the FileSystem repository
/// that found it (`Interpreter::resolve_module_source`).
pub(crate) type ResolvedModule = (std::path::PathBuf, Option<String>, Option<std::path::PathBuf>);

impl Interpreter {
    /// Resolve a module name to a file path by searching `$*REPO`'s chain.
    /// Returns (source_path, optional_dist_json) where optional_dist_json is Some for
    /// modules found in a CompUnit::Repository::Installation (inst# paths).
    // Cost: O(l * e), l = links of `$*REPO`'s chain, e = extension/probe
    // candidates.
    pub(crate) fn resolve_module_path(
        &self,
        module: &str,
    ) -> Option<(std::path::PathBuf, Option<String>)> {
        self.resolve_module_source(module)
            .map(|(path, dist_json, _)| (path, dist_json))
    }

    /// [`Self::resolve_module_path`], with the distribution root of the
    /// FileSystem repository that found the file: its prefix (a bundled
    /// battery's is the distribution directory above its `lib/`). `None` for
    /// an Installation, whose dist JSON describes the distribution.
    // Cost: as `resolve_module_path`.
    pub(crate) fn resolve_module_source(&self, module: &str) -> Option<ResolvedModule> {
        // Walk `$*REPO`'s chain ONCE, from the head (ADR-20604). `use lib`,
        // `-I`, `MUTSULIB`, `RAKULIB`, the installed repositories and any link
        // the program bound itself share that single precedence chain, exactly
        // like Raku's. Resolving every Installation up front -- as this once
        // did -- inverted it, so an installed module shadowed an explicit `-I`
        // path, which is the one thing the flag exists to prevent. A user
        // link was asked through its own `need` before the load came here
        // (`consult_repo_chain`); this native walk passes over it.
        for link in self.repo_chain_links() {
            if let Some((path, dist_json)) = self.probe_repo_link(&link, module) {
                let prefix = match &link {
                    super::repo_chain::RepoLink::FileSystem(prefix) => {
                        Some(std::path::absolute(prefix).unwrap_or_else(|_| prefix.into()))
                    }
                    _ => None,
                };
                return Some((path, dist_json, prefix));
            }
        }
        let path = self.module.probe_bundled(module)?;
        // A battery is a source distribution whose `META6.json` sits one level
        // above the `lib/` it is searched under: it carries its declared
        // resources as an installed distribution would (BATTERIES.md).
        let root = path
            .ancestors()
            .find(|dir| dir.file_name().is_some_and(|n| n == "lib"))
            .and_then(Path::parent)
            .map(Path::to_path_buf);
        Some((path, None, root))
    }

    /// Whether the built-in `link` holds `module`: its source file and, for
    /// an Installation, the dist JSON it came from. `None` for a user link.
    // Cost: O(e) path probes, e = extension candidates; an Installation reads
    // its `dist/` directory.
    pub(super) fn probe_repo_link(
        &self,
        link: &super::repo_chain::RepoLink,
        module: &str,
    ) -> Option<(std::path::PathBuf, Option<String>)> {
        match link {
            super::repo_chain::RepoLink::FileSystem(prefix) => {
                let base_path = Path::new(prefix);
                let base_name = module.replace("::", "/");
                for ext in [".rakumod", ".pm6", ".pm"] {
                    let filename = format!("{}{}", base_name, ext);
                    for candidate in [
                        base_path.join(&filename),
                        base_path.join("lib").join(&filename),
                    ] {
                        if candidate.exists() {
                            return Some((candidate, None));
                        }
                    }
                }
                resolve_module_from_meta6(base_path, module).map(|p| (p, None))
            }
            super::repo_chain::RepoLink::Installation(prefix) => {
                self.resolve_in_inst_repo(prefix, module)
            }
            super::repo_chain::RepoLink::User(_) => None,
        }
    }



    /// Resolve `module` inside ONE installed repository (`inst#<prefix>`), whose
    /// sources live at `<prefix>/sources/<file_id>` and whose dist metadata lives
    /// in `<prefix>/dist/*.json`. Returns the source path plus the dist JSON it
    /// came from, or `None` when this repository cannot satisfy the request — in
    /// which case the caller moves on to the next link of the search chain.
    ///
    /// Several installed dists may provide the same short name (two JSON::Class
    /// dists exist on fez, by different authors), so every candidate *within this
    /// repository* is collected, filtered by the `use` statement's dist selectors
    /// (`:ver`/`:auth`/`:api`, in `pending_dist_selectors`), and the highest
    /// version wins. That candidate selection is per-repository and is unrelated
    /// to path precedence: it must not reach across repositories.
    fn resolve_in_inst_repo(
        &self,
        prefix: &str,
        module: &str,
    ) -> Option<(std::path::PathBuf, Option<String>)> {
        let prefix_path = Path::new(prefix);
        // The per-process index of this repository's dist metadata, shared
        // with the parser's import scan (#22601): only the dists that provide
        // `module` have their metadata read again, for the selectors.
        let index = mutsu_syntax::installed_repo_index::index_for(prefix_path);
        let mut candidates: Vec<(std::path::PathBuf, String)> = Vec::new();
        for provider in index.providers(module) {
            let source_path = prefix_path.join("sources").join(&provider.file_id);
            if !source_path.exists() {
                continue;
            }
            let Ok(json_str) = std::fs::read_to_string(&provider.meta_path) else {
                continue;
            };
            candidates.push((source_path, json_str));
        }
        if candidates.is_empty() {
            return None;
        }
        self.select_dist_candidate(candidates, &self.module.pending_dist_selectors)
            .map(|(source_path, json_str)| (source_path, Some(json_str)))
    }

    /// The metadata `json_str` describes. The modules of one dist load one
    /// after another, each handing in the same text, so the last one parsed is
    /// kept.
    // Cost: O(n), n = bytes of `json_str` (one comparison when it is the last
    // one parsed).
    fn installed_dist_meta(&mut self, json_str: String) -> Option<Value> {
        if let Some((text, meta)) = &self.module.last_dist_meta
            && *text == json_str
        {
            return Some(meta.clone());
        }
        let meta = self.parse_json_to_value(&json_str).ok()?;
        self.module.last_dist_meta = Some((json_str, meta.clone()));
        Some(meta)
    }

    /// Pick one installed dist among several that provide the requested module:
    /// filter by the `use` statement's dist selectors (`:auth` = exact match,
    /// `:ver`/`:api` = Version smartmatch, so `0.0.14+` means at-least), then
    /// take the highest version. Returns None when selectors exclude them all.
    fn select_dist_candidate(
        &self,
        candidates: Vec<(std::path::PathBuf, String)>,
        selectors: &[(String, String)],
    ) -> Option<(std::path::PathBuf, String)> {
        // A lone candidate that no selector can refuse wins whatever its
        // metadata says, so that is not parsed.
        if selectors.is_empty() && candidates.len() == 1 {
            return candidates.into_iter().next();
        }
        let mut best: Option<(std::path::PathBuf, String, Vec<crate::value::VersionPart>)> = None;
        for (path, json_str) in candidates {
            let meta: serde_json::Value = serde_json::from_str(&json_str).unwrap_or_default();
            let meta_str = |key: &str| -> String {
                match &meta[key] {
                    serde_json::Value::String(s) => s.clone(),
                    serde_json::Value::Number(n) => n.to_string(),
                    _ => String::new(),
                }
            };
            let mut matches = true;
            for (key, want) in selectors {
                let have = meta_str(key);
                match key.as_str() {
                    "auth" => {
                        if have != *want {
                            matches = false;
                        }
                    }
                    "ver" | "api" => {
                        // The dist JSON stores the version under "version"
                        // (zef/S22 meta), while the api is under "api".
                        let have = if key == "ver" {
                            meta_str("version")
                        } else {
                            have
                        };
                        let (want_parts, plus, minus) = Value::parse_version_string(want);
                        let (have_parts, _, _) = Value::parse_version_string(&have);
                        let have_val = Value::version(have_parts, false, false);
                        if !Self::version_smart_match(&have_val, &want_parts, plus, minus) {
                            matches = false;
                        }
                    }
                    _ => {}
                }
            }
            if !matches {
                continue;
            }
            let (ver_parts, _, _) = Value::parse_version_string(&meta_str("version"));
            let better = match &best {
                None => true,
                Some((_, _, best_parts)) => {
                    crate::runtime::version_cmp_parts(&ver_parts, best_parts)
                        == std::cmp::Ordering::Greater
                }
            };
            if better {
                best = Some((path, json_str, ver_parts));
            }
        }
        best.map(|(p, j, _)| (p, j))
    }

    /// The runtime's own module search paths -- the path specs of `$*REPO`'s
    /// built-in links -- which the parser follows with the bundled batteries
    /// (`set_parser_lib_paths_with_bundle`) only when a parse resolves a module.
    // Cost: O(c), c = links of `$*REPO`'s chain.
    pub(crate) fn parser_runtime_lib_paths(&self) -> Vec<String> {
        self.repo_chain_specs()
    }

    /// Give the parser this interpreter's module search paths before a parse:
    /// the runtime's chain, then the bundled batteries (the discovered bundle,
    /// expanded only when the parse resolves a module, or the pinned one).
    // Cost: O(c + b), c = links of `$*REPO`'s chain, b = pinned bundle paths.
    pub(crate) fn set_parser_lib_paths_for_parse(&self) {
        let mut paths = self.parser_runtime_lib_paths();
        if self.module.bundle_pinned {
            paths.extend(self.module.bundled_lib_paths().iter().cloned());
            crate::parser::set_parser_lib_paths(paths);
        } else {
            crate::parser::set_parser_lib_paths_with_bundle(paths);
        }
    }

    /// Default install directory for a well-known repository name
    /// ("site"/"home"/"vendor"/"perl"), mirroring the XDG pattern used by
    /// `precomp.rs::cache_dir()`. Returns `None` (no default available) rather
    /// than erroring when `$HOME`/`XDG_DATA_HOME` can't be determined; callers
    /// must not assume the directory exists yet.
    /// Resolve the bundled-battery module search paths (`<bundle>/<Dist>/lib`).
    /// The bundle base is `$MUTSU_BUNDLE_DIR` if set, else discovered relative to
    /// the running binary: `share/mutsu/modules` next to `bin/` (release tarball
    /// / container layout), `modules/` two levels up (a `target/<profile>/mutsu`
    /// dev build), or `modules/` beside the binary. Each dist's `lib/` directory
    /// that exists is returned; a missing bundle yields an empty list (the
    /// interpreter simply has no bundled batteries).
    /// The parser's module-scan search paths: the runtime's chain specs followed
    /// by the bundled-battery paths, in the same precedence order the runtime
    /// resolves modules. The parse-time scan must see bundled modules too — a
    /// battery like OO::Monitors registers its EXPORTHOW::DECLARE declarator
    /// keyword during the scan of `use OO::Monitors`.
    pub(crate) fn parser_scan_lib_paths(&self) -> Vec<String> {
        let mut paths = self.repo_chain_specs();
        paths.extend(self.module.bundled_lib_paths().iter().cloned());
        paths
    }


    /// Reads `XDG_DATA_HOME` / `HOME` through `%*ENV`, which a program may
    /// change (writes never reach the process environment, #11241). The XDG
    /// specification calls a relative path invalid and has it ignored, and so
    /// does Rakudo.
    pub(super) fn default_repo_dir(&self, kind: &str) -> Option<std::path::PathBuf> {
        let xdg = self
            .env_var_or_process("XDG_DATA_HOME")
            .map(std::path::PathBuf::from)
            .filter(|path| path.is_absolute());
        let base = if let Some(xdg) = xdg {
            xdg
        } else {
            let home = self.env_var_or_process("HOME")?;
            std::path::PathBuf::from(home).join(".local").join("share")
        };
        Some(base.join("mutsu").join("repo").join(kind))
    }

    /// Append the default "site" repository (see `default_repo_dir`) to the
    /// tail of `$*REPO`'s chain as an Installation link, so a plain `use ModuleName`
    /// finds modules installed there via
    /// `CompUnit::RepositoryRegistry.repository-for-name("site").install(...)`.
    /// Appended (not prepended) so explicit `-I`/`MUTSULIB`/project-local
    /// paths still win, matching real Raku's `-I` semantics of inserting in
    /// front of the default site/vendor/core chain. No-op if the directory
    /// can't be determined; the directory need not exist yet.
    pub fn add_default_site_repo(&mut self) {
        if let Some(dir) = self.default_repo_dir("site") {
            // Hang a CompUnit::Repository::Installation for the site repo off the
            // tail of $*REPO's chain, so `$*REPO.repo-chain` exposes it as an
            // Installation repository the way real Raku always does (real Raku's
            // chain contains several Installation repos; mutsu's default was a
            // FileSystem-only chain). zef's `list-installed`/`locate` grep the
            // chain for CompUnit::Repository::Installation entries -- without an
            // Installation repo present those commands reported nothing installed
            // even when the site repo held modules.
            let mut site_attrs = HashMap::new();
            site_attrs.insert("prefix".to_string(), Value::str(dir.display().to_string()));
            let site_repo = Value::make_instance(
                crate::sym!("CompUnit::Repository::Installation"),
                site_attrs,
            );
            self.append_repo_to_chain_tail(site_repo);

            // Rakudo's chain also holds the `core` Installation, whose
            // distribution is the one carrying the core modules; mutsu's is the
            // bundled Rakudo-Core battery (`bundled_core_distribution`, which
            // is built only when something asks for it).
            if crate::runtime::run_modules_bundled_repo::has_bundled_core_distribution()
                && let Some(core_dir) = self.default_repo_dir("core")
            {
                let mut core_attrs = HashMap::new();
                core_attrs.insert(
                    "prefix".to_string(),
                    Value::str(core_dir.display().to_string()),
                );
                let core_repo = Value::make_instance(
                    crate::sym!("CompUnit::Repository::Installation"),
                    core_attrs,
                );
                self.append_repo_to_chain_tail(core_repo);
            }
        }
        // The bundled batteries are the lowest-priority link, after the site
        // repository, exactly where `resolve_module_path` searches them.
        self.add_bundled_repos();
    }



    /// Parse a module source file, using the precompilation cache when available.
    /// Returns (stmts, was_precompiled).
    /// Whether a module with this source may be served from (and written to)
    /// the precompilation cache: precompilation is on, the module did not opt
    /// out with `no precompilation`, and no dependency forces it off.
    // Cost: O(n), n = source bytes (the two directive scans).
    pub(super) fn module_precomp_eligible(&self, code: &str) -> bool {
        self.module.precomp_enabled
            && !crate::parser::source_has_no_precompilation(code)
            && !self.dependency_disables_precomp(code)
    }

    pub(super) fn parse_module_source(
        &mut self,
        module: &str,
        source_path: &Path,
    ) -> Result<(Vec<crate::ast::Stmt>, bool), RuntimeError> {
        self.parse_module_source_in(module, source_path, None)
            .map(|(stmts, precompiled, _, _)| (stmts, precompiled))
    }

    /// Replay the parser state a module's parse left behind (see
    /// `precomp::ParseEffects`), for a load that skips the parse.
    // Cost: O(e), e = size of the effects.
    pub(super) fn replay_parse_effects(&mut self, effects: &crate::precomp::ParseEffects) {
        crate::parser::set_current_language_version(&effects.language_version);
        crate::parser::replay_cached_type_names(
            &effects.type_names,
            &effects.enum_type_names,
            &effects.enum_value_names,
        );
        crate::parser::decl_doc::set_unit_docs(effects.decl_docs.clone());
        // The parse's warnings are not replayed: as in rakudo, a module's
        // compile-time worries are reported once, by the compile that
        // produced the cache (#22945).
    }

    /// [`Self::parse_module_source`] for a module load that claimed `unit`
    /// (ADR-11756 §2.3): the parse mints its declaration ids and anonymous
    /// type names from the load's content-addressed session, and only the
    /// first load of the file in the process reads or writes the cache.
    pub(super) fn parse_module_source_in(
        &mut self,
        module: &str,
        source_path: &Path,
        unit: Option<&super::module_bytecode::ModuleUnit>,
    ) -> Result<(Vec<crate::ast::Stmt>, bool, crate::precomp::ParseEffects, bool), RuntimeError>
    {
        // Raku code sees this file as `"path (Module)"` (#19244).
        crate::module_display_files::note(&source_path.to_string_lossy(), module);
        // Read source first so we can honor precompilation directives before cache lookup.
        let code = crate::bundle_paths::read_source(source_path).map_err(|err| {
            RuntimeError::new(format!("Failed to read module {}: {}", module, err))
        })?;

        // A cache hit skips the parse, which is where a unit's mention of a
        // deferral builtin is noted (`parser::parse_program`); note it here.
        crate::opcode::note_dispatcher_mention(&code);
        crate::parser::static_outer_latch::note_mention(&code);
        crate::parser::succeed_latch::note_mention(&code);
        // A built-in core module has no file to key a cache entry by.
        let precomp_eligible = !crate::bundle_paths::is_builtin(source_path)
            && self.module_precomp_eligible(&code)
            && unit.is_none_or(super::module_bytecode::ModuleUnit::may_use_cache);
        let parse_session = unit.map(super::module_bytecode::ModuleUnit::parse_session);

        // Try loading from precompilation cache when eligible. A hit skips the
        // parse, so the parser state the parse would have left behind must be
        // replayed from the entry — otherwise the module's mainline runs under
        // the *importer's* language revision. See `precomp::ParseEffects`.
        if precomp_eligible
            && let Some(unit) = crate::precomp::load_cached_unit(source_path, Some(&code))
            // A load that claimed a unit needs the AST its own session mints:
            // an entry another kind of load parsed (a `require`, a
            // `CompUnit::Repository` load) carries counter ids, and the
            // compile of it would be cached with them. Re-parse instead.
            && (parse_session.is_none() || unit.effects.parse_session == parse_session)
        {
            self.replay_parse_effects(&unit.effects);
            let mut stmts = unit.stmts;
            // The cached tree holds a module `BEGIN` that ran at its parse
            // with an effect it cannot record as written: this load runs it
            // again (ADR-21056 A2).
            super::module_begin_effects::settle_begins_ran_at_parse(&mut stmts);
            return Ok((stmts, true, unit.effects, false));
        }

        let preprocessed = crate::runtime::run_roast_preprocess::maybe_preprocess_roast_directives(&code);
        self.set_parser_lib_paths_for_parse();
        crate::parser::set_parser_program_path(self.io.program_path.clone());
        // `$?FILE` inside a module is the module's own file, not the script's.
        // Module parses nest (this module's `use` triggers another load), so
        // the previous value is restored rather than cleared.
        let saved_source_file =
            crate::parser::set_parser_source_file(Some(source_path.to_string_lossy().to_string()));
        let saved_module_unit = crate::parser::set_parser_module_unit(true);
        let parse = || parse_dispatch::parse_compilation_unit_of(&preprocessed);
        // The module's own `use`s load as its parser reaches them (ADR-17558),
        // with the module as their importing compunit, as when they load in
        // its prologue: what they publish (#7797) is the module's to see.
        let own_unit = self.io.unit_of_source(Some(&source_path.to_string_lossy()));
        self.module
            .module_loading_unit_stack
            .push((own_unit, self.routine_stack_len()));
        // The module's own parse retains its source-syntax tree for `$*CU`
        // (ADR-17558 §7.23) when the innermost unit guard is this module's
        // source; a `require` or repository load without one retains nothing.
        let unit_parse = crate::unit_source_text::UnitParseGuard::enter_module(&code);
        let importer_scopes = crate::parser::set_aside_unit_scopes();
        let (result, parse_effects) = crate::compile_time_loader::with_parse_effects(|| {
            self.parse_module_with_loader(|| match unit {
                Some(unit) => crate::anon_names::with_content_unit(unit.parse_session(), parse),
                None => parse(),
            })
        });
        drop(unit_parse);
        self.module.module_loading_unit_stack.pop();
        crate::parser::set_parser_module_unit(saved_module_unit);
        crate::parser::set_parser_source_file(saved_source_file);
        crate::parser::clear_parser_lib_paths();
        // Capture exactly what a later cache hit will have to replay, before
        // anything downstream can disturb it. `take_parse_warnings()` tags
        // each warning with its origin file (see `parser::add_parse_warning`)
        // for the deduplicated emission below; warnings are not cached (a hit
        // is silent, #22945).
        let tagged_warnings = crate::parser::take_parse_warnings();
        let (type_names, enum_type_names, enum_value_names) = crate::parser::cached_type_names();
        // The type names join the importer's, as a cache hit replays them.
        crate::parser::put_back_unit_scopes(importer_scopes);
        crate::parser::replay_cached_type_names(
            &type_names,
            &enum_type_names,
            &enum_value_names,
        );
        // The declarator docs stay published for the caller (the module's
        // `$=pod` is established from them) and are cached for a later hit.
        let decl_docs = crate::parser::decl_doc::take_unit_docs();
        crate::parser::decl_doc::set_unit_docs(decl_docs.clone());
        let effects = crate::precomp::ParseEffects {
            language_version: crate::parser::current_language_version(),
            type_names,
            enum_type_names,
            enum_value_names,
            decl_docs,
            layout: crate::parser::unit_layout::known(&preprocessed),
            parse_session,
        };
        self.emit_parse_warnings(tagged_warnings);
        // `unit class`/`unit role`/`unit grammar` bodies are already merged at
        // parse time by the statement-list unit-capture (see
        // `parser::stmt::stmtlist`), so no post-parse surgery is needed here.
        let mut stmts = result.map(|(stmts, _)| stmts).map_err(|mut err| {
            err.message = format!("Failed to parse module '{}': {}", module, err.message).into();
            // The parser's line/column above are relative to THIS module's own
            // source (`preprocessed`), not the entry-point script that
            // transitively `use`d it. Attach the module's own file and source
            // so the CLI renders "at <module file>:<line>" with the correct
            // snippet instead of misattributing the failure to the
            // entry-point's file (see error_render::render_error).
            name_the_module_file(&err, &source_path.to_string_lossy());
            err.set_source_file_text(
                source_path.to_string_lossy().to_string(),
                preprocessed.to_string(),
            );
            err
        })?;
        let code = crate::runtime::source_code_text::CodeText::from_source(&preprocessed);
        // A module can now load before the program's own preludes register
        // (its `use` loads at parse time, ADR-17558), so it brings the
        // `Rational` role it composes itself, as it brings every other one.
        crate::runtime::run_prelude::inject_prelude_roles(&code, &mut stmts);
        crate::runtime::run_prelude::inject_iosocket_prelude(&code, &mut stmts);
        crate::runtime::run_prelude::inject_repository_spec_prelude(&code, &mut stmts);
        crate::runtime::run_prelude::inject_distribution_locally_prelude(&code, &mut stmts);
        crate::runtime::run_prelude_repository_role::inject_repository_role_prelude(&code, &mut stmts);
        crate::runtime::run_prelude::inject_trait_mod_does_prelude(&code, &mut stmts);
        crate::runtime::run_prelude::inject_trait_mod_of_prelude(&code, &mut stmts);
        crate::runtime::run_prelude::inject_trait_mod_is_default_prelude(&code, &mut stmts);
        crate::runtime::run_prelude_trait_export::inject_trait_mod_is_export_prelude(&code, &mut stmts);
        crate::runtime::run_prelude::inject_metamodel_role_prelude(&code, &mut stmts);
        crate::runtime::run_prelude::inject_enumeration_prelude(&code, &mut stmts);
        crate::runtime::run_prelude_iterator::inject_iterator_role_prelude(&code, &mut stmts);
        crate::runtime::run_prelude_array_typed::inject_array_typed_role_prelude(&code, &mut stmts);
        crate::runtime::run_prelude_hash_ordered::inject_hash_ordered_prelude(&code, &mut stmts);
        crate::runtime::run_prelude::inject_x_wrapper_prelude(&code, &mut stmts);
        crate::runtime::run_prelude_tappable::inject_tappable_prelude(&code, &mut stmts);
        crate::runtime::run_prelude_scheduler::inject_scheduler_prelude(&code, &mut stmts);
        crate::runtime::run_prelude_awaitable_handle::inject_awaitable_handle_prelude(&code, &mut stmts);
        crate::runtime::run_prelude_awaiter::inject_awaiter_prelude(&code, &mut stmts);
        crate::runtime::run_prelude_x_comp::inject_x_comp_prelude(&code, &mut stmts);
        crate::runtime::run_prelude_precomp::inject_precomp_api_prelude(&code, &mut stmts);
        crate::runtime::run_prelude_formatter::inject_formatter_syntax_prelude(&code, &mut stmts);
        crate::runtime::run_prelude_deparse::inject_deparse_prelude(&code, &mut stmts);
        self.declare_unit_data(&preprocessed, &mut stmts);
        crate::runtime::run_prelude_pod_data::inject_hashray_prelude(&code, &mut stmts);
        crate::runtime::run_prelude_reducers::inject_reducers_prelude(&code, &mut stmts);
        crate::runtime::nqp_descriptor::inject_container_descriptor_prelude(&code, &mut stmts);

        // A compile whose parse had an effect a cache hit would skip (a
        // declarator slang action, a package composed at parse time) is not
        // cached (ADR-19959 §2.6).
        let precomp_eligible = precomp_eligible && !parse_effects;
        // Save to precompilation cache when the module is eligible.
        if precomp_eligible {
            crate::precomp::save_cached_unit(source_path, &stmts, &effects);
        }
        // A module `BEGIN` that ran at the parse with an effect the cache
        // cannot record compiles as its replay here, which no bytecode entry
        // may keep: a later load compiles the cached tree, which runs the
        // `BEGIN` again, and caches that (ADR-21056 A2).
        let ran_replay_unsafe = super::module_begin_effects::settle_begins_ran_at_parse(&mut stmts);

        Ok((stmts, precomp_eligible, effects, parse_effects || ran_replay_unsafe))
    }


    /// For a module loaded from an inst# installation repo, find the distribution JSON
    /// and build a distribution Value. Returns None if the module is not from an inst# repo.
    fn detect_inst_distribution(&self, module: &str) -> Option<Value> {
        for base in self.repo_chain_specs().iter() {
            // Skip plain directories rather than giving up on the whole search:
            // `-I` paths normally sit in front of the site repository, so bailing
            // out at the first non-`inst#` entry meant this never looked at the
            // installed repositories at all.
            let Some(prefix) = base.strip_prefix("inst#") else {
                continue;
            };
            let prefix_path = Path::new(prefix);
            let dist_dir = prefix_path.join("dist");
            if !dist_dir.is_dir() {
                continue;
            }
            let Ok(entries) = std::fs::read_dir(&dist_dir) else {
                continue;
            };
            for entry in entries.flatten() {
                let path = entry.path();
                if path.extension().and_then(|e| e.to_str()) != Some("json") {
                    continue;
                }
                let Ok(json_str) = std::fs::read_to_string(&path) else {
                    continue;
                };
                let Ok(meta_val) = self.parse_json_to_value(&json_str) else {
                    continue;
                };
                if let Some(provides) = meta_val.hash_get_str("provides")
                    && provides.hash_get_str(module).is_some()
                {
                    return Some(build_inst_distribution(prefix, &meta_val));
                }
            }
        }
        None
    }


    /// Load and run a module, recording which [`super::end_order`] class the
    /// ENDs its body registers belong to.
    ///
    /// A plain `use` is compile-time in rakudo, so the module's ENDs are
    /// installed before any of the loading compunit's own and the exit-time
    /// LIFO order then puts the script's first — that is `MODULE`. A `use`
    /// reached from an `EVAL` is *not* compile-time: rakudo installs it when
    /// the EVAL runs, i.e. after everything the main compunit declared, so it
    /// stays in the `RUNTIME` class and its ENDs run *before* the script's.
    /// (`File::Temp`'s test suite depends on exactly this: it EVALs
    /// `use File::Temp` so that the module's unlink-at-END runs before the
    /// file's own END inspects the files.)
    ///
    /// It is a stack rather than a flag because a module may `use` another one;
    /// a nested load inherits its loader's class, since a module reached from
    /// an EVAL'd `use` is just as runtime-installed as the outer one.
    pub(super) fn load_module(&mut self, module: &str) -> Result<(), RuntimeError> {
        let order = match self.control.module_load_order.last() {
            Some(&inherited) => inherited,
            None if self.env.get("__mutsu_in_eval").is_some() => super::end_order::RUNTIME,
            None => super::end_order::MODULE,
        };
        // A main-unit `use` the parse left to run time installs its ENDs at
        // the position the parse reserved for it (#18183).
        let reservation = if self.control.module_load_order.is_empty() {
            self.control
                .reserved_module_end_slots
                .remove(module)
                .map(|seq| (seq, 0))
        } else {
            None
        };
        let saved_reservation = match reservation {
            Some(r) => self.control.module_end_reservation.replace(r),
            None => self.control.module_end_reservation,
        };
        self.control.module_load_order.push(order);
        let result = self.load_module_inner(module, None);
        self.settle_infix_decls();
        self.control.module_load_order.pop();
        self.control.module_end_reservation = saved_reservation;
        result.map(|_precompiled| ())
    }

    /// Whether what the loaded `module` registered is still there: a routine
    /// under its package, the package itself, or a package-scope type its body
    /// published under another name (`require` reloads a module whose
    /// routines an import scope's pop dropped). A file that declares only
    /// types named apart from it (`class Thing` in `ReqDecl.rakumod`, Red's
    /// `model Zub` in `TestRed.pm6`) is still loaded while those types are
    /// known: running its body again re-applied every declaration's traits.
    // Cost: O(f + p), f = registered routines (a prefix scan, stopping at the
    // first hit), p = names any module published.
    pub(super) fn module_still_registered(&self, module: &str) -> bool {
        let prefix = format!("{module}::");
        self.types.is_known_package(module)
            || self
                .types.routines()
                .functions
                .keys_including_pending()
                .any(|k| k.as_str().starts_with(&prefix))
            || Symbol::lookup(module).is_some_and(|module| {
                self.module
                    .world
                    .module_visibility
                    .read()
                    .module_name_providers
                    .iter()
                    .any(|(name, provider)| {
                        *provider == module && self.types.is_known_package(name.as_str())
                    })
            })
    }

    /// Load `module` from an already-resolved `source_path` as its own
    /// compilation unit, without importing its exports into the caller.
    /// Returns whether the source came from the precompilation cache.
    ///
    /// This is what `CompUnit::Repository::*.need` does: the repository has
    /// picked the file itself (a `FileSystem` repo looks under its own
    /// prefix, an `Installation` repo under `sources/`), but the compunit
    /// must still run through the same machinery as a `use`d module --
    /// `?FILE`, `current_unit`, the module's own import scope. Running the
    /// parsed statements directly in the caller's scope instead attributed
    /// the module's routines to the caller's file and, when the caller was
    /// a routine with its own `use`, lost the module's imported subs once
    /// that routine returned (#10232).
    pub(crate) fn load_module_from_path(
        &mut self,
        module: &str,
        source_path: std::path::PathBuf,
    ) -> Result<bool, RuntimeError> {
        self.load_module_from_repo(module, source_path, None)
    }

    /// [`Self::load_module_from_path`] for a file a FileSystem repository
    /// rooted at `repo_root` found: the module belongs to that repository's
    /// distribution (#20658).
    pub(crate) fn load_module_from_repo(
        &mut self,
        module: &str,
        source_path: std::path::PathBuf,
        repo_root: Option<std::path::PathBuf>,
    ) -> Result<bool, RuntimeError> {
        // `need` of a unit a `use` (or an earlier `need`) already loaded
        // hands back the same compunit: running its body again redeclares
        // its routines (#14539, CompUnit::Util `load('NativeCall')`).
        // Another thread loading the same module finishes first (ADR-17216).
        let _claim = self.claim_module_load(module);
        if self.module.world.loaded_modules.read().contains(module)
            && (super::second_unit::is_second_unit_name(module)
                || self.module_still_registered(module))
        {
            return Ok(false);
        }
        let order = self
            .control
            .module_load_order
            .last()
            .copied()
            .unwrap_or(super::end_order::RUNTIME);
        self.control.module_load_order.push(order);
        // Like the `need` statement: the module's `is export` routines are
        // registered, so its `EXPORT::<tag>` stashes are populated
        // (`CompUnit::Handle.export-package`, #11002), but nothing is
        // imported into the caller's scope.
        let saved_suppress = std::mem::replace(&mut self.module.suppress_exports, false);
        let saved_no_import = std::mem::replace(&mut self.module.loading_without_import, true);
        let func_keys_before: HashSet<Symbol> = self.types.routines().functions.keys_materialized().copied().collect();
        let proto_keys_before = std::sync::Arc::clone(&self.types.routines().proto_functions);
        self.module.repository_need = true;
        // What the unit exports is recorded as its own, as for a `use`.
        self.module.module_load_stack.push(module.to_string());
        let result = self.load_module_inner(module, Some((source_path, None, repo_root)));
        self.module.module_load_stack.pop();
        self.module.repository_need = false;
        self.settle_infix_decls();
        self.module.suppress_exports = saved_suppress;
        self.module.loading_without_import = saved_no_import;
        if result.is_ok() {
            // Same bookkeeping as `use_module_with_tags_inner`: the routines the
            // module's own body registered (its definitions and what its nested
            // `use`s imported into its package) belong to the module, which stays
            // loaded. Without recording them, a registry restore on leaving the
            // block the load ran in (`CompUnit::Repository::FileSystem.need`
            // inside a bare block) dropped e.g. `Gen::helper`, and a later call
            // into the module died with "Unknown function".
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
        }
        self.control.module_load_order.pop();
        result
    }

    fn load_module_inner(
        &mut self,
        module: &str,
        resolved: Option<ResolvedModule>,
    ) -> Result<bool, RuntimeError> {
        // Whoever's `use`/`need` triggered this load, so newly-declared
        // classes/roles can also be made resolvable bare from the
        // *importer's* own scope (see `new_types` below), not just from the
        // declaring module's own package chain.
        //
        // NOT `current_package()`: a file-top-level `use` runs before its
        // own `unit class`/`unit module` body registration sets
        // `current_package` to that unit's name (`run_class_body` only does
        // that once the class is being *registered*, and `use` is hoisted
        // ahead of that) — so `current_package()` here is always whatever
        // the *outer* enclosing load left it as (typically "GLOBAL"), not
        // the file that's actually doing the importing.
        // `unit_module_loading_stack` is exactly the right signal instead:
        // it holds the `unit module`/`unit class`/`unit package` name of
        // whichever load is currently in progress, pushed right before that
        // load's own body runs (below) — so a *nested* `use` reached from
        // inside that body sees its own unit name on top, precisely because
        // it has not been popped yet.
        let importer_package = self.import_target_package_for_load();
        // #7797: which COMPUNIT (not package) is doing the importing, captured
        // before anything below switches `?FILE`/`current_unit` to this
        // load's own module. See `Interpreter::executing_unit_sym_for_module_load`
        // for why plain `executing_unit_sym` alone is not enough here.
        let importer_unit = self.executing_unit_sym_for_module_load();
        let repository_need = std::mem::take(&mut self.module.repository_need);
        // Snapshot the `use` args (set by `exec_use_module_op`) before running
        // the module body: a transitive `use` inside the body would otherwise
        // overwrite the field. Handed to the module's `sub EXPORT`, if any.
        let export_args = self.module.pending_use_export_args.take();
        let (source_path, inst_dist_json, repo_root) = match resolved {
            Some(found) => found,
            None => self
                .resolve_module_source(module)
                .ok_or_else(|| self.module_not_found(module))?,
        };
        crate::runtime::bump_unit_scope_epoch();
        crate::runtime::cow_table_mut(&mut self.module.world.module_source_packages.write_guard())
            .insert(
                crate::symbol::Symbol::intern(&source_path.to_string_lossy()),
                crate::symbol::Symbol::intern(module),
            );
        // Raku code sees this file as `"path (Module)"` (#19244); a load from
        // the bytecode cache never reaches `parse_module_source_in`.
        crate::module_display_files::note(&source_path.to_string_lossy(), module);
        // Detect distribution context for $?DISTRIBUTION.
        // For installed modules (inst# paths), use the dist JSON directly.
        // Otherwise fall back to META6.json detection.
        let saved_distribution = self.module.current_distribution.clone();
        let saved_distribution_floor = self.module.current_distribution_frame_floor;
        // Prefer the dist JSON of the distribution resolve_module_path actually
        // selected (selectors / highest-version pick): a by-name rescan could
        // land on a DIFFERENT dist that also provides this short name. The
        // source lives at <prefix>/sources/<id>, so prefix is two levels up.
        let inst_dist = inst_dist_json
            .and_then(|json_str| {
                let prefix = source_path.parent()?.parent()?;
                let meta_val = self.installed_dist_meta(json_str)?;
                Some(build_inst_distribution(
                    &prefix.to_string_lossy(),
                    &meta_val,
                ))
            })
            .or_else(|| self.detect_inst_distribution(module));
        // Classes/roles this module declares belong to its distribution too, so a
        // later OTF compile of one of their methods can resolve `$?DISTRIBUTION`
        // (e.g. a role method reads `$?DISTRIBUTION.meta` — zef's `Pluggable`).
        // The same set is what the module's imported type aliases are recorded
        // against (`package_type_aliases`), so snapshot the pre-load names
        // unconditionally.
        // A file the repository loaded belongs to the distribution that
        // repository describes (#20658): the one rooted at its prefix, never a
        // `META6.json` found by walking up from the file. A file loaded by
        // path, with no repository, belongs to the one its directory roots.
        let module_dist = inst_dist.or_else(|| {
            let root = repo_root.or_else(|| {
                source_path
                    .parent()
                    .map(|dir| std::path::absolute(dir).unwrap_or_else(|_| dir.to_path_buf()))
            })?;
            Some(crate::runtime::run_dist_synth::distribution_at_repo_root(&root))
        });
        if let Some(dist) = &module_dist {
            crate::runtime::cow_table_mut(&mut self.module.world.source_distributions.write_guard())
                .insert(source_path.to_string_lossy().to_string(), dist.clone());
        }
        // Copies of the type tables (reference-count bumps), not of their
        // ~1,000 names: `ClassTable::keys_added_since` diffs against them.
        let (before_class_names, before_role_names) = (
            self.types.registry().classes.clone(),
            self.types.registry().roles.clone(),
        );
        // Lexical (`Name\0<decl-id>`) enum keys present before the load: an
        // enum in a module's `my package` is reached from the module's own
        // routines through its unit's lexical types (`record_unit_lexical_types`).
        let before_lexical_enums: std::collections::HashSet<String> = self
            .types.registry()
            .enum_types
            .keys()
            .filter(|k| k.contains('\u{0}'))
            .cloned()
            .collect();
        if let Some(dist) = &module_dist {
            self.module.current_distribution = Some(dist.clone());
            // Everything this module's own mainline runs from here on sits at or
            // above this frame height; frames below belong to whoever triggered
            // the load (see `build_resources_for_package`).
            self.module.current_distribution_frame_floor = self.routine_stack_len();
            // Record the distribution for the module's package name
            // so OTF compilation can resolve $?DISTRIBUTION later.
            crate::runtime::cow_table_mut(
                &mut self.module.world.package_distributions.write_guard(),
            )
            .insert(module.to_string(), dist.clone());
        }
        // Save and restore the language version around module loading.
        // Each module may set its own `use v6.*` which should not leak
        // into the caller's language version.
        let saved_language_version = crate::parser::current_language_version();
        // ADR-0106 Slice 0: everything compiled for this module -- its mainline,
        // its routine bodies (the parser already compiles some of them), the
        // shared-body capture compile below -- belongs to the module's own
        // file, not to the script that `use`d it. Entered before the parse, so
        // a chunk built while parsing is stamped with the module too: a body
        // stamped with the importer kept that stamp for good, and the module's
        // own calls then saw the importer's `sub EXPORT` overrides. Restored
        // when this load returns, including on the `?` paths below.
        let _unit_file = crate::unit_source_file::UnitSourceFileGuard::enter(Some(
            crate::symbol::Symbol::intern(&source_path.to_string_lossy()),
        ));
        // A second unit runs a tree of its own (`second_unit`): no cache.
        let mut module_unit = if super::second_unit::is_second_unit_name(module) {
            None
        } else {
            super::module_bytecode::ModuleUnit::claim(self, &source_path)
        };
        // ADR-12026 §2.1: a precompilation entry for this exact source carries
        // the parse effects, the load facts and the AST its compile saw, so a
        // load that finds one parses nothing and reads no AST cache.
        let entry = module_unit
            .as_mut()
            .and_then(super::module_bytecode::ModuleUnit::take_entry);
        let source_text = match &module_unit {
            Some(unit) => unit.source.clone(),
            None => crate::bundle_paths::read_source(&source_path).map_err(|err| {
                RuntimeError::new(format!("Failed to read module {}: {}", module, err))
            })?,
        };
        // ADR-17640 §2.2: a cacheable load reuses the rule plans stored with
        // this source, or stores them once its mainline has run.
        let rule_plans = module_unit
            .as_ref()
            .and_then(|_| self.types.begin_rule_plans(&source_path, &source_text));
        // `$*CU` while this module compiles (`unit_source_text`).
        let _unit_text = crate::unit_source_text::UnitSourceTextGuard::enter(&source_text);
        crate::unit_source_text::mark_module_unit();
        let path_text = source_path.to_string_lossy().into_owned();
        let mut parse_loaded_env: Vec<(Symbol, Value)> = Vec::new();
        let (mut module_ast, facts, effects, precompiled) = match &entry {
            Some(entry) => {
                // A hit skips the parse, which is where a unit's mention of a
                // deferral builtin is noted (`parser::parse_program`).
                crate::opcode::note_dispatcher_mention(&source_text);
                crate::parser::static_outer_latch::note_mention(&source_text);
                crate::parser::succeed_latch::note_mention(&source_text);
                // The tree the compile retained builds this unit's `$*CU`,
                // as the parse's own tree would have (#17558 plan B.5).
                if let Some(tree) = &entry.cu_tree {
                    crate::unit_source_text::publish_encoded_unit(
                        &source_text,
                        std::rc::Rc::from(tree.as_slice()),
                    );
                }
                self.replay_parse_effects(&entry.effects);
                let ast = super::module_load_facts::ModuleAst::encoded(
                    entry.ast.clone(),
                    &entry.facts,
                    path_text,
                );
                crate::runtime::module_bytecode::verify_load_facts(&source_path, &ast, &entry.facts, &source_text)?;
                (ast, entry.facts.clone(), entry.effects.clone(), true)
            }
            None => {
                let env_keys_before_parse: HashSet<Symbol> = self.env.keys().copied().collect();
                let (mut stmts, precompiled, effects, parse_effects) =
                    self.parse_module_source_in(module, &source_path, module_unit.as_ref())?;
                // A parse with effects a cache hit would skip caches no
                // bytecode either, which adopts what the parse made
                // (ADR-19959 §2.6).
                if parse_effects {
                    module_unit = None;
                }
                self.separate_second_unit(module, &source_path, &mut stmts);
                // The module's own `use`s loaded while it parsed (ADR-17558),
                // ahead of the body window below that tells the module's
                // bindings from its importer's. What those loads left in the
                // shared env is the module's, as when they load in its
                // prologue: park it and put it back inside the window.
                let new_keys: Vec<Symbol> = self
                    .env
                    .keys()
                    .filter(|key| !env_keys_before_parse.contains(*key))
                    // `?FILE` and the other compile-time names are scoped by the
                    // loads themselves.
                    .filter(|key| !key.as_str().starts_with('?'))
                    .copied()
                    .collect();
                for key in new_keys {
                    if let Some(value) = self.env.remove(key.as_str()) {
                        parse_loaded_env.push((key, value));
                    }
                }
                // A term used before its declaration, judged in source order,
                // before the BEGIN-time effects move to the head.
                crate::runtime::undeclared_routines::check_terms_in_source_order(&stmts, |name, uses| {
                    self.loaded_uses_bring(name, uses)
                })?;
                crate::runtime::undeclared_routines::check_begin_time_order(&stmts)?;
                // The module's BEGIN-time effects run first, in source order (ADR-0134).
                let order = |stmts: &mut Vec<crate::ast::Stmt>| {
                    crate::runtime::begin_prologue::order_unit(stmts)
                };
                let prologue_len = match &module_unit {
                    Some(unit) => {
                        crate::anon_names::with_content_unit(unit.rewrite_session(), || {
                            order(&mut stmts)
                        })
                    }
                    None => order(&mut stmts),
                };
                crate::runtime::begin_prologue::split_package_bodies(&mut stmts);
                let prologue_len = crate::runtime::begin_prologue::insert_module_run_check_code(
                    &mut stmts,
                    prologue_len,
                );
                let facts = super::module_load_facts::ModuleLoadFacts::compute(
                    &stmts,
                    prologue_len,
                    &crate::runtime::run_roast_preprocess::maybe_preprocess_roast_directives(&source_text),
                );
                // Track operator subs exported by this module so EVAL can see them.
                for name in &facts.exported_operator_names {
                    crate::runtime::cow_table_mut(&mut self.module.imported_operator_names)
                        .insert(name.clone());
                }
                // Validate any `package EXPORTHOW { ... }` directives before running the
                // module: a member named `<directive>::<declarator>` must use a known
                // directive (DECLARE/SUPERSEDE/COMPOSE), else X::EXPORTHOW::InvalidDirective.
                // An entry is written only for a unit that got past this.
                crate::runtime::run_prelude::validate_exporthow_directives(&stmts)?;
                // A type used before the statement that declares it is a compile
                // error of the module, as of any unit (ADR-15760 Amendment 1, 1a).
                crate::rakuast::post_declared::check(&stmts, &crate::scope::NameScope::default())?;
                let ast =
                    super::module_load_facts::ModuleAst::loaded(stmts, prologue_len, path_text);
                (ast, facts, effects, precompiled)
            }
        };
        // The parse (or the replayed parse effects) left the module's own
        // `use v6.*` as the current revision: remember it for the module's
        // routines (ADR-17287).
        crate::parser::unit_revisions::note_unit_language_revision(
            Symbol::intern(&source_path.to_string_lossy()),
            &crate::parser::current_language_version(),
        );
        if entry.is_some() {
            for name in &facts.exported_operator_names {
                crate::runtime::cow_table_mut(&mut self.module.imported_operator_names)
                    .insert(name.clone());
            }
        }
        // `$=pod` belongs to the compilation unit that declares it. The main
        // program establishes its Pod variables before execution, but a module
        // used to skip that step and therefore saw the importer's (or no)
        // document instead. Keep the source view aligned with the parser,
        // including the roast-directive preprocessing used by the main path.
        let module_source = crate::runtime::run_roast_preprocess::maybe_preprocess_roast_directives(&source_text).into_owned();
        if let Some(layout) = &effects.layout {
            crate::parser::unit_layout::remember(&module_source, layout.clone());
        }
        // A loaded module is its own compilation unit: rakudo rejects a call
        // to a routine declared nowhere in it at CHECK time
        // (X::Undeclared::Symbols), before the module body runs -- the same
        // check the top-level program's own mainline gets (`run()`). This is
        // also the path a bareword-named `require ::($name)` reaches (a
        // non-path-like require target loads via `use_module`, not
        // `require_load_from_file`), so it is the one place that covers both
        // `use` and `require` of an installed/on-path module name. A verdict
        // that depends on a conditional `use` runs right after the prologue.
        let guards = self.guards_for_recorded_calls(facts.recorded_calls.as_ref())?;
        self.types.preregister_routine_enums(&facts.routine_enums);
        if !facts.exporthow_declares.is_empty() {
            crate::runtime::cow_table_mut(&mut self.module.world.exporthow_declares.write_guard())
                .insert(module.to_string(), facts.exporthow_declares.clone());
        }
        let code_slot =
            super::module_bytecode::ModuleCodeSlot::new(super::module_bytecode::MainlineParts {
                unit: module_unit,
                entry,
                effects,
                facts: &facts,
                ast: &module_ast,
                guards: &guards,
            })?;
        let use_only = facts.use_only && guards.is_empty();
        // A module whose body does not run has no window: what its parse-time
        // loads left in the env stays where they put it.
        if use_only {
            for (key, value) in std::mem::take(&mut parse_loaded_env) {
                self.env.insert_sym(key, value);
            }
        }
        let decl_docs_present = !crate::parser::decl_doc::unit_docs_is_empty();
        module_ast.set_guards(guards);
        // The few consumers the load facts cannot serve read the AST itself.
        // Decode it now, while an error can still leave the load cleanly.
        if facts.has_state_sub || facts.has_block_phasers || decl_docs_present {
            module_ast.stmts()?;
        }
        let mut module_scope_names: ValueMap = ValueMap::default();
        let mut body_imports = Vec::new();
        let mut module_type_aliases: HashMap<String, String> = HashMap::new();
        let mut imported_lexical_names: HashSet<String> = HashSet::new();
        let mut names_of_bodies: HashSet<String> = HashSet::new();
        // Hoisted above the `should_skip_runtime_for_use_only_module` branch
        // (#7797) so the package-visibility bookkeeping after that branch can
        // read it too, for a use-only module that skips the branch entirely.
        let unit_name = facts.unit_name.clone();
        // ADR-11136: the module's own top-level constants, packages, enums and
        // subsets, attributed to it once the load has run.
        // A `unit class Foo;`/`unit module Foo;` declares its own bare package
        // name; its other declarations are `Foo::`-qualified and reached through
        // #7797's qualified gate.
        let own_scope_names = match unit_name.as_deref() {
            None => self.unknown_scope_names(&facts.scope_name_candidates),
            Some(name) => {
                let sym = Symbol::intern(name);
                let known = self.binds_beyond_require_stub(name)
                    || self.has_type(name)
                    || Self::is_builtin_type(name);
                if crate::qualified::is_qualified(sym) || known {
                    Vec::new()
                } else {
                    crate::runtime::cow_table_mut(
                        &mut self
                            .module
                            .world
                            .module_visibility
                            .write_guard()
                            .unit_package_names,
                    )
                    .insert(sym);
                    vec![sym]
                }
            }
        };
        if let Some(dist) = &module_dist {
            // Also record the distribution under the package this module's OWN
            // top-level subs actually register under: `unit_name` if it declares
            // one, else "GLOBAL" (every module body runs under "GLOBAL" per the
            // `set_current_package` below, unless its own `unit module`/`unit
            // class` statement changes it once execution reaches that
            // statement). This is a static fact of the file being loaded, NOT
            // `self.current_package()` read here: at this point that reflects
            // whatever the *importer* left it as when this is a nested `use`
            // reached from within another module's still-executing mainline
            // (e.g. that importer's own `unit module Foo` statement already
            // ran) -- reading it here inserted THIS dependency's distribution
            // under the IMPORTER's own package key, clobbering the importer's
            // correct entry the moment it made a second `use` (#8004: any
            // module with `unit module Foo; use A; use B;` lost `%?RESOURCES`
            // the moment it gained a second `use`, because loading B stamped
            // `package_distributions["Foo"]` with B's own distribution).
            let effective_pkg = unit_name.clone().unwrap_or_else(|| "GLOBAL".to_string());
            if effective_pkg != *module {
                crate::runtime::cow_table_mut(
                    &mut self.module.world.package_distributions.write_guard(),
                )
                .insert(effective_pkg, dist.clone());
            }
        }
        if !use_only {
            // Module files should be compiled in a fresh GLOBAL scope, not
            // inheriting the caller's current_package.  Otherwise the compiler
            // would qualify top-level declarations inside the module file with
            // the caller's package (e.g. `Export_PackB::Export_PackA::foo`
            // instead of `Export_PackA::foo`).
            let saved_package = self.current_package();
            self.set_current_package("GLOBAL".to_string());
            // #7797: this load's own compunit identity, pushed for the
            // duration of its mainline regardless of whether it declares a
            // `unit module`/`unit class` -- see `module_loading_unit_stack`.
            let module_unit_for_loading_stack =
                self.io.unit_of_source(Some(&source_path.to_string_lossy()));
            self.module
                .module_loading_unit_stack
                .push((module_unit_for_loading_stack, self.routine_stack_len()));
            self.module.premerge_modules(module_unit_for_loading_stack, facts.top_level_uses.clone());
            // Scope `current_unit` to this module's own compilation unit while
            // its mainline runs, exactly like `?FILE` just below. Without this,
            // a top-level declaration made directly in the module's own body
            // (not inside a call, which sets `current_unit` per-call from the
            // callee's own source file) is attributed to whatever unit
            // TRIGGERED the load -- the importer's, not the module's own.
            // `sub infix:<...>(...) is export` recording ITS OWN declaring
            // unit (`registration_sub.rs`'s `user_declared_infix_ops`) is
            // exactly this shape: the operator was scoped to the IMPORTER's
            // unit, so the module's own other routines (which run with
            // `current_unit` correctly set to the module, via the per-call
            // restore) saw the operator as declared in a foreign unit and
            // fell back to the core operator (#8008).
            let saved_unit = self.current_unit;
            self.current_unit = module_unit_for_loading_stack;
            // If the module file is a `unit module X` (or unit package/class),
            // record X so that `register_exported_sub` can mirror exports into
            // `unit_module_exported_subs` for tag validation.
            if let Some(name) = unit_name.as_deref() {
                crate::runtime::bump_unit_scope_epoch();
                crate::runtime::cow_table_mut(
                    &mut self.module.world.unit_module_packages.write_guard(),
                )
                .insert(
                    module_unit_for_loading_stack,
                    crate::symbol::Symbol::intern(name),
                );
                crate::runtime::cow_table_mut(
                    &mut self
                        .module
                        .world
                        .module_declared_unit_packages
                        .write_guard(),
                )
                .insert(
                    crate::symbol::Symbol::intern(module),
                    crate::symbol::Symbol::intern(name),
                );
            }
            // A file with no `unit` declaration whose single top-level package
            // block is named differently from the module: its exports live
            // under that package.
            if unit_name.is_none()
                && let [only] = facts.block_package_names.as_slice()
                && only != module
            {
                crate::runtime::cow_table_mut(
                    &mut self.module.world.module_block_packages.write_guard(),
                )
                .insert(
                    crate::symbol::Symbol::intern(module),
                    crate::symbol::Symbol::intern(only),
                );
            }
            let pushed_unit = if let Some(name) = unit_name.clone() {
                self.module.unit_module_loading_stack.push(name);
                true
            } else {
                false
            };
            // The module body runs in the CALLER's env (see below), so its
            // file-scope `my` declarations land under the same plain env keys the
            // loading scope uses for its own `my`s — one storage cell, writes going
            // both ways. Snapshot whatever the caller has under those names so the
            // module's own initializers cannot clobber them, and move the module's
            // values into `unit_lexicals` once the body has run.
            //
            // A file without `unit` gets the same treatment: its file-scope
            // lexicals are just as much its own, and they move into a bucket
            // keyed by the compunit itself (ADR-12529 §3, slice 24; see
            // `vm_compunit_lexicals`).
            let mut unit_lex_names: Vec<String> = facts.unit_lexical_names.clone();
            let mut saved_unit_lex: Vec<(String, Option<Value>)> = unit_lex_names
                .iter()
                .map(|n| (n.clone(), self.env.get(n).cloned()))
                .collect();
            // Their `@`/`%` type lanes too: the body's declarations overwrite
            // the importer's (#13086, `vm_unit_lexical_meta_lanes`).
            // And those of a unit's `our` ones.
            let mut lane_names = unit_lex_names.clone();
            if unit_name.is_some() {
                lane_names.extend(facts.unit_our_var_names.iter().cloned());
            }
            let saved_unit_lex_lanes = self.snapshot_unit_lexical_meta_lanes(&lane_names);
            // The bindings a unit drops below take their type markers with them.
            let saved_type_markers = if unit_name.is_some() {
                let dropped = facts
                    .unit_package_scope_names
                    .iter()
                    .cloned()
                    .chain(facts.unit_our_var_names.iter().cloned());
                self.snapshot_type_markers(unit_lex_names.iter().cloned().chain(dropped))
            } else {
                self.snapshot_type_markers(unit_lex_names.iter().cloned())
            };
            // The module's own `my $*x` file-scope declarations (#8241) --
            // collected regardless of `unit_name`, since a bare-file module
            // leaks these the same way. See `collect_module_own_dynamic_names`.
            let module_own_dynamic_names = facts.own_dynamic_names.clone();
            let before_function_keys: std::collections::HashSet<crate::symbol::Symbol> =
                self.types.routines().functions.keys_materialized().copied().collect();
            // Capture the module's compiled sub bodies (keyed by fingerprint) so a
            // caller can dispatch a `state`-bearing module sub through one shared
            // body across threads instead of re-OTF-compiling it per thread (which
            // severs the shared `state` cell). Compiled under GLOBAL, matching the
            // package the module body runs under here.
            if facts.has_state_sub {
                self.capture_module_compiled_fns(
                    module_ast.materialized_or_empty(),
                    code_slot.as_ref(),
                );
            }
            // Scope `?FILE` to the module path while its mainline runs, so
            // routine registration records the module as each sub's
            // `source_file` (module backtrace frames, error-reporting.t 15).
            let saved_qfile = self.env.get("?FILE").cloned();
            self.env.insert(
                "?FILE".to_string(),
                Value::str(source_path.to_string_lossy().to_string()),
            );
            // See `package_type_aliases`: the module body runs in the CALLER's env,
            // so the short-name type aliases its own `use` statements install are
            // only as long-lived as the frame that triggered the load. Snapshot the
            // env so the new ones can be recorded against the module itself.
            let before_env_keys: std::collections::HashSet<crate::symbol::Symbol> =
                self.env.keys().copied().collect();
            // A module body executes against the loading scope's env for
            // historical reasons, but plain names already owned by that scope
            // must be restored after the body. In particular, an `our $x` in a
            // module can replace a same-named caller lexical's env entry before
            // the module's exports are installed, so the import-time `previous`
            // value alone is too late to recover it.
            let mut saved_plain_env: HashMap<crate::symbol::Symbol, Value> = self
                .env
                .keys()
                .filter(|key| !crate::qualified::is_qualified_str(key.as_str()))
                .filter_map(|key| self.env.get_sym(*key).map(|value| (*key, value.clone())))
                .collect();
            // The importer's document and finish section may live in an outer
            // env tier that `keys()` omits; restore both after loading.
            for name in ["=pod", "=finish"] {
                if let Some(value) = self.env.get(name) {
                    saved_plain_env
                        .entry(crate::symbol::Symbol::intern(name))
                        .or_insert_with(|| value.clone());
                }
            }
            for (key, value) in std::mem::take(&mut parse_loaded_env) {
                self.env.insert_sym(key, value);
            }
            let saved_monkey_see_no_eval = self.monkey_see_no_eval_snapshot();
            let saved_imports = std::mem::take(&mut self.module.module_imported_names);
            let saved_body_imports = std::mem::take(&mut self.module.body_imports);
            let saved_export_terms = std::mem::take(&mut self.module.module_export_terms);
            let saved_unit_bound_imports =
                std::mem::take(&mut self.module.module_unit_bound_imports);
            let saved_imported_routine_aliases =
                std::mem::take(&mut self.module.imported_routine_aliases);
            // Likewise the families the importer imported: a `multi` this
            // module declares extends the exports of its own imports only.
            let saved_imported_proto_tags =
                std::mem::take(&mut self.module.imported_protos);
            let saved_pending_rw_writeback_len = self.coherence.pending_rw_writeback_sources.len();
            // A module is its own lexical scope: a `my role R` in its body must
            // not read as a further candidate of the loading scope's (or an
            // earlier module's) same-named `my role R`
            // (`lexical_role_continuation`).
            let saved_pending = std::mem::take(&mut self.types.lexical_class_pending);
            let saved_pending_scopes = std::mem::take(&mut self.types.lexical_class_pending_scopes);
            // Pragmas set by a module are lexical to that module. The module
            // mainline runs in this interpreter, so restore the caller's mode
            // after it finishes instead of letting `use strict` leak outward.
            let saved_strict_mode = self.module.strict_mode;
            // See `hide_toplevel_global_routines`: a package-less top-level
            // routine in the module (e.g. its own `sub MAIN`) must not collide
            // with -- or silently overwrite -- a same-named one the loading
            // scope already declared.
            let hidden_toplevel = self.hide_toplevel_global_routines();
            let hidden_first_unit = self.hide_first_unit_routines(module);
            let functions_before_body = std::sync::Arc::clone(&self.types.routines().functions);
            // The importer's hoisted `multi`s are already registered; they are
            // lexical to it and must not take part in this module's dispatch
            // (#11310).
            self.scope_importer_families_for_nested_load(importer_unit);
            // `sub EXPORT` is per-compunit: hide whatever hook an enclosing
            // compunit already registered so this module's own (hoisted)
            // declaration lands on a clean `GLOBAL::EXPORT` instead of tripping
            // the redeclaration check (#7947). Restored below, *after*
            // `apply_module_export` has run and dropped this module's own --
            // see `hide_export_routines` for why this pair cannot share
            // `hidden_toplevel`'s restore point.
            let hidden_export = self.hide_export_routines();
            // `saved_plain_env` snapshots the importer's document and finish data.
            // Populate the module's own document only after that snapshot, so
            // restoration below returns the caller's values after module load.
            // The document-comment tables are interpreter state too, but unlike
            // `=pod` they are not part of the module env. Save them so loading
            // a dependency cannot replace the importing program's `.WHY`
            // metadata for the rest of its run. Nested module loads apply the
            // same save/restore pair and therefore return to this module's
            // document while its body is still executing.
            let saved_declarator_docs = self.declarator_docs.clone();
            // `_from_stmts`, not the source-only form: the module's AST is
            // already in hand here, so its declarator blocks get the concrete
            // routine/attribute `WHEREFORE` (and the matching `.WHY` identity)
            // that a renderer such as `Pod::To::Man` inspects, instead of a
            // bare `Sub`/`Method`/`Attribute` type placeholder.
            // `import_target_package` names the package THIS load imports into
            // (a role body's `use`, #8842); it was consumed into
            // `importer_package` above. The module's own nested `use`s import
            // into the module, so hide it while the body runs -- left set, an
            // operator the module imports for itself (`use CSS::Units :pt;`
            // then `12pt`) landed in the role's package and the module's own
            // `12pt` died with "Bogus postfix".
            let saved_import_target = self.module.import_target_package.take();
            // `parse_module_source` left the module's declarator docs behind
            // (from its parse, or replayed from the precompilation cache).
            let module_docs = crate::parser::decl_doc::take_unit_docs();
            self.module.next_mainline_doc_names = module_docs
                .iter()
                .filter(|doc| doc.wherefore_name.starts_with('&'))
                .map(|doc| doc.wherefore_name.clone())
                .collect();
            // `$=finish` is the module's own data section, not the importer's:
            // an absent one reads as undefined, never as the caller's.
            let importer_had_finish = self.env.contains_key("=finish");
            match crate::parser::unit_layout::split(&module_source).1 {
                Some(content) => {
                    self.env.insert("=finish".to_string(), Value::str(content.to_string()));
                }
                None => {
                    self.env.remove("=finish");
                }
            }
            // A readonly binding the body makes (`my $x := 'v'`) marks its
            // name, and the body runs in the loader's env: the mark is the
            // module's own and goes with the load, or the loader's `my $x`
            // of the same name is refused its assignment.
            let readonly_mark = self.lexicals.enter_readonly_frame();
            self.establish_pod_variables_from_stmts_in(
                &module_source,
                facts.pod_ranges.as_ref(),
                module_ast.materialized_or_empty(),
                module_docs,
            );
            let _outer_amps = super::registration_sub::ModuleOuterAmpNames::enter(&self.env);
            let result = self.run_compunit(|interp| {
                // The unit's own `$=pod` is a compunit lexical from the
                // start of its mainline: without it the mainline read
                // climbs to an already-loaded ancestor package's document
                // (`unit module Sway::Config::CLI` after `use Sway::Config`).
                interp.register_unit_pod_before_mainline(unit_name.as_deref());
                interp.run_module_mainline(|interp| {
                    interp.run_module_block(&module_ast, facts.has_block_phasers, code_slot)?;
                    interp.restart_module_from_rewritten_cu()
                })
            });
            // A compile error the body raised for itself (a `use` of a module
            // nobody can find) is this module's, not the importer's: render it
            // under the module's file, with a snippet of its own source.
            let result = result.map_err(|mut err| {
                // A `fail` of the mainline has no routine to leave: whoever
                // loads the module sees its exception.
                if err.is_fail() && err.fail_target().is_none() {
                    err.control = None;
                    err.clear_fail_in_routine_body();
                }
                if err.code().is_some_and(|code| code.is_parse()) && err.source_file().is_none() {
                    err.set_source_file_text(
                        source_path.to_string_lossy().to_string(),
                        module_source.clone(),
                    );
                }
                err
            });
            if result.is_ok()
                && let Some(session) = rule_plans
            {
                self.finish_rule_plans(session);
            }
            let constant_kinds = self.constant_kinds(&facts);
            self.lexicals.exit_readonly_frame(readonly_mark);
            self.module.import_target_package = saved_import_target;
            // The importer's tables come back, but the module's named docs are
            // kept under its unit: its declarations outlive the load, and so
            // must their `.WHY` (#12037).
            let module_declarator_docs =
                std::mem::replace(&mut self.declarator_docs, saved_declarator_docs);
            self.declarator_docs
                .keep_loaded_unit(module_unit_for_loading_stack, module_declarator_docs);
            self.types.lexical_class_pending = saved_pending;
            self.types.lexical_class_pending_scopes = saved_pending_scopes;
            // Snapshot the env exactly as the module body left it, before any
            // of the restoration below (the `leaked_packages` removal, the
            // `saved_plain_env` restore, `unit_lexicals` extraction) strips
            // module-local bindings back out. `apply_module_export` needs
            // this: `sub EXPORT` is part of the module's own closure and must
            // resolve everything the mainline could (see its doc comment).
            let module_body_env = self.env.clone();
            self.restore_monkey_see_no_eval(saved_monkey_see_no_eval);
            self.coherence.pending_rw_writeback_sources
                .truncate(saved_pending_rw_writeback_len);
            self.module.strict_mode = saved_strict_mode;
            let mut imported =
                std::mem::replace(&mut self.module.module_imported_names, saved_imports);
            body_imports = std::mem::replace(&mut self.module.body_imports, saved_body_imports);
            self.take_module_unit_bound_imports(
                saved_unit_bound_imports,
                &saved_plain_env,
                &mut unit_lex_names,
                &mut saved_unit_lex,
                &mut imported,
            );
            let module_routine_aliases = std::mem::replace(
                &mut self.module.imported_routine_aliases,
                saved_imported_routine_aliases,
            );
            self.module.imported_protos = saved_imported_proto_tags;
            if !module_routine_aliases.is_empty() {
                crate::runtime::cow_table_mut(&mut self.module.module_body_import_aliases)
                    .extend(module_routine_aliases.iter().copied());
            }
            module_scope_names = self.collect_module_scope_names(&before_env_keys);
            // Hook-installed sigilless terms the env diff may have missed (see
            // `module_export_terms`).
            let export_terms =
                std::mem::replace(&mut self.module.module_export_terms, saved_export_terms);
            module_scope_names.extend(export_terms);
            // Qualified terms a hook module handed to this one (`importer_export_terms`).
            if !self.module.importer_export_terms.is_empty() {
                let (mine, others): (Vec<_>, Vec<_>) =
                    std::mem::take(&mut self.module.importer_export_terms)
                        .into_iter()
                        .partition(|(importer, ..)| importer == module);
                self.module.importer_export_terms = others;
                module_scope_names.extend(mine.into_iter().map(|(_, key, value)| (key, value)));
            }
            // `module_imported_names` records the ENV KEY the import landed under,
            // because the restore loop below has to undo that exact key. The two
            // scope tables it feeds are keyed by the same text: an enum key stays
            // under its enum-key namespace key (#7914), so a scalar read of a
            // same-named `$literal` in the module's own routines cannot be
            // answered by the imported enum value (#14255); the bareword reader
            // (`running_module_bareword`) probes that namespace.
            let imported_spelling = |name: &String| -> String { name.clone() };
            // A re-import of a name an earlier module already installed adds
            // nothing to `env`, so the diff misses it even though it is part of
            // this module's scope (see `module_imported_names`).
            // A dynamic (`our $*X is export`) is read through the dynamic scope,
            // where the importer's `$*X := ...` binds it: it is no file-scope
            // lexical of the module that imported it, and recording it here
            // made the module's own routines answer the value it was imported
            // with in place of the caller's binding.
            let is_dynamic_import = |name: &String| {
                name.trim_start_matches(['$', '@', '%', '&'])
                    .starts_with('*')
            };
            let file_names = Self::file_names_over_body_imports(
                &body_imports,
                &facts.unit_package_scope_names,
                &module_scope_names,
            );
            module_scope_names.extend(
                imported
                    .iter()
                    .filter(|(name, _, _)| !is_dynamic_import(name))
                    .map(|(name, value, _)| (imported_spelling(name), value.clone())),
            );
            imported_lexical_names.extend(imported.iter().flat_map(|(name, _, _)| {
                if is_dynamic_import(name) {
                    return Vec::new();
                }
                let spelled = imported_spelling(name);
                let bare = spelled
                    .strip_prefix(['$', '@', '%'])
                    .unwrap_or(&spelled)
                    .to_string();
                vec![spelled, bare]
            }));
            imported_lexical_names.retain(|name| !file_names.contains_key(name));
            names_of_bodies = Self::body_only_imports(&body_imports, &imported);
            module_scope_names.extend(file_names);
            // Module bodies execute in the caller's env for compatibility with
            // existing declaration machinery. Imported variables/constants need
            // their pre-load value restored, including a caller binding they
            // shadowed. Other names created by the module body are retained here
            // for the package-variable and declaration machinery below; only
            // names explicitly recorded by `import_module` are aliases whose
            // visibility must be undone at the end of this compunit.
            for (name, _, _) in imported.iter().rev() {
                // A name the module's own top-level `use` also binds in its
                // mainline pad (`unit_lex_names`) is taken over from `env` by
                // the `unit_lexicals` extraction below, which restores the
                // loader's value itself; a dynamic import of the same name
                // (a re-exporting module's `UNIT::EXPORT` stash) must not
                // clear it first, or the module's routines read `Nil`.
                if unit_lex_names.contains(name) {
                    continue;
                }
                let key = crate::symbol::Symbol::intern(name);
                if let Some(value) = saved_plain_env.get(&key) {
                    self.env.insert_sym(key, value.clone());
                } else {
                    self.env.remove_sym(key);
                }
            }
            // `OpCode::RegisterPackage` binds a `unit module X` under its own
            // bare name, and the module body runs in the CALLER's env -- so a
            // module reached only through THIS module's own `use` statements
            // left its package name sitting in the importing scope. rakudo
            // makes that binding lexical to the compunit that asked for it, so
            // a file that never `use`d `Inner` reports an "Undeclared name" for
            // it (#7555 item 1, divergence (b); the alias half of the same
            // divergence is handled by the `imported` restore just above, and
            // by the `owned_types` filter on `new_types` below):
            //
            //     # Outer.rakumod:  use Inner; unit module Outer; ...
            //     use Outer;
            //     Inner::InnerClass.new;   # rakudo: Could not find symbol
            //
            // A package this module declares itself stays, and so does anything
            // nested under it. So does a *class* the load registered under an
            // unrelated name: a module file with no `unit` declarator can do
            // that (`RT128156/Top1.rakumod` declares plain `class Top1`, which
            // roast's `S10-packages/precompilation.t` requires in the loading
            // scope's `MY::`), which is why the registry diff is consulted
            // rather than the name alone.
            let registered_here: std::collections::HashSet<String> = self
                .types.registry()
                .classes
                .keys_added_since(&before_class_names)
                .chain(
                    self.types.registry()
                        .roles
                        .keys()
                        .filter(|k| !before_role_names.contains_key(k.as_str())),
                )
                .cloned()
                .collect();
            self.module.record_unit_lexical_types(module_unit_for_loading_stack, registered_here.iter());
            let lexical_enums_here: Vec<String> = self
                .types.registry()
                .enum_types
                .keys()
                .filter(|k| k.contains('\u{0}') && !before_lexical_enums.contains(*k))
                .cloned()
                .collect();
            self.module.record_unit_lexical_types(
                module_unit_for_loading_stack,
                lexical_enums_here.iter(),
            );
            let exported_type_names: HashSet<String> =
                facts.exported_type_names.iter().cloned().collect();
            // A type a `package EXPORT::<tag>` block declared is imported under
            // its short name: bind it where the importer reads it (#16332).
            for (short, stash_name) in &facts.export_stash_types {
                // Nested in a `unit module M;` the stash is `M::EXPORT::<tag>`.
                let registered = unit_name
                    .as_deref()
                    .map(|unit| {
                        crate::qualified::qualified_text(unit, stash_name)
                            .as_str()
                            .to_string()
                    })
                    .into_iter()
                    .chain(std::iter::once(stash_name.clone()))
                    .find(|candidate| {
                        let reg = self.types.registry();
                        reg.classes.contains_key(candidate)
                            || reg.roles.contains_key(candidate)
                            || reg.enum_types.contains_key(candidate)
                    });
                let Some(registered) = registered else {
                    continue;
                };
                let bound_to_type = self.env.get(short).is_some_and(
                    |v| matches!(v.view(), ValueView::Package(p) if p.as_str() == registered),
                );
                if !bound_to_type {
                    self.env
                        .insert(short.clone(), Value::package(Symbol::intern(&registered)));
                }
            }
            let leaked_packages: Vec<String> = module_scope_names
                .iter()
                .filter(|(name, value)| {
                    if name.starts_with(['@', '%', '&', '$']) {
                        return false;
                    }
                    // A file-scope scalar `my $x` is stored under the sigil-less
                    // key `x`, so a variable holding a type object (`my Int $x;`,
                    // `my IO::Handle $fh;`, `my $t = Int;`) looks exactly like a
                    // leaked package binding by value alone. It is a variable, not
                    // a type name: the `unit_lexicals` extraction below takes it
                    // over from `env`, so removing it here would make that
                    // extraction read a missing key as `Nil` (#10379).
                    if unit_lex_names.iter().any(|n| n == *name) {
                        return false;
                    }
                    match value.view() {
                        ValueView::Package(target) => {
                            let target = target.resolve();
                            // A `my class`/`my role` is registered under a
                            // package-qualified storage name, but its short
                            // env binding is still only lexical to the module
                            // body. Do not preserve that binding merely because
                            // the storage name belongs to this module: doing so
                            // lets a private type shadow a same-named declaration
                            // in the importing compunit (#8120).
                            (!exported_type_names.contains(*name)
                                && self.types.is_my_scoped_package_item(&target))
                                || (!package_is_owned_by(&target, module)
                                    && !registered_here.contains(&target))
                        }
                        _ => false,
                    }
                })
                .map(|(name, _)| name.clone())
                .collect();
            // A `unit` compunit's own file-scope `my class`/`my role` stays
            // lexically visible to its routines after the body's short binding
            // goes: record it in the unit's bucket under its type-only key, so
            // a routine resolves it ahead of a same-named type the importer
            // binds (`Interpreter::module_own_type_shadowing_global`, #18677).
            if let Some(unit) = unit_name.as_deref() {
                // A type beside a scalar of its name is bound under the
                // type-only key alone (#24180).
                let beside_scalars: Vec<(String, Value)> = self
                    .env
                    .iter()
                    .filter(|(key, value)| {
                        key.with_str(crate::runtime::term_names::is_lexical_type_key)
                            && matches!(value.view(), ValueView::Package(target)
                                if package_is_owned_by(target.as_str(), module)
                                    && self.types.is_my_scoped_package_item(target.as_str()))
                    })
                    .map(|(key, value)| (key.resolve(), value.clone()))
                    .collect();
                let own_lexical_types: Vec<(String, Value)> = leaked_packages
                    .iter()
                    .filter_map(|name| {
                        let value = module_scope_names.get(name)?;
                        let ValueView::Package(target) = value.view() else {
                            return None;
                        };
                        (package_is_owned_by(target.as_str(), module)
                            && self.types.is_my_scoped_package_item(target.as_str()))
                        .then(|| {
                            (
                                crate::runtime::term_names::lexical_type_key(name),
                                value.clone(),
                            )
                        })
                    })
                    .collect();
                for (key, value) in beside_scalars.into_iter().chain(own_lexical_types) {
                    self.lexicals.unit_lexicals_write(|t| {
                        t.entry(unit.to_string()).or_default().insert(key, value);
                    });
                }
            }
            for name in &leaked_packages {
                self.env.remove(name);
            }
            // The module's trait-composed routines' `&name` write-backs are
            // its own lexicals, not the importer's (#12907).
            self.drop_module_trait_routine_bindings(&before_env_keys);
            // A `unit` compunit's own file-scope `constant`s and enum values are
            // package symbols of that compunit in rakudo, not names the importer
            // sees bare (#7787). The module body ran in the CALLER's env, so drop
            // the plain binding here; `module_scope_names` keeps the value, so the
            // module's own routines still read it through `module_scope_lexicals`,
            // and the `saved_plain_env` restore below puts back whatever the
            // loading scope had under the same name.
            if let Some(unit) = unit_name.as_deref() {
                let package_scope_names = facts.unit_package_scope_names.clone();
                // Also protect these names the same way a plain file-scope `my`
                // is protected (below): `module_scope_lexicals` is consulted only
                // as a LAST RESORT, after `env`, so a `my constant @x` (unlike a
                // package-qualified `our constant`/bare `constant`, which also
                // gets a `@Unit::x` global the reads below find first) is
                // reachable ONLY through the bare `env` key until it is removed
                // a few lines down -- and in that window an IMPORTER's own
                // same-named declaration (sharing the identical bare env key)
                // can shadow it. Copying the value into `unit_lexicals` here
                // gives the module's own routines the same env-independent
                // read `unit_scope_lexical` already gives a plain `my` (#8027).
                // A copy, not a move: `module_scope_names` keeps the value too,
                // unlike the `unit_lex_names` loop below.
                for name in &package_scope_names {
                    if let Some(value) = module_scope_names.get(name) {
                        let cell = Self::unit_constant_cell(&constant_kinds, name, value.clone());
                        self.lexicals.unit_lexicals_write(|t| {
                            t.entry(unit.to_string())
                                .or_default()
                                .insert(name.clone(), cell);
                        });
                    }
                }
                // A unit's ordinary `our $x` loses its bare binding too: rakudo
                // reaches it as `$Unit::x`, or bare only through a real import
                // of an `is export` one, which `import_module` installs in the
                // scope of the `use` that asked for it -- never through the
                // body's own binding, which ran in the caller's env (#11009).
                // Unlike a constant it gets no `unit_lexicals` copy: the
                // module's own routines already resolve it to its package
                // cell (`vm_our_package_vars`), and a unit-lexical alias would
                // outrank a routine's own `my $x` captured by a closure.
                for name in &facts.unit_our_var_names {
                    self.env.remove(name);
                }
                for name in &package_scope_names {
                    self.env.remove(name);
                    // An enum value's bare binding lives in the enum-key namespace
                    // (#7914), so dropping the plain key alone would leave it
                    // resolvable in the loading scope.
                    self.env
                        .remove(&crate::runtime::enum_bare_names::enum_bare_key(name));
                }
            }
            if unit_name.is_none() {
                self.keep_file_constants_read_only(&constant_kinds, &facts.my_constant_names);
            }
            for name in &facts.my_constant_names {
                self.env.remove(name);
            }
            module_type_aliases = self.module_type_aliases_of(&module_scope_names);
            // Take the compunit's own file-scope lexicals out of `env` and into
            // `unit_lexicals`, restoring the loading scope's values under those
            // names. They stay out of `module_scope_names` so there is a single
            // authoritative store for them (that one is a last-resort read-only
            // snapshot, and a stale copy of a mutable lexical is worse than a miss).
            // A file without `unit` keys its bucket by the compunit, its
            // source path, which no package name can collide with.
            // A file-scope `my constant` of a file without `unit` is also read
            // by name from a method an `augment` installs (its body is compiled
            // from the raw AST at run time, so it has no slot of this
            // compunit to capture), which only the unit store gives an
            // env-independent read. Copies, as for a `unit` file's constants
            // above: `module_scope_names` keeps the value too.
            let file_scope_constants: Vec<(String, Value)> = if unit_name.is_none() {
                facts
                    .my_constant_names
                    .iter()
                    .filter_map(|name| {
                        module_scope_names
                            .get(name)
                            .map(|value| (name.clone(), value.clone()))
                    })
                    .collect()
            } else {
                Vec::new()
            };
            // The `our` variables of a file without `unit` are lexical names of
            // the file as well: its routines read its own `$x`, whatever `$x`
            // the program that loads it declares. The store shares the
            // container with the package variable.
            let file_our_variables: Vec<(String, Value)> = if unit_name.is_none() {
                facts
                    .unit_our_var_names
                    .iter()
                    .filter(|name| !unit_lex_names.contains(name))
                    .filter_map(|name| {
                        let held = self.get_our_var_sym(Symbol::intern(name))?;
                        if held.is_container_ref() {
                            Some((name.clone(), held))
                        } else if name.starts_with(['@', '%']) {
                            // The cell holds the package variable's own array
                            // or hash, which a store refills in place.
                            Some((name.clone(), held.into_container_ref()))
                        } else {
                            None
                        }
                    })
                    .collect()
            } else {
                Vec::new()
            };
            let lexical_bucket = unit_name.clone().or_else(|| {
                (!unit_lex_names.is_empty()
                    || !file_scope_constants.is_empty()
                    || !file_our_variables.is_empty())
                .then(|| {
                    self.lexicals.compunit_lexical_units.write(|units| {
                        units.insert(module_unit_for_loading_stack);
                    });
                    module_unit_for_loading_stack.resolve()
                })
            });
            if unit_name.is_none()
                && let Some(unit) = lexical_bucket.as_deref()
            {
                for (name, value) in file_scope_constants {
                    let cell = Self::unit_constant_cell(&constant_kinds, &name, value);
                    self.lexicals.unit_lexicals_write(|t| {
                        t.entry(unit.to_string()).or_default().insert(name, cell);
                    });
                }
                for (name, container) in file_our_variables {
                    self.lexicals.unit_lexicals_write(|t| {
                        t.entry(unit.to_string())
                            .or_default()
                            .insert(name, container);
                    });
                }
            }
            if let Some(unit) = lexical_bucket.as_deref()
                && !unit_lex_names.is_empty()
            {
                for name in &unit_lex_names {
                    // A package-qualified name here is a term a hook's import bound
                    // (`'Graph::Grid' => Graph::Grid`, via its term key), not a
                    // file-scope variable: it stays in the module's scope table, which
                    // the module's routines read it from.
                    if crate::qualified::is_qualified_str(name) {
                        continue;
                    }
                    module_scope_names.remove(name);
                    let value = self.env.get(name).cloned().unwrap_or(Value::NIL);
                    let cell = if value.is_container_ref() {
                        value
                    } else {
                        let cell = value.into_container_ref();
                        // The unit's own `my $x`, boxed from the env that
                        // declared it: an `is rw` argument of a module routine
                        // learns here that it is untyped (#12007).
                        self.mark_fresh_cell_declared_untyped(&cell, name);
                        cell
                    };
                    self.lexicals.unit_lexicals_write(|t| {
                        t.entry(unit.to_string())
                            .or_default()
                            .insert(name.clone(), cell);
                    });
                }
                for (name, saved) in saved_unit_lex {
                    match saved {
                        Some(v) => {
                            self.env.insert(name, v);
                        }
                        None => {
                            self.env.remove(&name);
                        }
                    }
                }
                self.leave_unit_lexical_meta_lanes(unit, saved_unit_lex_lanes);
            }
            // The module's own `$=pod` document is a compunit lexical too: its
            // routines read it after the load, when the restore below has put
            // the importer's document back under `=pod`.
            if let Some(unit) = unit_name.as_deref()
                && let Some(pod) = self.env.get("=pod").cloned()
            {
                let cell = if pod.is_container_ref() {
                    pod
                } else {
                    pod.into_container_ref()
                };
                self.lexicals.unit_lexicals_write(|t| {
                    t.entry(unit.to_string())
                        .or_default()
                        .insert("=pod".to_string(), cell);
                });
            }
            // Likewise the module's `$=finish`, which its routines read after
            // the load; a caller that had none gets none back.
            if let Some(unit) = unit_name.as_deref()
                && let Some(finish) = self.env.get("=finish").cloned()
            {
                let cell = if finish.is_container_ref() {
                    finish
                } else {
                    finish.into_container_ref()
                };
                self.lexicals.unit_lexicals_write(|t| {
                    t.entry(unit.to_string())
                        .or_default()
                        .insert("=finish".to_string(), cell);
                });
            }
            if !importer_had_finish {
                self.env.remove("=finish");
            }
            // Restore every plain caller binding after the module's own lexical
            // values have been extracted above. Qualified package globals and
            // newly-created module names are intentionally left alone.
            for (key, value) in &saved_plain_env {
                // A `$*x` the importer already owned belongs to ITS dynamic
                // scope, not to the module that assigned it: a mainline
                // `$*PACKAGE_LOADED++` is how a module reports a load-time
                // fact, and reverting it here threw that write away along with
                // the module's own lexicals (#8229). But a `$*x` the module
                // DECLARED FOR ITSELF (`my $*x = ...`, `module_own_dynamic_names`)
                // is not that -- it is not a compunit lexical either (dynamics
                // are excluded from `unit_lex_names` by definition), so restore
                // it like any other plain name: back to whatever the importer had
                // before (or removed entirely below if the importer had nothing,
                // #8241).
                if key.is_dynamic_var_env_key()
                    && !module_own_dynamic_names
                        .iter()
                        .any(|n| dynamic_var_names_match(n, key.as_str()))
                {
                    continue;
                }
                self.env.insert_sym(*key, value.clone());
            }
            self.restore_type_markers(saved_type_markers);
            // A dynamic the module declared for itself (`my $*x = ...`) that
            // the importer never had is not restored by the loop above (it
            // only walks `saved_plain_env`, which never held that key) --
            // remove it outright so it does not survive as a permanent
            // binding in the importer's scope (#8241). The actual `env` key a
            // top-level `my $*x` writes under keeps its `$` sigil (`$*x`),
            // unlike a plain `my $x`'s sigil-less key -- while `VarDecl.name`
            // (what `module_own_dynamic_names` holds) is already sigil-less
            // for a scalar. Comparing by `Self::dynamic_var_names_match`
            // (both sides stripped of `$@%&`) avoids relying on either
            // spelling exactly.
            let stale_own_dynamic_keys: Vec<crate::symbol::Symbol> = self
                .env
                .keys()
                .filter(|key| {
                    key.is_dynamic_var_env_key()
                        && module_own_dynamic_names
                            .iter()
                            .any(|n| dynamic_var_names_match(n, key.as_str()))
                        && !saved_plain_env.contains_key(key)
                })
                .copied()
                .collect();
            for key in stale_own_dynamic_keys {
                self.env.remove_sym(key);
            }
            match saved_qfile {
                Some(f) => {
                    self.env.insert("?FILE".to_string(), f);
                }
                None => {
                    self.env.remove("?FILE");
                }
            }
            if pushed_unit {
                self.module.unit_module_loading_stack.pop();
            }
            self.module.module_loading_unit_stack.pop();
            self.current_unit = saved_unit;
            self.set_current_package(saved_package);
            // The epilogue below moves routines in and out of the registry;
            // the invalidation after it evicts exactly the keys it changed.
            let fn_keys_before_epilogue = self.types.fn_key_snapshot();
            if result.is_ok() {
                // A `sub MAIN` defined in a used module is NOT the program's MAIN
                // and must not be auto-dispatched at program end -- unless the
                // module *exported* MAIN (`proto MAIN(|) is export`, as zef's CLI
                // does). Remove only non-exported leaked MAINs.
                self.promote_exported_main_to_global(&before_function_keys);
                // A package-less top-level routine the module declared but did
                // not export is lexical to the module's compunit, not a shared
                // global. Move it out of the registry before the loading
                // scope's own entries come back. See
                // `runtime/unit_private_routines.rs`.
                let module_path = source_path.to_string_lossy().to_string();
                // Import aliases first: a same-named private `sub` an earlier
                // compunit declared marks the name my-scoped, which would let
                // the private-routine pass claim the alias for the provider's
                // unit instead of this one.
                self.seclude_module_import_aliases(&module_routine_aliases, &module_path);
                self.seclude_private_toplevel_routines(&module_path, Some(module));
                // Its package-less `multi`/`proto` families stay registered
                // (candidates are additive across compunits) but become
                // visible only to it and to whoever imports them (#11004).
                self.scope_unit_multi_families(&module_path);
                self.remember_own_families(module, &module_path, &functions_before_body);
            }
            // See `hide_toplevel_global_routines`: restore the loading scope's
            // own top-level routines regardless of whether the module's body
            // ran to completion -- a partial/aborted load must not leave them
            // hidden.
            self.restore_toplevel_global_routines(hidden_toplevel);
            self.restore_first_unit_routines(hidden_first_unit);
            // Invalidate name-keyed resolution caches.
            self.invalidate_fn_resolution_since(&fn_keys_before_epilogue);
            // The export below (`sub EXPORT`, hidden export routines coming
            // back, leaked MAINs leaving) is diffed the same way.
            let fn_keys_before_export = self.types.fn_key_snapshot();
            // If the module defined `sub EXPORT`, call it with the `use` args and
            // install the symbols it returns into the caller's scope. The
            // enclosing compunit's hook comes back either way -- an aborted
            // load must not leave it hidden.
            // Keep what this compunit's own `sub EXPORT` is before `apply_module_export`
            // consumes it: `CompUnit::Handle.export-sub` reads it.
            let own_hooks: Vec<Arc<FunctionDef>> = self
                .export_routine_candidates()
                .into_iter()
                .map(|(_, def)| def)
                .collect();
            if !own_hooks.is_empty() {
                crate::runtime::cow_table_mut(
                    &mut self.module.world.module_export_hooks.write_guard(),
                )
                .insert(module.to_string(), own_hooks);
            }
            let export_result = match result {
                Ok(()) => {
                    // `$*CU` in the module's `sub EXPORT` is the importing unit.
                    let _export_phase = crate::unit_source_text::ExportPhaseGuard::enter();
                    // A module first loaded by a `use` in a block runs when the
                    // block does, after the importer's compile phase; in rakudo
                    // that `use` is compile time, so `$*CU` is still there (#15371).
                    let _compile_phase = crate::unit_source_text::ReopenCompilePhaseGuard::enter();
                    self.apply_module_export(export_args.unwrap_or_default(), module_body_env)
                }
                Err(err) => Err(err),
            };
            self.restore_export_routines(hidden_export);
            export_result?;
            // Only now drop the module's non-exported MAINs: its `sub EXPORT`
            // may hand the routine over itself (`"&MAIN" => &MAIN`), which
            // needs the candidates still registered while the hook runs and
            // keeps them as the program's MAIN afterwards.
            // A `need` imports nothing, so an exported MAIN stays the
            // module's own (`use Mod ()` must not dispatch it).
            let main_exported = !self.module.loading_without_import
                && (self
                    .module
                    .world
                    .exported_subs
                    .read()
                    .values()
                    .any(|m| m.contains_key("MAIN"))
                    || self.env.get("&MAIN").is_some_and(|v| {
                        matches!(v.view(), ValueView::Sub(_) | ValueView::Routine { .. })
                    })
                    || self.parse_time_hook_exports_main(module));
            crate::runtime::builtins_system_require::remove_leaked_main_routines(
                self.types.routines_mut().functions_mut(),
                &before_function_keys,
                main_exported,
            );
            self.invalidate_fn_resolution_since(&fn_keys_before_export);
            // The module's own package-less `our sub`s are part of its GLOBAL
            // merge (ADR-11136).
            if unit_name.is_none() {
                let our_routines = facts.our_routine_names.clone();
                self.record_module_routine_provenance(module, our_routines);
            }
        }
        // Every class/role this load just registered, regardless of whether the
        // module carries distribution metadata or picked up any scope names of
        // its own -- computed unconditionally so the importer-scoped aliasing
        // below always runs for a plain bundled module too.
        let new_types: Vec<String> = self
            .types.registry()
            .classes
            .keys_added_since(&before_class_names)
            .chain(
                self.types.registry()
                    .roles
                    .keys()
                    .filter(|k| !before_role_names.contains_key(k.as_str())),
            )
            .cloned()
            .collect();
        // #7797: record that `importer_unit` may reference this load's own
        // package(s) qualified (`Module::whatever`), but NOT a package
        // reached only through one of ITS `use` statements — `owned_types`'
        // filter just below already draws exactly that line for bare-name
        // aliasing, so this reuses it rather than re-deriving "which of
        // `new_types` belongs to this load" a second way.
        //
        // Full-name granularity, NOT a truncated first `::`-segment: a real
        // multi-file distribution routinely has several UNRELATED compunits
        // sharing a namespace prefix (`XML::Entity` and `XML::Element` are
        // separate `unit class`-scoped files, both under `XML::`). Keying
        // this by `"XML"` let whichever of them loaded first claim the
        // whole prefix and made every sibling's OWN qualified self-reference
        // to its OWN name look foreign — caught by `battery-testsuite.sh`,
        // not by `make test`/`make roast`.
        let module_unit = self.io.unit_of_source(Some(&source_path.to_string_lossy()));
        let mut granted_packages: HashSet<&str> = HashSet::new();
        // A source file without a `unit` declarator can still publish a
        // qualified type into an unrelated package, as HTTP::Tiny::Test does
        // with `class Test::Handle`. Keep unrelated parent packages separate
        // from declaring packages: a dependency such as HTTP::Header::Field
        // must not claim HTTP::Header before that sibling module is loaded.
        let mut owned_granted_packages: HashSet<String> = HashSet::new();
        let mut owned_declared_packages: HashSet<String> = HashSet::new();
        granted_packages.insert(module);
        if let Some(name) = unit_name.as_deref() {
            granted_packages.insert(name);
        }
        for qualified in &new_types {
            if *qualified == module || qualified.starts_with(&format!("{module}::")) {
                granted_packages.insert(qualified);
            }
        }
        if let Some(owned_types) = self
            .module
            .world
            .module_owned_types
            .read()
            .get(module)
            .cloned()
        {
            let own_prefix = format!("{module}::");
            for qualified in owned_types.declared {
                if let Some((package, _)) =
                    crate::qualified::split_qualified(crate::qualified::known_symbol(&qualified))
                        .map(|(head, tail)| (head.as_str(), tail.as_str()))
                {
                    let package = package.to_string();
                    owned_granted_packages.insert(package.clone());
                    if package == module || package.starts_with(&own_prefix) {
                        owned_declared_packages.insert(package);
                    }
                }
            }
        }
        {
            let mut package_declaring_units_w =
                self.module.world.package_declaring_units.write_guard();
            let declaring = crate::runtime::cow_table_mut(&mut package_declaring_units_w);
            for pkg in &granted_packages {
                declaring.entry((*pkg).to_string()).or_insert(module_unit);
            }
            for pkg in owned_declared_packages {
                declaring.entry(pkg).or_insert(module_unit);
            }
        }
        // The grant side additionally records each package's top-level
        // `::`-segment (never `package_declaring_units`, which stays
        // full-name-only — see the comment above): a distribution's own
        // files reference each other by shared top-level namespace alone,
        // not only by the exact package an individual `use` names (verified
        // against real rakudo: `IO::Socket::Async::SSL.rakumod` reads
        // `OpenSSL::Version::version_num()` in a top-level `constant`
        // without ever `use`ing `OpenSSL::Version` itself, only sibling
        // packages under the same `OpenSSL::` prefix).
        let grant: HashSet<String> = granted_packages
            .iter()
            .map(|pkg| (*pkg).to_string())
            .chain(owned_granted_packages.iter().cloned())
            .flat_map(|pkg| {
                let top = crate::qualified::package_ancestors(crate::symbol::Symbol::intern(&pkg))
                    .last()
                    .map(|sym| sym.as_str().to_string())
                    .unwrap_or_else(|| pkg.clone());
                [pkg, top]
            })
            .collect();
        // The module's own bare declarations are attributed to it, and the
        // importer gets them -- and the package grant -- only where its
        // `need`/`use` ran (ADR-11136).
        // Attributed from the module's own top-level declarations, not from
        // the registry delta, which also holds the stub parent packages
        // (`Log` for `class Log::Timeline`) and lazily-registered core types.
        let own_names = own_scope_names;
        self.module.record_module_provenance(module, module_unit, own_names);
        if repository_need {
            self.merge_needed_module(importer_unit, module_unit, module, &grant);
        } else {
            self.merge_module_into_importer(importer_unit, module, &grant);
        }
        // Remember the grant so a LATER importer of this same module gets it
        // too. Its `use` will be an already-loaded no-op that never reaches
        // this code, and the packages a module declares are not derivable
        // from its name -- `Acme/Cow.rakumod` declares `unit module Cow;`.
        // See `Interpreter::module_granted_packages`.
        crate::runtime::cow_table_mut(
            &mut self
                .module
                .world
                .module_visibility
                .write_guard()
                .module_granted_packages,
        )
        .entry(module.to_string())
        .or_default()
        .extend(grant);
        // Make each newly-declared class/role's bare short name resolvable from
        // the IMPORTER's own package/class too, not just from the declaring
        // module's own package-ancestor chain. An ordinary `use Foo::Native;`
        // from an unrelated sibling package must see `Foo::Native`'s exported
        // classes bare -- this is the common NativeCall shape
        // `DBDish::Pg::Native` declaring `class PGconn`, `use`d and referenced
        // bare from sibling class `DBDish::Pg`'s own methods. Ancestor-chain
        // walking from `DBDish::Pg` can never reach a sibling package, so this
        // is a separate write keyed by the *importer*, not the declaring
        // package (see `todo/tickets/package-short-name-alias-is-global.md`,
        // "Attempt #1" for the regression this fixes).
        if !new_types.is_empty() {
            // `new_types` also includes classes registered by transitive
            // dependencies loaded from this module. Those aliases belong to
            // this module's own package (the nested load recorded that), not to
            // the package that imported this module. Only the declarations
            // owned by this compunit may be visible in the importer's scope.
            // A type declared `is export` is importable by its bare name even
            // when it does NOT sit under the compunit's own file name: rakudo's
            // `is export` publishes into the COMPUNIT's `UNIT::EXPORT`, not into
            // the surrounding package's stash, so `unit package Test::Async;
            // class Event is export {...}` in `Test/Async/Event.rakumod` exports
            // `Event` (registered here as `Test::Async::Event`) although the
            // module is `Test::Async::Event` only by coincidence of file name —
            // `Foo/Ev.rakumod` with the same body exports `Event` just as well.
            // The prefix rule below cannot see those, so the compunit's own
            // `is export`-ed type names are admitted alongside it, restricted to
            // the `unit` package the declarations actually live in so a
            // transitively loaded dependency's same-named export cannot claim
            // the alias.
            let exported_here: HashSet<String> =
                facts.exported_type_names.iter().cloned().collect();
            let unit_prefix = unit_name.as_deref().map(|n| format!("{n}::"));
            // The types this compunit's own body declared (a nested load
            // records its declarations under its own name).
            let declared_here: HashSet<String> = self
                .module
                .world
                .module_owned_types
                .read()
                .get(module)
                .map(|owned| owned.declared.clone())
                .unwrap_or_default();
            let owned_types = new_types.iter().filter(|qualified| {
                if *qualified == module || qualified.starts_with(&format!("{module}::")) {
                    return true;
                }
                // The compunit's own `unit class` need not be named after its
                // file (`A/B/MD5.rakumod` declaring `unit class A::B::Other::MD5
                // is export`): an exported one is still this compunit's.
                if unit_name.as_deref() == Some(qualified.as_str())
                    && exported_here.contains(
                        crate::qualified::unqualified_part(crate::symbol::Symbol::intern(
                            qualified,
                        ))
                        .as_str(),
                    )
                {
                    return true;
                }
                // `class A::B::EmptyCI is export` in `A/B/CI.rakumod`: named by
                // its full name in this compunit's own export list.
                if crate::qualified::is_qualified(crate::symbol::Symbol::intern(qualified))
                    && exported_here.contains(qualified.as_str())
                {
                    return true;
                }
                // `package Avro { class BlobStream is export { } }` in a
                // `unit`-less `Avro/Auxiliary.pm`: a type this compunit itself
                // declared in a package block of its own, exported by its
                // short name.
                // A top-level type of that short name is the export itself
                // (`class Line is export` beside a private `class Style::Line`).
                let short = crate::qualified::unqualified_part(crate::symbol::Symbol::intern(
                    qualified,
                ));
                if declared_here.contains(qualified.as_str())
                    && exported_here.contains(short.as_str())
                    && !declared_here.contains(short.as_str())
                {
                    return true;
                }
                let Some(prefix) = unit_prefix.as_deref() else {
                    return false;
                };
                qualified
                    .strip_prefix(prefix)
                    .map(|rest| rest.split('\u{0}').next().unwrap_or(rest))
                    .is_some_and(|rest| {
                        !crate::qualified::is_qualified_str(rest) && exported_here.contains(rest)
                    })
            });
            let aliases: Vec<(String, String)> = owned_types
                .filter_map(|qualified| {
                    // A lexical (`my`) type is filed under a NUL-suffixed key;
                    // its source-facing short name stops at the NUL.
                    let source_name = qualified.split('\u{0}').next().unwrap_or(qualified);
                    crate::qualified::split_qualified(crate::qualified::known_symbol(source_name))
                        .map(|(_, short)| (short.as_str().to_string(), qualified.clone()))
                })
                .filter(|(short, qualified)| {
                    short != qualified
                        && !Self::is_builtin_type(short)
                        // Only exported types gain a short name in the importer.
                        // Declaration-time registration already gives the
                        // module's own code its private short-name alias.
                        && exported_here.contains(short)
                })
                .collect();
            if !aliases.is_empty() {
                for (_, qualified) in &aliases {
                    self.module.record_module_exported_type_alias(module, qualified);
                }
                // Keep them against the module's own name: each `use` copies
                // the ones its tags select from there into ITS importer
                // (`import_exported_type_aliases`), and `need` copies none.
                let table = crate::runtime::cow_table_mut(&mut self.types.package_type_aliases);
                let own = table.entry(module.to_string()).or_default();
                for (short, qualified) in aliases {
                    own.entry(short).or_insert(qualified);
                }
            }
        }
        // The nested packages the module published under their short name
        // (#13940).
        self.copy_published_outer_packages(module, &importer_package);
        self.file_types_see_imported_aliases(module);
        // Record the module's distribution for every class/role it just declared,
        // so an OTF compile of one of their methods resolves `$?DISTRIBUTION`, and
        // its own file-scope bare names (imported type aliases, `constant`s)
        // against the same set, so a routine of one of those classes can still
        // resolve them once the frame that ran the `require` is gone (see
        // `package_type_aliases` / `module_scope_lexicals`).
        if module_dist.is_some() || !module_scope_names.is_empty() {
            // A type under this module's name that a nested load declared
            // (`need N::DateTime` from `unit module N`) folded its own file's
            // names already; giving it this file's names too lets `our
            // constant DateTime = N::DateTime` in N shadow the core
            // `DateTime` inside N::DateTime's methods (#22966). Other
            // packages a load brought in (NativeCall::Native, whose trait
            // code resolves an `is native` routine's signature types) keep
            // receiving them.
            let mut owners: Vec<String> = {
                let owned = self.module.world.module_owned_types.read();
                new_types
                    .iter()
                    .filter(|ty| {
                        !(crate::qualified::package_ancestors(crate::symbol::Symbol::intern(ty))
                            .skip(1)
                            .any(|p| p.as_str() == module)
                            && owned.iter().any(|(m, o)| {
                                m.as_str() != module && o.declared.contains(ty.as_str())
                            }))
                    })
                    .cloned()
                    .collect()
            };
            if let Some(dist) = &module_dist {
                for name in &owners {
                    crate::runtime::cow_table_mut(
                        &mut self.module.world.package_distributions.write_guard(),
                    )
                    .entry(name.clone())
                    .or_insert_with(|| dist.clone());
                }
            }
            self.scope_body_imports_of_packages(&body_imports, &owners);
            owners.push(module.to_string());
            for owner in owners {
                let meanings = self.body_import_meanings(&body_imports, &owner);
                let class_static_names = self
                    .lexicals
                    .class_body_static_names
                    .read()
                    .get(&owner)
                    .cloned();
                if !module_type_aliases.is_empty() {
                    crate::runtime::cow_table_mut(&mut self.types.package_type_aliases)
                        .entry(owner.clone())
                        .or_default()
                        .extend(
                            module_type_aliases
                                .iter()
                                .filter(|(k, _)| {
                                    !meanings.iter().any(|(name, _, imported)| !imported && name == *k)
                                })
                                .map(|(k, v)| (k.clone(), v.clone())),
                        );
                }
                crate::runtime::cow_table_mut(
                    &mut self.module.world.module_scope_lexicals.write_guard(),
                )
                .entry(owner.clone())
                .or_default()
                .extend(
                    module_scope_names
                        .iter()
                        .filter(|(name, _)| {
                            !class_static_names
                                .as_ref()
                                .is_some_and(|names| names.contains(name.as_str()))
                        })
                        .map(|(k, v)| (k.clone(), v.clone()))
                        .chain(meanings.iter().map(|(k, v, _)| (k.clone(), v.clone()))),
                );
                let imported_names =
                    crate::runtime::cow_table_mut(&mut self.module.module_imported_lexical_names)
                        .entry(owner)
                        .or_default();
                for name in &imported_lexical_names {
                    let origin = NameOrigin::of_file_import(names_of_bodies.contains(name));
                    imported_names.entry(name.clone()).or_insert(origin);
                }
                for (name, _, imported) in meanings {
                    imported_names.insert(name, NameOrigin::of_body(imported));
                }
            }
        }
        crate::parser::set_current_language_version(&saved_language_version);
        self.module.current_distribution = saved_distribution;
        self.module.current_distribution_frame_floor = saved_distribution_floor;
        Ok(precompiled)
    }







    /// The file-scope bare names a module body just installed into `env`: entries
    /// added since `before` under a plain (sigilless, unqualified) name. Those are
    /// the module's own lexical scope — the short-name type aliases its `use`
    /// statements imported, plus its `constant`s and sigilless declarations. See
    /// `package_type_aliases` / `module_scope_lexicals` for why they cannot be left to
    /// live in `env`.
    fn collect_module_scope_names(
        &self,
        before: &std::collections::HashSet<crate::symbol::Symbol>,
    ) -> ValueMap {
        let mut names = ValueMap::default();
        for key in self.env.keys() {
            if before.contains(key) {
                continue;
            }
            let name = key.resolve();
            // An enum key is a module-scope declaration, recorded under its
            // enum-key namespace key (#7914) like the env entry it came from:
            // under its bare name it would answer a same-named `$`-scalar read
            // in the module's own routines (#14255). The name checks below
            // apply to the key without that prefix.
            let (enum_key, name) =
                match name.strip_prefix(crate::runtime::enum_bare_names::ENUM_BARE_PREFIX) {
                    Some(bare) => (true, bare.to_string()),
                    None => (false, name.to_string()),
                };
            // Twigils, qualified names and the `__mutsu_*` / `?FILE`-style
            // metadata keys are never plain module-scope declarations. A scalar
            // `my $x` is stored sigil-less (key `x`); `@`/`%` keep their sigil.
            // A `my constant &name` is a code value rather than a registered
            // routine, so retain its `&`-sigiled binding too: a later tagged
            // re-import needs a durable source after the module restores the
            // importer's plain environment. A sigil-less constant keeps its
            // term-namespace key (#9962), where the module's routines look it
            // up and a same-named module `$x` cannot collide with it.
            let bare = name
                .strip_prefix(['@', '%', '&', crate::runtime::term_names::TERM_PREFIX])
                .unwrap_or(name.as_str());
            if crate::qualified::is_qualified_str(&name)
                || !bare
                    .chars()
                    .next()
                    .is_some_and(|c| c.is_alphabetic() || c == '_')
            {
                continue;
            }
            if let Some(value) = self.env.get_sym(*key) {
                let recorded = if enum_key {
                    crate::runtime::enum_bare_names::enum_bare_key(&name)
                } else {
                    name.to_string()
                };
                names.insert(recorded, value.clone());
            }
        }
        names
    }


    /// The subset of [`Self::collect_module_scope_names`] that are short-name type
    /// aliases: a `Package` naming a *different* registered type
    /// (`THING2 => Drv2::Native::THING2`).
    fn module_type_aliases_of(&self, scope: &ValueMap) -> HashMap<String, String> {
        scope
            .iter()
            .filter_map(|(name, value)| {
                let ValueView::Package(target) = value.view() else {
                    return None;
                };
                let target = target.resolve();
                (target != *name
                    && (self.has_type_direct(&target) || self.is_declared_package(&target)))
                .then(|| (name.clone(), target.to_string()))
            })
            .collect()
    }

    /// Compile a module's statements and record each resulting compiled sub body
    /// into `imported_compiled_fns`, keyed by its body/signature fingerprint. A
    /// caller resolving one of these subs (via the registry `FunctionDef`, which
    /// carries the same fingerprint) can then run the *shared* captured body
    /// instead of OTF-recompiling it — the key to cross-thread `state` sharing for
    /// module subs (see `imported_compiled_fns`). Pure compilation: runs no user
    /// code and touches no `env`. Compiles under the current package (GLOBAL, set
    /// by the caller) so the bodies match the module's own execution.
    ///
    /// The shared body is only *consulted* for a `state`-declaring module sub
    /// (`imported_state_body_for_def`), so a module with no such sub gains nothing
    /// from capture. Skip the whole (double-)compile in that common case — the vast
    /// majority of modules declare no `state` sub, and the scan is a cheap AST walk.
    ///
    /// A cacheable load (`slot`) captures under the module's content-addressed
    /// capture session: this compile fills the parameter chunks the mainline
    /// compile reuses and caches, so their minted ids must not come from the
    /// process counters (#21821).
    fn capture_module_compiled_fns(
        &mut self,
        stmts: &[crate::ast::Stmt],
        slot: Option<&super::module_bytecode::ModuleCodeSlot>,
    ) {
        if !crate::runtime::run_modules_scans::module_has_state_sub(stmts) {
            return;
        }
        let _session = slot
            .map(|slot| crate::compile_session::enter_session(slot.capture_session_id()));
        // Compiled as the module's own mainline is (a module unit, whose
        // top-level `use`s fill lexical import sets): a `state`-declaring sub's
        // shared body is what a qualified call (`Mod::sub(...)`) runs, and
        // without the sets its calls to imported routines (`LexImportCall`)
        // would resolve by bare name in the caller's scope instead.
        let (_code, compiled_fns) = self.compile_module_mainline_uncached(stmts);
        for cf in compiled_fns.into_values() {
            self.module
                .imported_compiled_fns
                .entry(cf.fingerprint)
                .or_insert_with(|| cf);
        }
    }
}

/// Resolve a module through a filesystem repository's META6.json.
///
/// A distribution may provide a module from a file whose name does not
/// match the module's short name.  Rakudo uses the distribution's
/// `provides` map for that case, but only for a repository whose prefix
/// holds the `META6.json` itself (`-I dist`): `-I dist/lib` does not adopt
/// the `META6.json` one level above (measured with `raku`, which answers
/// "Could not find M"), so a `use lib` directory nobody pointed at a
/// distribution root never reads its parent.
fn resolve_module_from_meta6(base_path: &Path, module: &str) -> Option<std::path::PathBuf> {
    for meta_path in [base_path.join("META6.json")] {
        let Ok(content) = std::fs::read_to_string(&meta_path) else {
            continue;
        };
        let Ok(meta) = serde_json::from_str::<serde_json::Value>(&content) else {
            continue;
        };
        let Some(provides) = meta.get("provides").and_then(serde_json::Value::as_object) else {
            continue;
        };
        let Some(entry) = provides.get(module) else {
            continue;
        };
        let file = entry
            .as_str()
            .or_else(|| entry.get("file").and_then(serde_json::Value::as_str));
        let Some(file) = file else {
            continue;
        };
        let Some(prefix) = meta_path.parent() else {
            continue;
        };
        let source = prefix.join(file);
        if source.is_file() {
            return Some(source);
        }
    }
    None
}

/// Extract operator sub names (infix:<..>, prefix:<..>, etc.) that a
/// module exports with `is export` (DEFAULT or MANDATORY tag). Used by
/// `load_module` to populate `imported_operator_names` so EVAL can see
/// operators from imported modules without seeing non-exported subs.
/// Walks the already-parsed statements (fresh or from the precomp cache)
/// rather than re-reading and re-parsing the source file.
pub(super) fn extract_module_exported_operator_names(
    stmts: &[crate::ast::Stmt],
) -> Vec<String> {
    let mut out = Vec::new();
    for stmt in stmts {
        if let crate::ast::Stmt::SubDecl {
            name,
            is_export,
            export_tags,
            ..
        } = stmt
            && *is_export
            && export_tags
                .iter()
                .any(|t| t == "DEFAULT" || t == "MANDATORY")
        {
            let n = name.resolve();
            if n.starts_with("infix:<")
                || n.starts_with("prefix:<")
                || n.starts_with("postfix:<")
                || n.starts_with("circumfix:<")
                || n.starts_with("postcircumfix:<")
            {
                out.push(n);
            }
        }
    }
    out
}

/// Return the name of a top-level `unit module/package/class` statement
/// in `stmts`, if any. Used by `load_module` to track which unit module
/// is currently loading so exports can be mirrored under the module name.
pub(crate) fn detect_unit_package_name(stmts: &[crate::ast::Stmt]) -> Option<String> {
    // `unit module Widgets:ver<0.1>:auth<...>;` lowers to a synthetic block
    // holding the version/auth metadata call and the package itself: look
    // one level into it (it is never nested further).
    let flat = stmts.iter().flat_map(|s| match s {
        crate::ast::sequence!(inner) => inner.iter().collect::<Vec<_>>(),
        other => vec![other],
    });
    for s in flat {
        match s {
            crate::ast::Stmt::Package {
                name,
                is_unit: true,
                ..
            } => return Some(name.resolve()),
            // `unit class Foo;` (file-scoped body) has its own `is_unit`
            // flag on `ClassDecl`, distinct from `Stmt::Package` — DBIish's
            // driver classes (`unit class DBDish::Pg ... does
            // DBDish::Driver;`) are exactly this shape, and missing it here
            // left `unit_module_loading_stack` empty for a `use` reached
            // from inside such a class's own top-level body.
            crate::ast::Stmt::ClassDecl {
                name,
                is_unit: true,
                ..
            } => return Some(name.resolve()),
            _ => {}
        }
    }
    None
}

/// Build a `CompUnit::Repository::Installation::LazyDistribution` instance from an installed dist's
/// meta, with its "files" entries resolved to absolute paths under `prefix`.
fn build_inst_distribution(prefix: &str, meta_val: &Value) -> Value {
    use std::collections::HashMap;
    let prefix_path = Path::new(prefix);
    let resources_dir = prefix_path.join("resources");
    let mut resolved_files: ValueMap = ValueMap::default();
    if let Some(files_val) = meta_val.hash_get_str("files")
        && let ValueView::Hash(fmap) = files_val.view()
    {
        for (k, v) in fmap.iter() {
            let hash_id = v.to_string_value();
            // Determine full path based on key prefix
            let full_path = if k.starts_with("resources/") {
                resources_dir.join(&hash_id).to_string_lossy().to_string()
            } else {
                prefix_path.join(&hash_id).to_string_lossy().to_string()
            };
            resolved_files.insert(k.clone(), Value::str(full_path));
        }
    }
    let mut meta_map = match meta_val.view() {
        ValueView::Hash(m) => m.map.clone(),
        _ => ValueMap::default(),
    };
    meta_map.insert(
        "files".to_string(),
        Value::hash_with_data(Value::hash_arc(resolved_files)),
    );
    meta_map.insert("prefix".to_string(), Value::str(prefix.to_string()));
    let mut attrs = HashMap::new();
    attrs.insert(
        "meta".to_string(),
        Value::hash_with_data(Value::hash_arc(meta_map)),
    );
    attrs.insert("prefix".to_string(), Value::str(prefix.to_string()));
    Value::make_instance_without_destroy(
        crate::sym!("CompUnit::Repository::Installation::LazyDistribution"),
        attrs,
    )
}

/// Whether `decl_name` (a `VarDecl.name`, sigil-less for a scalar -- see
/// [`collect_module_own_dynamic_names`]) and `env_key` (an actual
/// `env` storage key, which keeps a scalar dynamic's `$` sigil at file
/// scope, e.g. `$*x` rather than `*x`) name the same dynamic variable.
/// Comparing both with every sigil character stripped sidesteps that
/// spelling difference instead of assuming either one (#8241).
fn dynamic_var_names_match(decl_name: &str, env_key: &str) -> bool {
    decl_name.trim_start_matches(['$', '@', '%', '&'])
        == env_key.trim_start_matches(['$', '@', '%', '&'])
}

/// The env keys of a `unit` compunit's own file-scope `my`/`state` variables.
/// These are lexical to the compunit, so they must not be left sharing an env
/// key with the loading scope — see [`LexicalState::unit_lexicals`](crate::runtime::lexical_state::LexicalState::unit_lexicals).
///
/// Only top-level declarations qualify: anything nested in a block already has
/// its own scope. `our` variables are package variables (legitimately shared),
/// `$*dynamic`s are dynamically scoped by definition, and an `is export`
/// variable is meant to reach the caller, so all three stay in `env`.
///
/// `@`/`%` compunit lexicals are included too (ADR-0039 slice 1) — see
/// `docs/adr/0039-container-lexicals-resolve-lexically.md`. Container
/// mutation in mutsu is write-through-the-shared-node (ADR-0013 §7,
/// `Value::with_array_inplace`/`with_hash_inplace`), not copy-on-write, so
/// moving a container into `unit_lexicals` does not detach `@a.push` from
/// the read chokepoint that already resolves it (`unit_scope_lexical`) —
/// the stale "every mutating method resolves by name out of `self.env`"
/// premise this comment used to record was corrected by that ADR.
/// See `todo/deep/module-file-scope-array-and-hash-still-share-the-caller.md`.
pub(super) fn collect_unit_lexical_names(stmts: &[crate::ast::Stmt]) -> Vec<String> {
    let mut names: Vec<String> = Vec::new();
    for s in crate::ast::scope_statements(stmts) {
        let crate::ast::Stmt::VarDecl {
            name,
            is_our,
            is_dynamic,
            is_export,
            constant,
            ..
        } = s
        else {
            continue;
        };
        if *is_our || *is_dynamic || *is_export || crate::qualified::is_qualified_str(name) {
            continue;
        }
        // A `constant` is NOT a compunit lexical, whichever way it is
        // spelled. [`Interpreter::collect_unit_package_scope_names`] owns
        // those: they keep their value in `module_scope_names` (and hence in
        // the package-keyed `module_scope_lexicals`, where the module's own
        // routines read them) and lose only their bare `env` binding.
        // Moving one into `unit_lexicals` instead takes it OUT of
        // `module_scope_names`, and the module's own routines then read it
        // as `Nil`.
        //
        // The `is_our` test above catches the bare `constant @a = ...`
        // spelling, which parses as `VarDecl { is_our: true }`, but NOT
        // `my constant @a = ...`, which parses with `is_our: false` — so
        // discriminate on the `__constant` trait the same way
        // `collect_unit_package_scope_names` does, rather than on a
        // scope keyword that only incidentally lines up.
        if constant.is_some() {
            continue;
        }
        // Anonymous container slots (`@__ANON_ARRAY__`/`%__ANON_HASH__`)
        // all share one name across every `my @ = EXPR`/`my % = EXPR`
        // declaration — each is a DISTINCT logical variable that merely
        // reuses the slot name, so it must never be treated as a single
        // stable compunit lexical (the same hazard PR #6711/1ec010ba8
        // fixed for in-place cell reassignment).
        if name.contains("__ANON") {
            continue;
        }
        // A scalar `my $x` is stored sigil-less (env key `x`); `@`/`%`/`&`
        // keep their sigil (`@a`/`%h`/`&f`). Twigils and compiler-internal
        // keys never start with a letter, `@`, `%` or `&`.
        if !name.chars().next().is_some_and(|c| {
            c.is_alphabetic()
                || c == '_'
                || c == '@'
                || c == '%'
                || (c == '&' && crate::env::is_user_variable_key(name))
                // The unit's own `$=data` (`declare_unit_data`).
                || name == "=data"
        }) {
            continue;
        }
        if !names.iter().any(|n| n == name) {
            names.push(name.clone());
        }
    }
    names
}

/// The env keys of a compunit's own file-scope `my $*name`/`my @*name`/
/// `my %*name` declarations (#8241) -- the dynamic-variable mirror of
/// [`collect_unit_lexical_names`], which explicitly EXCLUDES these
/// (a `$*dynamic` is "dynamically scoped by definition", so a plain `my`
/// vs `unit_lexicals` split does not apply to it).
///
/// That exclusion is right for a module that only WRITES an existing
/// dynamic the *caller* already declared (`$*PACKAGE_LOADED++` mutating a
/// caller-owned `my $*PACKAGE_LOADED`, #8229) -- the write must survive
/// the load. But a module's OWN `my $*x = ...` declaration is a different
/// case entirely: the module body runs against the CALLER's `env` (see
/// the big comment above `saved_plain_env`), so with no cleanup at all a
/// dynamic the module declares for ITSELF is simply left behind as a
/// permanent binding in the importer's scope once the load returns --
/// `EVAL q[use Own]; say $*MODULE_PRIVATE` printed the module's value
/// forever after, when real Raku says the name was never declared in the
/// importing scope at all.
///
/// Collected unconditionally (unlike `unit_lex_names`, which only matters
/// for a `unit`-declared compunit): a bare-file module with no `unit`
/// statement leaks its own dynamics the same way, for the same reason
/// (the whole body still runs against the caller's `env`).
pub(super) fn collect_module_own_dynamic_names(stmts: &[crate::ast::Stmt]) -> Vec<String> {
    let mut names: Vec<String> = Vec::new();
    for s in crate::ast::scope_statements(stmts) {
        let crate::ast::Stmt::VarDecl {
            name,
            is_our,
            is_dynamic,
            is_export,
            ..
        } = s
        else {
            continue;
        };
        if !*is_dynamic || *is_our || *is_export || crate::qualified::is_qualified_str(name) {
            continue;
        }
        if !names.iter().any(|n| n == name) {
            names.push(name.clone());
        }
    }
    names
}

/// The file-scope `constant` and `enum`-value names a `unit` compunit
/// declares. Like [`crate::runtime::run_modules::collect_unit_lexical_names`] these must not
/// stay visible under a plain `env` key once the load finishes — the module
/// body runs in the CALLER's env, so `constant FOO = 42` inside
/// `unit module M` otherwise leaves a bare `FOO` resolvable in whatever
/// scope triggered the load (#7787), and in a transitively-`use`d module it
/// leaks two levels out. rakudo makes them package symbols of `M` visible
/// only as `M::FOO`.
///
/// Unlike the `my` variables above, these are NOT moved into `unit_lexicals`:
/// they stay in `module_scope_names` (and hence in the package-keyed
/// `module_scope_lexicals`), which is where the module's own routines already
/// read them from. Only the `env` binding goes.
///
/// `our constant` / `our enum` are collected too. That is not an oversight:
/// measured against rakudo v2026.07, `our constant OUR-CONST` in a
/// `unit module` is exactly as invisible to the importer as the bare form
/// (both resolve only as `M::OUR-CONST`), so the `our`-versus-bare
/// discriminator #7787 expected to need does not arise here.
///
/// `is export` declarations are excluded — those are meant to reach the
/// caller, and `import_module` already owns their lifetime.
///
/// Only `unit` compunits qualify. A module file with no `unit` declarator
/// (`modules/Log-Async/lib/Log/Async.rakumod`, whose `enum Loglevels` sits at
/// file scope beside a braced `class Log::Async { ... }`) makes those names
/// visible to the importer under rakudo too, so removing them there would be
/// a divergence rather than a fix.
pub(super) fn collect_unit_package_scope_names(stmts: &[crate::ast::Stmt]) -> Vec<String> {
    let mut names: Vec<String> = Vec::new();
    let mut push = |name: &str| {
        if crate::qualified::is_qualified_str(name) || name.contains("__ANON") {
            return;
        }
        let bare = name
            .strip_prefix(['@', '%', '&', '$', crate::runtime::term_names::TERM_PREFIX])
            .unwrap_or(name);
        if !bare
            .chars()
            .next()
            .is_some_and(|c| c.is_alphabetic() || c == '_')
        {
            return;
        }
        if !names.iter().any(|n| n == name) {
            names.push(name.to_string());
        }
    };
    // Only declarations AFTER the `unit` statement belong to the unit's
    // package. A `constant`/`enum` written before `unit class Foo;` sits in
    // the compunit's mainline (GLOBAL), so rakudo leaves it visible to the
    // importer (Dist::META's `constant %phases-eq` read by its test).
    let after_unit = stmts
        .iter()
        .position(|s| {
            matches!(
                s,
                crate::ast::Stmt::Package { is_unit: true, .. }
                    | crate::ast::Stmt::ClassDecl { is_unit: true, .. }
            )
        })
        .map_or(0, |i| i + 1);
    // `unit class Foo;` (unlike `unit module`/`unit package`) wraps the rest
    // of the file in its own `ClassDecl` body rather than leaving it as
    // sibling statements, so the unit's declarations live there.
    let unit_class_body = stmts.iter().find_map(|s| match s {
        crate::ast::Stmt::ClassDecl {
            is_unit: true,
            body,
            ..
        } => Some(body.as_slice()),
        _ => None,
    });
    for s in stmts[after_unit..]
        .iter()
        .chain(unit_class_body.unwrap_or_default())
    {
        match s {
            crate::ast::Stmt::VarDecl {
                name,
                is_export: _,
                is_dynamic,
                constant,
                ..
            } => {
                // A `constant` parses to `VarDecl { is_our: true, .. }` with
                // a `__constant` trait; `is_our` alone cannot tell it from an
                // ordinary `our $x`, which is a package variable the loading
                // scope may legitimately share.
                if *is_dynamic || !constant.is_some() {
                    continue;
                }
                // A sigil-less constant is stored under its term key
                // (#9962); that is the `env` entry to drop.
                if crate::runtime::term_names::is_term_constant_decl(name, *constant) {
                    push(&crate::runtime::term_names::term_key(name));
                } else {
                    push(name);
                }
            }
            crate::ast::Stmt::EnumDecl {
                name,
                variants,
                is_export,
                ..
            } => {
                if *is_export {
                    continue;
                }
                push(name.as_str());
                for (variant, _) in variants {
                    push(variant);
                }
            }
            _ => {}
        }
    }
    names
}

/// The env keys of a compunit's file-scope `my constant`s. Such a constant
/// is lexical to the compunit in every file, `unit` or not: unlike a bare
/// `constant` (an `our` one, which the importer's `EVAL` can still reach), it
/// is no symbol of any package. The module body runs in the loader's env, so
/// the key is dropped there after the load and the value stays in
/// `module_scope_names` for the module's own routines (#14330).
// Cost: O(n), n = the unit's top-level statements.
pub(super) fn collect_my_constant_names(stmts: &[crate::ast::Stmt]) -> Vec<String> {
    let mut names: Vec<String> = Vec::new();
    for s in crate::ast::scope_statements(stmts) {
        let crate::ast::Stmt::VarDecl {
            name,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            constant,
            ..
        } = s
        else {
            continue;
        };
        if !constant.is_some()
            || crate::qualified::is_qualified_str(name)
            || name.contains("__ANON")
        {
            continue;
        }
        let key = if crate::runtime::term_names::is_term_constant_decl(name, *constant) {
            crate::runtime::term_names::term_key(name)
        } else {
            name.clone()
        };
        if !names.contains(&key) {
            names.push(key);
        }
    }
    names
}

/// The env keys of a `unit` compunit's own ordinary `our` variables
/// (`our $x` / `our @a` / `our %h`, exported or not), declared after its
/// `unit` statement. A `constant` (also `is_our`) and an `our $*x` are
/// excluded; see [`collect_unit_package_scope_names`] for the
/// constant case and the "after `unit`" rule.
// Cost: O(n), n = the unit's top-level statements.
pub(super) fn collect_unit_our_var_names(stmts: &[crate::ast::Stmt]) -> Vec<String> {
    let after_unit = stmts
        .iter()
        .position(|s| {
            matches!(
                s,
                crate::ast::Stmt::Package { is_unit: true, .. }
                    | crate::ast::Stmt::ClassDecl { is_unit: true, .. }
            )
        })
        .map_or(0, |i| i + 1);
    let mut names: Vec<String> = Vec::new();
    for s in crate::ast::scope_statements(&stmts[after_unit..]) {
        let crate::ast::Stmt::VarDecl {
            name,
            is_our: true,
            is_dynamic: false,
            constant,
            ..
        } = s
        else {
            continue;
        };
        if constant.is_some()
            || crate::qualified::is_qualified(crate::symbol::Symbol::intern(name))
            || name.contains("__ANON")
        {
            continue;
        }
        let bare = name.strip_prefix(['@', '%', '&']).unwrap_or(name);
        if bare
            .chars()
            .next()
            .is_some_and(|c| c.is_alphabetic() || c == '_')
            && !names.iter().any(|n| n == name)
        {
            names.push(name.clone());
        }
    }
    names
}

/// Whether the qualified package/type name `target` is `module` itself or
/// something nested under it, rather than something `module` reached
/// through one of its own `use` statements.
fn package_is_owned_by(target: &str, module: &str) -> bool {
    target == module
        || target
            .strip_prefix(module)
            .is_some_and(crate::qualified::is_type_capture)
}

impl crate::runtime::module_state::ModuleState {
    /// This interpreter's bundled-battery search paths: the process-wide scan
    /// ([`crate::bundle_paths::shared`]), taken on first use.
    // Cost: O(1) after the first call, which is the scan's O(d),
    // d = bundled distributions.
    pub(crate) fn bundled_lib_paths(&self) -> &Arc<Vec<String>> {
        self.bundled_lib_paths
            .get_or_init(crate::bundle_paths::shared)
    }

    /// Search `paths` as this interpreter's bundled batteries instead of the
    /// discovered bundle, and have the parser search them too.
    // Cost: O(1).
    pub(crate) fn pin_bundled_lib_paths(&mut self, paths: Vec<String>) {
        self.bundled_lib_paths = std::sync::OnceLock::from(Arc::new(paths));
        self.bundle_pinned = true;
    }
}

impl crate::runtime::module_state::ModuleState {
    /// The bundled batteries, the implicit tail behind the visible chain.
    // Cost: O(d * e), d = bundled distributions, e = extension candidates.
    pub(super) fn probe_bundled(&self, module: &str) -> Option<std::path::PathBuf> {
        // Nothing implicit sits between the explicit chain and the bundled
        // batteries: like Rakudo, neither the script's own directory nor a
        // `packages/` tree above it is searched (#11213). Either would let a
        // stray file next to — or anywhere above — a script silently shadow a
        // bundled module. Roast's `Test::Util` is reached through the test
        // files' own `use lib $?FILE.IO.parent(2).add('packages/Test-Helpers')`.
        // Bundled batteries are the lowest-priority source, so an explicit
        // `use lib`/`-I`/`MUTSULIB` module or an `mzef`-installed (site-repo)
        // version always shadows the bundled copy (BATTERIES.md §3/§6).
        let base_name = module.replace("::", "/");
        self.bundled_lib_paths().iter().find_map(|base| {
            let base_path = Path::new(base.as_str());
            [".rakumod", ".pm6", ".pm"]
                .iter()
                .map(|ext| base_path.join(format!("{base_name}{ext}")))
                .find(|path| crate::bundle_paths::source_exists(path))
        })
    }
}

/// `$!.filename` of a syntax error in a module is the module's file.
// Cost: O(1).
pub(super) fn name_the_module_file(err: &RuntimeError, file: &str) {
    if let Some(ValueView::Instance { attributes, .. }) = err.exception.as_deref().map(Value::view) {
        attributes.insert_if_absent("filename".to_string(), Value::str_from(file));
    }
}
