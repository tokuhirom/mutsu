use super::*;
use crate::value::ValueMap;

impl Interpreter {
    /// A `%?RESOURCES` entry (`Distribution::Resource`) splits the file's text,
    /// not its path: swap such a receiver of `.split` for its content. Any other
    /// receiver or method is returned untouched.
    // Cost: O(1) for any other receiver; O(f) for a resource, f = file size.
    pub(crate) fn resource_split_target(
        &mut self,
        target: Value,
        method: &str,
    ) -> Result<Value, RuntimeError> {
        if method == "split"
            && matches!(target.view(), ValueView::Instance { class_name, .. }
                if class_name == crate::sym!("Distribution::Resource"))
        {
            return self.call_method_with_values(target, "slurp", vec![]);
        }
        Ok(target)
    }

    /// Build `%?RESOURCES` from the source file attached to the executing code.
    /// This is the most precise context for a routine compiled in a module:
    /// runtime package state can still refer to the module that triggered a
    /// load, while the code object retains the module that owns the routine.
    pub(crate) fn build_resources_for_source_file(
        &self,
        source_file: Option<crate::symbol::Symbol>,
    ) -> Option<Value> {
        let dist = self.source_distribution(source_file?)?;
        Some(self.build_resources_from_dist(&dist))
    }

    /// Build the %?RESOURCES hash for the current package/distribution context.
    /// Looks up the distribution for the current package (or falls back to current_distribution)
    /// and returns a Hash mapping resource names to their absolute paths on disk.
    pub(crate) fn build_resources_for_package(&self) -> Value {
        // `%?RESOURCES` is lexically tied to the compilation unit whose source
        // contains the token, i.e. the module of the *currently executing*
        // routine — not whichever module is currently being loaded. So the
        // innermost routine-stack frame whose package owns a distribution wins.
        // This matters when one module's load-time code (e.g. a `constant`
        // initializer) calls into another module whose method reads
        // `%?RESOURCES` — MIME::Types.new being the canonical case: it runs
        // while the *outer* module is still loading, so `current_distribution`
        // would otherwise (incorrectly) point at the outer module's dist.
        //
        // Priority 1: the executing routine's defining package (innermost first).
        // Only frames pushed since the in-progress module load began count: a
        // module's own mainline / `BEGIN` runs with NO frame of its own, so the
        // innermost frame is then the caller that triggered the load (e.g. the
        // routine running `require`), whose distribution is the wrong answer.
        // `OpenSSL::NativeLib`'s `BEGIN … %?RESOURCES<libraries.json>.slurp` is
        // exactly that shape, and it is what stopped HTTP::UserAgent from
        // loading IO::Socket::SSL for an https request.
        let floor = self
            .module
            .current_distribution_frame_floor
            .min(self.routine_stack.len());
        for frame in self.routine_stack[floor..].iter().rev() {
            // A named sub's frame carries the file it was defined in
            // (`def_file`, from `SubData::source_file`). That is a more
            // precise key than `frame.package`: a module file with no `unit
            // module` declaration compiles its top-level subs under the
            // generic "GLOBAL" package (see `run_modules.rs`), so
            // `package_distributions["GLOBAL"]` is last-loaded-module-wins —
            // whichever OTHER bare module happens to `use` most recently
            // clobbers the entry, and a sub from an unrelated distribution
            // then resolves `%?RESOURCES` against the wrong one (seen with
            // Cro::HTTP::Router's `resources-from %?RESOURCES` inside a
            // caller-defined `sub` exported from its own distribution).
            // Resolving straight from the routine's own source file -- the
            // distribution its repository described when it loaded the file
            // (#20658) -- sidesteps the shared-key collision entirely.
            if let Some(file) = frame.def_file
                && let Some(dist) = self.source_distribution(file)
            {
                return self.build_resources_from_dist(&dist);
            }
            if let Some(dist) = self
                .module
                .world.package_distributions.read()
                .get(frame.package.as_str())
            {
                return self.build_resources_from_dist(&dist.clone());
            }
        }
        // Priority 2: current_distribution (set during module loading) — the
        // right answer for top-level module code that is not inside any routine.
        if let Some(dist) = &self.module.current_distribution {
            return self.build_resources_from_dist(&dist.clone());
        }
        // Priority 3: Look up by current package
        if let Some(dist) = self
            .module
            .world.package_distributions.read()
            .get(&self.current_package())
        {
            return self.build_resources_from_dist(&dist.clone());
        }
        // Outside any distribution Rakudo's `%?RESOURCES` is `Nil`, not an empty Hash.
        Value::NIL
    }

    fn build_resources_from_dist(&self, dist: &Value) -> Value {
        let meta = match dist.view() {
            ValueView::Instance { attributes, .. } => {
                attributes.as_map().get("meta").cloned().unwrap_or(Value::NIL)
            }
            _ => Value::NIL,
        };
        let prefix = match meta.view() {
            ValueView::Hash(map) => map
                .get("prefix")
                .map(|v| v.to_string_value())
                .unwrap_or_default(),
            _ => String::new(),
        };
        // If the dist has a "files" hash (installation repo), use it to resolve resource paths.
        // The files hash maps "resources/config.txt" -> "/inst-prefix/resources/HASH.txt"
        let files_val = match meta.view() {
            ValueView::Hash(map) => map.get("files").cloned(),
            _ => None,
        };
        let resources_val = match meta.view() {
            ValueView::Hash(map) => map.get("resources").cloned().unwrap_or(Value::NIL),
            _ => Value::NIL,
        };
        let mut result: ValueMap = ValueMap::default();
        match resources_val.view() {
            ValueView::Array(arr, _) => {
                for item in arr.iter() {
                    let key = item.to_string_value();
                    // Check files hash first (installation repo)
                    let files_key = format!("resources/{key}");
                    if let Some(ref fv) = files_val
                        && let Some(path_val) = fv.hash_get_str(&files_key)
                    {
                        // IO::Path-like entry: `%?RESOURCES<x>.slurp` works
                        // (rakudo's Distribution::Resource — License::SPDX
                        // slurps its licenses.json this way).
                        result.insert(
                            key,
                            self.make_resource_instance(&path_val.to_string_value()),
                        );
                        continue;
                    }
                    let actual_path = if key.starts_with("libraries/") {
                        let lib_name = key.strip_prefix("libraries/").unwrap_or(&key);
                        let libraries_dir = std::path::Path::new(&prefix)
                            .join("resources")
                            .join("libraries");
                        let platform_name = super::methods_distribution_helpers::library_resource_file_name(
                            &libraries_dir,
                            lib_name,
                        );
                        if prefix.is_empty() {
                            format!("resources/libraries/{platform_name}")
                        } else {
                            format!("{prefix}/resources/libraries/{platform_name}")
                        }
                    } else if prefix.is_empty() {
                        format!("resources/{key}")
                    } else {
                        format!("{prefix}/resources/{key}")
                    };
                    result.insert(key, self.make_resource_instance(&actual_path));
                }
            }
            // A synthesized distribution's resources: each file found under
            // its `resources/`, keyed by its path below it.
            ValueView::Hash(map) => {
                for (k, v) in map.iter() {
                    let entry = match v.view() {
                        ValueView::Str(_) => self.make_resource_instance(&v.to_string_value()),
                        _ => v.clone(),
                    };
                    result.insert(k.clone(), entry);
                }
                // `libraries/<name>` names a native library by its
                // platform-neutral name (`%?RESOURCES<libraries/pdf>` for
                // `libraries/pdf.dll`), as for a declared resource.
                for (k, v) in map.iter() {
                    let Some(file) = k.strip_prefix("libraries/") else {
                        continue;
                    };
                    let path = v.to_string_value();
                    let Some(libraries_dir) = Path::new(&path).parent() else {
                        continue;
                    };
                    let stem = file.split('.').next().unwrap_or(file);
                    for name in [Some(stem), stem.strip_prefix("lib")].into_iter().flatten() {
                        let alias = format!("libraries/{name}");
                        if name != file
                            && !result.contains_key(&alias)
                            && super::methods_distribution_helpers::library_resource_file_name(
                                libraries_dir,
                                name,
                            ) == file
                        {
                            result.insert(alias, self.make_resource_instance(&path));
                        }
                    }
                }
            }
            _ => {}
        }
        // Rakudo's `%?RESOURCES` is a `Distribution::Resources` object that
        // behaves as an Associative; carry the type name so `.^name` and type
        // constraints (`has Distribution::Resources $.resources`) see it.
        let mut data: crate::value::HashData = result.into();
        data.declared_type = Some("Distribution::Resources".to_string());
        // ...whose `AT-KEY` answers a Resource for every key, path-less when
        // the distribution declares none (#15816).
        data.default = Some(Box::new(self.make_pathless_resource_instance()));
        Value::hash_with_data(Value::hash_arc(data))
    }

    /// Resolve the distribution for a routine's defining package when compiling
    /// its body on-the-fly (`$?DISTRIBUTION` in the body is a compile-time
    /// constant). Tries the exact package, then progressively shorter `::`
    /// prefixes: a method of a nested package/role (e.g. `Zef::Pluggable`) or a
    /// role composed into another package inherits the distribution recorded for
    /// its enclosing module (`Zef`), which is the compilation unit that owns the
    /// source file. Falls back to the currently-loading distribution.
    pub(crate) fn resolve_package_distribution(&self, pkg: &str) -> Option<Value> {
        if let Some(dist) = self.module.world.package_distributions.read().get(pkg) {
            return Some(dist.clone());
        }
        for rest in crate::qualified::package_ancestors(crate::qualified::known_symbol(pkg)).skip(1)
        {
            if let Some(dist) = self.module.world.package_distributions.read().get(rest.as_str()) {
                return Some(dist.clone());
            }
        }
        self.module.current_distribution.clone()
    }

    /// The distribution of the loaded module file `source_file`, as the
    /// repository that loaded it described it (#20658). `None` for a file no
    /// repository loaded: the program, `-e`, an `EVAL`.
    // Cost: O(1), one table probe.
    fn source_distribution(&self, source_file: crate::symbol::Symbol) -> Option<Value> {
        self.module
            .world
            .source_distributions
            .read()
            .get(source_file.as_str())
            .cloned()
    }

    /// The distribution a FileSystem repository rooted at `root` describes,
    /// as rakudo's does: the `META6.json` at its root when there is one
    /// (`-I dist`), whose declared resources sit under `root/resources`
    /// whether or not they exist; otherwise one synthesized from the root
    /// (`-I dist/lib`), whose resources are the files under
    /// `root/../resources`. A `META6.json` outside the root is never read.
    // Cost: O(m) to read the root's `META6.json`, m = its size; the
    // synthesized one is O(f), f = files under the lib and resources dirs.
    pub(super) fn distribution_at_repo_root(root: &Path) -> Value {
        if let Ok(content) = fs::read_to_string(root.join("META6.json"))
            && let Some(dist) =
                Self::build_distribution_from_meta(&content, &root.to_string_lossy())
        {
            return dist;
        }
        Self::build_distribution_from_lib_dir(root)
    }

    fn build_distribution_from_meta(json_content: &str, dist_prefix: &str) -> Option<Value> {
        let mut meta_hash = Self::parse_meta6_json(json_content)?;
        Self::normalize_meta_identity(&mut meta_hash);
        // Store the distribution prefix in meta so %?RESOURCES can build absolute paths.
        meta_hash.insert("prefix".to_string(), Value::str(dist_prefix.to_string()));
        Some(Self::repository_distribution(meta_hash))
    }

    fn build_distribution_from_lib_dir(lib_dir: &Path) -> Value {
        let mut meta = ValueMap::default();
        let lib_path = lib_dir.to_string_lossy().to_string();
        meta.insert("name".to_string(), Value::str(lib_path));
        meta.insert("ver".to_string(), Value::str("*".to_string()));
        meta.insert("api".to_string(), Value::str("*".to_string()));
        meta.insert("auth".to_string(), Value::str(String::new()));
        let provides = Self::scan_lib_provides(lib_dir);
        meta.insert("provides".to_string(), provides);
        let resources_dir = lib_dir.parent().map(|p| p.join("resources"));
        let resources = if let Some(ref rd) = resources_dir
            && rd.exists()
        {
            Self::scan_resources(rd)
        } else {
            Value::hash_with_data(Value::hash_arc(ValueMap::default()))
        };
        meta.insert("resources".to_string(), resources);
        Self::repository_distribution(meta)
    }

    /// The `CompUnit::Repository::Distribution` a module's `$?DISTRIBUTION`
    /// is: its `meta` (which carries the distribution's `prefix`, so
    /// `%?RESOURCES` can build absolute paths).
    fn repository_distribution(meta: ValueMap) -> Value {
        let mut attrs = HashMap::new();
        attrs.insert(
            "meta".to_string(),
            Value::hash_with_data(Value::hash_arc(meta)),
        );
        Value::make_instance_without_destroy(
            crate::symbol::Symbol::intern("CompUnit::Repository::Distribution"),
            attrs,
        )
    }

    fn scan_lib_provides(lib_dir: &Path) -> Value {
        let mut provides = ValueMap::default();
        let extensions = [".rakumod", ".pm6", ".pm"];
        if let Ok(entries) = std::fs::read_dir(lib_dir) {
            for entry in entries.flatten() {
                let path = entry.path();
                if path.is_file() {
                    for ext in &extensions {
                        if let Some(name) = path.file_name().and_then(|n| n.to_str())
                            && let Some(stem) = name.strip_suffix(ext)
                        {
                            let module_name = stem.replace('/', "::");
                            let relative = format!("lib/{}", name);
                            provides.insert(module_name, Value::str(relative));
                        }
                    }
                }
            }
        }
        Value::hash_with_data(Value::hash_arc(provides))
    }

    /// The files under a synthesized distribution's `resources/`, keyed by
    /// their path below it (`libraries/x.so`), each to its absolute path.
    // Cost: O(f), f = files under the directory.
    fn scan_resources(resources_dir: &Path) -> Value {
        fn walk(dir: &Path, base: &Path, files: &mut ValueMap, depth: usize) {
            // Bounded: a resources tree is shallow, and a link cycle must not
            // recurse without end.
            if depth > 16 {
                return;
            }
            let Ok(entries) = std::fs::read_dir(dir) else {
                return;
            };
            for entry in entries.flatten() {
                let path = entry.path();
                if path.is_dir() {
                    walk(&path, base, files, depth + 1);
                } else if path.is_file()
                    && let Ok(key) = path.strip_prefix(base)
                {
                    let absolute = std::path::absolute(&path).unwrap_or(path.clone());
                    files.insert(
                        key.to_string_lossy().to_string(),
                        Value::str(absolute.to_string_lossy().to_string()),
                    );
                }
            }
        }
        let mut files = ValueMap::default();
        walk(resources_dir, resources_dir, &mut files, 0);
        Value::hash_with_data(Value::hash_arc(files))
    }

    /// Check for unresolved package/class stubs at program end.
    /// Throws X::Package::Stubbed if any stubs remain.
    pub(crate) fn check_unresolved_stubs(&mut self) -> Result<(), RuntimeError> {
        self.check_unresolved_stubs_excluding(&std::collections::HashSet::new())
    }

    /// Like `check_unresolved_stubs`, but ignores any stub whose name is in
    /// `exclude`. Used by EVAL: an EVAL'd string is its own compilation unit
    /// and must only report stubs it introduced itself — stubs that were
    /// already pending in the outer program will be defined later in that
    /// outer unit (class decls install at BEGIN time in raku), so they are
    /// not the EVAL's concern.
    ///
    /// A name already reported by a previous call is skipped too (tracked in
    /// `reported_stub_errors`, separate from `class_stubs`/`package_stubs`
    /// themselves — the name is STILL a stub for every class-system purpose,
    /// e.g. a later `class B is A {}` composition check must still see it as
    /// unresolved; only its *error* has already fired once). rakudo raises
    /// this once per compilation unit at CHECK time, so a stub that was
    /// already reported (e.g. by an inner EVAL whose caller caught the error)
    /// must not be reported again by an outer/later check — otherwise a
    /// `try { EVAL('role Bottle[::T] {...}; class Wine {...}; Bottle[Wine].new')
    /// ; CATCH { ... } }` that handles the error still aborts the whole
    /// program later, when the top-level end-of-program check finds the same
    /// never-defined `Wine` stub still sitting in the registry.
    pub(crate) fn check_unresolved_stubs_excluding(
        &mut self,
        exclude: &std::collections::HashSet<String>,
    ) -> Result<(), RuntimeError> {
        let mut unresolved: Vec<String> = Vec::new();
        for name in &self.registry().class_stubs {
            if !exclude.contains(name) && !self.registry().reported_stub_errors.contains(name) {
                unresolved.push(name.clone());
            }
        }
        for name in &self.registry().package_stubs {
            if !exclude.contains(name) && !self.registry().reported_stub_errors.contains(name) {
                unresolved.push(name.clone());
            }
        }
        if unresolved.is_empty() {
            return Ok(());
        }
        unresolved.sort();
        for name in &unresolved {
            self.registry_mut()
                .reported_stub_errors
                .insert(name.clone());
        }
        // `unresolved` holds REGISTRY storage names, which for a lexically-
        // scoped stub (`my class A {...}`) is mangled (ADR-0047 P1:
        // `Foo\u{0}<decl-id>`) — show the user-facing bare name in both the
        // message and the `.packages` attribute (`roast/S32-exceptions/misc2.t`).
        let display_names: Vec<String> = unresolved
            .iter()
            .map(|n| crate::value::user_facing_type_name(n).into_owned())
            .collect();
        let names_list = display_names
            .iter()
            .map(|n| format!("    {}", n))
            .collect::<Vec<_>>()
            .join("\n");
        let message = format!(
            "The following packages were stubbed but not defined:\n{}",
            names_list
        );
        let mut attrs = std::collections::HashMap::new();
        attrs.insert(
            "packages".to_string(),
            Value::array(display_names.into_iter().map(Value::str).collect()),
        );
        attrs.insert("message".to_string(), Value::str(message.clone()));
        let ex = Value::make_instance(crate::symbol::Symbol::intern("X::Package::Stubbed"), attrs);
        let mut err = RuntimeError::new(message);
        err.exception = Some(Box::new(ex));
        Err(err)
    }
}

#[cfg(test)]
mod tests {
    use super::Interpreter;

    #[test]
    fn preprocess_count_skip_skips_only_next_test() {
        let src = "#?rakudo 1 skip 'reason'\n{\n    is EVAL('$bar'), Any, 'x'\n    is 42, 42, 'still runs';\n}\nsay 42;\n";
        let out = Interpreter::preprocess_roast_directives(src);
        assert!(out.contains("skip 'reason', 1;"));
        assert!(!out.contains("is EVAL('$bar'), Any, 'x'"));
        assert!(out.contains("is 42, 42, 'still runs';"));
        assert!(out.contains("say 42;"));
    }

    #[test]
    fn preprocess_block_skip_consumes_entire_block() {
        let src = "#?rakudo skip 'reason'\n{\n    is EVAL('$bar'), Any, 'x'\n}\nsay 42;\n";
        let out = Interpreter::preprocess_roast_directives(src);
        assert!(out.contains("skip 'reason', 1;"));
        assert!(!out.contains("is EVAL('$bar'), Any, 'x'"));
        assert!(out.contains("say 42;"));
    }

    #[test]
    fn preprocess_rakudo_eval_skips_the_following_block() {
        let src = "use Test; plan 2;\n#?rakudo eval\n{\n    pass 'one';\n    flunk 'two';\n}\n";
        let out = Interpreter::preprocess_roast_directives(src);
        assert_eq!(out.matches("skip 'Rakudo-only eval', 1;").count(), 2);
        assert!(!out.contains("pass 'one'"));
        assert!(!out.contains("flunk 'two'"));
    }

    #[test]
    fn preprocess_block_skip_counts_tap_ok_as_test_assertion() {
        let src = "#?rakudo skip 'reason'\n{\n    tap-ok $s, [1], 'tap';\n    ok True, 'ok';\n}\n";
        let out = Interpreter::preprocess_roast_directives(src);
        assert_eq!(out.matches("skip 'reason', 1;").count(), 2);
        assert!(!out.contains("tap-ok $s, [1], 'tap';"));
        assert!(!out.contains("ok True, 'ok';"));
    }

    #[test]
    fn preprocess_rakudo_todo_emits_bare_reason() {
        let src = "#?rakudo todo 'NYI'\nok True, 'still runs';\n#?rakudo 2 todo 'later'\nis 42, 42, 'also runs';\n";
        let out = Interpreter::preprocess_roast_directives(src);
        // The reason is emitted bare: `use Test` loads rakudo's own module,
        // which has no "drop the annotation if it passes" convention (#7566).
        assert!(out.contains("todo 'NYI', 1;"), "output: {out}");
        assert!(out.contains("todo 'later', 2;"), "output: {out}");
    }

    #[test]
    fn eval_q_bracket_statement_list_runs_declaration_then_assertion() {
        let mut interp = Interpreter::new();
        interp.set_immediate_stdout(false);
        let result = interp.run(
            "use Test; plan 1; EVAL q[[my $sub = sub () { 42 }; is [$sub()], [42], 'q-bracket eval';]];",
        );
        assert!(result.is_ok(), "run failed: {:?}", result.err());
        assert!(
            interp.output_sink().output.contains("1..1"),
            "output: {}",
            interp.output_sink().output
        );
        assert!(
            interp
                .output_sink()
                .output
                .contains("ok 1 - q-bracket eval"),
            "output: {}",
            interp.output_sink().output
        );
    }

    #[test]
    fn rakudo_todo_passes_keep_todo_annotation() {
        let mut interp = Interpreter::new();
        interp.set_immediate_stdout(false);
        // run() only applies fudge when MUTSU_FUDGE is set; preprocess explicitly
        // so the test exercises the fudge pipeline regardless of the env gate.
        let src = Interpreter::preprocess_roast_directives(
            "use Test; plan 1;\n#?rakudo todo 'NYI'\nok True, 'pass';",
        );
        let result = interp.run(&src);
        assert!(result.is_ok(), "run failed: {:?}", result.err());
        // A passing `#?rakudo todo` keeps the annotation: mutsu reports it the
        // way rakudo's own `Test` does (#7566).
        assert_eq!(
            interp.output_sink().output,
            "1..1\nok 1 - pass # TODO NYI\n"
        );
    }

    #[test]
    fn rakudo_todo_failures_keep_todo_annotation() {
        let mut interp = Interpreter::new();
        interp.set_immediate_stdout(false);
        // run() only applies fudge when MUTSU_FUDGE is set; preprocess explicitly
        // so the test exercises the fudge pipeline regardless of the env gate.
        let src = Interpreter::preprocess_roast_directives(
            "use Test; plan 1;\n#?rakudo todo 'NYI'\nok False, 'fail';",
        );
        let result = interp.run(&src);
        assert!(result.is_ok(), "run failed: {:?}", result.err());
        assert!(
            interp
                .output_sink()
                .output
                .starts_with("1..1\nnot ok 1 - fail # TODO NYI\n"),
            "output: {}",
            interp.output_sink().output
        );
    }

    // END phasers must run even after die() or exit().
    // Spec: raku-doc/doc/Language/phasers.rakudoc (END runs "at runtime, ALAP, only ever runs once")
    // Roast: roast/integration/error-reporting.t line 99 ("END phasers are run after die()")
    // Roast: roast/S04-phasers/end.t line 53 ("exit does not prevent running of END blocks")

    #[test]
    fn end_phaser_runs_after_die() {
        let mut interp = Interpreter::new();
        interp.set_immediate_stdout(false);
        let result = interp.run("END { say 'end-ran' }; die 'boom';");
        assert!(result.is_err(), "die should propagate as error");
        assert_eq!(interp.output_sink().output, "end-ran\n");
    }

    #[test]
    fn end_phaser_runs_after_exit() {
        let mut interp = Interpreter::new();
        interp.set_immediate_stdout(false);
        let result = interp.run("END { say 'end-ran' }; exit;");
        assert!(result.is_ok());
        assert_eq!(interp.output_sink().output, "end-ran\n");
    }

    #[test]
    fn end_phaser_runs_after_exit_with_code() {
        let mut interp = Interpreter::new();
        interp.set_immediate_stdout(false);
        let result = interp.run("END { say 'end-ran' }; exit(5);");
        assert!(result.is_ok());
        assert_eq!(interp.exit_code(), 5);
        assert_eq!(interp.output_sink().output, "end-ran\n");
    }

    #[test]
    fn end_phaser_runs_in_reverse_order() {
        let mut interp = Interpreter::new();
        interp.set_immediate_stdout(false);
        let result = interp.run("END { print 'A' }; END { print 'B' }; END { print 'C' };");
        assert!(result.is_ok());
        assert_eq!(interp.output_sink().output, "CBA");
    }

    #[test]
    fn end_phaser_reverse_order_with_die() {
        let mut interp = Interpreter::new();
        interp.set_immediate_stdout(false);
        let result = interp.run("END { print 'A' }; END { print 'B' }; die 'x';");
        assert!(result.is_err());
        assert_eq!(interp.output_sink().output, "BA");
    }

    #[test]
    fn end_phaser_runs_on_normal_completion() {
        let mut interp = Interpreter::new();
        interp.set_immediate_stdout(false);
        let result = interp.run("say 'hello'; END { say 'end' };");
        assert!(result.is_ok());
        assert_eq!(interp.output_sink().output, "hello\nend\n");
    }

    #[test]
    fn die_preserves_exit_code_with_end_phaser() {
        let mut interp = Interpreter::new();
        interp.set_immediate_stdout(false);
        let result = interp.run("END { say 'end' }; die 'boom';");
        assert!(result.is_err());
        let err = result.unwrap_err();
        assert!(
            err.message.contains("boom"),
            "error message should contain 'boom'"
        );
    }
}
