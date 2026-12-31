use super::*;

impl Interpreter {







    /// Whether the innermost named routine running is a method of `package`
    /// (a `my class` declared now is lexical to that method, not part of
    /// the class body).
    // Cost: O(f), f = block frames above the innermost named routine.
    pub(crate) fn running_method_of(&self, package: crate::symbol::Symbol) -> bool {
        self.routine_stack
            .iter()
            .rev()
            .find(|frame| !frame.is_block)
            .is_some_and(|frame| frame.is_method && frame.package == package)
    }








    pub(crate) fn register_lexical_class(&mut self, name: String) {
        if let Some(scope) = self.types.lexical_class_scopes.last_mut() {
            scope.push(name.clone());
        }
        if let Some(set) = self.lexicals.block_declared_vars.last_mut() {
            set.insert(crate::symbol::Symbol::intern(&name));
        }
    }

    /// Record the env binding `name` holds BEFORE a lexical type declaration
    /// (`my class`/`my package`/`my role`, a `require` stub) overwrites it, in
    /// the innermost branch/loop-body scope, so `pop_loop_local_scope` puts it
    /// back -- or removes it -- when that body exits (#10594).
    ///
    /// A bare `{ ... }` block and an `EVAL` have scope exits of their own that
    /// take the bare-name binding away (`register_lexical_class` enrolls the
    /// name in `block_declared_vars`); an `if`/`unless`/`given`/`when` branch and a
    /// loop body only have the shadow-only restore of `loop_local_saved_env`,
    /// which is keyed by name and records a binding when it is first
    /// overwritten. A type name is bound by its declaring op rather than by a
    /// `SetLocalDecl`, so that op has to ask for the save itself, before its
    /// first env write -- the same ordering constraint as
    /// `save_type_meta_for_scope_exit`.
    ///
    /// First write wins, so a loop body that re-declares on every iteration
    /// still restores the value from before the loop. A no-op outside a
    /// branch/loop scope of the executing routine.
    // Cost: O(1) amortized (one set probe, plus one env probe and a name copy
    // the first time this scope sees `name`).
    pub(crate) fn save_lexical_type_binding_for_scope_exit(&mut self, name: &str) {
        let Some(scope) = self.topic_state.loop_local_saved_env.last() else {
            return;
        };
        let sym = crate::symbol::Symbol::intern(name);
        if scope.contains_key(&sym) {
            return;
        }
        let prev = self.env().get_sym(sym).cloned();
        if let Some(scope) = self.topic_state.loop_local_saved_env.last_mut() {
            scope.insert(sym, prev);
        }
    }

    /// Resolve a parent type reference (`is Foo`) through the current lexical env.
    /// A lexical parent may live in the registry under a mangled storage name; the
    /// env binds the bare name to that storage name, so `is Foo` links to the Foo
    /// visible in *this* scope rather than a same-named class from another scope.
    pub(crate) fn lexical_env_remap_name(&self, name: &str) -> String {
        // A qualified parent name addresses a package member before lexical
        // aliases. When a lexical child shadows that same source-facing name
        // (`module M { my class C is M::C {} }`), the env contains `M::C` as
        // the child's mangled binding, but the qualified spelling still names
        // the existing package class. Keep the qualified name when that
        // package member exists; namespaced lexical types with no package
        // member continue through the env remap below.
        if let Some(own) = self.package_type_behind_lexical(name) {
            return own.resolve();
        }
        if crate::qualified::is_qualified_str(name) {
            let registry = self.types.registry();
            if registry.classes.contains_key(name)
                || registry.roles.contains_key(name)
                || registry.enum_types.contains_key(name)
            {
                return name.to_string();
            }
        }
        if let Some(ValueView::Package(p)) = self.env().get(name).map(Value::view) {
            let resolved = p.resolve();
            // Only trust this as an ADR-0047 lexical-class remap when `resolved`
            // is unmistakably a mangled storage name (`Foo\u{0}<decl-id>`) — the
            // ONLY way `exec_register_class_op` ever binds a bare name to a
            // DIFFERENT string. Without this guard, ANY unrelated env entry
            // whose bare name happens to collide with the argument (e.g. a
            // user's own `my $default = Int;` aliases the bare name `default`
            // to the type object `Any` via `main_unqualified_name` — nothing to
            // do with `my class`) gets misread as a lexical-class alias. That
            // silently renamed the BUILT-IN trait name `default` in `my @a is
            // default(42)` to `"Any"`, so the `if trait_name == "default"`
            // branch in `exec_apply_var_trait_op` never ran and the container's
            // default was never tagged (`roast/S32-array/delete-adverb.t`).
            if resolved != name && resolved.contains('\u{0}') {
                return resolved;
            }
        }
        // A parameterized reference (`does R1[::T]`, `does R1[Bool]`) names
        // the lexical role by its base; remap that and keep the arguments.
        if let Some((base, args)) = name.split_once('[')
            && !base.is_empty()
        {
            let mapped = self.lexical_env_remap_name(base);
            if mapped != base {
                return format!("{mapped}[{args}");
            }
        }
        name.to_string()
    }

    /// Remap a freshly-registered role's recorded class parents through the
    /// lexical env (see `lexical_env_remap_name`). Mirrors the class-parent
    /// remapping in `exec_register_class_op` so a role's `is C0` links to the same
    /// (possibly mangled) lexical class that a class's `is C0` would.
    pub(crate) fn remap_role_parents_via_env(&mut self, name: &str) {
        let parents = self.types.registry().role_parents.get(name).cloned();
        if let Some(parents) = parents {
            let remapped: Vec<String> = parents
                .iter()
                .map(|p| self.lexical_env_remap_name(p))
                .collect();
            if remapped != parents {
                let mut reg = self.types.registry_mut();
                if let Some(v) = reg.role_parents.get_mut(name) {
                    *v = remapped;
                }
            }
        }
        // The most recently pushed candidate carries this declaration's own
        // parents (used for MRO construction); remap those too.
        let cand_parents = self
            .types.registry()
            .role_candidates
            .get(name)
            .and_then(|c| c.last())
            .map(|c| c.parents.clone());
        if let Some(cand_parents) = cand_parents {
            let remapped: Vec<String> = cand_parents
                .iter()
                .map(|p| self.lexical_env_remap_name(p))
                .collect();
            if remapped != cand_parents {
                let mut reg = self.types.registry_mut();
                if let Some(last) = reg.role_candidates.get_mut(name).and_then(|c| c.last_mut()) {
                    last.parents = remapped;
                }
            }
        }
    }









    /// Whether a lexically scoped type's source-facing name is visible from
    /// the current compilation unit. The registry keeps the type globally so
    /// escaped values retain their identity, but a type declared by an
    /// imported module must not become a package-qualified symbol in the
    /// importing unit. A same-compilation-unit declaration remains visible,
    /// including namespaced `my class` declarations. Exception classes under
    /// `X::` are package-qualified API even when their declaration uses `my`;
    /// a namespaced lexical type under an existing class (`my class A::B { }`)
    /// is likewise visible through that class's package (for example, a
    /// package-local test double), one declared in its body is not (#23766).
    pub(crate) fn my_scoped_type_visible_here(&self, fq_name: &str) -> bool {
        if !self.types.is_my_scoped_type_name(fq_name) {
            return true;
        }
        // A storage name (`A\0<decl-id>`) cannot be written: whoever holds one
        // has resolved the type already.
        if fq_name.contains('\0') {
            return true;
        }
        if fq_name == "X" || fq_name.starts_with("X::") {
            return true;
        }
        let type_package =
            crate::qualified::split_qualified(crate::qualified::known_symbol(fq_name))
                .map(|(head, tail)| (head.as_str(), tail.as_str()))
                .map(|(package, _)| package);
        let current_package = self.current_package();
        let method_class = self.types.method_class_stack_top_str();
        if let Some(type_package) = type_package
            && (current_package == type_package
                || type_package.starts_with(&format!("{current_package}::"))
                // Code in a package nested inside the declaring one (a
                // class's method in `module M { my role R {} class C {} }`)
                // sits in the lexical scope of the declaration.
                || current_package.starts_with(&format!("{type_package}::")))
        {
            return true;
        }
        if let Some(type_package) = type_package
            && method_class.is_some_and(|class| {
                class == type_package || type_package.starts_with(&format!("{class}::"))
            })
        {
            return true;
        }
        // A lexical type declared inside a `module`/`package`/`class` body is
        // still in the same compilation unit, but its package-qualified name
        // is only available while code is running in that package. A same-file
        // lookup after the package block must not turn the lexical declaration
        // into a package symbol (`module M { my class C {} }; M::C`). The
        // package-kind table distinguishes this from a namespaced lexical
        // declaration at file scope (`my class M::C {}`), whose qualified name
        // remains visible within its own compilation unit.
        if type_package.is_some_and(|package| {
            let registry = self.types.registry();
            registry.package_kinds.contains_key(package)
                || registry.classes.contains_key(package)
                || registry.roles.contains_key(package)
        }) && !self.types.registry().namespaced_lexical_types.contains(fq_name)
        {
            return false;
        }
        if type_package.is_some_and(|package| {
            let registry = self.types.registry();
            registry.classes.contains_key(package)
                || registry.roles.contains_key(package)
                || registry.enum_types.contains_key(package)
                || registry.subsets.contains_key(package)
        }) {
            return true;
        }
        // Several units may each have declared a type of this name (an `EVAL`
        // run again): one of them being this unit's is enough.
        let keys: Vec<String> = {
            let registry = self.types.registry();
            registry
                .lexical_type_keys_for(fq_name)
                .iter()
                .map(|key| key.to_string())
                .chain(std::iter::once(fq_name.to_string()))
                .filter(|key| {
                    (registry.classes.contains_key(key) || registry.roles.contains_key(key))
                        && self.types.is_my_scoped_package_item(key)
                })
                .collect()
        };
        if keys.is_empty() {
            return true;
        }
        let executing = self.executing_unit_sym_for_module_load();
        let declaring_units = self.module.world.class_declaring_units.read();
        keys.iter().any(|key| {
            // Roles and enums do not currently record a declaring unit. Keep
            // their existing behavior until they have equivalent provenance.
            declaring_units.get(key).is_none_or(|&unit| {
                self.unit_chain_contains_unit(executing, unit)
                    || self.unit_chain_contains_unit(self.current_unit, unit)
            })
        })
    }

    /// The `my`-scoped classes and roles of the running compilation unit's
    /// top level, keyed by their source name: what `UNIT::` lists besides the
    /// unit's variables and routines (a module's `sub EXPORT` returning
    /// `UNIT::.grep({ .key eq 'Type' ... })`, highlighter).
    // Cost: O(m), m = `my`-scoped package items across all units.
    pub(crate) fn unit_lexical_types(&self) -> Vec<(String, Value)> {
        let mut out = Vec::new();
        for item in self.types.my_scoped_package_items.iter() {
            let display = item.split('\u{0}').next().unwrap_or(item);
            if display.is_empty() || crate::qualified::is_qualified(Symbol::intern(display)) {
                continue;
            }
            let is_type = {
                let registry = self.types.registry();
                registry.classes.contains_key(item) || registry.roles.contains_key(item)
            };
            if !is_type {
                continue;
            }
            // Only the running unit's own declarations: a type another unit
            // declared (a module this one imported) is not in this pad.
            let Some(&declaring_unit) = self.module.world.class_declaring_units.read().get(item) else {
                continue;
            };
            if self
                .unit_chain_contains_unit(self.executing_unit_sym_for_module_load(), declaring_unit)
                || self.unit_chain_contains_unit(self.current_unit, declaring_unit)
            {
                out.push((display.to_string(), Value::package(Symbol::intern(item))));
            }
        }
        out
    }




    /// Record a bare enum name in the current scope for poisoning detection.
    /// Only marks as poisoned if the name was already declared in the *same*
    /// scope level by a different enum.
    ///
    /// A routine or closure body is a lexical scope of its own but pushes no
    /// enum frame, so each entry also records the invocation it was declared
    /// in: an `enum` inside a `supply { }` body run from a tap is not a sibling
    /// of a same-named key declared by the unit that called it. Nor does the
    /// body of a loop, an `if` or a `when` push one: `scope` is its number
    /// (`OpCode::RegisterEnum`, #25742).
    pub(crate) fn register_enum_bare_name(&mut self, name: &str, enum_type: &str, scope: u32) {
        let invocation = self
            .routine_stack()
            .last()
            .map_or(0, |frame| frame.invocation_id);
        // Check only the current scope for the same name from a different enum
        if let Some(current_scope) = self.types.enum_scope_names.last()
            && current_scope.iter().any(|entry| {
                // The next pass of a loop declares the same enum again.
                entry.name == name
                    && (entry.invocation, entry.scope) == (invocation, scope)
                    && entry.enum_type != enum_type
            })
            && let Some(prev) = self.enum_bare_value(name)
            && let ValueView::Enum {
                enum_type: prev_type,
                ..
            } = prev.view()
            && prev_type.as_str() != enum_type
        {
            crate::runtime::cow_table_mut(&mut self.types.poisoned_enum_aliases)
                .insert(name.to_string(), enum_type.to_string());
        }
        // A loop's next pass finds its key noted already.
        if let Some(current_scope) = self.types.enum_scope_names.last_mut()
            && !current_scope.iter().any(|entry| {
                entry.name == name
                    && (entry.invocation, entry.scope) == (invocation, scope)
                    && entry.enum_type == enum_type
            })
        {
            current_scope.push(super::type_state::DeclaredEnumKey {
                name: name.to_string(),
                invocation,
                scope,
                enum_type: enum_type.to_string(),
            });
        }
    }


    /// Resolve a nested class short name to its qualified form through the owner
    /// package chain. For example, if we are inside class `Forest`, this returns
    /// `Some("Forest::Frog")` for `Frog` if `Forest::Frog` is a known type.
    ///
    /// The probe runs for a name that is either currently suppressed *or* was ever
    /// registered as a class-body-scoped short name. The latter is what keeps a
    /// method body seeing its own class's nested type after an unrelated module
    /// registers a same-named type: registering `Some::Other::Header` calls
    /// `unsuppress_name("Header")` and binds the short name in the global env, so
    /// gating on the suppression set alone made `Header.parse` inside
    /// `Cro::HTTP::Header` dispatch to the foreign type instead of the class's own
    /// `my grammar Header`.
    pub(crate) fn resolve_suppressed_type(&self, name: &str) -> Option<String> {
        // Only a type a class or role body declared is reached through its
        // owner package. A name suppressed only because the block or `EVAL`
        // that declared it ended (`pop_lexical_class_scope`) is out of scope
        // everywhere: probing the running package for it found an `EVAL`'s
        // `my class` again from a later `EVAL` in the same class (#17750).
        // A type a module or package block declared (#18481).
        if let Some(storage) = self.resolve_package_block_type(name) {
            return Some(storage.as_str().to_string());
        }
        if !self.types.class_scoped_short_names.contains(name) {
            return None;
        }
        // Check current package
        let current_pkg = &self.current_package();
        if !crate::qualified::is_global_name(current_pkg) {
            let qualified = crate::qualified::qualified_text(current_pkg, name)
                .as_str()
                .to_string();
            if let Some(key) = self.resolve_lexical_type_key(&qualified) {
                return Some(key);
            }
        }
        // A method's lexical package is the package where its body was
        // declared, which can be a sibling of the owning class rather than
        // the class itself. Prefer that declaration scope before walking the
        // dynamic method-class stack: the latter also contains callers, so a
        // caller with a nested type of the same short name could otherwise
        // capture this method's bareword.
        if let Some(package) = self
            .routine_stack
            .iter()
            .rev()
            .find(|frame| frame.is_method)
            .and_then(|frame| frame.lexical_package)
        {
            let qualified =
                crate::qualified::qualified(package, crate::symbol::Symbol::intern(name));
            if let Some(key) = self.resolve_lexical_type_key(qualified.as_str()) {
                return Some(key);
            }
        }
        // Check method class stack
        for class_name in self.types.method_class_stack_syms_rev() {
            let qualified = crate::qualified::qualified_text(class_name, name)
                .as_str()
                .to_string();
            if let Some(key) = self.resolve_lexical_type_key(&qualified) {
                return Some(key);
            }
        }
        // A method composed from a role runs with the *consuming class* on the
        // method-class stack, but a `my class` declared in the role body is
        // registered under the ROLE's package (`R::Foo`). Method dispatch binds
        // `::?ROLE` to the method's originating role, so use that rather than
        // sweeping every role the class composes — only the role the running
        // method came from may lend its lexical types.
        let role_value = self.frame_fixture_value(crate::symbol::wk::role_decl());
        if let Some(ValueView::Package(role)) = role_value.as_ref().map(|v| v.view()) {
            let role_name = role.resolve();
            let qualified = crate::qualified::qualified_text(&role_name, name)
                .as_str()
                .to_string();
            if let Some(key) = self.resolve_lexical_type_key(&qualified) {
                return Some(key);
            }
            // The role itself may be nested inside an enclosing class/package
            // (`class Outer { role R { ... } }` registers `R` as
            // `Outer::R`). Rakudo keeps a role method's lexical visibility
            // anchored at the role's own declaration site through
            // composition, so a bare type declared as a sibling of the role
            // (`Outer::Inner`) must still resolve after `R` is composed into
            // an unrelated class — walk the role's own package chain
            // upward, not the composing class's (github.com/tokuhirom/mutsu/issues/8565).
            //
            // A qualified name is not always block-nesting, though: `role
            // Foo::Bar::Baz { ... }` is frequently just a dotted name chosen
            // by convention, with no enclosing `class Foo::Bar { ... }`
            // anywhere -- there "Foo::Bar" is nothing but a string prefix, and
            // treating it as a real lexical scope risks matching an unrelated
            // same-named type declared elsewhere under that prefix (measured
            // via Cro::HTTP: `Cro::HTTP::Middleware::RequestResponse`'s
            // private `Request` was shadowed by the unrelated top-level
            // `Cro::HTTP::Request` once the walk reached the `Cro::HTTP`
            // prefix). Only climb into an enclosing segment that is ITSELF a
            // registered class/role -- i.e. actually declared, not merely a
            // namespace prefix -- which is what real block nesting
            // guarantees.
            let mut scope = role_name.as_str();
            while let Some((outer, _)) =
                crate::qualified::split_qualified(crate::qualified::known_symbol(scope))
                    .map(|(head, tail)| (head.as_str(), tail.as_str()))
            {
                if !self.has_type_direct(outer) {
                    break;
                }
                let qualified = crate::qualified::qualified_text(outer, name)
                    .as_str()
                    .to_string();
                if let Some(key) = self.resolve_lexical_type_key(&qualified) {
                    return Some(key);
                }
                scope = outer;
            }
        }
        // The class currently being constructed. A typed attribute's default
        // type object (`has Inner $.x` defaults to `BareWord("Inner")`) is
        // evaluated during construction with no method-class / package context,
        // yet the nested name must resolve within its owning class. This is set
        // only for the duration of attribute-default evaluation, so it does not
        // leak the suppressed name into outer lexical scopes (where raku keeps it
        // undeclared).
        if let Some(class_name) = &self.types.constructing_class {
            let qualified = crate::qualified::qualified_text(class_name, name)
                .as_str()
                .to_string();
            if let Some(key) = self.resolve_lexical_type_key(&qualified) {
                return Some(key);
            }
        }
        None
    }

    pub fn set_pid(&mut self, pid: i64) {
        self.env.insert("*PID".to_string(), Value::int(pid));
    }

    pub fn set_program_path(&mut self, path: &str) {
        self.io.program_path = Some(path.to_string());
        self.io.program_path_sym = Some(Symbol::intern(path));
        let io_path = self.make_io_path_instance(path);
        self.env.insert("*PROGRAM".to_string(), io_path);
        self.env
            .insert("*PROGRAM-NAME".to_string(), Value::str(path.to_string()));
    }

    pub fn set_args(&mut self, args: Vec<Value>) {
        self.env
            .insert("@*ARGS".to_string(), Value::real_array(args));
        self.rebind_argfiles();
    }


    /// Seed `%*COMPILING<%?OPTIONS>` with mutsu's own subset of the CLI
    /// options this compilation was invoked with (issue #8572). Called once
    /// from `main.rs`, between `Interpreter::new()` and `run()`, the same way
    /// `set_program_path`/`set_args` seed `$*PROGRAM`/`@*ARGS` — so
    /// `hoist_builtin_dynamics` (`BASE_TIER_DYNAMICS` in `io_env.rs`) moves it
    /// into the shared base tier the same way.
    ///
    /// Not a full port of rakudo's `%?OPTIONS`: it only reports flags mutsu
    /// itself parses (`-e`, `-I`, `-M`) plus the always-present `encoding`
    /// (mutsu has no alternate source encodings, so this is always `utf8`).
    /// `-I`/`-M` collapse a single value to a `Str` and multiple values to a
    /// `List`, matching rakudo's own single-vs-repeated-flag behavior.
    /// mutsu has no nested-compilation-unit concept, so unlike rakudo, a
    /// nested `EVAL` sees the same top-level `%*COMPILING` rather than one
    /// scoped to its own source.
    pub fn set_compiling_options(
        &mut self,
        e_source: Option<&str>,
        lib_paths: &[String],
        preload_modules: &[String],
    ) {
        fn one_or_list(values: &[String]) -> Value {
            match values {
                [single] => Value::str(single.clone()),
                _ => Value::real_array(values.iter().map(|s| Value::str(s.clone())).collect()),
            }
        }
        let mut options = ValueMap::default();
        if let Some(source) = e_source {
            options.insert("e".to_string(), Value::str(source.to_string()));
        }
        if !lib_paths.is_empty() {
            options.insert("I".to_string(), one_or_list(lib_paths));
        }
        self.module.preload_modules = preload_modules.to_vec();
        if !preload_modules.is_empty() {
            options.insert("M".to_string(), one_or_list(preload_modules));
        }
        options.insert("encoding".to_string(), Value::str("utf8".to_string()));
        let mut compiling = ValueMap::default();
        compiling.insert("%?OPTIONS".to_string(), Value::hash(options));
        self.env
            .insert("%*COMPILING".to_string(), Value::hash(compiling));
    }

    /// Add a search path (`-I`, `MUTSULIB`) to `$*REPO`'s chain, behind
    /// every path added before it and ahead of the default head and the
    /// installed repositories behind it. `Interpreter::new` hangs those
    /// repositories on the chain before the caller ever sees the interpreter,
    /// so a plain append would leave every explicit path *behind* the
    /// installed modules -- the exact inversion of what `-I` is for.
    // Cost: O(c), c = links ahead of the default head.
    pub fn add_lib_path(&mut self, path: String) {
        // Absolute, as `use lib` makes it (`absolute_lib_spec`): one directory
        // named relatively on one path and absolutely on another is one
        // repository (#17690).
        let path = self.absolute_lib_spec(Self::strip_file_repo_spec(path));
        if path.is_empty() {
            return;
        }
        self.chain_repo_before_default_head(&path);
    }
}

/// The built-in encoding table, built **once per process** and handed out
/// as a shared `Arc`.
///
/// Building it allocates ~30 `String`s, and `Interpreter::new` ran it on
/// every construction — including the 1,609 regex/grammar scratch
/// interpreters one YAMLish parse builds. Sharing is safe because
/// `encoding_registry` is already copy-on-write: `register_encoding` goes
/// through `cow_table_mut`, so the first interpreter to add a user encoding
/// forks itself a private copy. Same mechanism as
/// `Interpreter::shared_builtin_registry`.
pub(crate) fn shared_builtin_encodings() -> std::sync::Arc<Vec<EncodingEntry>> {
    static TEMPLATE: std::sync::OnceLock<std::sync::Arc<Vec<EncodingEntry>>> =
        std::sync::OnceLock::new();
    std::sync::Arc::clone(
        TEMPLATE.get_or_init(|| std::sync::Arc::new(builtin_encodings())),
    )
}

pub(crate) fn builtin_encodings() -> Vec<EncodingEntry> {
    vec![
        EncodingEntry {
            name: "utf8".into(),
            alternative_names: vec!["utf-8".into()],
            user_type: None,
            object: Default::default(),
        },
        EncodingEntry {
            name: "utf8-c8".into(),
            alternative_names: vec!["utf8c8".into(), "utf-8-c8".into()],
            user_type: None,
            object: Default::default(),
        },
        EncodingEntry {
            name: "ascii".into(),
            alternative_names: Vec::new(),
            user_type: None,
            object: Default::default(),
        },
        EncodingEntry {
            name: "iso-8859-1".into(),
            alternative_names: vec![
                "iso_8859-1:1987".into(),
                "iso_8859-1".into(),
                "iso-ir-100".into(),
                "latin1".into(),
                "latin-1".into(),
                "csisolatin1".into(),
                "l1".into(),
                "ibm819".into(),
                "cp819".into(),
            ],
            user_type: None,
            object: Default::default(),
        },
        EncodingEntry {
            name: "utf16".into(),
            alternative_names: vec!["utf-16".into()],
            user_type: None,
            object: Default::default(),
        },
        EncodingEntry {
            name: "utf16le".into(),
            alternative_names: vec![
                "utf-16le".into(),
                "utf16-le".into(),
                "utf-16-le".into(),
            ],
            user_type: None,
            object: Default::default(),
        },
        EncodingEntry {
            name: "utf16be".into(),
            alternative_names: vec![
                "utf-16be".into(),
                "utf16-be".into(),
                "utf-16-be".into(),
            ],
            user_type: None,
            object: Default::default(),
        },
        EncodingEntry {
            name: "windows-932".into(),
            alternative_names: vec!["windows932".into()],
            user_type: None,
            object: Default::default(),
        },
        EncodingEntry {
            name: "windows-1251".into(),
            alternative_names: vec!["windows1251".into()],
            user_type: None,
            object: Default::default(),
        },
        EncodingEntry {
            name: "windows-1252".into(),
            alternative_names: vec!["windows1252".into()],
            user_type: None,
            object: Default::default(),
        },
        EncodingEntry {
            name: "gb2312".into(),
            alternative_names: vec!["gb2312".into()],
            user_type: None,
            object: Default::default(),
        },
        EncodingEntry {
            name: "gb18030".into(),
            alternative_names: vec!["gb18030".into()],
            user_type: None,
            object: Default::default(),
        },
    ]
}

impl crate::runtime::io_state::IoState {
    /// Register a user-defined encoding. Returns Ok(()) on success,
    /// or the conflicting name on failure.
    pub(crate) fn register_encoding(&mut self, entry: EncodingEntry) -> Result<(), String> {
        // Check for conflicts
        let name_fc = entry.name.to_lowercase();
        for existing in self.encoding_registry.iter() {
            if existing.name.to_lowercase() == name_fc {
                return Err(entry.name.into_owned());
            }
            if existing
                .alternative_names
                .iter()
                .any(|alt| alt.to_lowercase() == name_fc)
            {
                return Err(entry.name.into_owned());
            }
        }
        for alt in &entry.alternative_names {
            let alt_fc = alt.to_lowercase();
            for existing in self.encoding_registry.iter() {
                if existing.name.to_lowercase() == alt_fc {
                    return Err(alt.to_string());
                }
                if existing
                    .alternative_names
                    .iter()
                    .any(|a| a.to_lowercase() == alt_fc)
                {
                    return Err(alt.to_string());
                }
            }
        }
        crate::runtime::cow_table_mut(&mut self.encoding_registry).push(entry);
        Ok(())
    }
}

impl crate::runtime::module_state::ModuleState {
    /// Mark `name` as registered while loading a foreign compunit via runtime
    /// `require` (see [`ModuleState::require_loaded_type_names`](crate::runtime::module_state::ModuleState::require_loaded_type_names)'s doc comment).
    pub(crate) fn mark_require_loaded_type_name(&mut self, name: String) {
        crate::runtime::cow_table_mut(&mut self.require_loaded_type_names).insert(name);
    }

    /// Check whether `name` was registered while loading a foreign compunit
    /// via runtime `require`, and so must not be trusted by a lookup that
    /// ignores the declaring call frame's lifetime.
    pub(crate) fn is_require_loaded_type_name(&self, name: &str) -> bool {
        self.require_loaded_type_names.contains(name)
    }

    /// The program text begins with `count` `use` statements the command line
    /// wrote for `-M` (after a leading version pragma): they load and import
    /// as written, but the program's `$*CU` does not list them (#21119).
    // Cost: O(1).
    pub fn set_cli_use_count(&mut self, count: usize) {
        self.cli_use_count = count;
    }
}

impl crate::runtime::type_state::TypeState {
    pub(crate) fn suppress_name(&mut self, name: &str) {
        crate::runtime::cow_table_mut(&mut self.suppressed_names).insert(name.to_string());
    }

    pub(crate) fn unsuppress_name(&mut self, name: &str) {
        crate::runtime::cow_table_mut(&mut self.suppressed_names).remove(name);
    }

    /// Record that `name` is the short name of a type declared inside a class
    /// body, so bareword resolution keeps probing the owner package chain for it
    /// even after `unsuppress_name` clears the suppression (see
    /// `class_scoped_short_names`).
    pub(crate) fn register_class_scoped_short_name(&mut self, name: &str) {
        // Already recorded (a re-run declaration): no write, so no copy of a
        // table a thread clone still shares (#13010).
        if self.class_scoped_short_names.contains(name) {
            return;
        }
        crate::runtime::cow_table_mut(&mut self.class_scoped_short_names)
            .insert(name.to_string());
    }

    /// Push a new lexical class scope frame.
    pub(crate) fn push_lexical_class_scope(&mut self) {
        self.lexical_class_scopes.push(Vec::new());
        self.lexical_class_pending_scopes.push(Vec::new());
    }

    /// Pop a lexical class scope frame, suppressing all class names registered
    /// in it (see `lexical_class_scope_names`) and releasing this frame's
    /// pending-stub records (see `lexical_class_pending`). Restoring the *env
    /// binding* each of those names shadowed is not this function's job any
    /// more (ADR-0047 D2/P2): a `my class Foo` registers its resolved name
    /// through `register_lexical_class`, which also enrolls it in
    /// `block_declared_vars` exactly like a `my $x` — the general block-exit
    /// restore in `vm_misc_scope.rs` (the `saved_env`/`current_env`/
    /// `block_declared` dance) then reverts the bare-name env binding to
    /// whatever the enclosing scope had, the same way it reverts an ordinary
    /// lexical variable. This function only has to keep the name suppressed so
    /// bareword resolution outside the block does not fall back to a
    /// registry hit for the (now out-of-scope) storage name.
    pub(crate) fn pop_lexical_class_scope(&mut self) {
        if let Some(names) = self.lexical_class_scopes.pop() {
            for name in names {
                crate::runtime::cow_table_mut(&mut self.suppressed_names).insert(name);
            }
        }
        if let Some(owned) = self.lexical_class_pending_scopes.pop() {
            for super::type_state::PendingLexicalClass { qualified, storage, outer } in owned.into_iter().rev() {
                self.lexical_class_awaiting.remove(&storage);
                if self.lexical_class_pending.get(&qualified) != Some(&storage) {
                    continue;
                }
                // The stub of the scope around may still wait for its
                // definition (`my class C {...}; { my class C { } }; my class
                // C { }`).
                match outer {
                    Some(outer) => self.lexical_class_pending.insert(qualified, outer),
                    None => self.lexical_class_pending.remove(&qualified),
                };
            }
        }
    }

    /// Record `storage` as `qualified`'s current declaration in the innermost
    /// open lexical scope, so a later same-scope statement can find it via
    /// `lexical_class_pending_stub` if it is still a stub when that happens.
    pub(crate) fn record_lexical_class_pending(&mut self, qualified: String, storage: String) {
        let outer = self
            .lexical_class_pending
            .insert(qualified.clone(), storage.clone());
        if let Some(frame) = self.lexical_class_pending_scopes.last_mut() {
            frame.push(super::type_state::PendingLexicalClass {
                qualified,
                storage,
                outer,
            });
        }
    }

    /// The names the innermost lexical class scope has claimed so far. Block exit
    /// consults this to keep a `my class` binding from propagating out with the
    /// general "a Package declared in a block stays visible" rule.
    pub(crate) fn lexical_class_scope_names(&self) -> &[String] {
        self.lexical_class_scopes
            .last()
            .map(Vec::as_slice)
            .unwrap_or(&[])
    }

    pub(crate) fn mark_my_scoped_package_item(&mut self, fq_name: String) {
        // Already marked (a re-run declaration): no write, so no copy of a
        // table a thread clone still shares.
        if self.my_scoped_package_items.contains(&fq_name) {
            return;
        }
        crate::runtime::cow_table_mut(&mut self.my_scoped_package_items).insert(fq_name);
    }

    /// Mark the routine `fq_name` as lexical to its package.
    // Cost: O(1) expected, plus the table's copy-on-write for a new name.
    pub(crate) fn mark_my_scoped_routine(&mut self, fq_name: String) {
        if self.my_scoped_routines.contains(&fq_name) {
            return;
        }
        crate::runtime::cow_table_mut(&mut self.my_scoped_routines).insert(fq_name);
    }

    /// Mark the routine `fq_name` as explicitly `our`-scoped, overriding any
    /// `my`-scoped marking of the same name. Needed where one Raku routine is
    /// registered from several declarations of differing scope: an
    /// `our proto sub` publishes the name while each bare `multi` candidate
    /// would otherwise mark it lexical.
    pub(crate) fn mark_our_scoped_routine(&mut self, fq_name: String) {
        crate::runtime::cow_table_mut(&mut self.my_scoped_routines).remove(&fq_name);
        crate::runtime::cow_table_mut(&mut self.our_scoped_routines).insert(fq_name);
    }

    /// Take the scope marks of the routine `fq_name` off, for a declaration of the same
    /// name that is another unit's; [`Self::set_routine_scope`] puts them
    /// back.
    // Cost: O(1) expected, plus the tables' copy-on-write.
    pub(crate) fn take_routine_scope(&mut self, fq_name: &str) -> super::type_state::RoutineScope {
        super::type_state::RoutineScope {
            is_my: crate::runtime::cow_table_mut(&mut self.my_scoped_routines).remove(fq_name),
            is_our: crate::runtime::cow_table_mut(&mut self.our_scoped_routines)
                .remove(fq_name),
        }
    }

    /// Give the routine `fq_name` exactly the marks `scope`.
    // Cost: O(1) expected, plus the tables' copy-on-write.
    pub(crate) fn set_routine_scope(&mut self, fq_name: &str, scope: super::type_state::RoutineScope) {
        self.take_routine_scope(fq_name);
        if scope.is_my {
            crate::runtime::cow_table_mut(&mut self.my_scoped_routines)
                .insert(fq_name.to_string());
        }
        if scope.is_our {
            crate::runtime::cow_table_mut(&mut self.our_scoped_routines)
                .insert(fq_name.to_string());
        }
    }

    /// Whether the type `fq_name` is `my`-scoped within its parent package.
    // Cost: O(1) expected.
    pub(crate) fn is_my_scoped_package_item(&self, fq_name: &str) -> bool {
        self.my_scoped_package_items.contains(fq_name)
    }

    /// Whether the routine `fq_name` is lexical to its package.
    // Cost: O(1) expected.
    pub(crate) fn is_my_scoped_routine(&self, fq_name: &str) -> bool {
        self.my_scoped_routines.contains(fq_name) && !self.our_scoped_routines.contains(fq_name)
    }

    pub(crate) fn is_name_suppressed(&self, name: &str) -> bool {
        self.suppressed_names.contains(name)
    }

    /// Whether the plain type name `name` is out of scope: it was `my`-scoped
    /// and its block has ended, or it belongs to the program that is loading
    /// this module. A core type's name then means the core type again (#24373),
    /// unless the program registered a class or role of its own under it.
    // Cost: O(1) expected; one intern more for a suppressed name.
    pub(crate) fn hides_type_name(&self, name: &str) -> bool {
        self.is_name_suppressed(name)
            && !crate::qualified::is_qualified(Symbol::intern(name))
            && (!crate::ast::core_named_type::is_core_type_name(name) || {
                let registry = self.registry();
                registry.classes.contains_key(name) || registry.roles.contains_key(name)
            })
    }

    /// Check if a bare enum variant name is poisoned (declared by multiple enums).
    pub(crate) fn is_poisoned_enum_alias(&self, name: &str) -> Option<&str> {
        self.poisoned_enum_aliases
            .get(name)
            .map(|s| s.as_str())
    }

    /// Push a new enum scope frame (called on block enter).
    pub(crate) fn push_enum_scope(&mut self) {
        self.enum_scope_names.push(Vec::new());
    }

    /// Pop an enum scope frame, removing poisoned aliases for names
    /// that were introduced in the exiting scope.
    pub(crate) fn pop_enum_scope(&mut self) {
        if let Some(names) = self.enum_scope_names.pop() {
            for key in names {
                crate::runtime::cow_table_mut(&mut self.poisoned_enum_aliases).remove(&key.name);
            }
        }
    }
}

impl crate::runtime::lexical_state::LexicalState {
    /// Register a class name as lexically scoped in the current block.
    ///
    /// Also enrolls the name in `block_declared_vars` (ADR-0047 D2/P2), the
    /// same set an ordinary `my $x` declaration joins. That is what makes the
    /// general block-exit restore in `vm_misc_scope.rs` treat a `my class Foo`
    /// binding exactly like a `my` variable: on scope exit it reverts the bare
    /// env name back to whatever the enclosing scope had bound it to (or drops
    /// it if the enclosing scope had nothing), rather than letting the block's
    /// own (possibly mangled) storage-name binding leak out and permanently
    /// steal the name.
    /// [`Interpreter::register_lexical_class`] without the scope-exit suppression:
    /// the declaring scope's exit takes the bare-name binding away, but the
    /// spelling stays a visible type (a `my subset` shadowing a package
    /// subset of the same name).
    // Cost: O(1).
    pub(crate) fn register_lexical_binding_only(&mut self, name: &str) {
        if let Some(set) = self.block_declared_vars.last_mut() {
            set.insert(crate::symbol::Symbol::intern(name));
        }
    }
}

impl crate::runtime::io_state::IoState {
    /// Find an encoding by name (case-insensitive). Returns the entry index if found.
    pub(crate) fn find_encoding(&self, name: &str) -> Option<&EncodingEntry> {
        let name_fc = name.to_lowercase();
        self.encoding_registry.iter().find(|e| {
            e.name.to_lowercase() == name_fc
                || e.alternative_names
                    .iter()
                    .any(|alt| alt.to_lowercase() == name_fc)
        })
    }
}

impl crate::runtime::type_state::TypeState {
    /// A storage name a currently-open lexical scope registered `qualified`
    /// under, if that declaration is STILL a stub (`class C { ... }` not yet
    /// completed). See `exec_register_class_op`: a stub and its later full
    /// definition are two separate `Stmt::ClassDecl` nodes with two different
    /// `decl_id`s (the parser assigns a fresh id per node, even for a
    /// textually adjacent `class C { ... }; class C { method m {} }`), so
    /// ADR-0047 P1's unconditional per-`decl_id` mangling would otherwise
    /// register the completing definition under a BRAND NEW mangled key,
    /// leaving the stub's key permanently stubbed and orphaned. This lets the
    /// completing declaration find and reuse the stub's own storage name
    /// instead, so the definition lands on the SAME registry entry the stub
    /// occupies — exactly like two executions of one loop-body site sharing
    /// one `decl_id`, just reached through a different route (same open
    /// scope, adjacent statements) rather than a stable `decl_id`.
    ///
    /// Scoped to currently-open scopes only (released at `pop_lexical_class_scope`)
    /// so it can never bridge two SEQUENTIAL (already-exited) scopes the way
    /// the pre-ADR-0047 `lexical_class_sites` arbitration did — that cross-scope
    /// reach is exactly what caused ADR-0047 S2 (a later sibling block's `my
    /// class C` silently retargeting an earlier, already-exited block's `C`).
    /// Gating reuse on "still a stub" additionally means a FULLY DEFINED
    /// class is never reused this way, even if some enclosing scope is still
    /// open — only a genuinely incomplete declaration is a continuation
    /// target.
    ///
    /// "Still a stub" is the stub statement having run in this scope without
    /// its completion (`lexical_class_awaiting`), not only the registry's stub
    /// flag: when the scope runs again (a role body re-run for another
    /// composition), the stub statement finds the class already completed and
    /// registers nothing, yet the definition after it still completes that
    /// same class.
    // Cost: O(s), s = declarations recorded in the innermost scope frame.
    pub(crate) fn lexical_class_pending_stub(&self, qualified: &str) -> Option<String> {
        let storage = self.lexical_class_pending.get(qualified)?;
        // A class of that name in a block nested in the stub's scope is
        // another class.
        if let Some(frame) = self.lexical_class_pending_scopes.last()
            && !frame.iter().any(|declared| declared.storage == *storage)
        {
            return None;
        }
        (self.lexical_class_awaiting.contains(storage)
            || self.registry().class_stubs.contains(storage))
        .then(|| storage.clone())
    }

    /// `bound`, the storage name `qualified` reads as, when an earlier `my role`
    /// declaration of that name in the INNERMOST open lexical scope registered
    /// it (see `lexical_role_storage_name`). A same-named role in an OUTER scope is
    /// shadowed rather than joined, so only the innermost frame is consulted
    /// (any storage name of `qualified` when no frame is open: the file's top
    /// level, where the last one recorded may be that of a branch that ended).
    // Cost: O(s + n), s = declarations recorded in the innermost scope frame,
    // n = name length.
    pub(crate) fn lexical_role_continuation(
        &self,
        qualified: &str,
        bound: Symbol,
    ) -> Option<String> {
        let bound = bound.as_str();
        let declared_here = match self.lexical_class_pending_scopes.last() {
            Some(frame) => frame.iter().any(|declared| declared.storage == bound),
            None => bound
                .strip_prefix(qualified)
                .is_some_and(|rest| rest.starts_with('\0')),
        };
        (declared_here && self.registry().roles.contains_key(bound)).then(|| bound.to_string())
    }

    /// A `package`/`module` declaration with a bare `name` shadows any same-named
    /// `class`/`role`/`enum` whose lexical scope has already exited (i.e. the name
    /// is in `suppressed_names`). Without this, a stale out-of-scope `class A` left
    /// in the registry keeps `has_type("A")` true, so a later `my package A {}; my A $x`
    /// resolves `A` to the dead class and never reports X::Syntax::Variable::BadType.
    /// Remove the stale type and un-suppress the name so the package becomes the
    /// active `A`. Only out-of-scope (suppressed) types are removed — an in-scope
    /// same-named class is a genuine redeclaration handled elsewhere.
    pub(crate) fn shadow_suppressed_type_with_package(&mut self, name: &str) {
        if crate::qualified::is_qualified_str(name) || !self.suppressed_names.contains(name) {
            return;
        }
        self.registry_mut().classes.remove(name);
        self.registry_mut().roles.remove(name);
        self.registry_mut().enum_types.remove(name);
        self.registry_mut().subsets.remove(name);
        // ADR-0019 F4c-8(e): explicit mutator calls, matching
        // `__MUTSU_UNREGISTER_CLASS__`'s own F4c-8(e) fix -- this
        // `classes.remove` called no sync at all, leaving permanently stale
        // `method_entries` rows behind.
        let owner = crate::symbol::Symbol::intern(name);
        self.registry_mut().clear_user_methods_for_owner(owner);
        self.registry_mut().sync_accessor_entries(owner);
        crate::runtime::cow_table_mut(&mut self.suppressed_names).remove(name);
    }

    /// Mark a fully-qualified name as `my`-scoped within its parent package.
    /// Items in this set are excluded from the parent package's stash.
    /// Record that the lexical type `fq_name` was declared under that
    /// namespaced spelling itself (see `namespaced_lexical_types`).
    pub(crate) fn mark_namespaced_lexical_type(&mut self, fq_name: String) {
        self.registry_mut().namespaced_lexical_types.insert(fq_name);
    }

    /// Check whether `fq_name` is the source-facing name of a lexically scoped
    /// type. Lexical types use an opaque NUL-suffixed registry key, so the
    /// package-item marker cannot be queried with the unmangled spelling that
    /// appears in source (`M::State`).
    // Cost: O(1) expected, plus O(k), k = the NUL-mangled keys that carry the
    // name (`Registry::lexical_type_keys_for`).
    pub(crate) fn is_my_scoped_type_name(&self, fq_name: &str) -> bool {
        if !crate::qualified::is_qualified_str(fq_name) {
            return false;
        }
        let registry = self.registry();
        // A match is a key that is either `fq_name` itself or carries
        // `fq_name` before its first NUL, and this runs on every `has_type` of
        // a qualified name. The exact key is one probe per table; only a name
        // that has mangled (NUL-suffixed) keys needs the scan below — see
        // `Registry::has_lexical_type_key_for`. Scanning every type key for a
        // plain `CSV::Field` (with a `format!` to build the prefix) was an
        // O(types) cost on each type check of a module's own class (#9494).
        let exact_key = registry.classes.contains_key(fq_name)
            || registry.roles.contains_key(fq_name)
            || registry.enum_types.contains_key(fq_name)
            || registry.subsets.contains_key(fq_name);
        // A type declared under the name itself (`class A::B { }`) is the
        // symbol, whatever lexical type a body has under the same name.
        if exact_key {
            return self.is_my_scoped_package_item(fq_name);
        }
        registry
            .lexical_type_keys_for(fq_name)
            .iter()
            .any(|key| self.is_my_scoped_package_item(key))
    }

    /// Must a call to this qualified name stay unresolved? True for a
    /// `my`-scoped package item. A plain `sub f` in a module or class body is
    /// lexical: it is exported and callable under its short name, but it is
    /// never in the package stash, so raku answers "Could not find symbol '&f'
    /// in 'M'" for `M::f()` — from *inside* the declaring package as well as
    /// from outside. Only `our sub f` is a package symbol.
    pub(crate) fn qualified_name_hidden_here(&self, fq_name: &str) -> bool {
        crate::qualified::is_qualified_str(fq_name) && self.is_my_scoped_routine(fq_name)
    }
}
