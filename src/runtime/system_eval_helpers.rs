use super::*;

impl Interpreter {
    pub(in crate::runtime) fn eval_result_is_unresolved_bareword(
        &self,
        stmts: &[Stmt],
        result: &Value,
    ) -> bool {
        let [Stmt::Expr(Expr::BareWord(name))] = stmts else {
            return false;
        };
        matches!(result.view(), ValueView::Str(s) if s.as_str() == name)
            && !self.env().contains_key(name)
            && self.term_binding(name).is_none()
            && !self.types.has_class(name)
            && !self.has_function(name)
            && !self.has_multi_function_unindexed(name)
            && !matches!(name.as_str(), "NaN" | "Inf" | "Empty")
    }

    /// Collect operator sub names from the current environment for EVAL pre-registration.
    pub(crate) fn collect_operator_sub_names(&self) -> Vec<String> {
        let mut names: Vec<String> = Vec::new();
        // Include all user-defined operators (infix, prefix, postfix,
        // circumfix, postcircumfix) so the EVAL parser can recognize them.
        // A multi candidate's key ends in its arity and types (`infix:</>/2`),
        // so its definition tells the name; the EVAL knows it where a call
        // written here would find the candidate.
        for (key, def) in self.types.routines().functions.iter_materialized() {
            let name = crate::qualified::last_segment(*key).as_str();
            if is_operator_routine_name(name) && !name.contains(">/") {
                names.push(name.to_string());
            } else if def.name.with_str(is_operator_routine_name)
                && self.call_here_searches_candidate(*key, def)
            {
                names.push(def.name.resolve());
            }
        }
        for key in self.env.keys() {
            if key.with_str(is_operator_routine_name) {
                names.push(key.resolve());
            }
        }
        // `my &postfix:<§> = { ... }`, in this frame or one around it.
        names.extend(
            self.env
                .visible_user_keys_where(|key| {
                    key.strip_prefix('&').is_some_and(is_operator_routine_name)
                })
                .iter()
                .map(|key| key[1..].to_string()),
        );
        // Also include operators imported via `use Module` at runtime. This
        // captures prefix/infix/postfix operators declared with `is export`
        // in loaded modules, without exposing non-exported subs.
        for name in self.module.imported_operator_names.iter() {
            names.push(name.clone());
        }
        // A `term:<name>` a `use` around the EVAL bound in its lexical import
        // set has no entry in the environment.
        {
            let tables = self.module.lexical_imports.read();
            for set in self.active_lexical_import_chain().iter().filter_map(|id| tables.sets.get(id)) {
                names.extend(
                    set.keys()
                        .filter(|name| name.with_str(|n| n.starts_with("term:<")))
                        .map(|name| name.resolve()),
                );
            }
        }
        names.sort_unstable();
        names.dedup();
        names
    }



    /// The type names the calling scope declares, for the RakuAST conversion of
    /// an EVAL string: the registry's types, plus the lexical ones (`my class
    /// P`), which live in the environment as the package they are stored under.
    // Cost: O(r + e + m + x*d), r = registry types, e = environment entries,
    // m = loaded modules, x = export namespaces, d = EVAL ancestry (at most 64).
    pub(crate) fn eval_caller_type_names(&self) -> Vec<String> {
        let mut names: Vec<String> = self
            .types.collect_eval_user_type_names()
            .into_iter()
            .map(|n| super::lexical_package_keys::written_package_name(&n).into_owned())
            .collect();
        names.extend(self.eval_caller_scope_type_names());
        names
    }

    /// The part of [`Self::eval_caller_type_names`] that is not the
    /// registry's (which `eval_world_names` shares between `EVAL`s): lexical
    /// packages in the environment, loaded modules and export namespaces.
    // Cost: O(e + m + x*d), as above.
    pub(crate) fn eval_caller_scope_type_names(&self) -> Vec<String> {
        let mut names: Vec<String> = Vec::new();
        names.extend(self.env.iter().filter_map(|(key, value)| {
            let name = key.resolve();
            matches!(value.view(), ValueView::Package(_))
                .then(|| name.split('\u{0}').next().unwrap_or(&name).to_string())
        }));
        // A loaded module's package is global, whatever frame the `EVAL` runs
        // in (`require Test; ... eval-lives-ok 'Test'` from inside `Test`).
        names.extend(self.module.world.loaded_modules.read().iter().cloned());
        // Generated EXPORT stashes are visible namespace objects without being
        // user package declarations. Preserve their classification in EVAL.
        names.extend(
            self.module.world.package_export_namespaces.read().iter().map(|name| name.resolve()),
        );
        let unit = self.executing_unit_sym_for_module_load();
        names.extend(self.module.world.unit_export_namespaces.read().iter().filter_map(|(owner, name)| {
            if self.unit_chain_contains_unit(unit, *owner)
                || self.unit_chain_contains_unit(self.current_unit, *owner)
            {
                Some(name.resolve())
            } else {
                None
            }
        }));
        names
    }

    /// The enum values the calling scope declares, bare and qualified by their
    /// enum's name, for the RakuAST conversion of an EVAL string.
    // Cost: O(v), v = enum values in the registry.
    pub(crate) fn eval_caller_enum_value_names(&self) -> Vec<String> {
        let mut names = self.collect_eval_user_value_term_names();
        for (owner, variants) in &self.types.registry().enum_types {
            // As the source spells a `my enum` (`E\0<id>`).
            // The enum's package holds its values too, but not a `my enum`'s.
            let package = crate::qualified::split_qualified(Symbol::intern(owner))
                .filter(|(_, name)| !name.as_str().contains('\u{0}'))
                .map(|(package, _)| {
                    super::lexical_package_keys::written_package_name(package.as_str()).into_owned()
                });
            let owner = super::lexical_package_keys::written_package_name(owner).into_owned();
            let holders: Vec<Symbol> = package
                .iter()
                .chain([&owner])
                .map(|holder| Symbol::intern(holder))
                .collect();
            for (variant, _) in variants {
                names.push(variant.clone());
                names.extend(holders.iter().map(|holder| {
                    crate::qualified::qualified(*holder, Symbol::intern(variant)).resolve()
                }));
            }
        }
        names
    }

    /// The sigilless variables (`my \x`, a `\x` parameter) in scope of the
    /// running code, constants apart.
    // Cost: O(n), n = the names of the env.
    pub(crate) fn visible_sigilless_variables(&self) -> Vec<String> {
        let mut names: Vec<String> = self
            .env
            .visible_user_keys_where(|key| key.starts_with(crate::term_names::TERM_PREFIX))
            .into_iter()
            .filter(|key| !self.constant_marker_visible(key))
            .filter_map(|key| crate::term_names::term_spelling(&key).map(str::to_string))
            .collect();
        names.sort();
        names
    }

    /// Collect the sigilless *value* term names (`constant Foo = 1`, `my \\x`)
    /// the calling unit has declared, so an EVAL'd snippet parses them as
    /// declared terms. The type-name twin above reads the class/role/enum
    /// registry; constants have no such registry, but every one of them leaves a
    /// `__mutsu_constant_var::<name>` marker in the environment when it is
    /// declared, which is exactly the set the parser wants back. A module's
    /// top-level constants keep that marker in a package-keyed table instead
    /// (`runtime::toplevel_markers`); those visible from the running
    /// code count too, unless an env marker hides one for this scope.
    ///
    /// Sigiled constants (`constant $x = 1`) are skipped: they are read through
    /// their sigil, never as a bareword term, so they are not term symbols.
    pub(crate) fn collect_eval_user_value_term_names(&self) -> Vec<String> {
        const MARKER: &str = "__mutsu_constant_var::";
        fn term_name(stored: &str) -> Option<String> {
            // A sigil-less constant's marker names its term key (#9962).
            let bare = crate::runtime::term_names::term_spelling(stored).unwrap_or(stored);
            let first = bare.chars().next()?;
            (!matches!(first, '$' | '@' | '%' | '&') && !bare.contains(':'))
                .then(|| bare.to_string())
        }
        // Every enclosing scope's markers count, not only the current frame's
        // tier: a block whose frame does not flatten its outer scope still sees
        // the outer `constant b` (`constant b = 1; { EVAL 'b' }`).
        let mut names: Vec<String> = self
            .env
            .visible_user_keys_where(|name| name.starts_with(MARKER))
            .into_iter()
            .filter_map(|name| {
                let stored = name.strip_prefix(MARKER)?;
                // A `False` marker hides a table marker for this scope.
                if !self
                    .env
                    .get_sym(Symbol::intern(&name))
                    .is_some_and(Value::truthy)
                {
                    return None;
                }
                term_name(stored)
            })
            .collect();
        names.extend(
            self.visible_toplevel_constant_marker_names()
                .into_iter()
                .filter(|stored| self.constant_marker_visible(stored))
                .filter_map(term_name),
        );
        // An enum key is read before a sub of its name.
        names.extend(self.visible_enum_keys());
        // `my \term:<•> = ...`: the parser takes the symbol for a term only when
        // it knows the declaration, unlike the bareword `my \x` names (#23068).
        // A `my \pi` is one of the latter that it would read as the number.
        names.extend(
            self.env
                .visible_user_keys_where(|name| {
                    name.starts_with("\\term:<")
                        || name
                            .strip_prefix('\\')
                            .is_some_and(crate::parser::names_math_constant)
                })
                .into_iter()
                .filter_map(|key| key.strip_prefix('\\').map(str::to_string)),
        );
        // A constant is `our`-scoped too: one declared in a block that has
        // already ended (`{ constant c = 1 }; EVAL 'c'`) is still a GLOBAL
        // member. `our_vars` keeps a GLOBAL sigilless symbol under its `\name`
        // spelling; a named package's members carry no such mark, so only
        // code running in GLOBAL gets them.
        if crate::qualified::is_global_package(Symbol::intern(&self.current_package())) {
            names.extend(
                self.lexicals.our_vars.snapshot().iter()
                    .filter_map(|(key, _)| key.strip_prefix('\\'))
                    .filter_map(term_name),
            );
        }
        names.extend(crate::parser::imported_value_term_names());
        // Runtime import aliases survive nested parses and cold module loads,
        // unlike the parser's current import table. Their display spelling
        // distinguishes sigilless terms from ordinary exported variables.
        names.extend(self.env_imports_here().into_iter().filter_map(|(key, spelling)| {
            let value = self.env.get_sym(key)?;
            if matches!(value.view(), ValueView::Package(_)) {
                return None;
            }
            term_name(spelling.as_str())
        }));
        names.sort_unstable();
        names.dedup();
        names
    }

    /// What the operators around an `EVAL` declare about their grouping: those
    /// of the current package or the mainline, and the imported ones.
    // Cost: O(r + a), r = registered routines, a = declared associativities.
    pub(crate) fn caller_operators(&mut self) -> crate::parser::CallerOperators {
        self.materialize_all_pending();
        let current = self.current_package_sym();
        let routines = self.types.routines();
        let mut found = Vec::new();
        for def in routines.functions.values_all() {
            let Some(declared) = &def.op_prec else {
                continue;
            };
            let name = def.name.as_str();
            let own = def.package == current || crate::qualified::is_global_package(def.package);
            if own || self.module.imported_operator_names.contains(name) {
                found.push((def.package == current, name, declared));
            }
        }
        // The last one counts: that of the current package.
        found.sort_by_key(|(is_current, name, _)| (*is_current, *name));
        crate::parser::CallerOperators {
            assoc: self.dispatch.collect_operator_assoc_map(),
            prec: found
                .into_iter()
                .map(|(_, name, declared)| (name.to_string(), declared.clone()))
                .collect(),
        }
    }
}

impl crate::runtime::dispatch_state::DispatchState {
    pub(crate) fn collect_operator_assoc_map(&self) -> HashMap<String, String> {
        let mut assoc = HashMap::new();
        for (key, value) in self.operator_assoc.iter() {
            let name = crate::qualified::last_segment(crate::qualified::known_symbol(key)).as_str();
            if name.starts_with("infix:<") {
                assoc.insert(name.to_string(), value.clone());
            }
        }
        assoc
    }
}

impl crate::runtime::type_state::TypeState {
    /// Collect the type names (classes, roles, enums, subsets) the calling unit
    /// has declared, so an EVAL'd snippet parses them as declared types. mutsu
    /// registers user types in the runtime registry, not in the parser's scope
    /// stack, and the nested parse starts from an empty scope stack — without
    /// this seed every outer type looks undeclared to it, which the `when`
    /// gobbled-block check would report as a syntax error on valid code.
    /// The core's enums are in the registry too, and are no declared types.
    pub(crate) fn collect_eval_user_type_names(&self) -> Vec<String> {
        let registry = self.registry();
        registry
            .classes
            .keys()
            .chain(registry.roles.keys())
            .chain(registry.enum_types.keys().filter(|name| {
                let core = crate::builtin_enum_consts::ENUMS;
                !core.iter().any(|known| known.name == name.as_str())
            }))
            .chain(registry.subsets.keys())
            .cloned()
            .collect()
    }
}

/// Whether `name` is an operator routine's name (`infix:<+>`, `postfix:<!>`,
/// ...), which the parser of an `EVAL` must know. The first byte settles most
/// names without comparing a category.
// Cost: O(1).
fn is_operator_routine_name(name: &str) -> bool {
    match name.as_bytes().first() {
        Some(b'i') => name.starts_with("infix:"),
        Some(b'p') => {
            name.starts_with("prefix:") || name.starts_with("postfix:") || name.starts_with("postcircumfix:")
        }
        Some(b'c') => name.starts_with("circumfix:"),
        // `sub term:<•>`: only its declaration makes the symbol a term.
        Some(b't') => name.starts_with("term:"),
        _ => false,
    }
}
