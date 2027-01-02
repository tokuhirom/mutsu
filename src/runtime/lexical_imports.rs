//! The routines a block-scoped `use` binds lexically (ADR-8751 stage 1).
//!
//! Rakudo installs a `use`'s symbols in the lexical pad of the block that
//! contains it. mutsu's `use` still installs them into the routine registry
//! for the block's dynamic extent (the `ImportScope` snapshot); on top of
//! that, a `use` below the unit's top level records the routines it imports
//! in a *lexical import set*, keyed by an id the compiler gives the `use`
//! (its module, tags and arguments, so every `use` with the same import list
//! shares one set). A bareword call lexically inside the block carries the
//! ids of its enclosing sets (`OpCode::LexImportCall`) and calls the bound
//! routine ahead of everything else, so a closure created in the block keeps
//! the import after the block exited, and the import wins over the importing
//! unit's own routine of the same name.

use super::*;

/// What a lexical import set binds a routine name to.
#[derive(Clone)]
pub(crate) enum LexicalImport {
    /// A code object a `sub EXPORT` hook bound (`'&name' => -> |c { ... }`).
    Code(Value),
    /// A routine the import aliased from its module: its definition, which
    /// outlives the block's registry alias. It is called as the alias was,
    /// by definition (`compile_and_call_qualified_def`), so it runs in the
    /// module's own scope.
    Routine(std::sync::Arc<crate::ast::FunctionDef>),
}

pub(crate) use crate::lexical_import_marks::*;

/// What a `use` that fills a lexical import set imported, collected while
/// it runs.
pub(crate) struct LexicalImportCapture {
    /// The compunit doing the importing: a module loaded by this `use`
    /// records its own `use`s through the same hooks, and those are not
    /// this block's imports.
    pub(super) unit: Symbol,
    /// `(package, name)` of each routine alias the import installed.
    routines: Vec<(Symbol, Symbol)>,
    /// The `&name` env keys the import wrote (a `sub EXPORT` hook binds its
    /// routines there, not in the registry).
    amp_env_keys: HashSet<Symbol>,
    /// The plain routines the import bound lexically instead of aliasing
    /// them into the registry ([`Interpreter::bind_routine_lexically`]).
    lexical_defs: HashMap<Symbol, std::sync::Arc<crate::ast::FunctionDef>>,
    /// The multi candidates the import installed, per family name: what the
    /// family's dispatcher value binds. Rakudo's import binds the module's
    /// dispatcher in the block, hiding an outer family of the same name.
    multi_defs: rustc_hash::FxHashMap<Symbol, Vec<std::sync::Arc<crate::ast::FunctionDef>>>,
    /// The multi families the importing block declares itself: the import
    /// merges with them, so they keep the registry path.
    block_multis: HashSet<Symbol>,
    /// The user operator families the importing block extends itself
    /// (`BLOCK_OPS_MARK`): a family the import would bind keeps the registry.
    block_ops: HashSet<Symbol>,
    /// The core listop families whose candidates extend CORE's dispatch set
    /// (ADR-0044 D1): they keep the registry path.
    core_extending: HashSet<Symbol>,
    /// The proto of each family in `multi_defs` whose body does more than
    /// dispatch: the family's dispatcher value runs it.
    protos: HashMap<Symbol, std::sync::Arc<crate::ast::FunctionDef>>,
    /// Families that carry a `proto` of any body, an only-star one included
    /// (which `protos` leaves out): such a proto shadows a built-in operator.
    declared_protos: std::collections::HashSet<Symbol>,
    /// The variables (in their declaration spelling, `x` / `@a`) the importing
    /// block declares itself, bound to the module's package variables: the
    /// import writes no env alias for them.
    block_vars: HashSet<Symbol>,
    /// The values a `sub EXPORT` hook returned for names in `block_vars`
    /// (their declaration keys), which the block's bindings read
    /// (`ModuleState::lexical_import_hook_values`).
    pub(super) hook_values: rustc_hash::FxHashMap<Symbol, Value>,
    /// The plain routines a `sub EXPORT` hook returned, by name: bound in
    /// the set as they are, with no env alias.
    pub(super) hook_routines: HashMap<Symbol, Value>,
    /// Whether the set is a module unit's own top-level one
    /// (`MODULE_UNIT_MARK`): its pad bindings belong to the module's
    /// mainline, not to an open block of the loading scope.
    pub(super) module_unit: bool,
    /// The trait handler families (`trait_mod:<is>`) this import bound as a
    /// dispatcher in a block's set (ADR-8751 stage 2): trait application asks
    /// such a set's binding of the name (`Interpreter::lexical_trait_dispatcher`).
    pub(super) trait_families: HashSet<Symbol>,
    /// Whether the import is the program's own top-level `use` running at
    /// parse time (ADR-17558 §7.19): the parse has not yet seen the `multi`s
    /// the unit declares after the `use`, which the set's id names at run
    /// time (`BLOCK_MULTIS_MARK`), so every multi family keeps the registry
    /// path, where the unit's candidates merge with it. Its plain routines
    /// still bind in the set, the program's own.
    families_on_registry: bool,
}

/// Whether `name` is one of the seven core array listops (ADR-0044 D1).
// Cost: O(1).
fn is_core_listop_name(name: &str) -> bool {
    matches!(
        name,
        "push" | "pop" | "shift" | "unshift" | "append" | "prepend" | "splice"
    )
}

impl Interpreter {
    /// Start collecting the imports of a `use` that fills a lexical import
    /// set. Every run of the `use` refills it: the import binds its plain
    /// routines only there, never in the registry. Returns the capture that
    /// was running (a module loading inside an outer block's `use`).
    // Cost: O(n), n = length of the set id `id`.
    pub(crate) fn begin_lexical_import_capture(
        &mut self,
        id: Symbol,
    ) -> Option<LexicalImportCapture> {
        let text = id.resolve();
        let block_multis = id_section(&text, BLOCK_MULTIS_MARK);
        let block_ops = id_section(&text, BLOCK_OPS_MARK);
        let block_vars = id_section(&text, BLOCK_VARS_MARK);
        let importer = self.executing_unit_sym_for_module_load();
        // A module unit's own top-level `use`: its mainline declares these.
        let module_unit = text.contains(MODULE_UNIT_MARK);
        if module_unit && !block_vars.is_empty() {
            self.module
                .module_unit_bound_imports
                .extend(block_vars.iter().copied());
        }
        // A `use` in a block of the program (a `BEGIN` body, a `do` block in
        // it) is the block's even while it runs at parse time: only the
        // program's own top-level `use` keeps its families on the registry
        // (#20312).
        let in_block_region = self
            .module
            .import_scope_stack
            .last()
            .is_some_and(|scope| scope.unit == importer && scope.region.is_some());
        let capture = LexicalImportCapture {
            block_multis,
            block_ops,
            core_extending: HashSet::new(),
            block_vars,
            unit: importer,
            routines: Vec::new(),
            amp_env_keys: HashSet::new(),
            lexical_defs: HashMap::new(),
            multi_defs: rustc_hash::FxHashMap::default(),
            protos: HashMap::new(),
            declared_protos: std::collections::HashSet::new(),
            hook_values: rustc_hash::FxHashMap::default(),
            hook_routines: HashMap::new(),
            module_unit,
            trait_families: HashSet::new(),
            families_on_registry: !module_unit
                && !in_block_region
                && !self.module.module_load_active()
                && crate::runtime::compile_time_begin::is_program_parse()
                && !crate::runtime::begin_fragment_imports::in_begin_fragment_run(),
        };
        self.module.lexical_import_capture.replace(capture)
    }

    /// Whether the running import is the top-level `use` of a module unit: its
    /// bindings are the whole unit's, not a block's.
    // Cost: O(1).
    pub(crate) fn lexical_import_is_module_unit(&self) -> bool {
        self.module
            .lexical_import_capture
            .as_ref()
            .is_some_and(|capture| {
                capture.module_unit && capture.unit == self.executing_unit_sym_for_module_load()
            })
    }

    /// Whether the running import is a `use` inside a block of the importing
    /// compunit (its import scope is open and is a block's region, not the
    /// BEGIN preload's or an `EVAL`'d unit's top level), rather than a unit's
    /// own top-level `use`. An `EVAL` of a whole program must import as the
    /// program does (the RakuAST `EVAL(slurp($file).AST)` check). A trait family
    /// binds lexically only there: a top-level import keeps the registry
    /// path, whose per-importer scoping keeps a module's unexported
    /// candidates out (#11310).
    // Cost: O(1).
    pub(crate) fn import_runs_in_open_block(&self) -> bool {
        let importer = self.executing_unit_sym_for_module_load();
        !self.lexical_import_is_module_unit()
            && self
                .module
                .lexical_import_capture
                .as_ref()
                .is_some_and(|capture| capture.unit == importer)
            && self
                .module
                .import_scope_stack
                .last()
                .is_some_and(|scope| {
                    let eval_unit_top = self.module.eval_import_unit == Some(importer)
                        && scope.region == self.module.eval_unit_region;
                    scope.scope_classes
                        && scope.unit == importer
                        && scope.region.is_some()
                        && !eval_unit_top
                })
    }

    /// [`Self::bind_family_lexically`] for a trait handler family: binds it
    /// and records it as one trait application may ask the set for.
    // Cost: as `bind_family_lexically`.
    pub(crate) fn bind_trait_family_lexically(
        &mut self,
        name: &str,
        entries: &[(Symbol, std::sync::Arc<crate::ast::FunctionDef>)],
        proto: Option<&crate::ast::FunctionDef>,
    ) -> bool {
        if !self.import_runs_in_open_block() || !self.bind_family_lexically(name, entries, proto) {
            return false;
        }
        if let Some(capture) = self.module.lexical_import_capture.as_mut() {
            capture.trait_families.insert(Symbol::intern(name));
        }
        true
    }

    /// Whether the running import binds `name` lexically rather than
    /// aliasing it into the registry, and if so record `def` as its binding.
    /// Only a plain routine (no multi candidates, no proto, not an operator)
    /// imported by the compunit that wrote the block-scoped `use` qualifies;
    /// everything else keeps the registry alias (ADR-8751 stage 2).
    // Cost: O(1).
    pub(crate) fn bind_routine_lexically(
        &mut self,
        name: &str,
        def: &std::sync::Arc<crate::ast::FunctionDef>,
    ) -> bool {
        let importer = self.executing_unit_sym_for_module_load();
        let Some(capture) = self.module.lexical_import_capture.as_mut() else {
            return false;
        };
        if capture.unit != importer {
            return false;
        }
        capture
            .lexical_defs
            .insert(Symbol::intern(name), std::sync::Arc::clone(def));
        true
    }

    /// Whether the importing block declares the variable `name` (its
    /// declaration spelling) itself, bound to the module's package variable,
    /// so the running import writes no env alias for it (ADR-8751).
    // Cost: O(1); O(v) in a role body's `use`, v = the variables it imports.
    pub(crate) fn block_binds_imported_var(&self, name: &str) -> bool {
        if let Some((unit, names)) = &self.module.role_body_bound_imports
            && names.contains(&Symbol::intern(name))
            && *unit == self.executing_unit_sym_for_module_load()
        {
            return true;
        }
        let Some(capture) = self.module.lexical_import_capture.as_ref() else {
            return false;
        };
        !capture.block_vars.is_empty()
            && capture.unit == self.executing_unit_sym_for_module_load()
            && (capture.block_vars.contains(&Symbol::intern(name))
                // A type is bound as a term (`my \T := ...`).
                || capture
                    .block_vars
                    .contains(&Symbol::intern(&crate::runtime::term_names::term_key(name))))
    }

    /// Whether the importing block declares a `multi` of the family `name`
    /// itself (`BLOCK_MULTIS_MARK`, or `BLOCK_OPS_MARK` for a user operator).
    /// Such a family keeps the registry path, where the import still starts a
    /// new lexical family that hides the enclosing one (#19934).
    // Cost: O(1).
    pub(crate) fn import_block_extends_family(&self, name: &str) -> bool {
        let Some(capture) = self.module.lexical_import_capture.as_ref() else {
            return false;
        };
        let sym = Symbol::intern(name);
        capture.unit == self.executing_unit_sym_for_module_load()
            && (capture.block_multis.contains(&sym) || capture.block_ops.contains(&sym))
    }

    /// The candidates of the family `name` the importing block declared
    /// itself: the ones its own hoisted `multi` declarations registered since
    /// its import scope opened (`decl_order_at_open`), in the importing unit.
    /// `None` when there is no such scope to tell them by, or when the block's
    /// candidates are not registered yet (an import running at parse time,
    /// before the block's declarations): the family then keeps the registry
    /// path, and the block's run-time `use` binds it.
    // Cost: O(k), k = registry keys of the family.
    fn block_own_candidates(
        &self,
        name: &str,
    ) -> Option<Vec<std::sync::Arc<crate::ast::FunctionDef>>> {
        let importer = self.executing_unit_sym_for_module_load();
        let scope = self
            .module
            .import_scope_stack
            .last()
            .filter(|scope| scope.unit == importer && scope.region.is_some())?;
        let opened = scope.decl_order_at_open;
        let family = crate::qualified::qualified(self.current_package_sym(), Symbol::intern(name));
        let registry = self.types.routines();
        let own: Vec<_> = registry
            .functions
            .family_keys(family.as_str())
            .iter()
            .filter_map(|key| registry.functions.get(key))
            .filter(|def| {
                def.decl_order >= opened
                    && self.io.unit_of_source_sym(def.source_file.as_deref().map(Symbol::intern))
                        == importer
            })
            .cloned()
            .collect();
        (!own.is_empty()).then_some(own)
    }

    /// Whether the running import binds the multi family `name` (its
    /// candidates `entries`, `proto` its proto if it exported one) lexically
    /// rather than aliasing it into the registry, and if so record the
    /// candidates as the family's binding (ADR-8751 stage 2). A proto whose
    /// body does more than `{*}` is recorded too: the family's dispatcher
    /// value runs it, and its `{*}` comes back to the candidates.
    // Cost: O(c), c = candidates.
    pub(crate) fn bind_family_lexically(
        &mut self,
        name: &str,
        entries: &[(Symbol, std::sync::Arc<crate::ast::FunctionDef>)],
        proto: Option<&crate::ast::FunctionDef>,
    ) -> bool {
        if self
            .module
            .lexical_import_capture
            .as_ref()
            .is_some_and(|capture| capture.families_on_registry)
        {
            return false;
        }
        // An only-star proto with no candidates (a bodied one imports as a
        // plain routine) has nothing to dispatch to, but binding it keeps the
        // import out of the registry, where it would hide the importer's
        // routine of the name from callees outside the block (#13994).
        if entries.is_empty()
            && let Some(proto) = proto
        {
            return self.bind_routine_lexically(name, &std::sync::Arc::new(proto.clone()));
        }
        if proto.is_none() && is_core_listop_name(name) {
            if let Some(capture) = self.module.lexical_import_capture.as_mut() {
                capture.core_extending.insert(Symbol::intern(name));
            }
            return false;
        }
        if entries.is_empty() || !entries.iter().all(|(key, _)| key.as_str().contains('/')) {
            return false;
        }
        // The block declares a `multi` of the family itself: its candidates
        // join the imported family, which hides the enclosing one (rakudo: the
        // import is the module's proto, and the block's `multi` adds to it).
        let own = if self.import_block_extends_family(name) {
            match self.block_own_candidates(name) {
                Some(own) => own,
                None => return false,
            }
        } else {
            Vec::new()
        };
        let importer = self.executing_unit_sym_for_module_load();
        if !own.is_empty() && !name.contains(":<") && importer == crate::runtime::main_unit() {
            let defs: Vec<_> = entries.iter().map(|(_, def)| std::sync::Arc::clone(def)).collect();
            self.share_block_family_with(Symbol::intern(name), &defs);
        }
        let Some(capture) = self.module.lexical_import_capture.as_mut() else {
            return false;
        };
        if capture.unit != importer {
            return false;
        }
        // `entries` come from a registry key walk (hash order), but the family
        // later ranks equally narrow candidates by the order they are listed
        // here (`pick_captured_multi_candidate` stamps them in turn): keep the
        // declaration order Rakudo breaks such ties by.
        let mut defs: Vec<std::sync::Arc<crate::ast::FunctionDef>> =
            entries.iter().map(|(_, def)| std::sync::Arc::clone(def)).collect();
        for def in own {
            if !defs.iter().any(|d| std::sync::Arc::ptr_eq(d, &def)) {
                defs.push(def);
            }
        }
        defs.sort_by_key(|def| def.decl_order);
        capture.multi_defs.insert(Symbol::intern(name), defs);
        if proto.is_some() {
            capture.declared_protos.insert(Symbol::intern(name));
        }
        if let Some(proto) = proto.filter(|proto| !proto_body_only_dispatches(&proto.body)) {
            capture
                .protos
                .insert(Symbol::intern(name), std::sync::Arc::new(proto.clone()));
        }
        true
    }

    /// Bind a plain `sub infix:<op>` of a built-in operator as the one
    /// candidate of a family that shadows the built-in in the importing block
    /// (a plain routine replaces CORE's operator, it does not extend it).
    // Cost: O(1).
    pub(crate) fn bind_plain_builtin_operator_lexically(
        &mut self,
        name: &str,
        def: &std::sync::Arc<crate::ast::FunctionDef>,
    ) -> bool {
        let importer = self.executing_unit_sym_for_module_load();
        let Some(capture) = self.module.lexical_import_capture.as_mut() else {
            return false;
        };
        let sym = Symbol::intern(name);
        if capture.unit != importer || capture.block_multis.contains(&sym) {
            return false;
        }
        capture.multi_defs.insert(sym, vec![std::sync::Arc::clone(def)]);
        capture.declared_protos.insert(sym);
        true
    }


    /// Finish the capture [`Self::begin_lexical_import_capture`] started and
    /// bind the imported routines into the set `id`. `outer` is the capture
    /// that was running when this one began (a nested load's own `use`).
    // Cost: O(r) plus O(e + c) per imported multi family, r = routines the
    // `use` imported, e = the frame env (the dispatcher captures it), c = the
    // family's candidates.
    pub(crate) fn finish_lexical_import_capture(
        &mut self,
        id: Symbol,
        outer: Option<LexicalImportCapture>,
    ) {
        let Some(capture) = std::mem::replace(&mut self.module.lexical_import_capture, outer)
        else {
            return;
        };
        // A `sub EXPORT` hook that handed out routines (`hook_routines`) leaves
        // its set an entry even with no values for the block's own names: the
        // hook runs on every import and may return different code each time,
        // so such a set is never replayed (`lexical_import_replay`).
        let hook_values = (!capture.hook_values.is_empty() || !capture.hook_routines.is_empty())
            .then(|| std::sync::Arc::new(capture.hook_values));
        self.module.lexical_imports.write(|tables| match hook_values {
            Some(values) => {
                tables.hook_values.insert(id, values);
            }
            None => {
                tables.hook_values.remove(&id);
            }
        });
        // A family an earlier `use` of this scope bound too (the provider and
        // a module extending its exported proto) is one family: this set's
        // dispatcher spans the earlier candidates as well.
        let mut multi_defs = capture.multi_defs;
        // Candidates for a core listop name extend CORE's dispatch set
        // (ADR-0044 D1): a dispatcher over them alone would hide the core
        // array forms, so a family without its own proto stays a registry alias.
        multi_defs.retain(|name, _| !capture.core_extending.contains(name));
        let importer = self.executing_unit_sym_for_module_load();
        let earlier_sets: Vec<Symbol> = match self.module.import_scope_stack.last() {
            Some(scope) if scope.unit == importer => scope.lexical_sets.clone(),
            _ => self
                .module
                .lexical_imports.read().unit_sets
                .get(&importer)
                .cloned()
                .unwrap_or_default(),
        }
        .into_iter()
        .filter(|s| *s != id)
        .collect();
        for (name, defs) in multi_defs.iter_mut() {
            for earlier in &earlier_sets {
                let Some(prior) = self
                    .module
                    .lexical_imports.read().families
                    .get(earlier)
                    .and_then(|families| families.get(name).cloned())
                else {
                    continue;
                };
                for def in prior.iter().rev() {
                    if !defs.iter().any(|d| std::sync::Arc::ptr_eq(d, def)) {
                        defs.insert(0, std::sync::Arc::clone(def));
                    }
                }
            }
        }
        self.module.lexical_imports.write(|tables| {
            tables.families.insert(id, multi_defs.clone());
        });
        let mut set = rustc_hash::FxHashMap::default();
        for (package, name) in capture.routines {
            if set.contains_key(&name) {
                // Each candidate of a multi family notes the family's name.
                continue;
            }
            let amp = Symbol::intern(&format!("&{}", name.resolve()));
            // A value the `sub EXPORT` hook handed out under the name is the
            // import, ahead of a same-named routine a module the hook `use`d
            // for itself left in the capture.
            let binding = if let Some(value) = capture.hook_routines.get(&name) {
                Some(LexicalImport::Code(value.clone()))
            } else if let Some(def) = capture.lexical_defs.get(&name) {
                Some(LexicalImport::Routine(std::sync::Arc::clone(def)))
            } else if let Some(candidates) = multi_defs
                .get(&name)
                .filter(|_| !capture.amp_env_keys.contains(&amp))
            {
                // (A family a `sub EXPORT` hook also handed candidates of
                // keeps the env alias that carries both.)
                // A multi family binds as its dispatcher value over the
                // candidates the import installed (ADR-8751 stage 2), which a
                // closure keeps after the block's registry aliases are gone.
                // Neither the `&name` env key nor the proto's plain key may
                // answer instead: a call through either re-dispatches by name.
                let dispatcher =
                    self.sub_value_from_multi_candidates(name.as_str(), candidates.clone());
                // A built-in operator's user candidates add to the built-in:
                // a call none of them accepts is the operator's own.
                let dispatcher = if extends_builtin_operator(name.as_str()) {
                    self.module.note_lexical_operator_candidate_defs(&dispatcher, candidates);
                    let dispatcher = Self::with_builtin_operator_fallback(dispatcher);
                    if capture.declared_protos.contains(&name) {
                        crate::runtime::accessors_resolve::with_proto_shadowing_core(dispatcher)
                    } else {
                        dispatcher
                    }
                } else if Self::is_builtin_routine_name(name.as_str())
                    && !capture.declared_protos.contains(&name)
                {
                    // A proto-less `multi` named like a core routine adds
                    // candidates to CORE's proto (Future's
                    // `multi await(Future $f) is export`): a call none of
                    // them accepts is the core routine's own. The family
                    // still hides an outer user family (#19950).
                    crate::runtime::accessors_resolve::with_lexical_family_marker(Self::with_builtin_operator_fallback(
                        dispatcher,
                    ))
                } else {
                    // The family is the import's candidates alone (#19950).
                    crate::runtime::accessors_resolve::with_lexical_family_marker(dispatcher)
                };
                Some(LexicalImport::Code(match capture.protos.get(&name) {
                    Some(proto) => self.with_dispatch_proto(dispatcher, proto),
                    None => dispatcher,
                }))
            } else if capture.amp_env_keys.contains(&amp) {
                // A hook handed out candidates of a built-in operator: they
                // join the operator through its env alias (the operator's own
                // dispatch finds them there, with the built-in as fallback), a
                // set binding would shadow the built-in for a call none of
                // them accepts.
                // An earlier `use` of the scope that bound the operator's family
                // as a dispatcher keeps it; this set binds that dispatcher
                // extended by the hook's candidates (#17828).
                if extends_builtin_operator(name.as_str()) {
                    self.extend_earlier_family_with_hook(name, &earlier_sets, self.env.get_sym(amp))
                } else {
                    self.env
                        .get_sym(amp)
                        .filter(|value| matches!(value.view(), ValueView::Sub(_)))
                        .cloned()
                        .map(LexicalImport::Code)
                }
            } else if capture.core_extending.contains(&name) {
                None
            } else {
                self.types.routines()
                    .function_def(crate::qualified::qualified(package, name))
                    .map(LexicalImport::Routine)
            };
            if let Some(binding) = binding {
                // A family an earlier `use` of the scope handed out as a
                // dispatcher value (a `sub EXPORT` hook) is the same family.
                let is_family = !capture.hook_routines.contains_key(&name)
                    && multi_defs.contains_key(&name);
                let env_hook = (is_family
                    && self.module.export_amp_override_names.contains(&name))
                .then(|| self.env.get_sym(amp).cloned())
                .flatten();
                let binding = self.merge_earlier_import_dispatchers(
                    binding,
                    name,
                    &earlier_sets,
                    is_family,
                    env_hook.as_ref(),
                );
                set.insert(name, binding);
            }
        }
        let binds_operator = set
            .values()
            .any(|b| matches!(b, LexicalImport::Code(v) if is_builtin_operator_dispatcher(v)));
        // One world write: the `LexImportCall` site memos are keyed by the
        // table's generation, which it moves (#18137).
        if binds_operator {
            super::lexical_operator_import_flag::note_operator_import();
        }
        // Only a family this import bound as a dispatcher answers a trait: a
        // set can name `trait_mod:<is>` through other bindings (a hook value,
        // a module routine) that trait application never consulted.
        let binds_trait = capture
            .trait_families
            .iter()
            .any(|name| matches!(set.get(name), Some(LexicalImport::Code(_))));
        self.module.lexical_imports.write(|tables| {
            tables.binds_trait_family |= binds_trait;
            if binds_trait {
                tables.trait_sets.insert(id);
            } else {
                tables.trait_sets.remove(&id);
            }
            if binds_operator {
                tables.operator_sets.insert(id);
            } else {
                tables.operator_sets.remove(&id);
            }
            tables.sets.insert(id, std::sync::Arc::new(set));
        });
    }


    /// Note a routine alias the running import installed (see
    /// [`Self::record_imported_routine_alias`]).
    // Cost: O(1).
    pub(crate) fn note_lexical_import_routine(&mut self, package: &str, name: &str) {
        let importer = self.executing_unit_sym_for_module_load();
        if let Some(capture) = self.module.lexical_import_capture.as_mut()
            && capture.unit == importer
        {
            capture
                .routines
                .push((Symbol::intern(package), Symbol::intern(name)));
        }
    }

    /// Note a multi candidate of family `name` the running import installed. A
    /// family the importing scope extends itself keeps the registry, where its
    /// own candidates are (#25466).
    // Cost: O(1) amortized.
    pub(crate) fn note_lexical_import_candidate(
        &mut self,
        name: &str,
        def: &std::sync::Arc<crate::ast::FunctionDef>,
    ) {
        let importer = self.executing_unit_sym_for_module_load();
        if let Some(capture) = self.module.lexical_import_capture.as_mut()
            && capture.unit == importer
            && !capture.families_on_registry
            && !capture.block_multis.contains(&Symbol::intern(name))
            && !capture.block_ops.contains(&Symbol::intern(name))
        {
            capture
                .multi_defs
                .entry(Symbol::intern(name))
                .or_default()
                .push(std::sync::Arc::clone(def));
        }
    }

    /// Note an env key the running import wrote (see
    /// [`Self::import_env_insert`]).
    // Cost: O(1).
    pub(crate) fn note_lexical_import_env_key(&mut self, key: Symbol) {
        if !key.as_str().starts_with('&') {
            return;
        }
        let importer = self.executing_unit_sym_for_module_load();
        if let Some(capture) = self.module.lexical_import_capture.as_mut()
            && capture.unit == importer
        {
            capture.amp_env_keys.insert(key);
        }
    }

    /// Record that the innermost import scope's block declares the import
    /// `name` itself (a variable, constant or type it binds in its pad), so
    /// a routine written outside the block hides it like an imported env key.
    // Cost: O(|name|).
    pub(crate) fn note_block_bound_import(&mut self, name: &str) {
        let name = crate::runtime::term_names::term_spelling(name).unwrap_or(name);
        let term = crate::runtime::term_names::term_key(name);
        // A unit's own top-level `use` binds in the unit's mainline (a
        // module unit's, or the program's, which opens no import scope): the
        // import is the unit's, recorded as its provenance, which the unit's
        // own routines consult (`bare_name_visible_here`).
        if self.module.import_scope_stack.is_empty()
            || self
                .module
                .lexical_import_capture
                .as_ref()
                .is_some_and(|capture| capture.module_unit)
        {
            self.note_unit_env_import(Symbol::intern(name));
            self.note_unit_env_import(Symbol::intern(&term));
            return;
        }
        if let Some(top) = self.module.import_scope_stack.last_mut() {
            top.block_bound_keys.insert(Symbol::intern(name));
            top.block_bound_keys.insert(Symbol::intern(&term));
        }
    }

    /// Record that the innermost import scope's block filled set `id`.
    // Cost: O(s), s = sets the scope already holds (usually 0).
    pub(crate) fn note_active_lexical_import_set(&mut self, id: Symbol) {
        let importer = self.executing_unit_sym_for_module_load();
        // A `use` at the unit's own top level, or in a module's body loaded
        // while an importer's block is open, belongs to the unit (the scope on
        // top is the importer's).
        match self.module.import_scope_stack.last_mut() {
            Some(top) if top.unit == importer => {
                if !top.lexical_sets.contains(&id) {
                    top.lexical_sets.push(id);
                }
            }
            _ => {
                self.module.lexical_imports.write(|tables| {
                    let sets = tables.unit_sets.entry(importer).or_default();
                    if !sets.contains(&id) {
                        sets.push(id);
                    }
                });
            }
        }
    }

    /// The routines the running unit's top-level `use`s bound in their import
    /// sets, by name.
    // Cost: O(r), r = routines those sets bind.
    pub(crate) fn unit_lexical_import_routines(&self) -> Vec<(Symbol, Value)> {
        let mut routines: Vec<(Symbol, Value)> = Vec::new();
        for id in self.running_unit_lexical_sets() {
            let Some(set) = self.module.lexical_imports.read().sets.get(&id).cloned() else {
                continue;
            };
            for (name, binding) in set.iter() {
                if routines.iter().any(|(seen, _)| seen == name) {
                    continue;
                }
                let value = match binding {
                    LexicalImport::Code(value) => value.clone(),
                    LexicalImport::Routine(def) => self.sub_value_from_function_def((**def).clone()),
                };
                routines.push((*name, value));
            }
        }
        routines
    }

    /// The routine `name` the top-level `use`s of `unit` imported: what
    /// `::CALLERS::<&name>` finds in a caller's lexical scope. Reads the unit's
    /// sets, whichever unit is running.
    // Cost: O(s), s = import sets the unit filled.
    pub(crate) fn unit_import_routine(&self, unit: Symbol, name: &str) -> Option<Value> {
        let chain: Vec<Symbol> = self
            .module
            .lexical_imports
            .read()
            .unit_sets
            .get(&unit)?
            .iter()
            .rev()
            .copied()
            .collect();
        match self.module.lexical_import_binding(&chain, Symbol::intern(name))? {
            LexicalImport::Code(value) => Some(value),
            LexicalImport::Routine(def) => Some(self.sub_value_from_function_def((*def).clone())),
        }
    }

    /// Whether the code running now is a module's own top level (or a role
    /// body composed from it) while a routine of its importer is still on the
    /// stack: the module sees its own `use`s, not the importer's scopes (#14481).
    /// An `END` that an `EVAL`'d unit installed also runs as its unit's own top
    /// level, but sees the chain it was installed with (`eval_import_chain`).
    // Cost: O(1).
    fn running_module_mainline(&self) -> bool {
        !self.module.module_loading_unit_stack.is_empty()
            && self.executing_unit_sym_for_module_load() != self.executing_unit_sym()
            && self.module.eval_import_unit != Some(self.executing_unit_sym_for_module_load())
    }

    /// The import sets around code running in a module's own top level: the
    /// open blocks of that module, then its top-level `use`s.
    // Cost: O(s), s = open import scopes' sets.
    fn module_mainline_import_chain(&self) -> Vec<Symbol> {
        let unit = self.executing_unit_sym_for_module_load();
        self.module
            .import_scope_stack
            .iter()
            .rev()
            .filter(|scope| scope.unit == unit)
            .flat_map(|scope| scope.lexical_sets.iter().rev())
            .copied()
            .chain(self.running_unit_lexical_sets())
            .collect()
    }

    /// The import sets the running unit's top-level `use`s filled, innermost
    /// first.
    // Cost: O(s), s = sets the unit filled.
    fn running_unit_lexical_sets(&self) -> impl Iterator<Item = Symbol> + '_ {
        let sets: Vec<Symbol> = if self.module.unit_sets_hidden {
            Vec::new()
        } else {
            self.module
                .lexical_imports
                .read()
                .unit_sets
                .get(&self.executing_unit_sym_for_module_load())
                .map(|sets| sets.iter().rev().copied().collect())
                .unwrap_or_default()
        };
        sets.into_iter()
    }

    /// The lexical import sets a BEGIN phaser sees, innermost first: the
    /// active chain, then every import scope open around the phaser (the
    /// blocks being compiled, an `EVAL`'d unit's top level whose chain is not
    /// recorded until its compilation ends), then the running unit's own.
    // Cost: O(s), s = sets of the open import scopes and the unit.
    pub(crate) fn compile_time_import_chain(&self) -> Vec<Symbol> {
        let mut chain = self.active_lexical_import_chain();
        let open = self
            .module
            .import_scope_stack
            .iter()
            .rev()
            .flat_map(|scope| scope.lexical_sets.iter().rev().copied());
        for set in open.chain(self.running_unit_lexical_sets()) {
            if !chain.contains(&set) {
                chain.push(set);
            }
        }
        chain
    }

    /// The lexical import sets of the blocks whose import scope is open,
    /// innermost first: what a lookup by a run-time name sees.
    // Cost: O(s), s = open import scopes' sets.
    pub(crate) fn active_lexical_import_chain(&self) -> Vec<Symbol> {
        if self.running_module_mainline() {
            return self.module_mainline_import_chain();
        }
        if let Some(eval_chain) = &self.module.eval_import_chain {
            // The sets the EVAL'd unit's own `use`s filled (its top level and
            // the blocks open inside it) come before the sets around the
            // `EVAL` call: `use P5substr; substr($s, 4) = 'dy'` in an EVAL
            // finds the import.
            let mut chain: Vec<Symbol> = Vec::new();
            // Only code of the EVAL'd unit itself: a routine of another
            // compunit it called does not see the unit's imports.
            let in_eval_unit = self.module.eval_import_unit == Some(self.executing_unit_sym());
            if in_eval_unit && let Some(region) = self.module.eval_unit_region {
                let own = self
                    .module
                    .import_scope_stack
                    .iter()
                    .rposition(|scope| scope.region == Some(region));
                if let Some(first) = own {
                    chain.extend(
                        self.module.import_scope_stack[first..]
                            .iter()
                            .rev()
                            .flat_map(|scope| scope.lexical_sets.iter().rev())
                            .copied(),
                    );
                }
            }
            for set in eval_chain {
                if !chain.contains(set) {
                    chain.push(*set);
                }
            }
            // A routine of another compunit the EVAL'd code called (a role
            // body composed in the EVAL, #14481) sees its own unit's
            // top-level `use`s, which the EVAL's chain cannot name.
            if self.module.eval_import_unit != Some(self.executing_unit_sym()) {
                for set in self.running_unit_lexical_sets() {
                    if !chain.contains(&set) {
                        chain.push(set);
                    }
                }
            }
            return chain;
        }
        self.module
            .import_scope_stack
            .iter()
            .rev()
            .flat_map(|scope| scope.lexical_sets.iter().rev())
            .copied()
            .chain(self.running_unit_lexical_sets())
            .collect()
    }

    /// The import sets of the `use`-blocks the running frame itself opened,
    /// innermost first. The frame is the innermost routine or closure, not an
    /// inlined bare block.
    // Cost: O(s + b), s = open import scopes' sets, b = inlined blocks on top
    // of the routine stack.
    pub(crate) fn frame_import_sets(&self) -> Vec<Symbol> {
        let frame_depth = self
            .routine_stack()
            .iter()
            .rposition(|f| !f.is_inlined_block)
            .map_or(0, |i| i + 1);
        self.module
            .import_scope_stack
            .iter()
            .rev()
            .filter(|scope| scope.routine_depth >= frame_depth)
            .flat_map(|scope| scope.lexical_sets.iter().rev())
            .copied()
            .collect()
    }

    /// The import sets an `EVAL` called from the running frame starts inside,
    /// innermost first: the sets of the `use`-blocks open in this frame (a
    /// scope a routine this frame was called from opened is outside it), then
    /// the chain the running code's `EVAL` sites were compiled under. Code
    /// that records no `EVAL` site keeps every open set.
    // Cost: O(s + e), s = open import scopes' sets, e = the code's EVAL site chains.
    pub(crate) fn eval_lexical_import_chain(&self) -> Vec<Symbol> {
        if self.running_module_mainline() {
            return self.module_mainline_import_chain();
        }
        let Some(code) = self.running_code() else {
            return self.active_lexical_import_chain();
        };
        let mut sites = code.eval_site_chains.iter();
        let Some(first) = sites.next() else {
            return self.active_lexical_import_chain();
        };
        let mut chain = self.frame_import_sets();
        for set in self.running_unit_lexical_sets() {
            if !chain.contains(&set) {
                chain.push(set);
            }
        }
        // Innermost first, so the sets every EVAL site shares are a suffix.
        let mut common: &[Symbol] = first;
        for site in sites {
            let shared = common
                .iter()
                .rev()
                .zip(site.iter().rev())
                .take_while(|(a, b)| a == b)
                .count();
            common = &common[common.len() - shared..];
        }
        for set in common {
            if !chain.contains(set) {
                chain.push(*set);
            }
        }
        chain
    }

    /// [`Self::eval_lexical_import_chain`] for the `EVAL` call running now:
    /// the sets around that call, where the code has other `EVAL`s outside
    /// them (`{ use M; try EVAL $a }; EVAL $b`).
    // Cost: O(s + e), s = open import scopes' sets, e = the code's EVAL site chains.
    pub(crate) fn eval_call_import_chain(&self) -> Vec<Symbol> {
        let known = self.eval_lexical_import_chain();
        let [scope] = self.eval_scope_names() else {
            return known;
        };
        if self.running_module_mainline() {
            return known;
        }
        let mut chain = self.frame_import_sets();
        for set in scope.import_chain.iter().chain(&known) {
            if !chain.contains(set) {
                chain.push(*set);
            }
        }
        chain
    }

    /// Whether an open block's `use` bound the routine `name` lexically, for
    /// the sets an `EVAL` running now starts inside.
    // Cost: O(s), s = open import scopes' sets.
    pub(crate) fn lexically_imported_routine(&self, name: &str) -> bool {
        if self.module.import_scope_stack.is_empty()
            && self.module.eval_import_chain.is_none()
            && self.module.lexical_imports.read().unit_sets.is_empty()
        {
            return false;
        }
        let chain = self.active_lexical_import_chain();
        !chain.is_empty()
            && self
                .module.lexical_import_binding(&chain, Symbol::intern(name))
                .is_some()
    }

    /// Whether the running unit declares a routine `name` itself (in its own
    /// file), as opposed to importing one.
    // Cost: O(1) hashed probes plus one unit lookup.
    pub(crate) fn running_unit_declares_routine(&self, name: &str) -> bool {
        let anchor = self.current_unit;
        self.resolve_function(name).is_some_and(|def| {
            def.source_file.is_some()
                && self.io.unit_of_declaring_file(def.source_file.as_deref()) == anchor
        })
    }

    /// Whether the scopes of the running unit that are open declare `name` as a
    /// `multi` family, with a candidate of the unit's own file.
    // Cost: O(1) hashed probes for a name without candidates; else O(k), k =
    // the family's candidates.
    fn running_unit_declares_family(&self, name: &str) -> bool {
        let anchor = self.current_unit;
        self.resolve_all_multi_candidates(name).iter().any(|def| {
            def.source_file.is_some()
                && self.io.unit_of_declaring_file(def.source_file.as_deref()) == anchor
        })
    }

    /// Whether the running unit declares a `multi` family `name` that is
    /// scoped to its importers (`unit_multi_scope.rs`).
    // Cost: O(1) hash probes.
    fn unit_scoped_family_declared(&self, name: &str) -> bool {
        Symbol::lookup(name)
            .and_then(|name| self.module.operator_import_units.get(&name))
            .is_some_and(|families| families.contains_key(&self.current_unit))
    }

    /// The code object the innermost set of `chain` that binds `name` holds.
    // Cost: O(c) plus building the code object, c = the chain's sets.
    pub(crate) fn lexical_import_code_object(
        &self,
        chain: &[Symbol],
        name: Symbol,
    ) -> Option<Value> {
        Some(match self.module.lexical_import_binding(chain, name)? {
            LexicalImport::Code(value) => value,
            LexicalImport::Routine(def) => self.sub_value_from_function_def((*def).clone()),
        })
    }

    /// The code object `&name` is lexically imported as in an open block, for
    /// a by-name lookup (`::('&name')`, `&::("name")`).
    // Cost: O(s) plus building the code object.
    pub(crate) fn active_lexical_import_value(&self, name: &str) -> Option<Value> {
        if self.module.import_scope_stack.is_empty() && self.module.lexical_imports.read().unit_sets.is_empty() {
            return None;
        }
        // The sets lexically around the lookup site, as for an `EVAL`: a
        // routine called from the `use`-block is outside them.
        let mut chain = self.eval_lexical_import_chain();
        // A routine the running unit declares itself wins over what its
        // top-level `use`s import (Rakudo reports a redeclaration there);
        // a block's own `use` still wins over the unit's routine.
        if self.running_unit_declares_routine(name)
            || self.unit_scoped_family_declared(name)
        {
            let mut unit_sets: Vec<Symbol> = self.running_unit_lexical_sets().collect();
            // Nor does the unit's code see the blocks of another compunit it
            // is called from (#23099).
            unit_sets.extend(
                self.module
                    .import_scope_stack
                    .iter()
                    .filter(|scope| scope.unit != self.current_unit)
                    .flat_map(|scope| scope.lexical_sets.iter().copied()),
            );
            // An `EVAL`'d unit's own top-level `use`s are its unit sets too.
            if let Some(region) = self.module.eval_unit_region
                && let Some(scope) = self
                    .module
                    .import_scope_stack
                    .iter()
                    .rev()
                    .find(|scope| scope.region == Some(region))
            {
                unit_sets.extend(scope.lexical_sets.iter().copied());
            }
            chain.retain(|id| !unit_sets.contains(id));
        }
        let name_sym = Symbol::intern(name);
        // So does a `multi` of a scope around the site, which the code knows:
        // one that only a caller declares hides nothing here.
        if let Some(code) = self.running_code()
            && !code.site_hidden_imports.is_empty()
            && !chain.is_empty()
            && self.running_unit_declares_family(name)
        {
            let nearest = self.module.lexical_import_binding(&chain, name_sym);
            let around = chain.len();
            self.leave_hidden_imports_out(&mut chain, code, name_sym);
            // Without a `proto` of its own, the `multi` adds its candidates to
            // an imported family, and hides an imported plain routine.
            if chain.len() < around
                && let Some(LexicalImport::Code(family)) = nearest
                && let Some(joined) = self.family_joined_by_running_multis(&family, name)
            {
                return Some(joined);
            }
        }
        if chain.is_empty() {
            return None;
        }
        self.lexical_import_code_object(&chain, name_sym)
    }

    /// The imported family `family` with the candidates that the running
    /// scopes declare for its `name`; `None` when it is a plain routine or the
    /// scopes declare a `proto`, which opens a family of its own.
    // Cost: O(c), c = the candidates of both, plus building the code object.
    fn family_joined_by_running_multis(&self, family: &Value, name: &str) -> Option<Value> {
        let ValueView::Sub(data) = family.view() else {
            return None;
        };
        let mut candidates = Self::captured_dispatch_candidates(&data)?;
        if self.has_proto(name) {
            return None;
        }
        let own = self.sub_value_from_multi_candidates(name, self.resolve_all_multi_candidates(name));
        if let ValueView::Sub(own) = own.view() {
            candidates.extend(Self::captured_dispatch_candidates(&own).unwrap_or_default());
        }
        Some(with_dispatch_candidates(&data, candidates))
    }

    /// Take out of `chain` the import sets whose `name` a routine around the
    /// running site hides (`CompiledCode::site_hidden_imports`). The site is
    /// told by the `use`-blocks that the running frame has open.
    // Cost: O(s * c), s = such sites of `code`, c = `chain`.
    fn leave_hidden_imports_out(&self, chain: &mut Vec<Symbol>, code: &CompiledCode, name: Symbol) {
        let of_unit: Vec<Symbol> = self.running_unit_lexical_sets().collect();
        let mut open = self.frame_import_sets();
        open.retain(|set| !of_unit.contains(set));
        let around = || {
            let sites = code.site_hidden_imports.iter();
            sites.filter(|site| site.chain.starts_with(&open))
        };
        let Some(fewest) = around().map(|site| site.chain.len()).min() else {
            return;
        };
        let hides = |set: Symbol| {
            around().any(|site| site.chain.len() == fewest && site.hidden.contains(&(set, name)))
        };
        // A set of the unit that the code was not compiled in holds what the
        // unit's own `use`s imported as it was parsed: what hides the
        // outermost set of the site hides that one (as in
        // `EvalScope::imports_hidden_from`).
        let hides_unit = around().filter_map(|site| site.chain.last()).any(|&set| hides(set));
        chain.retain(|&set| !(hides(set) || hides_unit && of_unit.contains(&set)));
    }

    /// [`crate::runtime::module_state::ModuleState::lexical_import_binding`] for the user candidates of a built-in
    /// operator: every import set of `chain` that binds `name` adds its
    /// candidates, as two `use`s of modules that both extend `+` add both
    /// modules' candidates to the block's `+` (roast `S11-modules/export.t`).
    // Cost: O(c) probe, c = enclosing `use`-blocks; O(k) more to merge, k =
    // candidates, when more than one set binds the operator.
    pub(crate) fn lexical_import_operator_binding(
        &self,
        chain: &[Symbol],
        name: Symbol,
    ) -> Option<LexicalImport> {
        // No set binds a built-in operator's dispatcher: nothing to merge.
        if self.module.lexical_imports.read().operator_sets.is_empty() {
            return self.module.lexical_import_binding(chain, name);
        }
        let mut found = chain.iter().filter_map(|id| {
            match self.module.lexical_imports.read().sets.get(id)?.get(&name)? {
                LexicalImport::Code(value) if is_builtin_operator_dispatcher(value) => {
                    Some(value.clone())
                }
                _ => None,
            }
        });
        let Some(first) = found.next() else {
            return self.module.lexical_import_binding(chain, name);
        };
        let rest: Vec<Value> = found.collect();
        if rest.is_empty() {
            return Some(LexicalImport::Code(first));
        }
        let candidates_of = |value: &Value| -> Vec<Value> {
            match value.view() {
                ValueView::Sub(data) => Self::captured_dispatch_candidates(&data).unwrap_or_default(),
                _ => Vec::new(),
            }
        };
        let mut candidates = candidates_of(&first);
        for value in &rest {
            candidates.extend(candidates_of(value));
        }
        let ValueView::Sub(data) = first.view() else {
            return Some(LexicalImport::Code(first));
        };
        Some(LexicalImport::Code(with_dispatch_candidates(&data, candidates)))
    }


    /// Whether one of the import sets `chain` binds the bare word `name`:
    /// as a term a `sub EXPORT` hook bound
    /// ([`Self::lexical_import_hook_term`]) or as a routine
    /// ([`crate::runtime::module_state::ModuleState::lexical_import_binding`]). One read of the tables for both
    /// questions: the smartmatch type lane asks it on every `$v ~~ T` under a
    /// block or unit `use` (#17876).
    ///
    /// The second half says whether the answer reads only the tables: a
    /// hook-bound term the running frame hides (`frame_hides_unit_name`) is a
    /// miss here that another frame may not see as one.
    // Cost: O(c) hash probes, c = enclosing `use`-blocks (usually 1).
    pub(crate) fn lexical_import_binds_bare_word(
        &self,
        chain: &[Symbol],
        name: Symbol,
    ) -> (bool, bool) {
        let (hook_hit, routine_hit) = {
            let tables = self.module.lexical_imports.read();
            let hook_hit = (!tables.hook_values.is_empty()).then(|| {
                let key = crate::runtime::term_names::term_key_sym(name);
                chain
                    .iter()
                    .any(|id| tables.hook_values.get(id).is_some_and(|v| v.contains_key(&key)))
                    .then_some(key)
            });
            let routine_hit = chain
                .iter()
                .any(|id| tables.sets.get(id).is_some_and(|set| set.contains_key(&name)));
            (hook_hit.flatten(), routine_hit)
        };
        if let Some(key) = hook_hit {
            if !self.env.frame_hides_unit_name(key) {
                return (true, true);
            }
            return (routine_hit, false);
        }
        let routine_bound = routine_hit
            && !(self.module.builtin_op_fallback_depth > 0 && name.with_str(|n| n.contains(":<")));
        // The operator fallback depth is a run-time state too.
        (routine_bound, !routine_hit)
    }

}

/// Whether the operator routine `name` binds in a lexical import set
/// instead of the registry: an `infix:<op>` that is not a built-in
/// operator, whose every use site reads the set (`LexImportInfix`,
/// `LexImportMeta`, `LexImportCall` for `&infix:<op>`), or a `prefix`,
/// `postfix` or `circumfix` operator that is not a built-in one: the
/// parser turns each use of one into a bareword call of its full name,
/// which reads the set through `LexImportCall`. A built-in operator's
/// opcode finds user candidates in the registry, so it keeps the alias,
/// as does `postcircumfix` (its uses compile to subscript ops).
// Cost: O(m), m = bytes of `name`.
pub(crate) fn lexically_bindable_operator(name: &str) -> bool {
    crate::lexical_builtin_op::lexically_bindable_operator(name)
}

/// Whether `value` is a dispatcher over user candidates of a built-in
/// operator (`Interpreter::with_builtin_operator_fallback`).
// Cost: O(1).
pub(crate) fn is_builtin_operator_dispatcher(value: &Value) -> bool {
    matches!(value.view(), ValueView::Sub(data)
        if data.env.get_sym(crate::symbol::wk::multi_dispatch_builtin_fallback()).is_some())
}

/// Whether `name` is a built-in operator (`prefix:<->`, `infix:<+>`) that a
/// user `multi` adds candidates to. Its dispatcher value falls back to the
/// built-in (`with_builtin_operator_fallback`): without that, a candidate's
/// own `-$a.v` on an Int found no match once the family was bound in the
/// block's set (ADR-8751 stage 2).
// Cost: O(m), m = bytes of `name`.
pub(crate) fn extends_builtin_operator(name: &str) -> bool {
    name.contains(":<")
        && !is_trait_mod_family(name)
        && (crate::lexical_builtin_op::binds_lexically(name)
            || !lexically_bindable_operator(name))
}

/// Whether `name` is a trait handler family (`trait_mod:<is>`,
/// `trait_mod:<does>`, ...). A block-scoped `use` binds its imported
/// candidates in the block's set as a dispatcher (ADR-8751 stage 2), which
/// trait application tries before the by-name dispatch
/// (`Interpreter::imported_trait_dispatcher`); a trait none of them accepts
/// falls through to that dispatch, which reaches the program's own candidates
/// and the built-in traits. So the dispatcher has no built-in fallback of its
/// own, unlike an operator's.
// Cost: O(1).
pub(crate) fn is_trait_mod_family(name: &str) -> bool {
    name.starts_with("trait_mod:<")
}

/// Whether a proto body only dispatches: it is `{*}` or empty. Such a proto
/// adds nothing to a call its candidates answer: mutsu checks an only-star
/// proto's signature only for literal arguments (`call_proto_function`), so
/// a captured-candidate dispatcher does not run it (ADR-8751 stage 2).
// Cost: O(s), s = body statements.
pub(crate) fn proto_body_only_dispatches(body: &[crate::ast::Stmt]) -> bool {
    use crate::ast::{Expr, Stmt};
    let significant: Vec<&Stmt> = body.iter().filter(|s| !s.is_marker()).collect();
    match significant.as_slice() {
        [] => true,
        [Stmt::Expr(expr)] => matches!(expr, Expr::Whatever) || expr.is_onlystar_dispatch(),
        _ => false,
    }
}

impl crate::runtime::module_state::ModuleState {
    /// Record the definition of each captured candidate of `dispatcher`,
    /// built from `defs` in order (`lexical_operator_candidate_defs`).
    // Cost: O(c), c = candidates.
    pub(crate) fn note_lexical_operator_candidate_defs(
        &mut self,
        dispatcher: &Value,
        defs: &[std::sync::Arc<crate::ast::FunctionDef>],
    ) {
        let ValueView::Sub(data) = dispatcher.view() else {
            return;
        };
        let Some(candidates) = data
            .env
            .get_sym(crate::symbol::wk::multi_dispatch_candidates())
            .and_then(|list| list.as_list_items().map(ToOwned::to_owned))
        else {
            return;
        };
        let table = crate::runtime::cow_table_mut(&mut self.lexical_operator_candidate_defs);
        for (candidate, def) in candidates.iter().zip(defs) {
            if let ValueView::Sub(cand) = candidate.view() {
                table.insert(cand.id, std::sync::Arc::clone(def));
            }
        }
    }
}

impl crate::runtime::module_state::ModuleState {
    /// The routine `name` is bound to in the first of the import sets
    /// `chain` (innermost first) that binds it.
    // Cost: O(c), c = enclosing `use`-blocks (usually 1).
    pub(crate) fn lexical_import_binding(
        &self,
        chain: &[Symbol],
        name: Symbol,
    ) -> Option<LexicalImport> {
        if self.builtin_op_fallback_depth > 0 && name.with_str(|n| n.contains(":<")) {
            return None;
        }
        chain
            .iter()
            .find_map(|id| self.lexical_imports.read().sets.get(id)?.get(&name).cloned())
    }
}

/// The dispatcher `family` over `candidates` in place of its own.
// Cost: O(c) plus a copy of the code object, c = `candidates`.
fn with_dispatch_candidates(family: &crate::value::SubData, candidates: Vec<Value>) -> Value {
    let mut merged = family.clone();
    merged.env.insert_sym(
        crate::symbol::wk::multi_dispatch_candidates(),
        Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(candidates)),
            crate::value::ArrayKind::List,
        ),
    );
    Value::sub_value(crate::gc::Gc::new(merged))
}
