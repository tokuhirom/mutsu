use super::*;

#[path = "system_suggestions.rs"]
mod suggestions;

/// Core built-in type names used as candidates for type-name "Did you mean"
/// suggestions (in addition to user-registered classes).
pub(crate) const CORE_TYPE_NAMES: &[&str] = &[
    "Mu",
    "Any",
    "Cool",
    "Int",
    "Num",
    "Rat",
    "FatRat",
    "Complex",
    "Str",
    "Bool",
    "Array",
    "Hash",
    "List",
    "Map",
    "Set",
    "Bag",
    "Mix",
    "SetHash",
    "BagHash",
    "MixHash",
    "Range",
    "Pair",
    "Seq",
    "Slip",
    "Junction",
    "Regex",
    "Match",
    "Grammar",
    "Exception",
    "Failure",
    "Version",
    "Nil",
    "Block",
    "Code",
    "Routine",
    "Sub",
    "Method",
    "Whatever",
    "WhateverCode",
    "Callable",
    "Numeric",
    "Real",
    "Stringy",
    "Positional",
    "Associative",
    "Iterable",
    "Iterator",
    "Capture",
    "Signature",
    "Parameter",
    "Date",
    "DateTime",
    "Instant",
    "Duration",
    "Buf",
    "Blob",
    "Promise",
    "Supply",
    "Channel",
    "Thread",
    "Proc",
    "IO",
    "Scalar",
];

/// A top-level `use lib` whose argument is a literal (or a flat list of
/// literals): evaluating it ahead of the unit has no effect but the search
/// path, which the unit's own run then leaves unchanged.
// Cost: O(a), a = size of the argument list.
fn is_literal_use_lib(stmt: &Stmt) -> bool {
    matches!(stmt, Stmt::Use { module, arg: Some(arg), .. }
        if module == "lib" && super::eval_nested_hook_uses::is_literal_arg(arg))
}

impl Interpreter {
    pub(super) fn validate_eval_source(&self, stmts: &[Stmt]) -> Result<(), RuntimeError> {
        self.validate_eval_source_with(stmts, false)
    }

    /// [`Self::validate_eval_source`]; `imports_unseen` skips the two checks that
    /// judge a bareword against the unit's imports, for a unit whose imports
    /// are not known before it runs ([`undeclared_routines::imports_follow_use_lib`]).
    fn validate_eval_source_with(
        &self,
        stmts: &[Stmt],
        imports_unseen: bool,
    ) -> Result<(), RuntimeError> {
        // A pure-expression unit has no declaration, variable or type name
        // for the other checks to judge: only its calls are checked. Debug
        // builds run every check too and assert they agree.
        if crate::runtime::eval_pure_unit::is_pure_expression_unit(stmts) {
            // Literals and operators only: only argument types are left to
            // judge (#22586).
            let calls = if crate::runtime::eval_pure_unit::calls_only_operators(stmts) {
                let types = self.check_eval_param_type_constraints(stmts);
                debug_assert_eq!(
                    types.is_ok(),
                    self.check_eval_calls(stmts, imports_unseen).is_ok(),
                    "an operator-only EVAL unit's type checks disagree with its call checks"
                );
                types
            } else {
                self.check_eval_calls(stmts, imports_unseen)
            };
            debug_assert_eq!(
                calls.is_ok(),
                self.check_eval_all(stmts, imports_unseen).is_ok(),
                "a pure-expression EVAL unit's call checks disagree with the full checks"
            );
            return calls;
        }
        // So has a unit that only reads variables, but for the variables.
        if crate::runtime::eval_pure_unit::declares_nothing(stmts) {
            let checked = self.check_eval_reads(stmts, imports_unseen);
            debug_assert_eq!(
                checked.as_ref().map_err(|e| &e.message),
                self.check_eval_all(stmts, imports_unseen).as_ref().map_err(|e| &e.message),
                "the checks of an EVAL unit that declares nothing disagree with the full ones"
            );
            return checked;
        }
        self.check_eval_all(stmts, imports_unseen)?;
        if !imports_unseen {
            self.check_eval_unknown_traits(stmts)?;
        }
        self.check_type_capture_inheritance(stmts)
    }

    /// The checks of [`Self::check_eval_all`], in its order, that a unit which
    /// declares nothing can fail.
    // Cost: O(n), n = size of the unit, plus a registry lookup per call.
    fn check_eval_reads(&self, stmts: &[Stmt], imports_unseen: bool) -> Result<(), RuntimeError> {
        self.check_eval_mainline_placeholders(stmts)?;
        self.check_eval_mainline_attributes(stmts)?;
        super::undeclared_attributes::check_undeclared_attributes(
            stmts,
            self.get_env_self().is_some(),
        )?;
        self.check_eval_undeclared_vars(stmts)?;
        if crate::runtime::eval_pure_unit::calls_a_routine(stmts) {
            self.check_eval_calls(stmts, imports_unseen)?;
        }
        crate::runtime::eval_routine_magicals::check_eval_routine_magicals(stmts)
    }

    /// The checks of [`Self::validate_eval_source_with`] that judge calls,
    /// the only ones a pure-expression unit can fail.
    fn check_eval_calls(&self, stmts: &[Stmt], imports_unseen: bool) -> Result<(), RuntimeError> {
        if !imports_unseen {
            self.check_eval_undeclared_names(stmts)?;
            self.check_eval_terms_in_source_order(stmts)?;
            self.check_eval_undeclared_routines(stmts)?;
        }
        self.check_eval_param_type_constraints(stmts)
    }

    /// The CHECK-time checks of [`Self::validate_eval_source_with`] that
    /// `Str.AST` makes too, in order.
    // Cost: O(n), n = size of the unit; O(n * s) when it is refused, s = its
    // top-level statements.
    pub(super) fn check_eval_all(&self, stmts: &[Stmt], imports_unseen: bool) -> Result<(), RuntimeError> {
        self.check_eval_mainline_placeholders(stmts)?;
        self.check_eval_mainline_attributes(stmts)?;
        self.check_eval_class_redeclarations(stmts)?;
        if let Err(refused) = self.check_eval_declarations(stmts, imports_unseen) {
            // rakudo stops at an undeclared variable as it reads it, and finds
            // these when it has read the unit, but for a type's name.
            let ahead = match super::type_name_place::refuses_a_type_name(&refused) {
                true => (1..stmts.len())
                    .find(|end| self.check_eval_declarations(&stmts[..*end], imports_unseen).is_err())
                    .unwrap_or(stmts.len())
                    .saturating_sub(1),
                false => stmts.len(),
            };
            self.check_eval_undeclared_vars(&stmts[..ahead])?;
            return Err(refused);
        }
        self.check_eval_undeclared_vars(stmts)?;
        self.check_eval_outer_binds(stmts)?;
        // Before the undeclared calls: `PDG.new; my class PDG { }` names a type
        // that is declared too late, not a routine that is missing.
        crate::rakuast::post_declared::check(stmts, &crate::scope::NameScope::default())?;
        if !imports_unseen {
            self.check_eval_undeclared_names(stmts)?;
            self.check_eval_terms_in_source_order(stmts)?;
            self.check_eval_undeclared_routines(stmts)?;
        }
        crate::runtime::eval_routine_magicals::check_eval_routine_magicals(stmts)?;
        self.check_eval_param_type_constraints(stmts)
    }

    /// The checks of [`Self::check_eval_all`] that judge what the declarations
    /// of the unit name.
    fn check_eval_declarations(&self, stmts: &[Stmt], imports_unseen: bool) -> Result<(), RuntimeError> {
        self.check_eval_undeclared_trusts(stmts)?;
        crate::runtime::dynamic_postdeclaration::check_dynamic_postdeclaration(stmts)?;
        self.check_eval_undeclared_types(stmts, !imports_unseen)?;
        super::undeclared_attributes::check_undeclared_attributes(
            stmts,
            self.get_env_self().is_some(),
        )?;
        if self.get_env_self().is_none() {
            super::objectless_self::check_objectless_self(stmts)?;
        }
        super::unresolved_packages::check_unresolved_packages(stmts)?;
        super::static_default_check::check_static_defaults(stmts)?;
        super::role_our_scope_check::check_roles_declare_no_our(stmts)
    }

    /// Run the unit's top-level `use`s and `import`s before the CHECK-time
    /// validation, as rakudo does at BEGIN time, so the checks can read what
    /// they really import (#13441). The ones that count are the module loads
    /// the compiled unit would run through `OpCode::UseModule` / `ImportModule`
    /// ([`crate::compiler::begin_use::loads_module_in_position`] holds the
    /// special cases the compile arm makes, so pragmas, `:from<NQP>` and the
    /// like are left to it), ahead of the first `use lib` / BEGIN, which need
    /// the unit's own position.
    ///
    /// A module that imports through a `sub EXPORT` hook cannot run twice:
    /// what it imports depends on the `use` arguments and its hook has side
    /// effects. A top-level one's statement is dropped from the unit. A nested
    /// one stays in its block and replays the map the pre-run recorded
    /// (`ModuleState::eval_hook_results`). Every other pre-run statement stays
    /// in the unit: the in-position run re-imports idempotently and records the
    /// lexical import set the unit's by-name calls read (ADR-8751), which this
    /// out-of-unit run has no id for.
    // Cost: O(u) static checks plus the load of each pre-run `use`, u =
    // top-level statements.
    pub(super) fn run_eval_hook_uses(&mut self, mut stmts: Vec<Stmt>) -> Result<Vec<Stmt>, RuntimeError> {
        // A `use` nested in a block runs here too, ahead of the unit (its
        // import is then not confined to the block).
        let mut lifted = 0;
        let mut lifted_set_ids: Vec<Option<Symbol>> = Vec::new();
        let positional = super::undeclared_routines::contains_use_lib(&stmts)
            || stmts.iter().any(|stmt| {
                matches!(stmt, Stmt::Phaser { kind: crate::ast::PhaserKind::Begin, .. })
            });
        if !positional {
            let nested = super::eval_nested_hook_uses::take_nested_hook_uses(&mut stmts);
            lifted = nested.len();
            if !nested.is_empty() {
                let (copies, ids): (Vec<Stmt>, Vec<Option<Symbol>>) = nested.into_iter().unzip();
                lifted_set_ids = ids;
                stmts.splice(0..0, copies);
            }
        }
        // Past a BEGIN only a hook module runs ahead, like after a `use lib`:
        // a plain module's load must keep its place relative to the block.
        let first_begin = stmts.iter().position(|stmt| {
            matches!(stmt, Stmt::Phaser { kind: crate::ast::PhaserKind::Begin, .. })
        });
        // A top-level `use lib` whose argument reads only the calling scope is
        // evaluated here, as rakudo evaluates it at BEGIN time (#13441).
        let lib_ahead = |idx: usize, stmt: &Stmt| {
            matches!(stmt, Stmt::Use { module, arg: Some(arg), .. }
                if module == "lib"
                    && first_begin.is_none_or(|b| idx < b)
                    && super::eval_use_lib_ahead::evaluates_ahead(arg, &stmts[..idx]))
        };
        let limit = stmts
            .iter()
            .enumerate()
            .position(|(idx, stmt)| {
                !is_literal_use_lib(stmt)
                    && !lib_ahead(idx, stmt)
                    && super::undeclared_routines::contains_use_lib(std::slice::from_ref(stmt))
            })
            .unwrap_or(stmts.len());
        let lib_ahead: Vec<bool> =
            stmts.iter().enumerate().map(|(idx, stmt)| lib_ahead(idx, stmt)).collect();
        #[derive(Clone, Copy, PartialEq)]
        enum Prerun {
            No,
            /// Runs here and stays in the unit.
            Keep,
            /// Runs here and is dropped from the unit (a `sub EXPORT` hook).
            Drop,
            /// A hook module's `use` with literal arguments: runs here into its
            /// lexical import set, records the map the hook returned, and stays
            /// in the unit, whose in-position run replays that map into the
            /// same set (ADR-8751).
            Replay,
        }
        // An `import` is pre-run only for a module an earlier pre-run `use`
        // loaded: one the unit declares itself does not exist yet.
        let mut loaded: HashSet<&str> = HashSet::new();
        let mut after_use_lib = false;
        let mut plan: Vec<Prerun> = Vec::with_capacity(stmts.len());
        for (idx, stmt) in stmts.iter().enumerate() {
            plan.push(match stmt {
                _ if idx >= limit => Prerun::No,
                // A copy of a `use` nested in a block, which stays there; a
                // hook module's records the map its `sub EXPORT` returns, for
                // the in-position run to replay.
                Stmt::Use { module, .. } if idx < lifted => {
                    loaded.insert(module.as_str());
                    Prerun::Drop
                }
                Stmt::Import { module, arg: None, .. } if loaded.contains(module.as_str()) => Prerun::Keep,
                // Adds its path now so the loads after it resolve; the unit's
                // own run finds the path at the front and adds nothing.
                // The search path is in place before the `use` statements after
                // it are probed for a `sub EXPORT` hook; the unit's own run then
                // finds the path already at the front.
                Stmt::Use { arg: Some(arg), .. } if is_literal_use_lib(stmt) => {
                    let value = self.eval_block_value(&[Stmt::Expr(arg.clone())])?;
                    self.add_lib_paths(&value)?;
                    after_use_lib = true;
                    Prerun::Keep
                }
                // Evaluated once, here: the unit's own run would evaluate the
                // argument a second time.
                Stmt::Use { arg: Some(arg), .. } if lib_ahead[idx] => {
                    let value = self.eval_block_value(&[Stmt::Expr(arg.clone())])?;
                    self.add_lib_paths(&value)?;
                    after_use_lib = true;
                    Prerun::Drop
                }
                Stmt::Use { arg, .. } => match crate::compiler::begin_use::loads_module_in_position(stmt) {
                    // Past a BEGIN the arguments may read what it computed:
                    // only literal ones are safe to evaluate ahead of it.
                    Some(_)
                        if first_begin.is_some_and(|b| idx > b)
                            && !arg.as_ref().is_none_or(super::eval_nested_hook_uses::is_literal_arg) =>
                    {
                        Prerun::No
                    }
                    Some(module) if self.module_imports_through_export_hook(module) => {
                        loaded.insert(module);
                        if arg.as_ref().is_none_or(super::eval_nested_hook_uses::is_literal_arg) {
                            Prerun::Replay
                        } else {
                            Prerun::Drop
                        }
                    }
                    // One with arguments keeps its place: they would be
                    // evaluated twice. After a `use lib` only a hook module
                    // runs ahead (above): loading a plain module before the
                    // unit registers its own declarations lets the `trait_mod`
                    // candidates of the modules it loads outrank the unit's
                    // (t/modules/compunit/trait-mod-candidate-is-compunit-scoped.t
                    // run as `EVAL($ast)`). Its names come from the source scan
                    // of `eval_declared_types`, which finds the module through
                    // the path the `use lib` added.
                    Some(module)
                        if arg.is_none() && !after_use_lib && first_begin.is_none_or(|b| idx < b) =>
                    {
                        loaded.insert(module);
                        Prerun::Keep
                    }
                    _ => Prerun::No,
                },
                // `need` loads without importing; its module's qualified names
                // are then known to the validation (#13441). Past a `use lib`
                // it keeps its place, as a plain `use` does.
                Stmt::Need { module } if !after_use_lib && first_begin.is_none_or(|b| idx < b) => {
                    loaded.insert(module.as_str());
                    Prerun::Keep
                }
                _ => Prerun::No,
            });
        }
        if plan.iter().all(|p| *p == Prerun::No) {
            return Ok(stmts);
        }
        // The set each top-level `use` fills when the unit runs: the pre-run
        // imports into it too, so what the unit declares as its own lexicals
        // (`Compiler::bind_block_imported_vars`) writes no env alias here.
        let mut set_ids = crate::compiler::Compiler::eval_unit_use_set_ids(&stmts);
        // A lifted copy fills the set of the block it came from.
        for (slot, id) in set_ids.iter_mut().zip(&lifted_set_ids) {
            *slot = *id;
        }
        self.module.eval_prerun_sets = lifted_set_ids.iter().flatten().copied().collect();
        let mut rest = Vec::with_capacity(stmts.len());
        let mut preran: HashSet<String> = HashSet::new();
        for (idx, ((stmt, how), set_id)) in stmts.into_iter().zip(plan).zip(set_ids).enumerate() {
            match (&stmt, how) {
                (_, Prerun::No) => {}
                (Stmt::Import { module, tags, .. }, _) => {
                    self.import_module(module, tags)
                        .map_err(|err| self.module.in_place_use_error(module, err))?;
                }
                // A literal `use lib` was applied while planning.
                (Stmt::Use { module, .. }, _) if module == "lib" => {}
                (Stmt::Need { module }, _) => {
                    self.need_module(module)
                        .map_err(|err| self.module.in_place_use_error(module, err))?;
                }
                (Stmt::Use { module, arg, tags, site, .. }, _) => {
                    preran.insert(module.clone());
                    // The `use` arguments are what the module's `sub EXPORT`
                    // sees (the compiler pushes one value per top-level list
                    // element).
                    let arg_exprs: Vec<&Expr> = match arg {
                        Some(Expr::ArrayLiteral(items)) => items.iter().collect(),
                        Some(other) => vec![other],
                        None => Vec::new(),
                    };
                    let mut args = Vec::with_capacity(arg_exprs.len());
                    for expr in arg_exprs {
                        args.push(self.eval_block_value(&[Stmt::Expr(expr.clone())])?);
                    }
                    self.module.pending_use_export_args = (!args.is_empty()).then_some(args);
                    // In position, like the compiled `use`: a LEAVE phaser the
                    // hook attaches (`$*R.find-attach-target`) belongs to this
                    // compunit.
                    self.module.eval_hook_recording = idx < lifted || how == Prerun::Replay;
                    let set_id = set_id.filter(|_| idx < lifted || matches!(how, Prerun::Keep | Prerun::Replay));
                    let outer = set_id.map(|id| self.begin_lexical_import_capture(id));
                    // The map the parse recorded for this statement, if it
                    // loaded the module (`OpCode::UseModule` passes it alike).
                    let outer_site = std::mem::replace(&mut self.module.pending_use_site, *site);
                    let loaded = self
                        .with_use_attach_depth(|this| this.use_module_with_tags(module, tags));
                    self.module.pending_use_site = outer_site;
                    if let (Some(id), Some(outer)) = (set_id, outer) {
                        if loaded.is_ok() {
                            self.finish_lexical_import_capture(id, outer);
                        } else {
                            self.module.lexical_import_capture = outer;
                        }
                    }
                    self.module.eval_hook_recording = false;
                    loaded.map_err(|err| {
                        let err = self.use_error_as_compile_time(err);
                        self.module.in_place_use_error(module, err)
                    })?;
                }
                _ => {}
            }
            if !matches!(how, Prerun::Drop) {
                rest.push(stmt);
            }
        }
        self.module.eval_prerun_modules = preran;
        Ok(rest)
    }

    // Cost: the parse and run of `src`.
    pub(super) fn parse_and_eval_unit(
        &mut self,
        src: &str,
        op_names: &[String],
        caller_operators: &crate::parser::CallerOperators,
    ) -> Result<Value, RuntimeError> {
        // A source that spells no name looks none up while it parses: it
        // needs none of the caller's routine, term or type names (#22586).
        let nameless = crate::unit_source_text::source_names_nothing(src);
        let (user_sub_names, user_value_term_names) = if nameless {
            (Vec::new(), Vec::new())
        } else {
            let mut subs = self.collect_eval_user_sub_names();
            if src.contains("does") && self.reaches_does_handler() {
                subs.push(crate::ast::var_does::HANDLER.to_string());
            }
            (subs, self.collect_eval_user_value_term_names())
        };
        // Parsing and static module probes can reset parser import tables.
        // Capture the calling unit's names before either step. The
        // registry's share one value between EVALs (ADR-22586 D2).
        let mut scope_type_names =
            if nameless { Vec::new() } else { self.eval_caller_scope_type_names() };
        // A REPL session's unit does not know the main program's types
        // (`runtime::repl_session_scope`): `Out(...)` is a call there.
        // Nor a module's it has not merged (ADR-11136), which the parse of an
        // ordinary EVAL keeps knowing.
        let session_hidden = self.session_hidden_type_names();
        let (user_type_names, world_names) = if let Some(hidden) = &session_hidden {
            let visible = |name: &String| {
                !hidden.contains(name.as_str()) && !self.module_name_hidden_here(name)
            };
            scope_type_names.retain(&visible);
            self.eval_world_names_where(visible)
        } else {
            self.eval_world_names()
        };
        // Make module search paths visible to the parser so that `use Foo`
        // inside the EVAL'd code can resolve and register Foo's exported sub
        // names (needed for parenless calls like `use Foo; bar`).
        // A source that spells no compile-time code loads no module while it
        // parses, so it never reads the search paths (#22586).
        let may_read_compunit = crate::unit_source_text::source_may_read_compunit(src);
        if may_read_compunit {
            self.set_parser_lib_paths_for_parse();
        }
        crate::parser::set_parser_program_path(self.io.program_path.clone());
        // An EVAL'd `use` loads as the EVAL's parse reaches it (ADR-17558).
        // While the parse runs, a `BEGIN` it runs reads the EVAL unit's
        // pending `$*CU` (#20242). The EVAL's own parse retains its source
        // syntax for `$*CU` (ADR-17558 §7.24): a re-parse of the source would
        // not know the caller's operators and routines.
        // A unit whose source spells no compile-time code cannot read its
        // `$*CU` while it compiles: it skips the retention.
        let unit_parse = crate::unit_source_text::UnitParseGuard::enter(may_read_compunit);
        let outside_classes = src.contains('!') && !self.in_class_package();
        let takes_no_methods = ["method", "token", "rule", "regex", "$.", "@.", "%.", "&."]
            .iter()
            .any(|word| src.contains(word))
            && (self.frame_invocant().is_some() || !self.in_class_package());
        let experimental = crate::runtime::experimental_pragma::traits_enabled(self.executing_source_file_sym());
        // Only a name with a package asks for them.
        let packages = crate::qualified::is_qualified_str(src).then(|| self.eval_caller_packages());
        let (parse_result, already_run_begins) = self.parse_with_loader(|| {
            crate::parse_dispatch::parse_retaining_unit_syntax(src, || {
                crate::parser::set_eval_experimental(experimental);
                if outside_classes {
                    crate::parser::set_eval_outside_classes();
                }
                if takes_no_methods {
                    crate::parser::set_eval_takes_no_methods();
                }
                if let Some(packages) = packages {
                    crate::parser::set_eval_packages(packages);
                }
                crate::parser::parse_program_with_operators_and_user_subs(
                    src,
                    op_names,
                    caller_operators,
                    &user_sub_names,
                    &user_type_names,
                    &user_value_term_names,
                )
            })
        });
        drop(unit_parse);
        crate::parser::clear_parser_lib_paths();
        match parse_result {
            Ok((mut stmts, finish)) => {
                if let Some(content) = finish {
                    self.env.insert("=finish".to_string(), Value::str(content));
                }
                if let Some(hidden) = &session_hidden {
                    super::repl_session_scope::declare_session_types_apart(&mut stmts, hidden);
                }
                // Build the EVAL unit's Pod, including #| declaration docs,
                // before mainline execution (Pod::EOD needs those declarations).
                let docs = crate::parser::decl_doc::take_unit_docs();
                self.establish_pod_variables_from_stmts(src, &stmts, docs);
                // A placeholder parameter used directly in the mainline is
                // `X::Placeholder::Mainline`, and this has to run BEFORE the
                // undeclared check -- otherwise `@_` / `%_` are reported as
                // `X::Undeclared`. It used to live only in the retired native
                // `throws-like`, which is why `roast/S32-exceptions/misc2.t`
                // passed there and failed under the real `Test` module, whose
                // `throws-like` EVALs its string through this ordinary path.
                // A refused conversion must not hide the source unit's typed
                // CHECK-time diagnostic. Valid converted units are checked
                // after lowering, when imported names have been resolved.
                let mut stmts = match crate::rakuast::frontend::finish_eval_unit(
                    &stmts,
                    crate::rakuast::frontend::eval_scope(
                        world_names,
                        scope_type_names,
                        user_value_term_names.clone(),
                        op_names,
                    ),
                ) {
                    Ok(lowered) => lowered,
                    Err(refusal) => {
                        let place =
                            |err| super::type_name_place::place_type_name(err, Some(src));
                        let refusal = place(refusal.into());
                        // An undeclared variable and the refusal are reported
                        // in source order.
                        if self.check_eval_undeclared_vars(&stmts).is_err() {
                            return Err(self.undeclared_ahead_of_failure(
                                refusal,
                                src,
                                |interp, stmts| interp.check_eval_undeclared_vars(stmts),
                            ));
                        }
                        self.validate_eval_source(&stmts).map_err(place)?;
                        return Err(refusal);
                    }
                };
                self.declare_unit_data(src, &mut stmts);
                self.validate_and_run_eval_unit(stmts, false, Some(src))
            }
            Err(parse_err) => {
                // BEGIN blocks should execute even when a later parse error occurs.
                // Do a partial parse to find any BEGIN phasers and execute them
                // before returning the parse error.
                let warnings = crate::parser::take_parse_warnings();
                let parse_err = super::type_name_place::place_type_name(parse_err, Some(src));
                let err = self.undeclared_ahead_of_failure(parse_err, src, |interp, stmts| {
                    interp.check_eval_undeclared_vars(stmts)
                });
                let (partial_stmts, _) =
                    crate::parser::parse_program_partial_with_operators(src, op_names, caller_operators);
                // The second parse finds what the first one found.
                crate::parser::take_parse_warnings();
                self.execute_begin_phasers(&partial_stmts, already_run_begins);
                Err(super::unit_worries::join(err, warnings))
            }
        }
    }

    /// Validate and run the statements of an EVAL'd unit: its `use`s run first
    /// (as rakudo does at BEGIN time) so the CHECK-time checks read what they
    /// really import, then the unit runs. String `EVAL` and a lowered
    /// `RakuAST::Node.EVAL` share it, so a tree holding a `use` sees its
    /// imports the way the same source text does (#15868).
    // Cost: O(u) static checks plus the load of each pre-run `use`, then the
    // unit itself.
    pub(super) fn validate_and_run_eval_unit(
        &mut self,
        stmts: Vec<Stmt>,
        lowered: bool,
        source: Option<&str>,
    ) -> Result<Value, RuntimeError> {
        // A lowered tree was not parsed here: when its imports follow a
        // `use lib` they are unknown until it runs. So are those of a `use`
        // in a block after one, which no pre-run lifts.
        let imports_unseen = (lowered
            && super::undeclared_routines::imports_follow_use_lib(&stmts))
            || super::undeclared_routines::nested_imports_follow_use_lib(&stmts)
            || crate::unit_source_file::recompiling_unit_declaration();
        // The hook maps the pre-run recorded are replayed by the
        // unit's own `use`s and end with the unit.
        let outer_hook_results = std::mem::take(&mut self.module.eval_hook_results);
        // The pre-run's imports (a `sub EXPORT` hook's terms, whose
        // `use` is dropped from the unit and so leaves the unit no
        // region of its own) are the EVAL's own: they bind in an env
        // import region that ends with it, or the next EVAL would
        // read them (`Logic::Ternary`'s `True`, #15770).
        let prerun_region =
            crate::compiler::Compiler::has_use_stmt(&stmts).then(|| self.open_import_region());
        // The worries of the parse are reported with an error of the checks.
        let warnings = crate::parser::take_parse_warnings();
        let ran = self.run_eval_hook_uses(stmts).and_then(|stmts| {
            let checked = self.check_eval_unit(&stmts, imports_unseen, source);
            if let Err(err) = checked {
                return Err(super::unit_worries::join(err, warnings));
            }
            self.emit_parse_warnings(warnings);
            self.run_eval_unit_stmts(stmts)
        });
        if let Some(region) = prerun_region {
            self.close_import_region(region);
        }
        self.module.eval_hook_results = outer_hook_results;
        ran
    }

    /// The CHECK-time errors of an EVAL'd unit.
    // Cost: O(u), u = nodes of the unit.
    fn check_eval_unit(
        &mut self,
        stmts: &[Stmt],
        imports_unseen: bool,
        source: Option<&str>,
    ) -> Result<(), RuntimeError> {
            let judged = self.types.with_unit_preludes(stmts);
            let validated = self.validate_eval_source_with(&judged, imports_unseen);
            self.module.eval_prerun_modules.clear();
            self.module.eval_prerun_sets.clear();
            // An undeclared routine or name is a CHECK-time report.
            validated.map_err(|err| {
                let err = match source {
                    Some(source) => {
                        crate::runtime::type_name_place::infix_behind_undeclared(err, source, &|word| {
                            self.types.suggest_routine_names_including(word, &Default::default())
                        })
                    }
                    None => err,
                };
                let undeclared = err.exception.as_deref().is_some_and(|exception| {
                    matches!(exception.view(), ValueView::Instance { class_name, .. }
                        if class_name.as_str() == "X::Undeclared::Symbols")
                });
                if undeclared {
                    self.name_check_time_unit(err)
                } else {
                    let err = crate::runtime::type_name_place::place_type_name(err, source);
                    crate::runtime::system_eval_vars::place_undeclared_variable(err, source)
                }
            })?;
            self.check_eval_static_refutations(stmts, source)
    }

    /// Run the parsed (or RakuAST-lowered) statements of an EVAL'd unit:
    /// phaser reordering, `our` routine installation, and the lexical
    /// cleanup that keeps the unit's own `my` declarations out of the
    /// caller's pad. String `EVAL` and `RakuAST::Node.EVAL` share it.
    pub(super) fn run_eval_unit_stmts(&mut self, stmts: Vec<Stmt>) -> Result<Value, RuntimeError> {
        // A unit that imports binds the names in an env import region of its
        // own, dropped when the unit ends; one that imports nothing needs no
        // region (ADR-14140).
        let region = crate::compiler::Compiler::has_use_stmt(&stmts)
            .then(|| self.open_import_region());
        let result = self.run_eval_unit_stmts_body(stmts);
        if let Some(region) = region {
            self.close_import_region(region);
        }
        result
    }




    fn run_eval_unit_stmts_body(&mut self, stmts: Vec<Stmt>) -> Result<Value, RuntimeError> {
        // When EVAL is called inside a class body, MethodDecl statements
        // should be added to the enclosing class rather than lowered to subs.
        let mut stmts = self.inject_eval_methods_into_class(stmts);
        // The restart of a unit whose CHECK phase rewrote `$*CU` keeps the
        // first compile's compile-time state (#17676/#17681): a top-level `my`
        // declaration without an initializer adopts the first compile's binding
        // of the same name (whatever its BEGIN/CHECK phasers wrote into it),
        // instead of resetting it, so dropping the declaration lets its uses
        // resolve to that binding in the restart's enclosing frame. BEGIN and
        // CHECK phasers are skipped separately (`CheckPhaserStart`).
        if crate::unit_source_text::active_unit_is_rewritten() {
            adopt_rewritten_restart_toplevel_decls(&mut stmts);
        }
        crate::runtime::run_prelude_deparse::inject_deparse_prelude_for_unit(&mut stmts);
        // The unit has no source text of its own (it may be a tree): the
        // preludes it needs are asked of the names its tree uses (#16203).
        crate::runtime::run_prelude::inject_unit_preludes(
            &crate::runtime::source_code_text::CodeText::from_unit(&stmts),
            &mut stmts,
        );
        // Reorder so the top-level BEGINs run first, in the EVAL unit's
        // prologue (ADR-0134): a read textually preceding a BEGIN sees
        // its side effects and a later initializer still clobbers it,
        // so `EVAL 'my $x = 0; BEGIN { $x = 1 }; $x'` is 0, as in raku.
        // CHECK runs at compile time and INIT once before the main body,
        // matching the top-level pipeline. The EVAL-specific variant also
        // lifts BEGIN from closure bodies in the EVAL'd code.
        // A unit with a BEGIN prologue keeps its per-run capture bucket
        // (`eval_unit_capture_key`): the declaring frame's reads of the bucket
        // name the running unit's key (`eval_unit_declaring_key`, #16476).
        // A unit that declares nothing has nothing these passes move.
        let pure = crate::runtime::eval_pure_unit::declares_nothing(&stmts);
        let prologue_len = if pure {
            0
        } else {
            crate::runtime::begin_prologue::lift_package_var_traits(&mut stmts);
            crate::runtime::begin_prologue::lift_unit_var_traits(&mut stmts);
            crate::runtime::begin_prologue::split_package_bodies(&mut stmts);
            crate::runtime::phasers::reorder_phasers_for_eval(&mut stmts)
        };
        // Everything before this marker is the unit's BEGIN-time prologue: a
        // closure compiled after it treats a binding the prologue only declared
        // (`my &f := ...`) as a forward reference (#16351).
        if prologue_len > 0 {
            stmts.insert(prologue_len, Stmt::BeginPrologueEnd);
        }
        insert_run_check_code(&mut stmts, prologue_len);
        let end_start = self.control.end_phasers.len();
        self.preregister_eval_end_phasers(&stmts);
        let end_indices: Vec<u32> = self
            .control
            .main_end_slots
            .iter()
            .filter_map(|(index, slot)| (*slot >= end_start).then_some(*index))
            .collect();
        let has_end_phasers = !end_indices.is_empty();
        if let Some(frame) = self.control.compunit_leave_frames.last_mut() {
            frame.end_indices.extend(end_indices);
        }
        if has_end_phasers {
            stmts.insert(mainline_start(&stmts), Stmt::MainlineStart);
        }
        self.preinstall_unit_our_symbols(&stmts);
        // An `our` routine is installed in its package when the unit is
        // compiled, wherever it is declared -- inside an uncalled routine
        // of the snippet too (#13137), as for the mainline (#13091).
        self.preregister_inline_package_subs(&stmts)?;
        // A `my` declared inside EVAL is lexically scoped to that EVAL and
        // must NOT leak into the caller's pad (raku: `EVAL 'my $y'; $y` is
        // X::Undeclared). Snapshot the set of *plain user lexical* keys
        // present before running, so any new ones the EVAL introduces (no
        // matter where: a bare `my`, a loop/if/while-condition declaration,
        // a comma expression, …) can be removed afterwards. Pre-existing
        // keys are untouched, so assignments to outer variables persist,
        // matching raku. `&`-sub keys are handled by the callable-key
        // restore in `eval_eval_string`, so they are excluded here.
        //
        // `visible_keys_where`, not `keys()`: `Env::keys` exposes only the
        // innermost tier's overlay, but inside a closure or a routine the
        // frame env is a scoped child and the caller's lexicals live in a
        // PARENT tier. Scanning the overlay alone made every such lexical
        // look brand-new, so `EVAL '$a = 32'` — whose write lands in the
        // overlay — was classified as an EVAL-local `my` and deleted on the
        // way out. Worse, removing a name from a scoped env leaves a
        // TOMBSTONE, so the caller's binding was hidden outright: a second
        // `EVAL 'say $a'` in the same block then died with
        // "Variable '$a' is not declared". (Mirrors the identical `keys()`
        // -> `visible_keys_where` fix already made for the `&`-code-var
        // shadow snapshot in `eval_eval_string`.)
        //
        // A unit that declares nothing declares no lexical, so it skips the
        // snapshot (debug builds still take it and assert nothing leaked).
        let eval_pre_lexicals: Option<HashSet<crate::symbol::Symbol>> =
            (!pure || cfg!(debug_assertions)).then(|| {
                self.env
                    .visible_user_keys_where(|s| {
                        crate::env::is_plain_user_lexical(s) && !s.starts_with('&')
                    })
                    .iter()
                    .map(|s| crate::symbol::Symbol::intern(s))
                    .collect()
            });
        // Removing only the *new* keys is not enough: a `my` whose name the
        // caller already uses SHADOWS it, and the shared env has one entry
        // per name, so the declaration overwrites the caller's value in
        // place. `my $a = 10; EVAL 'my $a = 999'; say $a` printed 999.
        // Collect the names this snippet declares and snapshot exactly
        // those, so they are restored afterwards while a plain assignment
        // (`EVAL '$a = 999'`, which must write through) is untouched.
        let unit_level = super::eval_decl_scans::unit_level_lexical_keys(&stmts);
        let eval_shadowed: Vec<(crate::symbol::Symbol, Option<Value>)> =
            super::eval_decl_scans::eval_declared_lexical_keys(&stmts)
                .into_iter()
                .flat_map(|key| {
                    // A `my class`/`my role` is also bound in the
                    // type-only key space (`lexical_type_key`).
                    let type_key = crate::term_names::lexical_type_key(&key);
                    // The `constant` marker the declaration leaves
                    // (`my constant uc`, `my \lc`) is the EVAL's too: left
                    // behind it makes the next EVAL parse that name as a
                    // declared term, one that shadows a builtin routine.
                    let marker = |name: &str| {
                        crate::meta_ns::MetaNs::ConstantVar
                            .key_for_str(name)
                            .as_str()
                            .to_string()
                    };
                    let (marker_key, marker_sigilless) =
                        (marker(&key), marker(&format!("\\{key}")));
                    [key, type_key, marker_key, marker_sigilless]
                })
                .map(|key| {
                    let sym = crate::symbol::Symbol::intern(&key);
                    let prev = self.env.get_sym(sym).cloned();
                    (sym, prev)
                })
                .collect();
        // Snapshot stubs already pending in the outer unit. Class/package
        // decls install at BEGIN time in raku, so an outer stub that is
        // defined later in the file is NOT undefined from the EVAL's view;
        // only stubs the EVAL itself introduces (and leaves unresolved)
        // should error here.
        let eval_pre_stubs: HashSet<String> = self
            .types.registry()
            .class_stubs
            .iter()
            .chain(self.types.registry().package_stubs.iter())
            .cloned()
            .collect();
        // Raku resolves `self!private()` at compile time, so a typo'd
        // private call in the EVAL'd string errors even if a preceding
        // `return` would short-circuit it at runtime.
        self.validate_private_calls_against_self(&stmts)?;
        // The lexical cleanup below has to run whatever the snippet did, so
        // carry the outcome instead of `?`-ing out of the middle: a
        // `my` in code that then *dies* (`throws-like 'my $x = 1; die …'`
        // is a common assertion shape) is still EVAL-scoped.
        //
        // A `my class`/`my package` the snippet declares must not stay
        // resolvable by bareword after the EVAL returns (raku: `EVAL 'my
        // package A { }'; A` is `X::Undeclared` even when nothing else in
        // the program ever mentions `A`) — the same push/pop pair a bare
        // `{ ... }` block already uses (`vm_misc_scope.rs`) to re-suppress
        // whatever it declared on the way out. Without this, a `my class A`
        // that had gone out of scope *earlier* in the program (and was
        // therefore suppressed) gets silently un-suppressed for good the
        // moment ANY later EVAL — even one that itself fails after
        // declaring `A` — redeclares the same bare name, since
        // `unsuppress_name` runs unconditionally when a class/package body
        // starts executing (`vm_typedecl_ops.rs`) and nothing here used to
        // undo it. Pop runs unconditionally (mirrors the block cleanup
        // being exception-safe), so a failing snippet is cleaned up too.
        self.types.push_lexical_class_scope();
        // Two enums that share a member name poison it in this unit only.
        self.types.push_enum_scope();
        let mut free_var_writes = Vec::new();
        // `nqp::getcomp("Raku").eval` keeps what this unit declares for
        // the next line of a REPL session (runtime::repl_compiler); the
        // snapshot has to be taken before the cleanup below drops it.
        self.begin_unit_capture();
        let unit_depth = self.block_scope_depth;
        let outer_unstarted =
            std::mem::replace(&mut self.control.mainline_unstarted, has_end_phasers);
        let mut outcome = self.eval_unit_value(&stmts, &mut free_var_writes);
        // A `when`/`default` of the unit's own leaves the unit, as it leaves
        // any block: a `given` or `for` around the `EVAL` goes on.
        if matches!(&outcome, Err(e) if e.is_succeed())
            && crate::compiler::Compiler::body_has_toplevel_when(&stmts)
        {
            self.topic_state.set_when_matched(false);
            outcome = outcome.or_else(|e| Ok(e.return_value.unwrap_or(Value::NIL)));
        }
        if std::mem::replace(&mut self.control.mainline_unstarted, outer_unstarted) {
            self.control.drop_current_compunit_end_phasers();
        }
        self.refresh_unreached_eval_end_phasers();
        // The closures the unit created see its final values through `UNIT::`.
        self.settle_eval_unit_holders(unit_depth);
        self.eval.end_unit_capture();
        // The free variables this snippet WROTE (`EVAL '$a = 32'`). They are
        // assignments to the caller's lexicals, not the snippet's own `my`,
        // so the leaked-lexical cleanup below must leave them alone.
        let snippet_free_var_writes: HashSet<crate::symbol::Symbol> = free_var_writes
            .iter()
            .filter(|n| crate::env::is_plain_user_lexical(n))
            .map(|n| crate::symbol::Symbol::intern(n))
            .collect();
        self.types.pop_enum_scope();
        self.types.pop_lexical_class_scope();
        if let Ok(value) = &outcome
            && self.eval_result_is_unresolved_bareword(&stmts, value)
        {
            // An undeclared bareword is an undeclared routine to rakudo (#20060).
            let name = value.to_string_value();
            outcome = Err(crate::runtime::undeclared_routines::undeclared_routines_report(vec![
                self.types.undeclared_term_entry(&name, 1, &Default::default()),
            ]));
        }
        if outcome.is_ok()
            && let Err(e) = self.types.check_unresolved_stubs_excluding(&eval_pre_stubs)
        {
            outcome = Err(e);
        }
        // The EVAL is its own compilation unit, so a stub it introduced
        // and left unresolved dies WITH that unit — whatever the
        // outcome. The check above only runs when the snippet
        // succeeded, so an EVAL that died BEFORE reaching it (e.g.
        // `class A { ... }; class B does A { }`, which dies composing
        // against the stub) used to leave `A` sitting in the outer
        // program's registry; the top-level end-of-run check then
        // reported "The following packages were stubbed but not
        // defined: A" for a name the outer program never mentioned,
        // and the process exited non-zero after every test had passed.
        // raku prints nothing at all there (measured). Surfaced by
        // `roast/integration/error-reporting.t` and
        // `roast/S12-class/augment-supersede.t` under
        // `MUTSU_REAL_TEST=1`, where `throws-like` really EVALs the
        // code string it is given.
        //
        // Mark them reported rather than REMOVING them: `class_stubs`
        // is what every class-system check reads to answer "is this
        // name still an open stub", so deleting the entry would make a
        // *later* EVAL that re-stubs the same name see a fully-defined
        // class instead — `EVAL 'class A { ... }; class B is A {}'`
        // stopped raising `X::Inheritance::NotComposed` once a previous
        // EVAL had stubbed `A` (caught by `roast/S12-class/stubs.t`
        // test 7). `reported_stub_errors` exists for exactly this
        // distinction: the name stays a stub, only its *error* is
        // spent.
        let eval_introduced_stubs: Vec<String> = self
            .types.registry()
            .class_stubs
            .iter()
            .chain(self.types.registry().package_stubs.iter())
            .filter(|n| !eval_pre_stubs.contains(*n))
            .cloned()
            .collect();
        for name in eval_introduced_stubs {
            self.types.registry_mut().reported_stub_errors.insert(name);
        }
        // Drop the EVAL's own `my` lexicals (plain user lexical keys that
        // did not exist before) so they don't leak into the caller's pad.
        //
        // A name the snippet ASSIGNED to is not one of its own lexicals,
        // even when the caller's env had no entry for it: a `my $a;` with no
        // initializer materializes no env key, so `EVAL '$a = 32'` created
        // the key and this cleanup used to delete the write — which is how
        // an `EVAL` that assigns an outer lexical silently lost the
        // assignment as soon as it ran inside a closure or a routine (the
        // mainline still worked only because the caller's slot was
        // reconciled from `env` before the removal). The snippet's own
        // compiler knows exactly which free variables it wrote; those are
        // exempt. A `my` the snippet really declares is a LOCAL of its code,
        // never a free variable, so it is still dropped here (and a `my`
        // that shadows a caller name is separately restored by
        // `eval_shadowed` below).
        let leaked: Vec<crate::symbol::Symbol> = eval_pre_lexicals
            .map(|pre| {
                self.env
                    .keys()
                    .filter(|k| {
                        !pre.contains(k)
                            && !snippet_free_var_writes.contains(k)
                            && k.with_str(|s| {
                                crate::env::is_plain_user_lexical(s) && !s.starts_with('&')
                            })
                    })
                    .copied()
                    .collect()
            })
            .unwrap_or_default();
        debug_assert!(
            !pure || leaked.is_empty(),
            "a pure-expression EVAL unit leaked lexicals {leaked:?}"
        );
        for key in leaked {
            self.env.remove_sym(key);
        }
        // Restore the caller's value for each name the snippet re-declared,
        // so the EVAL's `my` stayed scoped to the EVAL.
        for (sym, prev) in eval_shadowed {
            // Only a block of the snippet declared the name, and its exit took
            // that away: what the snippet wrote besides is the caller's.
            if snippet_free_var_writes.contains(&sym) && !unit_level.contains(&sym) {
                continue;
            }
            match prev {
                Some(v) => {
                    self.env.insert_sym(sym, v);
                }
                None => {
                    self.env.remove_sym(sym);
                }
            }
        }
        outcome
    }

    /// When EVAL is called inside a class body, method declarations should be
    /// added to the enclosing class rather than lowered to subs. This method
    /// extracts MethodDecl statements and injects them into the current class,
    /// returning the remaining statements for normal evaluation.
    pub(super) fn inject_eval_methods_into_class(&mut self, stmts: Vec<Stmt>) -> Vec<Stmt> {
        // Only applies when current_package is a class being defined
        let class_name = self.current_package();
        if !self.types.registry().classes.contains_key(&class_name) {
            return stmts;
        }
        let mut remaining = Vec::new();
        for stmt in stmts {
            if let Stmt::MethodDecl {
                name: method_name,
                name_expr: _,
                param_defs,
                body: method_body,
                multi,
                is_rw,
                is_raw,
                is_private,
                is_my,
                return_type,
                is_default_candidate,
                deprecated_message,
                ..
            } = &stmt
            {
                let resolved_method_name = method_name.resolve();
                let effective_param_defs =
                    crate::method_signature_shared::effective_method_param_defs(param_defs, false);
                let effective_params: Vec<String> = effective_param_defs
                    .iter()
                    .map(|p| p.name.clone())
                    .collect();
                let def = MethodDef {
                    value_prototype: None,
                    syms: Default::default(),
                    lexical_package: self.current_package_sym(),
                    lexical_import_chain: Default::default(),
                    params: (effective_params).into(),
                    param_defs: (effective_param_defs).into(),
                    body: std::sync::Arc::new(method_body.clone()),
                    is_rw: *is_rw,
                    is_raw: *is_raw,
                    is_private: *is_private,
                    is_multi: *multi,
                    is_my: *is_my,
                    role_origin: None,
                    original_role: None,
                    return_type: return_type.clone(),
                    compiled_code: None,
                    compiled_fns: None,
                    delegation: None,
                    is_default: *is_default_candidate,
                    deprecated_message: deprecated_message.clone(),
                    is_submethod: false,
                    is_hidden_from_backtrace: false,
                    captured_env: None,
                    capture_cell: None,
                    source_file: self.current_source_file(),
                    role_param_bindings: None,
                    nested_capture_index: None,
                    captured_readonly: None,
                    routine_cell: Default::default(),
                    augment_epoch: 0,
                };
                let owner = crate::symbol::Symbol::intern(&class_name);
                let method_sym = crate::symbol::Symbol::intern(&resolved_method_name);
                if *multi {
                    self.types.registry_mut().push_user_method(owner, method_sym, def);
                } else {
                    self.types.registry_mut()
                        .set_user_methods(owner, method_sym, vec![def]);
                }
            } else {
                remaining.push(stmt);
            }
        }
        remaining
    }

    /// Execute BEGIN phasers found in a list of statements (used for partial
    /// parse results where a later parse error prevents full evaluation).
    pub(super) fn execute_begin_phasers(&mut self, stmts: &[Stmt], already_run: usize) {
        for stmt in stmts.iter().filter(|stmt| {
            matches!(stmt, Stmt::Phaser { kind: PhaserKind::Begin, .. })
        }).skip(already_run) {
            if let Stmt::Phaser {
                kind: PhaserKind::Begin,
                body,
                ..
            } = stmt
            {
                let _ = self.eval_block_value(body);
            }
        }
    }

}

/// Where the mainline of a reordered `EVAL` unit starts: after its last CHECK
/// or INIT phaser and the ENTER and PRE phasers that open the unit.
// Cost: O(n), n = top-level statements.
fn mainline_start(stmts: &[Stmt]) -> usize {
    use crate::ast::PhaserKind;
    let is_phaser = |stmt: &Stmt, kinds: &[PhaserKind]| {
        matches!(stmt, Stmt::Phaser { kind, .. } if kinds.contains(kind))
    };
    let mut start = stmts
        .iter()
        .rposition(|s| {
            matches!(s, Stmt::RunCheckCode | Stmt::BeginPrologueEnd)
                || is_phaser(s, &[PhaserKind::Check, PhaserKind::Init])
        })
        .map_or(0, |last| last + 1);
    for (i, stmt) in stmts.iter().enumerate().skip(start) {
        if is_phaser(stmt, &[PhaserKind::Enter, PhaserKind::Pre]) {
            start = i + 1;
        } else if !matches!(stmt, Stmt::SetLine(..)) {
            break;
        }
    }
    start
}

/// Marks where the closures `$*CU.add-check-code` queued run: after the
/// unit's last CHECK phaser, or at the end of its BEGIN prologue when it
/// has none (as the main unit does, `run.rs`), or before the mainline
/// when only a `BEGIN` its parse ran queued some. A unit with none of
/// these queued nothing.
// Cost: O(s), s = statements of the unit.
fn insert_run_check_code(stmts: &mut Vec<Stmt>, prologue_len: usize) {
    let is_check = |stmt: &Stmt| {
        matches!(
            stmt,
            Stmt::Phaser {
                kind: crate::ast::PhaserKind::Check,
                ..
            }
        )
    };
    if let Some(last) = stmts.iter().rposition(is_check) {
        stmts.insert(last + 1, Stmt::RunCheckCode);
    } else if prologue_len > 0 {
        stmts.insert(prologue_len + 1, Stmt::RunCheckCode);
    } else if let Some(last) = stmts.iter().rposition(|stmt| match stmt {
        Stmt::Phaser {
            kind: crate::ast::PhaserKind::Begin,
            ..
        } => true,
        // A final `BEGIN { ... }` with no `;` parses as an expression.
        Stmt::Expr(expr) => {
            let mut expr = expr;
            while let crate::ast::Expr::Grouped(inner) = expr {
                expr = inner;
            }
            matches!(
                expr,
                crate::ast::Expr::PhaserExpr {
                    kind: crate::ast::PhaserKind::Begin,
                    ..
                }
            )
        }
        _ => false,
    }) {
        // A BEGIN that reads a name the unit does not declare stays in
        // place (it is not lifted into the prologue) and runs with the
        // body; what it queued runs right after it.
        stmts.insert(last + 1, Stmt::RunCheckCode);
    } else if crate::unit_source_text::has_queued_check_code() {
        // A `BEGIN` the parse ran queued check code: it runs before the
        // mainline.
        stmts.insert(0, Stmt::RunCheckCode);
    }
}

/// Drop the top-level `my` declarations (without an initializer) of a
/// rewritten restart, so their uses resolve to the first compile's bindings
/// instead of fresh, reset ones (#17676/#17681). Only a plain, un-typed
/// `my` is dropped: `our`/`state`/`constant`/`:=`-bound/dynamic/typed
/// declarations keep their own handling, and a declaration with an explicit
/// initializer runs its initializer (run-time code), writing through to the
/// adopted binding.
// Cost: O(n), n = top-level statements.
pub(super) fn adopt_rewritten_restart_toplevel_decls(stmts: &mut Vec<Stmt>) {
    stmts.retain(|stmt| {
        let Stmt::VarDecl {
            name,
            is_our,
            is_state,
            is_dynamic,
            has_initializer,
            constant,
            bind,
            type_constraint,
            ..
        } = stmt
        else {
            return true;
        };
        let plain_adoptable = !*is_our
            && !*is_state
            && !*is_dynamic
            && !*has_initializer
            && constant.is_none()
            && bind.is_none()
            && type_constraint.is_none()
            && !name.starts_with('*');
        // Keep everything that is not a plain, initializer-less `my`.
        !plain_adoptable
    });
}

impl crate::runtime::type_state::TypeState {
    /// The unit as it is judged: with the preludes it asks for, whose classes
    /// its names include. Only the judged copy carries them; the unit gets them
    /// where it runs (`run_eval_unit_stmts_body`).
    // Cost: O(g * n), g = number of prelude gates, n = size of the unit's AST;
    // one clone of the unit when it asks for a prelude.
    pub(super) fn with_unit_preludes<'s>(&self, stmts: &'s [Stmt]) -> std::borrow::Cow<'s, [Stmt]> {
        let mut judged = Vec::new();
        crate::runtime::run_prelude::inject_unit_preludes(
            &crate::runtime::source_code_text::CodeText::from_unit(stmts),
            &mut judged,
        );
        // A prelude type an earlier unit declared is already known.
        self.drop_declared_prelude_types(&mut judged);
        if judged.is_empty() {
            return stmts.into();
        }
        judged.extend(stmts.iter().cloned());
        judged.into()
    }

    /// Drop the class and role declarations of the judged copy's prelude that
    /// the interpreter already holds: judging them again would call the second
    /// declaration a redeclaration.
    // Cost: O(a), a = prelude statements.
    fn drop_declared_prelude_types(&self, prelude: &mut Vec<Stmt>) {
        prelude.retain(|stmt| match stmt {
            Stmt::ClassDecl { name, .. } => {
                let name = name.resolve();
                !self.has_class(name.strip_prefix("GLOBAL::").unwrap_or(&name))
            }
            Stmt::RoleDecl { name, .. } => {
                let name = name.resolve();
                !self
                    .registry()
                    .roles
                    .contains_key(name.strip_prefix("GLOBAL::").unwrap_or(&name))
            }
            _ => true,
        });
    }
}
