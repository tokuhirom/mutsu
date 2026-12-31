use super::*;

mod sub_names;
mod type_rollback;
#[cfg(debug_assertions)]
pub(crate) use type_rollback::EvalTypeSnapshot;

impl Interpreter {
    /// `EVAL` of an already lowered RakuAST tree (`RakuAST::Node.EVAL`): the
    /// same compilation-unit isolation as a string `EVAL`, so the tree's
    /// `my` declarations, subs and lexical types stay inside it (#13274),
    /// and the same CHECK-time validation (undeclared names, redeclarations,
    /// ...) before it runs (#13295).
    pub(crate) fn eval_lowered_unit(&mut self, stmts: Vec<Stmt>) -> Result<Value, RuntimeError> {
        self.eval_lowered_unit_with_docs(stmts, Vec::new(), None)
    }

    /// [`Self::eval_lowered_unit`] for a tree whose declarations carry docs:
    /// `docs` is the unit's table of documented declarations, which a parsed
    /// unit gets from the parser.
    pub(crate) fn eval_lowered_unit_with_docs(
        &mut self,
        stmts: Vec<Stmt>,
        docs: Vec<crate::decl_doc::DocComment>,
        finish: Option<Value>,
    ) -> Result<Value, RuntimeError> {
        // The tree was parsed elsewhere, so the parser's import table holds
        // none of what its `use` statements import; the CHECK-time routine
        // scan reads it (#15868).
        self.set_parser_lib_paths_for_parse();
        crate::parser::set_parser_program_path(self.io.program_path.clone());
        let result = crate::parser::with_rakuast_lexical_scope(|| {
            crate::runtime::eval_lowered_use_exports::register_lowered_unit_imports(&stmts);
            self.with_eval_import_scope(|interp| {
                interp.run_compunit(|interp| {
                    interp.isolated_eval_unit(|interp| {
                        if let Some(content) = finish {
                            interp.env.insert("=finish".to_string(), content);
                        }
                        if !docs.is_empty() {
                            interp.add_pod_declarator_entries_from_stmts(&stmts, docs);
                        }
                        interp.validate_and_run_eval_unit(stmts, true, None)
                    })
                })
            })
        });
        crate::parser::clear_parser_lib_paths();
        result
    }

    /// Run `body` as an EVAL'd compilation unit: snapshot what the unit may
    /// declare (routines, roles, classes, lexical code variables, pragmas,
    /// the topic) and restore the caller's view afterwards.
    pub(super) fn isolated_eval_unit(
        &mut self,
        body: impl FnOnce(&mut Self) -> Result<Value, RuntimeError>,
    ) -> Result<Value, RuntimeError> {
        // An `EVAL` unit's setup enumerates the routine table (operator names,
        // redeclaration keys): register what is deferred first (ADR-21203).
        self.materialize_all_pending();
        // A `load-source` unit (`standalone_eval_unit`); a nested `EVAL` its
        // code runs is an ordinary one.
        let standalone = std::mem::take(&mut self.module.standalone_eval_unit);
        let through_caller = std::mem::take(&mut self.module.eval_through_caller);
        let saved_standalone_depth = std::mem::replace(
            &mut self.module.standalone_eval_unit_depth,
            standalone.then_some(self.routine_stack.len()),
        );
        // The sets lexically around the `EVAL` call, taken before the unit's
        // own frames exist; the unit's by-name lookups read them.
        let eval_chain = self.eval_call_import_chain();
        let saved_eval_chain = self.module.eval_import_chain.replace(eval_chain);
        let eval_unit = self.executing_unit_sym();
        let saved_eval_unit = self.module.eval_import_unit.replace(eval_unit);
        let saved_unit_depth =
            std::mem::replace(&mut self.module.eval_unit_block_depth, self.block_scope_depth + 1);
        let saved_unit_routine_depth =
            std::mem::replace(&mut self.module.eval_unit_routine_depth, self.routine_stack.len());
        let dispatch_floor = self.dispatch.dispatch_token_counter;
        let saved_dispatch_floor = self.dispatch.eval_dispatch_floor.replace(dispatch_floor);
        self.module.eval_unit_counter += 1;
        let unit_capture_key: std::sync::Arc<str> = std::sync::Arc::from(format!(
            "{}{}>",
            crate::runtime::EVAL_UNIT_CAPTURE_PREFIX,
            self.module.eval_unit_counter
        ));
        // The names an `our sub` of this unit needs cells for (`resolution_eval`) are the unit's
        // own: a later unit's same-named `our`/`my` must not resolve through them.
        let saved_escaping_names = self.lexicals.escaping_our_lexical_names.clone();
        let saved_escaping_params = self.lexicals.escaping_our_env_param_names.clone();
        let saved_unit_capture_key = self
            .module
            .eval_unit_capture_key
            .replace(unit_capture_key.clone());
        let saved_package_capture_key = self.module.eval_package_capture_key.take();
        let routine_snapshot = self.snapshot_routine_registry();
        // An END installed by a nested EVAL may call a routine the enclosing
        // EVAL imported. Both units leave the registry before that END runs,
        // so compare its capture against the outermost EVAL's base.
        let saved_functions_base = self.module.eval_unit_functions_base.clone();
        if saved_functions_base.is_none() {
            self.module.eval_unit_functions_base =
                Some(std::sync::Arc::clone(&routine_snapshot.0));
        }
        let hidden_local_subsets = self.hide_dynamic_callers_local_subs();
        // An EVAL'd `use` may load a module whose exported MAIN is recorded as
        // a module-owned GLOBAL routine.  The EVAL rollback deliberately
        // reinstates module-owned routines so a later re-use can find the
        // module's helpers, but an imported MAIN must not become the outer
        // program's implicit command-line entry point.  Remember the pre-EVAL
        // routine keys so the restore below can remove only newly introduced
        // GLOBAL::MAIN candidates.
        // The snapshot's own table answers "was this key there before": no
        // copy of the key set per `EVAL` (#22586).
        let functions_before = std::sync::Arc::clone(&routine_snapshot.0);
        let callable_ids_before = self.module.module_toplevel.callable_ids.clone();
        let type_snapshot = self.snapshot_eval_types();
        let env_snapshot = self.env.clone();
        let saved_failed_classes = std::mem::take(&mut self.module.eval_failed_classes);
        let saved_package = self.current_package();
        let previous_pod = self.env.get("=pod").cloned();
        let previous_finish = self.env.get("=finish").cloned();
        let previous_doc_comments = self.declarator_docs.doc_comments.clone();
        let previous_doc_comment_list = self.declarator_docs.doc_comment_list.clone();
        let previous_why_cache = self.declarator_docs.why_cache.clone();
        let previous_why_object_cache = self.declarator_docs.why_object_cache.clone();
        let saved_in_eval = self.env.get("__mutsu_in_eval").cloned();
        // A pragma the EVAL'd unit turns on is scoped to that unit. `use fatal`
        // is the one that bites: mutsu keeps it as an interpreter-wide flag, so
        // without this the *caller* kept throwing on every later soft Failure
        // long after the EVAL returned. (`throws-like 'use fatal; ...'` is a
        // common assertion shape, so one of them poisoned the rest of the file.)
        let saved_fatal_mode = self.module.fatal_mode;
        let saved_lexical_fatal_mode = self.module.lexical_fatal_mode;
        // ... and the EVAL'd unit does not INHERIT one either. `fatal` is
        // lexical to a compilation unit and EVAL compiles a fresh one, so a
        // caller's `use fatal` — or `try`'s implicit one — must not fatalize the
        // snippet. Measured against rakudo: `use fatal; try EVAL 'my $x =
        // Failure.new; 1'` answers 1, and so does the same without `use fatal`;
        // only `EVAL 'use fatal; my $x = Failure.new; 1'`, where the snippet
        // turns it on itself, dies. (The `use fatal; try { EVAL q["bar"[5]] }`
        // -> X::OutOfRange case that once argued for inheriting it proves
        // nothing: an out-of-range subscript throws there with or without
        // `fatal`.)
        self.module.fatal_mode = false;
        self.module.lexical_fatal_mode = false;
        // Unlike `fatal` (a runtime dynamic-scope check the EVAL'd unit
        // legitimately inherits from its caller -- `raku -e 'use
        // MONKEY-SEE-NO-EVAL; use fatal; try { EVAL q["bar"[5]] }; say
        // $!.^name'` prints X::OutOfRange, so the caller's `fatal` IS live
        // inside the EVAL), `MONKEY-TYPING` gates a COMPILE-TIME check
        // (`augment class Foo {}` is only legal syntax when it's active) and
        // EVAL is a fresh compilation unit for that check: an outer `use
        // MONKEY-TYPING;` does NOT make an `augment` inside a *separately
        // EVAL'd* string legal (verified against `raku -e 'use MONKEY-TYPING;
        // try { EVAL q[class C { method f {} }; augment class C { method f
        // {} }] }; say $!.^name'` -> X::Syntax::Augment::WithoutMonkeyTyping,
        // not the method-clash error an inherited pragma would reach).
        // `roast/S12-class/augment-supersede.t` exercises exactly this shape.
        let saved_monkey_typing = self.module.monkey_typing;
        self.module.monkey_typing = false;
        // CALLER:: from the EVAL'd unit's mainline must not resolve directly in
        // the scope that invoked EVAL (see push_eval_caller_frames for the
        // frame layout raku exposes).
        self.push_eval_caller_frames(through_caller);
        // Record the `&name` code-vars that already exist in the enclosing scope,
        // so a sub declared inside this EVAL may shadow them without being treated
        // as a redeclaration (see registration_sub.rs).
        //
        // `visible_keys_where`, not `keys()`: the redeclaration check this feeds
        // resolves the name with `env.get`, which walks the parent chain and the
        // base tier, while `keys()` exposes only the innermost tier's overlay.
        // A name reachable through the chain was therefore *found* by the check
        // but *absent* from the shadow snapshot, so an EVAL'd `sub f` collided
        // with an outer `f` instead of shadowing it — which is what
        // `roast/S04-statements/given.t` does, EVALing a fresh `sub test-given`
        // per subtest while an earlier subtest's `my sub test-given` is still
        // reachable.
        //
        // The static scopes around the call count too
        // (`Self::eval_scope_names`): a `my &h` held only in the
        // caller's slot is in no env tier, and an EVAL that assigns it keeps
        // the store (#13657).
        let caller_code_vars: Vec<String> = self
            .eval_scope_names()
            .iter()
            .flat_map(|scope| &scope.names)
            .filter(|name| name.starts_with('&'))
            .cloned()
            .collect();
        crate::runtime::registration_sub::push_eval_outer_amp_names(
            self.env
                .visible_user_keys_where(|k| k.starts_with('&'))
                .into_iter()
                .chain(caller_code_vars),
        );
        // ...and the registry counterpart, which is what the redeclaration
        // checks against `functions` consult. Interned `Symbol`s, so no strings
        // are allocated to take it.
        crate::runtime::registration_sub::push_eval_outer_routine_keys(
            self.types.routines().functions.keys_including_pending().copied(),
        );
        crate::runtime::registration_sub::push_eval_routine_depth(self.routine_stack.len());
        self.env.insert("__mutsu_in_eval".to_string(), Value::TRUE);
        let mut result = body(self);
        self.pop_eval_caller_frames(through_caller);
        if let Some(saved) = previous_pod {
            self.env.insert("=pod".to_string(), saved);
        } else {
            self.env.remove("=pod");
        }
        if let Some(saved) = previous_finish {
            self.env.insert("=finish".to_string(), saved);
        } else {
            self.env.remove("=finish");
        }
        // The docs table is name-keyed and put back below, so a routine the
        // unit declared would lose its documentation as the unit ends. Pin the
        // docs to the routine objects first: their ids are unique, so the
        // entries stay valid after the table is restored.
        let pinned = self.pin_eval_routine_docs(&previous_doc_comments, &result);
        self.declarator_docs.doc_comments = previous_doc_comments;
        self.declarator_docs.doc_comment_list = previous_doc_comment_list;
        self.declarator_docs.why_cache = previous_why_cache;
        self.declarator_docs.why_object_cache = previous_why_object_cache;
        self.declarator_docs.why_object_cache.extend(pinned);
        if let Some(saved) = saved_in_eval {
            self.env.insert("__mutsu_in_eval".to_string(), saved);
        } else {
            self.env.remove("__mutsu_in_eval");
        }
        self.module.eval_import_chain = saved_eval_chain;
        self.module.eval_import_unit = saved_eval_unit;
        self.module.eval_unit_block_depth = saved_unit_depth;
        self.module.eval_unit_routine_depth = saved_unit_routine_depth;
        self.dispatch.eval_dispatch_floor = saved_dispatch_floor;
        self.module.eval_unit_capture_key = saved_unit_capture_key;
        self.module.eval_package_capture_key = saved_package_capture_key;
        // Drop exactly the names the unit added; whatever else was added meanwhile (the
        // program's own, collected at its start) stays.
        self.lexicals.drop_escaping_names_added_since(&saved_escaping_names, &saved_escaping_params);
        self.module.fatal_mode = saved_fatal_mode;
        self.module.lexical_fatal_mode = saved_lexical_fatal_mode;
        self.module.monkey_typing = saved_monkey_typing;
        // A `unit package P;` / `unit module P;` in the snippet scopes only the
        // snippet: a later EVAL starts in the caller's package again (#12135).
        self.set_current_package(saved_package);
        self.module.eval_unit_functions_base = saved_functions_base;
        // A `load-source` unit's routines belong to the unit, which stays
        // loaded like a module: recorded as module routines, the restore
        // below puts them back.
        self.module.standalone_eval_unit_depth = saved_standalone_depth;
        if standalone {
            let unit_funcs: Vec<Symbol> = self
                .types.routines()
                .functions
                .keys_materialized()
                .filter(|key| !functions_before.materialized_contains(**key))
                .filter(|key| crate::qualified::is_qualified_str(key.as_str()))
                .copied()
                .collect();
            crate::runtime::cow_table_mut(
                &mut self.module.world.module_registered_functions.write_guard(),
            )
            .extend(unit_funcs);
            self.record_module_registered_protos(&routine_snapshot.1);
        }
        self.restore_routine_registry_eval(routine_snapshot);
        self.restore_callable_ids(&callable_ids_before, &functions_before);
        self.types.restore_hidden_local_subsets(hidden_local_subsets);
        // A unit that registered no routine left the snapshot's table in
        // place, and so added no MAIN.
        let eval_main_keys: Vec<Symbol> = if std::sync::Arc::ptr_eq(
            &self.types.routines().functions,
            &functions_before,
        ) {
            Vec::new()
        } else {
            self.types
                .routines()
                .functions
                .keys_materialized()
                .filter(|key| {
                    !functions_before.materialized_contains(**key)
                        && key.with_str(|name| {
                            name == "GLOBAL::MAIN" || name.starts_with("GLOBAL::MAIN/")
                        })
                })
                .copied()
                .collect()
        };
        if !eval_main_keys.is_empty() {
            let mut registry = self.types.routines_mut();
            for key in &eval_main_keys {
                registry.functions_mut().remove(key);
            }
            drop(registry);
            self.invalidate_fn_resolution_for_keys(eval_main_keys);
        }
        let current_env = self.env.clone();
        let failed_classes = std::mem::replace(&mut self.module.eval_failed_classes, saved_failed_classes);
        self.restore_eval_types(type_snapshot, &result, &failed_classes, &current_env, &env_snapshot);
        self.end_eval_lexical_types(&env_snapshot);
        // Lexical code variables created inside EVAL must not leak back into the
        // caller's environment, or repeated EVALs of the same helper sub will
        // trip routine redeclaration checks on stale `&name` bindings. A
        // caller's own `my &h` the EVAL assigned keeps its new value (#13657).
        let outer_amp_writes = crate::runtime::registration_sub::pop_eval_outer_amp_names();
        let callable_keys: std::collections::HashSet<String> = current_env
            .keys()
            .chain(env_snapshot.keys())
            .filter(|key| key.starts_with("&"))
            .map(|key| key.resolve())
            .filter(|key| !outer_amp_writes.contains(key))
            .collect();
        for key in callable_keys {
            if let Some(value) = env_snapshot.get(&key).cloned() {
                self.env.insert(key, value);
            } else {
                self.env.remove(&key);
            }
        }
        self.env
            .retain(|key, _| !key.starts_with("__mutsu_eval_role::"));
        // The caller's `$_` is deliberately not restored: the unit's tail value
        // travels on the VM stack (`Compiler::unit_tail_on_stack`), so whatever
        // `$_` holds now was written by the snippet itself (`EVAL '$_ = 1'`).
        crate::runtime::registration_sub::pop_eval_outer_routine_keys();
        crate::runtime::registration_sub::pop_eval_routine_depth();
        // An EVAL parse failure is exposed as `$!`, whose string form is what
        // Test.rakumod's `eval-lives-ok` prints after `# Error:`.  The raw
        // parser diagnostic is useful to the CLI renderer, but starts with an
        // internal "Confused. parse error ..." wrapper that is neither useful
        // nor compatible with Raku's EVAL diagnostic.  Keep the structured
        // parse code and location intact while giving the caught exception the
        // EVAL-facing prefix Raku uses.
        if let Err(err) = &mut result
            && err.code().is_some_and(|code| code.is_parse())
            && err.message.starts_with("Confused. parse error")
            && !err.message.starts_with("Unable to parse")
        {
            err.message = format!("Unable to parse expression; {}", err.message).into();
        }
        result
    }
}
