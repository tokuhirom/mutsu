use super::proto_method_lookup::ProtoMethodCall;
use super::*;

impl Interpreter {
    /// Whether any `trait_mod:<is>` candidate is registered anywhere, visible
    /// to the running code or not. A class declared inside a module loaded
    /// later than the module that exports the trait does not see the
    /// candidate through the bare-name search (the import lands in the
    /// exporter's own set), yet `is Foo` on an unknown name is still the
    /// named trait argument there (`class X is Singleton` in a module that
    /// `use`s the trait's provider, Pop); the dispatch that follows
    /// resolves the candidates through the normal path and falls back to
    /// X::Inheritance::UnknownParent when none matches.
    // Cost: O(1) with the base-name key index filled, O(n) once to fill it,
    // n = registered routines.
    pub(crate) fn has_any_trait_mod_is(&mut self) -> bool {
        !self.fn_keys_for_base("trait_mod:<is>").is_empty()
    }

    pub(crate) fn has_proto(&self, name: &str) -> bool {
        // Same gate `resolve_proto_function` applies: a `my`-scoped (non-`our`)
        // proto is not in the package stash, so a package-qualified call must
        // not even see that a proto exists. Without this the resolver answered
        // `None` (correctly gated) while this probe answered `true`, and the
        // caller reported "Cannot resolve caller M::f(Int:D); none of these
        // signatures matches" where rakudo says "Could not find symbol '&f' in
        // 'M'" -- refusing for the wrong reason, and leaking the candidate
        // signatures of a routine the caller cannot see.
        if self.types.qualified_name_hidden_here(name) {
            return false;
        }
        let packages = self.bare_name_packages_syms();
        packages
            .iter()
            .any(|pkg| self.types.routines().has_proto(pkg.as_str(), name))
            && (!self.module.operator_has_import_scope(name) || self.scoped_proto_visible(&packages, name))
    }

    /// Check if any multi candidates exist for this function name (any arity).
    ///
    /// `&mut self` because the answer is narrowed to the base-name key index
    /// (`fn_keys_for_base`), which fills lazily — the probe itself reads only
    /// the registry and the package context.
    pub(crate) fn has_multi_candidates(&mut self, name: &str) -> bool {
        // The registry half is memoised like `has_multi_function`'s, in the
        // family-generation cache `has_multi_candidates_cached_sym` shares (it
        // stores exactly this half for an unscoped name); only the compunit
        // visibility half runs per call.
        let sym = Symbol::intern(name);
        let generation = self.caches.fn_resolve_gen;
        let key = self.bare_name_ctx_key(sym);
        let cached = self
            .caches
            .multi_candidates_cache
            .get(generation, &key, || self.dispatch.fn_family_gens.of_name(sym));
        let mut base_keys = None;
        let in_registry = match cached {
            Some(known) => known,
            None => {
                let keys = self.fn_keys_for_base(name);
                let packages = self.bare_name_packages_syms();
                let found = self
                    .types.routines()
                    .has_multi_candidates(Some(&keys), &packages, name);
                self.caches.multi_candidates_cache.insert(
                    generation,
                    self.caches.fn_resolve_gen,
                    || self.dispatch.fn_family_gens.of_name(sym),
                    key,
                    found,
                );
                base_keys = Some(keys);
                found
            }
        };
        in_registry
            && (!self.module.operator_has_import_scope(name)
                || self.scoped_family_visible(name, base_keys, false))
    }

    /// [`Self::has_multi_candidates`] for a `&self` caller — see
    /// [`Self::has_multi_function_unindexed`].
    ///
    /// It cannot fill the base-name key index, but it reads an entry the
    /// `&mut` paths already filled, exactly as they do: without it every
    /// probe walked the whole functions map, and `resolve_function` -- which
    /// runs for each by-name `&name` read -- paid that walk per call (ADR-12529
    /// phase 2 profile: ~190k instructions a probe on FunctionalParsers).
    // Cost: O(k) with the index filled, k = registered keys sharing `name`'s
    // base, when `peek_fn_keys_for_base` answers (an entry, or a complete
    // index); else O(n), n = registered routines.
    pub(crate) fn has_multi_candidates_unindexed(&self, name: &str) -> bool {
        // The registry half is the memo the `&mut` probes fill (see
        // `has_multi_candidates`): read it, so `resolve_function` -- ~250 of
        // these per Red model create -- does not walk the family again.
        // `Symbol::lookup`: a name never interned has no memo.
        let memo = Symbol::lookup(name).and_then(|sym| {
            self.caches.multi_candidates_cache.peek(
                self.caches.fn_resolve_gen,
                &self.bare_name_ctx_key(sym),
                || self.dispatch.fn_family_gens.of_name(sym),
            )
        });
        // The package chain and the base-name keys are read only when the
        // memo has no answer or the name is import-scoped: a memo hit that
        // says "no candidate" (a plain routine) needs neither.
        let import_scoped = || self.module.operator_has_import_scope(name);
        if memo == Some(false) || (memo == Some(true) && !import_scoped()) {
            return memo == Some(true);
        }
        let packages = self.bare_name_packages_syms();
        let base_keys = self.peek_fn_keys_for_base(name);
        let base_keys = base_keys.as_deref();
        let in_registry = memo.unwrap_or_else(|| {
            self.types.routines()
                .has_multi_candidates(base_keys, &packages, name)
        });
        in_registry
            && (!import_scoped() || self.any_visible_candidate_of(base_keys, &packages, name))
    }

    pub(super) fn resolve_proto_function_with_alias(
        &self,
        name: &str,
    ) -> Option<(String, FunctionDef)> {
        if let Some(def) = self.resolve_proto_function(name) {
            return Some((name.to_string(), def));
        }
        // No `:` at all, so in particular no `::` qualifier.
        if name.contains(':') {
            return None;
        }
        for alias in [format!("prefix:<{name}>"), format!("postfix:<{name}>")] {
            if let Some(def) = self.resolve_proto_function(&alias) {
                return Some((alias, def));
            }
        }
        None
    }

    pub(crate) fn resolve_proto_function(&self, name: &str) -> Option<FunctionDef> {
        self.resolve_proto_function_shared(name)
            .map(|def| (*def).clone())
    }

    /// [`Self::resolve_proto_function`] without the copy: the registry's own
    /// shared definition. A caller that only inspects the proto (its body's
    /// triviality, its signature) takes this one; cloning a `FunctionDef` per
    /// call was a third of a trivial proto's dispatch.
    // Cost: O(p), p = packages on the bare-name search path.
    pub(crate) fn resolve_proto_function_shared(&self, name: &str) -> Option<Arc<FunctionDef>> {
        if crate::qualified::is_qualified_str(name) {
            // A `my`-scoped (non-`our`) proto/multi in a module is exported
            // and callable under its short name, but is never in the package
            // stash — a package-qualified call to it must stay unresolved,
            // exactly like the plain-sub gate in `dispatch_resolve.rs`
            // (`qualified_name_hidden_here`). This lookup previously skipped
            // that gate entirely, so `Pkg::protoName(...)` wrongly succeeded
            // from outside the module even without `our`.
            if self.types.qualified_name_hidden_here(name) {
                return None;
            }
            return self
                .types.routines()
                .proto_functions
                .get(&Symbol::intern(name))
                .cloned();
        }
        for pkg in self.bare_name_packages_syms().iter() {
            if let Some(def) = dispatch_key::qualified_lookup(pkg.as_str(), name)
                .and_then(|key| self.types.routines().proto_functions.get(&key).cloned())
                .and_then(|def| self.visible_operator_def(name, def))
            {
                return Some(def);
            }
        }
        None
    }

    pub(crate) fn call_proto_function(
        &mut self,
        proto_name: &str,
        def: &FunctionDef,
        args: &[Value],
        site: &CallSite,
    ) -> Result<Value, RuntimeError> {
        if def.empty_sig && !args.is_empty() {
            return Err(Self::reject_args_for_empty_sig(args));
        }
        // A `{*}`-only proto never binds its own signature: Rakudo hands the
        // arguments straight to the candidates (#13250).
        // Rakudo still rejects a call whose arguments are ALL literals at
        // compile time (`proto f(Int $x) {*}; multi f($) {...}; f 'foo'`).
        // The CHECK-time pass does so for the calls it can place in the source
        // (`static_refute_check::proto`); the others are refused here, unless
        // an `only` sub of the name is registered too: the call may be that
        // one's, which the candidates' lookup decides.
        let marked = (site.literal_native_args | site.literal_native_args >> super::LITERAL_MASK_SHIFT)
            & ((1 << super::LITERAL_MASK_SHIFT) - 1);
        let all_literal = marked != 0 && marked.count_ones() as usize == args.len();
        // Nor does a value constraint of the proto's own go unasked: Rakudo
        // binds a `{*}`-only proto that has a `where` (or a literal).
        let refuted = all_literal
            && self.proto_refutes(&def.param_defs, args, &std::collections::HashSet::new())
            && !self.has_declared_function(proto_name);
        let only_star = !refuted
            && !super::dispatch_proto_rewrite::proto_constrains_a_value(&def.param_defs)
            && (def.body.is_empty()
                || super::dispatch_proto_rewrite::is_only_star_block(&def.body));
        if only_star
            && let Some(result) =
                self.try_call_only_star_proto_frameless(proto_name, def, args, site)
        {
            return result;
        }
        let saved_env = self.env.clone();
        let saved_readonly = self.lexicals.enter_readonly_frame();
        let (bind_defs, bind_params): (&[ParamDef], &[String]) = if only_star {
            (&[], &[])
        } else {
            (&def.param_defs, &def.params)
        };
        // Its `where` clauses and defaults read the scope that declares it
        // (#23453).
        let bound = self.with_candidate_scope(def, |this| {
            this.bind_function_args_values_with_argspec(
            bind_defs,
            bind_params,
            args,
            Some(crate::ast::body_reads_args_array(&def.body)),
            Some(
                def.param_defs.is_empty()
                    && !def.params.is_empty()
                    && args.iter().any(|arg| {
                        matches!(
                            crate::runtime::types::unwrap_varref_value(arg.clone()).view(),
                            ValueView::Pair(..)
                        )
                    })
                    && crate::ast::body_reads_args_hash(&def.body),
            ),
            )
        });
        let rw_bindings = match bound {
            Ok(bindings) => bindings,
            Err(e) => {
                self.env = saved_env;
                self.lexicals.exit_readonly_frame(saved_readonly);
                // Convert binding type-check errors to X::TypeCheck::Argument for proto calls
                let is_binding_param = e.exception.as_ref().is_some_and(|ex| {
                    if let ValueView::Instance { class_name, .. } = ex.as_ref().view() {
                        class_name.as_str() == "X::TypeCheck::Binding::Parameter"
                    } else {
                        false
                    }
                }) || e
                    .message
                    .contains("X::TypeCheck::Binding::Parameter: Type check failed");
                if is_binding_param {
                    let type_names: Vec<String> = args
                        .iter()
                        .filter(|a| !a.is_string_pair_value())
                        .map(|a| super::value_type_name(a).to_string())
                        .collect();
                    let mut err = RuntimeError::new(format!(
                        "X::TypeCheck::Argument: Calling {}({}) will never work with proto signature ({})",
                        proto_name,
                        type_names.join(", "),
                        def.param_defs
                            .iter()
                            .map(|p| {
                                if let Some(tc) = &p.type_constraint {
                                    format!("{} {}", tc, p.name)
                                } else {
                                    p.name.clone()
                                }
                            })
                            .collect::<Vec<_>>()
                            .join(", ")
                    ));
                    let signature = format!(
                        "({})",
                        def.param_defs
                            .iter()
                            .map(|p| {
                                // Type-only params (`Str`) carry a synthetic name;
                                // render just the type constraint.
                                if p.name.starts_with("__") {
                                    return p
                                        .type_constraint
                                        .as_deref()
                                        .unwrap_or("Any")
                                        .to_string();
                                }
                                if let Some(tc) = &p.type_constraint {
                                    format!("{} {}", tc, p.name)
                                } else {
                                    p.name.clone()
                                }
                            })
                            .collect::<Vec<_>>()
                            .join(", ")
                    );
                    let mut attrs = std::collections::HashMap::new();
                    attrs.insert("message".to_string(), Value::str(err.message.to_string()));
                    attrs.insert("objname".to_string(), Value::str(proto_name.to_string()));
                    attrs.insert("signature".to_string(), Value::str(signature));
                    attrs.insert(
                        "arguments".to_string(),
                        Value::array(type_names.iter().cloned().map(Value::str).collect()),
                    );
                    // This dispatch failure is against a `proto` signature.
                    attrs.insert("protoguilt".to_string(), Value::TRUE);
                    err.exception = Some(Box::new(Value::make_instance(
                        crate::sym!("X::TypeCheck::Argument"),
                        attrs,
                    )));
                    return Err(err);
                }
                return Err(e);
            }
        };
        let invocation_id = self.async_state.take_invocation_id();
        let frame = RoutineFrame {
            package: def.package,
            lexical_package: None,
            name: def.name,
            line: None,
            file: None,
            is_method: false,
            is_submethod: false,
            is_block: false,
            is_inlined_block: false,
            is_hidden_from_backtrace: only_star,
            def_file: None,
            invocation_id,
            callable_id: 0,
            outer_id: 0,
            code: 0,
            fixtures: 0,
            unit_scoped: false,
            fixtures_floor: 0,
            value_only_result: false,
            display: Default::default(),
        };
        self.record_profile_routine_frame(&frame);
        self.routine_stack.push(frame);
        self.dispatch.push_proto_dispatch_frame(
            proto_name.to_string(),
            args.to_vec(),
            None,
            site.literal_native_args,
        );
        let result = if def.body.is_empty()
            || super::dispatch_proto_rewrite::is_only_star_block(&def.body)
        {
            // A bodyless or `{*}`-bodied proto dispatches implicitly. When it
            // bound no signature of its own (`only_star`), no proto body runs
            // either: `{*}` must not rebuild an `is rw` argument from a proto
            // parameter that was never bound, but keep the call site's
            // sources, so the candidate writes back to the caller's variable
            // (#22901).
            if only_star && let Some(frame) = self.dispatch.proto_dispatch_stack.last_mut() {
                frame.bodyless = true;
            }
            self.call_proto_dispatch()
        } else {
            self.eval_block_value(&def.body)
        };
        self.dispatch.pop_proto_dispatch_frame();
        self.routine_stack.pop();
        let mut restored_env = saved_env;
        let mut rw_bindings = rw_bindings;
        self.drop_shared_aggregate_rw_bindings(&mut rw_bindings, &restored_env);
        self.apply_rw_bindings_to_env(&rw_bindings, &mut restored_env);
        self.restore_env_preserving_existing(&restored_env, &def.params);
        self.lexicals.exit_readonly_frame(saved_readonly);
        match result {
            Err(e) if e.is_value_exit() => Ok(e.return_value.unwrap()),
            other => other,
        }
    }

    /// Run a `proto method` body, with `{*}` dispatching to the matching multi
    /// candidate on `invocant`. Reuses the normal resolved-method runner so the
    /// proto body gets `self`, attributes, and parameter binding like any method.
    pub(crate) fn run_proto_method(
        &mut self,
        invocant: Value,
        receiver_class: &str,
        owner_class: &str,
        method_name: &str,
        args: Vec<Value>,
        proto: Arc<FunctionDef>,
    ) -> Result<Value, RuntimeError> {
        // A `{*}`-only proto never binds its own signature: Rakudo hands the
        // arguments straight to the candidates, so a call only a candidate
        // accepts is not rejected by the proto's parameter types (#13250).
        let only_star = super::dispatch_proto_rewrite::is_only_star_block(&proto.body);
        // A `where` clause in the proto's signature makes rakudo bind it after
        // all, nominal types included, and a failed bind is the caller's
        // binding error (#23033).
        let binds_signature = only_star
            && proto
                .param_defs
                .iter()
                .any(|pd| pd.where_constraint.is_some());
        let skips_binding = only_star && !binds_signature;
        // Such a proto has no body of its own to run, so, as in rakudo's
        // onlystar dispatch, `{*}` goes straight to the winning candidate: no
        // proto frame, proto-body bytecode or proto signature binding. A
        // scalar `is rw`/`is raw` proto parameter still needs the proto body's
        // slot to rebuild the redispatch arguments (`proto_rw_redispatch_args`).
        // Cost: O(1) plus the candidate dispatch.
        if skips_binding
            && !proto
                .param_defs
                .iter()
                .any(|pd| pd.traits.iter().any(|t| t == "rw" || t == "raw"))
        {
            let call_arg_sources = self.dispatch.take_pending_call_arg_sources();
            self.dispatch.push_proto_dispatch_frame(
                method_name.to_string(),
                args,
                Some(ProtoMethodCtx {
                    invocant,
                    call_arg_sources,
                }),
                0,
            );
            // `current_code` names the caller's bytecode here, not a proto
            // body. It stays set: the candidate's call-frame record then
            // describes its real caller, whose variables an `is rw` parameter
            // binds as containers (ADR-19693 D1).
            let Some(frame) = self.dispatch.proto_dispatch_stack.last_mut().map(|frame| {
                frame.bodyless = true;
                frame.clone()
            }) else {
                return Err(RuntimeError::new("proto dispatch frame was not pushed"));
            };
            let result = self.in_method_call(|interp| interp.dispatch_proto_frame(frame));
            self.dispatch.pop_proto_dispatch_frame();
            return result;
        }
        let mut method_def = MethodDef {
            value_prototype: None,
            syms: Default::default(),
            lexical_package: proto.package,
            lexical_import_chain: Default::default(),
            params: if skips_binding { Default::default() } else { proto.params.clone() },
            param_defs: if skips_binding {
                Default::default()
            } else {
                proto.param_defs.clone()
            },
            // A `{*}`-only body is the routine-level onlystar: the bare `*`
            // in it is the dispatch (the onlystar *term* in a longer body is
            // parsed into the dispatch call already, #10746).
            body: std::sync::Arc::new(
                if super::dispatch_proto_rewrite::is_only_star_block(&proto.body) {
                    vec![Stmt::Expr(Expr::onlystar_dispatch())]
                } else {
                    proto.body.clone()
                },
            ),
            is_rw: false,
            is_raw: false,
            is_private: false,
            is_multi: false,
            is_my: false,
            role_origin: None,
            original_role: None,
            return_type: None,
            compiled_code: None,
            compiled_fns: None,
            delegation: None,
            is_default: false,
            deprecated_message: None,
            is_submethod: false,
            is_hidden_from_backtrace: only_star
                || self
                    .types.registry()
                    .method_entry_proto_hidden(owner_class, method_name),
            captured_env: None,
            capture_cell: None,
            source_file: proto.source_file.clone(),
            role_param_bindings: None,
            nested_capture_index: None,
            captured_readonly: None,
            routine_cell: Default::default(),
            augment_epoch: 0,
        };
        // ADR-0019 D3-8 never compiled proto method bodies at plan-lowering
        // time (`todo/tickets/adr0019-method-body-compile-dedup-remnants.md`
        // item 2): without this cache, `method_def` above always started with
        // `compiled_code: None`, forcing `run_resolved_method_compiled_or_treewalk`'s
        // on-demand-compile path to recompile the SAME proto body from AST on
        // every single call rather than once. Reuse a prior compile of this
        // exact `(owner_class, method_name)` proto if one exists; otherwise
        // compile once here and cache it for every later call.
        if let Some((cc, fns)) = self.types.registry().get_proto_compiled(owner_class, method_name) {
            method_def.compiled_code = Some(cc);
            method_def.compiled_fns = fns;
        } else {
            let dist = self.module.resolve_package_distribution(owner_class);
            crate::runtime::accessors_resolve::compile_method_def_in_place_with_dist(&mut method_def, owner_class, dist);
            if let Some(cc) = method_def.compiled_code.clone() {
                self.types.registry_mut().set_proto_compiled(
                    owner_class,
                    method_name,
                    (cc, method_def.compiled_fns.clone()),
                );
            }
        }
        let attributes = match invocant.view() {
            ValueView::Instance { attributes, .. } => attributes.as_map().clone(),
            _ => crate::value::AttrMap::new(),
        };
        let call_arg_sources = self.dispatch.pending_call_arg_sources().cloned();
        self.dispatch.push_proto_dispatch_frame(
            method_name.to_string(),
            args.clone(),
            Some(ProtoMethodCtx {
                invocant: invocant.clone(),
                call_arg_sources,
            }),
            0,
        );
        self.push_method_samewith_context(receiver_class, method_name, &args, Some(invocant.clone()));
        if let Some(context) = self.dispatch.samewith_context_stack.last_mut() {
            context.proto_method_owner = Some(crate::symbol::Symbol::intern(owner_class));
        }
        let result = self.run_resolved_method_compiled_or_treewalk(
            receiver_class,
            owner_class,
            method_name,
            method_def,
            attributes,
            args,
            Some(invocant),
        );
        self.dispatch.pop_method_samewith_context();
        self.dispatch.pop_proto_dispatch_frame();
        result.map(|(v, _)| v)
    }

    /// Proto-method-body interception shared by all method-call op handlers and
    /// `call_method_with_values`. If `target`'s class (or an ancestor) declares a
    /// `proto method`/`proto submethod` body for `method`, run that body (its
    /// `{*}` dispatches to the matching multi candidate) and return `Some(result)`.
    /// Returns `None` when the caller should dispatch normally.
    ///
    /// ADR-0019 E9c-2: `{*}`'s redispatch no longer re-enters this interception
    /// by name (`call_proto_dispatch`'s method branch resolves the winning
    /// candidate directly via `resolve_method_within_boundary` and invokes it
    /// through the ordinary resolved-method run leg), so the former one-shot
    /// `proto_method_skip` guard that used to suppress re-interception here has
    /// no re-entry left to guard against and was deleted.
    ///
    /// TODO: methods reached via `handles` delegation forwarders run through
    /// `assign_method_lvalue_with_values` rather than the method-call op handlers
    /// or `call_method_with_values`, so a delegated proto method's body is not yet
    /// intercepted here. Cover that path when delegation dispatch is unified.
    /// Whether `try_proto_method_body` would intercept `target.method(...)`: the
    /// receiver's class declares a `proto method` for `method`. Cheap for a
    /// program without a proto method (`Registry::has_proto_methods`).
    // Cost: O(1) without proto methods; otherwise one MRO walk (`lookup_proto_method`).
    pub(crate) fn proto_method_declared_for(&mut self, target: &Value, method: &str) -> bool {
        if !self.types.registry().has_proto_methods {
            return false;
        }
        let cn = match target.view() {
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            ValueView::Package(name) if method != "new" => name.resolve(),
            ValueView::Mixin(inner, _) if method != "new" => match inner.view() {
                ValueView::Package(name) => name.resolve(),
                _ => return false,
            },
            _ => return false,
        };
        self.lookup_proto_method(&cn, method).is_some()
    }

    pub(crate) fn try_proto_method_body(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // A lazy Match is an instance of its cursor class, read on its tag:
        // `view()` would materialize it on every method call (#12917).
        let cn = match target.match_lazy_class_sym() {
            Some(class) => class.resolve(),
            None => match target.view() {
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            // A type-object invocant (`P.m(5)`, not `P.new.m(5)`): a
            // non-trivial `proto method` body must still run (raku:
            // `proto(5) / int(5)`), same as for an instance invocant. `new`
            // is excluded — it already has its own proto interception in
            // `dispatch_new`/`methods_object_dispatch_new.rs`, reached
            // before this generic method-call path, so widening the gate to
            // it here would risk double-running that constructor's proto
            // body instead of leaving it to the dedicated leg.
            ValueView::Package(name) if method != "new" => name.resolve(),
            // A mixed-in type object (`Class.^mixin(R)`, a deparser
            // specialised by a role) keeps its class's `proto method` body.
            ValueView::Mixin(inner, _) if method != "new" => match inner.view() {
                ValueView::Package(name) => name.resolve(),
                _ => return None,
            },
            _ => return None,
            },
        };
        let (owner, proto) = self.lookup_proto_method(&cn, method)?;
        // A `.wrap` on the proto's dispatcher runs before the proto body (#11701).
        if let Some(chain) = self.dispatcher_wrap_chain(&cn, method) {
            return Some(self.run_dispatcher_wrap_chain(&cn, method, args, target, &chain));
        }
        match self.proto_method_call(&cn, &owner, method, &proto) {
            ProtoMethodCall::RunsProto => {}
            ProtoMethodCall::Transparent => return None,
            ProtoMethodCall::NoCandidates => {
                return Some(Err(self.proto_without_candidates(target, &cn, method, args)));
            }
        }
        // env_dirty substrate (docs/captured-outer-cell-sharing.md §10): a multi
        // candidate dispatched through the proto body's `{*}` runs via the slow
        // `run_resolved_instance_method` path, which merges captured-outer caller
        // scalar writes (e.g. `multi method l(%t,*@l){ $r ~= '%'; ... }` mutating
        // a caller lexical `$r`) back into env but does NOT set `env_dirty` or
        // record a precise writeback. So the owning caller slot was refreshed only
        // by the call site's blanket pull — and the blanket pull does not fire
        // reliably here (the slow path does not flag `env_dirty`), so the caller
        // slot stayed stale in *default* builds too, not just under double-OFF.
        // Snapshot the writeback-safe env scalars before the proto dispatch and
        // record the names it changes into the retain-on-miss caller-var
        // writeback, drained at the proto call site (`apply_pending_rw_writeback`).
        // This is ungated: it is a precise subset of the blanket reconcile (so it
        // never changes a correct result) and it fixes the latent default-build
        // bug rather than merely the double-OFF measurement surface.
        let pre_env = ProtoPreEnv::capture(&self.env);
        let result =
            self.run_proto_method(target.clone(), &cn, &owner, method, args.to_vec(), proto);
        let changed: Vec<String> = if pre_env.unchanged(&self.env) {
            Vec::new()
        } else {
            self.env
                .iter()
                .filter(|(k, v)| {
                    // `self`/`$_` are the callee's invocant and topic, never a caller
                    // lexical to write back. The nested proto dispatch can leave the
                    // enclosing method's `self` slot holding a type object (a
                    // writeback-safe `Package`); recording it here would clobber the
                    // enclosing invocant on return — a plain method that merely
                    // delegates to an attribute's cross-module `proto method` would
                    // turn its own `self` into `Any` (HTTP::Message.field ->
                    // HTTP::Header.field). Exclude the invocant explicitly.
                    // Only a name that ALREADY existed as a writeback-safe scalar
                    // before the proto dispatch and whose value the dispatch
                    // changed is a genuine caller-lexical mutation to propagate.
                    // A name that is *new* to env (or was a non-scalar before) is
                    // internal leakage from the proto run — bareword type objects
                    // (`Any`/`POuter`), magic vars (`?FILE`), `__mutsu_*` keys, and
                    // even the caller's own instance var reset to a type object.
                    // Recording those clobbers the caller (`unwrap_or(true)` turned
                    // `$o` into `Any`). Require a real pre-existing scalar.
                    pre_env.get(**k).is_some_and(|p| p != *v) && {
                        let kn = k.resolve();
                        kn != "_"
                            && kn != "$_"
                            && kn != "self"
                            && !kn.starts_with("__mutsu_")
                            && Self::is_writeback_safe_scalar(v)
                    }
                })
                .map(|(k, _)| k.resolve())
                .collect()
        };
        for n in changed {
            self.record_caller_var_writeback(&n);
        }
        Some(result)
    }
}

/// The writeback-safe caller scalars as they were before a proto dispatch, so
/// the dispatch's changes to them can be told from internal leakage.
///
/// Capturing is O(1) when the overlay can be pinned ([`Env::pin_overlay`]):
/// the dispatch then either leaves the overlay untouched, proven by pointer
/// equality, so nothing is compared at all, or copies it on its first write
/// and the pinned tier is the "before" picture. Only an env that cannot be
/// pinned (a flat env over a capture fallback) pays for a snapshot.
enum ProtoPreEnv {
    Pinned(crate::env::OverlayPin),
    Snapshot(std::collections::HashMap<Symbol, Value>),
}

impl ProtoPreEnv {
    // Cost: O(1) pinned; O(e) for the snapshot fallback, e = env entries.
    fn capture(env: &crate::env::Env) -> Self {
        match env.pin_overlay() {
            Some(pin) => Self::Pinned(pin),
            None => Self::Snapshot(
                env.iter()
                    .filter(|(_, v)| Interpreter::is_writeback_safe_scalar(v))
                    .map(|(k, v)| (*k, v.clone()))
                    .collect(),
            ),
        }
    }

    // Cost: O(1).
    fn unchanged(&self, env: &crate::env::Env) -> bool {
        match self {
            Self::Pinned(pin) => env.overlay_unchanged_since(pin),
            Self::Snapshot(_) => false,
        }
    }

    /// The pre-dispatch value of `key`, only when it was a writeback-safe scalar.
    // Cost: O(1).
    fn get(&self, key: Symbol) -> Option<&Value> {
        match self {
            Self::Pinned(pin) => pin
                .get(key)
                .filter(|v| Interpreter::is_writeback_safe_scalar(v)),
            Self::Snapshot(map) => map.get(&key),
        }
    }
}
