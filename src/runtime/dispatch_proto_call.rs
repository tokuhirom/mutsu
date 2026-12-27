use super::*;
use crate::value::ValueView;

impl Interpreter {
    /// `{*}`: resolved from the callers (`resolve_onlystar`, #10746); a
    /// reachable proto body has its winning candidate run as a method call, so
    /// a `{*}` inside that candidate finds the candidate's own dispatcher.
    pub(crate) fn call_proto_dispatch(&mut self) -> Result<Value, RuntimeError> {
        let Some(frame) = self.resolve_onlystar()? else {
            return Ok(Value::NIL);
        };
        self.in_method_call(|interp| interp.dispatch_proto_frame(frame))
    }

    /// Run `frame`'s winning candidate; the caller has resolved the `{*}` to
    /// `frame` and opened the method call the candidate runs as.
    pub(crate) fn dispatch_proto_frame(
        &mut self,
        frame: ProtoDispatchFrame,
    ) -> Result<Value, RuntimeError> {
        if let Some(dispatcher) = &frame.dispatcher {
            return self.call_proto_frame_dispatcher(dispatcher, frame.args.clone());
        }
        let ProtoDispatchFrame {
            name: proto_name,
            args,
            method_ctx,
            bodyless,
            literal_native_args,
            ..
        } = frame;
        // `{*}` re-dispatches the proto call with that call's literal
        // arguments (ADR-21711 E1).
        let site = CallSite {
            literal_native_args,
            ..CallSite::none()
        };
        // `proto method` body: `{*}` redispatches to the matching multi *method*
        // candidate on the invocant.
        //
        // ADR-0019 E9c-2: resolves the winning candidate DIRECTLY within the
        // governing boundary (`resolve_method_within_boundary`) and invokes it
        // through the same resolved-method run path ordinary dispatch uses
        // (`run_resolved_instance_method`), instead of the former by-name
        // re-entry into `call_method_with_values` bracketed by the ambient
        // `proto_redispatch_boundary` field. No re-entry is left to guard
        // against, so the former one-shot `proto_method_skip` flag is gone too.
        if let Some(ctx) = method_ctx {
            if let Some(result) = self.run_behind_mixin_role_proto(
                &ctx.invocant,
                ctx.receiver_class,
                &proto_name,
                &args,
            ) {
                return result;
            }
            // ADR-0019 E9c-2 fix: Junction auto-threading. The pre-E9c-2
            // by-name re-entry into `call_method_with_values` incidentally
            // provided this — that function's own top-of-body Junction check
            // (`methods_call_dispatch.rs`) fired on the re-entry's `args`,
            // which for a slurpy `proto method f(|) {*}` are exactly the
            // outer call's original arguments (still containing an
            // unresolved Junction whenever the OUTER call reached here via a
            // fast/compiled path that itself never autothreaded). Direct
            // resolution has no such incidental checkpoint, so a Junction
            // argument reaching `{*}` — e.g. `self.contains-spec(any(@specs),
            // :$strict)` recursing through `Zef::Distribution`'s
            // `proto method contains-spec` — failed to resolve against any
            // concrete-typed multi candidate. Restored explicitly here,
            // mirroring `methods_call_dispatch.rs`'s own target/arg checks.
            if crate::runtime::methods_call_helpers::should_autothread_method(&proto_name)
                && (ctx.invocant.is_junction_value() || args.iter().any(Value::is_junction_value))
            {
                let proto_params: Option<Vec<crate::ast::ParamDef>> = match ctx.invocant.view() {
                    ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
                    ValueView::Package(name) => Some(name.resolve()),
                    _ => None,
                }
                .and_then(|cn| self.lookup_proto_method(&cn, &proto_name))
                .map(|(_, proto)| proto.param_defs.as_ref().clone());
                if let ValueView::Junction { kind, values } = ctx.invocant.view() {
                    let mut results = Vec::with_capacity(values.len());
                    for value in values.iter() {
                        results.push(self.call_method_with_values(
                            value.clone(),
                            &proto_name,
                            args.clone(),
                        )?);
                    }
                    return Ok(Value::junction(kind, results));
                }
                // The proto's own parameters decide: `proto method CALL-ME(Mu)
                // {*}` binds a Junction whole (`Kind`'s `Refine(any(..))`), so
                // `{*}` hands it on to the candidates unthreaded.
                let junction_indices: Vec<usize> = args
                    .iter()
                    .enumerate()
                    .filter(|(_, a)| a.is_junction_value())
                    .map(|(i, _)| i)
                    .collect();
                // A slurpy proto (`proto method f(|) {*}`) leaves the choice to
                // the candidates, as before: a Junction threads when none of
                // them takes it whole.
                let proto_threads: Vec<usize> = match &proto_params {
                    Some(pds) => junction_indices
                        .into_iter()
                        .filter(|idx| !Self::proto_param_takes_junction_whole(pds, *idx))
                        .collect(),
                    None => junction_indices,
                };
                if let Some((idx, kind, values)) = args.iter().enumerate().find_map(|(idx, arg)| {
                    if !proto_threads.contains(&idx) || !arg.is_junction_value() {
                        return None;
                    }
                    match arg.view() {
                        ValueView::Junction { kind, values } => Some((idx, kind, values.clone())),
                        _ => None,
                    }
                }) {
                    let mut results = Vec::with_capacity(values.len());
                    for value in values.iter() {
                        let mut threaded_args = args.clone();
                        threaded_args[idx] = value.clone();
                        results.push(self.call_method_with_values(
                            ctx.invocant.clone(),
                            &proto_name,
                            threaded_args,
                        )?);
                    }
                    return Ok(Value::junction(kind, results));
                }
            }
            // `{*}` rw-redispatch for a proto *method* (ledger §D): like the proto
            // *sub* path (`vm_call_proto_dispatch`), Rakudo redispatches with the
            // proto's CURRENT (body-mutated) parameter, and a candidate's `is rw`
            // param needs a writable argument. The proto method body runs compiled
            // (`compile_method_def_in_place`), so its `$x = ...` mutation lands in a
            // VM local slot; under the (B) env-write gate that write is not mirrored
            // to env, so the live value must be read from the currently-executing
            // proto-body frame's slot. Pass its `CompiledCode` (via `self.current_code`,
            // which is exactly that frame at the `{*}`/`__PROTO_DISPATCH__` point) so
            // `proto_rw_redispatch_args` reads slot-first. Gate OFF keeps `None`
            // (env mirrors the slot, byte-identical).
            //
            let receiver_class_name = ctx.receiver_class.as_str();
            let proto_body_code: Option<&CompiledCode> = if self.current_code != 0 && !bodyless {
                // SAFETY: `self.current_code` is the CompiledCode of the compiled
                // proto-method body synchronously executing this `{*}` dispatch.
                Some(unsafe { &*(self.current_code as *const CompiledCode) })
            } else {
                None
            };
            // The (owner_class, proto def) governing this redispatch. `owner`
            // is the class that actually declared this `proto method` body
            // (`lookup_proto_method`'s MRO walk stops at the nearest EXPLICIT
            // proto, whether that is the receiver's own class or an
            // ancestor's). It doubles as the candidate-set boundary below.
            let owner_and_proto = self.lookup_proto_method(receiver_class_name, &proto_name);
            let (args, rw_sources) = match owner_and_proto.as_ref().and_then(|(_, proto)| {
                self.proto_rw_redispatch_args(&proto.param_defs, &args, proto_body_code)
            }) {
                Some((rebuilt, sources)) => (rebuilt, Some(sources)),
                None => (args, None),
            };
            let Some((owner, _)) = owner_and_proto else {
                // No governing owner could be re-derived from the invocant (an
                // exotic non-Instance/non-Package view). Preserve the pre-E9c-2
                // fallback: an untruncated by-name redispatch.
                // `try_proto_method_body`'s Instance-only gate means this can
                // never actually re-intercept for such an invocant.
                if rw_sources.is_some() {
                    self.dispatch.set_pending_call_arg_sources(rw_sources);
                } else if ctx.call_arg_sources.is_some() {
                    self.dispatch.set_pending_call_arg_sources(ctx.call_arg_sources.clone());
                }
                return self.call_method_with_values(ctx.invocant, &proto_name, args);
            };
            // "Part B", shrunk to a tight scope immediately before the
            // resolved-method invocation (formerly it spanned the whole
            // by-name re-dispatch pipeline): restore the original call site's
            // argument sources so an `is rw` candidate can bind through.
            if rw_sources.is_some() {
                self.dispatch.set_pending_call_arg_sources(rw_sources);
            } else if ctx.call_arg_sources.is_some() {
                self.dispatch.set_pending_call_arg_sources(ctx.call_arg_sources.clone());
            }
            let boundary_owner = Some(Symbol::intern(&owner));
            let attributes = match ctx.invocant.view() {
                ValueView::Instance { attributes, .. } => attributes.as_map().clone(),
                _ => crate::value::AttrMap::new(),
            };
            let resolved = match self.resolve_proto_redispatch_cached(
                receiver_class_name,
                &proto_name,
                &args,
                &ctx.invocant,
                Symbol::intern(&owner),
            ) {
                Ok(resolved) => resolved,
                Err(e) => {
                    // No candidate runs to consume the call-site sources set
                    // above for it.
                    self.dispatch.set_pending_call_arg_sources(None);
                    return Err(e);
                }
            };
            // A `.wrap` on the dispatcher was entered where the proto body was
            // intercepted (`try_proto_method_body`), before this `{*}`; the
            // winning candidate must not enter that chain a second time
            // (#11701). The redispatch bypass is keyed by call depth, which the
            // proto body's frames have left, so re-key it to the depth the
            // candidate runs at.
            let saved_bypass = if self.types.registry().dispatcher_wrapped_methods.contains(&proto_name) {
                let key = (
                    proto_name.clone(),
                    self.call_frames.len(),
                    self.routine_stack_len(),
                );
                Some(self.dispatch.dispatcher_wrap_bypass.replace(key))
            } else {
                None
            };
            let outcome = match resolved {
                Some((resolved_owner, method_def)) => self
                    .run_resolved_instance_method(
                        receiver_class_name,
                        &attributes,
                        &proto_name,
                        args,
                        Some(ctx.invocant.clone()),
                        ctx.invocant,
                        resolved_owner,
                        &method_def,
                    )
                    .map(|(v, _)| v),
                None => self
                    .instance_method_not_found(
                        receiver_class_name,
                        &proto_name,
                        args,
                        ctx.invocant,
                        boundary_owner,
                    )
                    .map(|(v, _)| v),
            };
            if let Some(saved) = saved_bypass {
                self.dispatch.dispatcher_wrap_bypass = saved;
            }
            return outcome;
        }
        // `{*}` rw-redispatch, as the VM's `vm_dispatch_proto_frame` does it
        // before it falls back here: the candidate binds the proto's CURRENT
        // rw parameter (the caller's container, ADR-19693 D1), named by the
        // proto parameter, not the entry-time argument re-resolved by the
        // caller variable's name.
        let proto_body_code: Option<&CompiledCode> = (self.current_code != 0 && !bodyless).then(|| {
            // SAFETY: `self.current_code` is the CompiledCode of the proto body
            // synchronously executing this `{*}` dispatch.
            unsafe { &*(self.current_code as *const CompiledCode) }
        });
        // A `{*}`-only proto that bound no parameters (`bodyless`) has no
        // current rw parameter to rebuild from: the call site's own argument
        // sources, still pending, name the caller's variables (#22901).
        let (args, rw_sources) = match (!bodyless)
            .then(|| self.resolve_proto_function(&proto_name))
            .flatten()
            .and_then(|proto| self.proto_rw_redispatch_args(&proto.param_defs, &args, proto_body_code))
        {
            Some((rebuilt, sources)) => (rebuilt, Some(sources)),
            None => (args, None),
        };
        let had_rw_sources = rw_sources.is_some();
        if had_rw_sources {
            self.dispatch.set_pending_call_arg_sources(rw_sources);
        }
        let resolved = self.resolve_proto_candidate_with_types(&proto_name, &args, &site);
        if had_rw_sources && !matches!(resolved, Ok(Some(_))) {
            self.dispatch.set_pending_call_arg_sources(None);
        }
        let Some(def) = resolved? else {
            // No candidate takes a Junction argument whole: `{*}` threads it,
            // calling the routine again per eigenstate (the proto body bound
            // the Junction whole, through a `|capture` or a `Mu` parameter).
            if let Some((idx, kind, values, pair_key)) =
                args.iter().enumerate().find_map(|(idx, arg)| match arg.view() {
                    ValueView::Junction { kind, values } => Some((idx, kind, values.clone(), None)),
                    ValueView::Pair(key, val) => match val.view() {
                        ValueView::Junction { kind, values } => {
                            Some((idx, kind, values.clone(), Some(key.clone())))
                        }
                        _ => None,
                    },
                    _ => None,
                })
            {
                let mut results = Vec::with_capacity(values.len());
                for value in values.iter() {
                    let mut threaded_args = args.clone();
                    threaded_args[idx] = match &pair_key {
                        Some(key) => Value::pair(key.clone(), value.clone()),
                        None => value.clone(),
                    };
                    results.push(self.call_function(&proto_name, threaded_args)?);
                }
                return Ok(Value::junction(kind, results));
            }
            // A qualified call (`M::f("a")`) finds the package's candidates by
            // their full key, which the bare-name probe does not read.
            if !self.has_multi_candidates(&proto_name)
                && self
                    .collect_multi_candidate_signatures(&proto_name, args.len())
                    .is_empty()
            {
                return Err(self.multi_no_candidates_error(&proto_name, &args));
            }
            return Err(self.multi_no_match_error(&proto_name, &args));
        };
        let args = match self.try_call_proto_winner_compiled(&proto_name, &def, args, had_rw_sources)
        {
            Ok(result) => return result,
            Err(args) => args,
        };
        // Set up multi dispatch stack so nextsame/nextwith can walk through
        // remaining candidates when called inside a proto-dispatched multi sub.
        // Get candidates in dispatch order (same sorting as resolve_function_with_types)
        // and take all candidates after the first (current) match.
        let remaining = self.resolve_remaining_proto_candidates(&proto_name, &args, &def, &site);
        let pushed_dispatch = !remaining.is_empty();
        if pushed_dispatch {
            // Already winner-excluded by `resolve_remaining_proto_candidates`,
            // so the chain needs no fingerprint filter of its own (#8727).
            let remaining = super::MultiRemaining::from_vec(remaining, None);
            let rw_params =
                super::builtins_dispatch_next::rw_scalar_positional_params(&def.param_defs);
            let dispatch_token = self.dispatch.next_dispatch_token();
            self.dispatch.multi_dispatch_stack.push((
                proto_name.clone(),
                remaining,
                args.clone(),
                rw_params,
                dispatch_token,
            ));
        }
        self.dispatch.push_samewith_context(&proto_name, None, None);
        // The compiled entry replaces the run_block(&def.body) body run that
        // lived here (ADR-0019 C6d-3): it enforces empty_sig, binds parameters
        // (including the rw writeback), pushes the routine frame, and performs
        // the caller-env writeback merge. An explicit `return` comes back
        // already unwrapped by finalize_return_with_spec, so a surviving
        // Err-with-return_value is a non-local return targeting an outer
        // callable and must propagate.
        let result = self.call_routine_def(&def, args);
        if had_rw_sources {
            self.dispatch.set_pending_call_arg_sources(None);
        }
        self.dispatch.pop_samewith_context();
        if pushed_dispatch {
            self.dispatch.multi_dispatch_stack.pop();
        }
        result
    }

    /// Collect remaining multi candidates after the current one, in dispatch order.
    /// Uses the same candidate sorting as resolve_function_with_types to ensure
    /// nextsame/nextwith walk candidates in the correct order.
    fn resolve_remaining_proto_candidates(
        &mut self,
        name: &str,
        args: &[Value],
        current_def: &FunctionDef,
        site: &CallSite,
    ) -> Vec<Arc<FunctionDef>> {
        let arity = args.iter().filter(|v| !v.is_string_pair_value()).count();
        let base_keys = self.fn_keys_for_base(name);
        // A qualified proto (`our proto kind` reached as `KO::kind`, the name an
        // importer of the `is export` proto calls) keeps its candidates under
        // its own package, `KO::kind/<arity>…`: search that package for the
        // last segment, not every bare-name package for the whole spelling,
        // which matched nothing and left `callsame` without a dispatcher
        // (#22901).
        let (search_pkgs, name) =
            match crate::qualified::split_qualified(crate::symbol::Symbol::intern(name)) {
                Some((pkg, short)) => (vec![pkg.as_str().to_string()], short.as_str()),
                None => (self.bare_name_packages(), name),
            };
        let typed_prefixes: Vec<String> = search_pkgs
            .iter()
            .map(|pkg| format!("{}::{}/{}:", pkg, name, arity))
            .collect();
        let generic_keys: Vec<String> = search_pkgs
            .iter()
            .map(|pkg| format!("{}::{}/{}", pkg, name, arity))
            .collect();
        let m_prefixes: Vec<String> = generic_keys.iter().map(|k| format!("{}__m", k)).collect();
        // Collect all candidates (typed + generic) like resolve_function_with_types.
        // Every key either pattern can match shares `name`'s base name, so the
        // walk runs over the base-name index (`fn_keys_for_base`) rather than
        // the whole functions map (#17553).
        let mut candidates: Vec<(String, Arc<FunctionDef>)> = Vec::new();
        let registry = self.types.routines();
        for key in base_keys.iter() {
            let Some(def) = registry.functions.get(key) else {
                continue;
            };
            let ks = key.as_str();
            let hit = typed_prefixes.iter().any(|p| ks.starts_with(p.as_str()))
                || generic_keys.iter().any(|g| ks == g.as_str())
                || m_prefixes.iter().any(|m| ks.starts_with(m.as_str()));
            if hit {
                candidates.push((key.resolve(), def.clone()));
            }
        }
        drop(registry);
        self.sort_deferral_chain(&mut candidates);
        // Walk sorted candidates: find all matching ones, skip duplicates,
        // and return everything after the current candidate.
        // Read fingerprints through the defs' memoized caches: a plan-derived
        // def carries its original body's fingerprint even once `legacy_body`
        // is dropped (ADR-0019 C6e-3); recomputing from the fields here would
        // diverge from that and break the "skip up to current" scan.
        let current_fp = current_def.body_fingerprint();
        let mut seen_fps = std::collections::HashSet::new();
        let mut found_current = false;
        let mut remaining = Vec::new();
        let family: Vec<_> = candidates.iter().map(|(_, cand)| Arc::clone(cand)).collect();
        for cand in &family {
            let fp = cand.body_fingerprint();
            if !seen_fps.insert(fp) {
                continue; // duplicate
            }
            if self.out_of_chain(cand, &family, args).unwrap_or(false) {
                continue;
            }
            // A probe of the candidates `nextsame` may reach later: rakudo runs
            // their `where` only when the chain gets there, so one that dies
            // here does not fail the call that already has its winner.
            if !self
                .args_match_multi_candidate_in_scope(args, cand, site)
                .unwrap_or(false)
            {
                continue; // doesn't match
            }
            if !found_current {
                if fp == current_fp {
                    found_current = true;
                }
                continue;
            }
            remaining.push(cand.clone());
        }
        remaining
    }

    pub(crate) fn resolve_proto_candidate_with_types(
        &mut self,
        name: &str,
        arg_values: &[Value],
        site: &CallSite,
    ) -> Resolved {
        if crate::qualified::is_qualified_str(name) {
            return self.resolve_qualified_proto_winner_memoized(name, arg_values, site);
        }
        self.resolve_proto_winner_memoized(name, arg_values, site)
    }

    /// [`Self::resolve_function_with_types`] for a proto family, remembered
    /// per argument types while the functions map and the protos stay exactly
    /// as they were: a call through a trivial proto re-ranked every candidate
    /// on each call (#15786). A family whose winner depends on argument
    /// VALUES (`where`, subsets) and arguments that cannot be keyed by type
    /// resolve fresh, as do errors; a compunit-scoped family is keyed by the
    /// units that decide it.
    // Cost: O(a) on a hit, a = arguments (the type keys); a resolution on a miss.
    fn resolve_proto_winner_memoized(
        &mut self,
        name: &str,
        arg_values: &[Value],
        site: &CallSite,
    ) -> Resolved {
        let name_sym = Symbol::intern(name);
        let Some(arg_keys) = self.multi_arg_type_keys_with_named_at(arg_values, site) else {
            return self.resolve_function_with_types_at(name, arg_values, site);
        };
        let pkg_sym = self.current_package_sym();
        if !self.func_multi_dispatch_type_cacheable(pkg_sym, name_sym, name) {
            return self.resolve_function_with_types_keyed(name, arg_values, Some(&arg_keys), site);
        }
        // A compunit-scoped family's winner depends on the executing unit
        // (#11004): the units that decide it join the key, as they do the
        // candidate memo's (`resolve_all_multi_candidates_cached_sym`).
        let units = self.module.operator_has_import_scope_sym(name_sym).then(|| {
            (
                self.current_unit,
                self.executing_unit_sym(),
                self.module.operator_import_gen,
            )
        });
        let generation = (
            self.caches.fn_resolve_gen,
            self.types.routines().proto_generation(),
        );
        if self.caches.proto_winner_memo_gen != generation {
            self.caches.proto_winner_memo.clear();
            self.caches.proto_winner_memo_gen = generation;
        }
        let key = (
            name_sym,
            pkg_sym,
            self.routine_stack()
                .last()
                .and_then(|frame| frame.lexical_package),
            units,
            arg_keys,
        );
        if let Some(hit) = self.caches.proto_winner_memo.get(&key) {
            return Ok(Some(hit.clone()));
        }
        let resolved = self.resolve_function_with_types_keyed(name, arg_values, Some(&key.4), site)?;
        // A resolution that itself registered something is not remembered.
        if let Some(def) = &resolved
            && (self.caches.fn_resolve_gen, self.types.routines().proto_generation()) == generation
        {
            self.caches.proto_winner_memo.insert(key, def.clone());
        }
        Ok(resolved)
    }

    /// The `X::Multi::NoMatch` a call that reached a routine's candidate set
    /// without matching any of it raises:
    ///
    /// ```text
    /// Cannot resolve caller infix:<cross>(List:D, List:D); none of these signatures matches:
    ///     (Q $a, Q $b)
    /// ```
    ///
    /// `name` is the routine as the call named it (`"infix:<cross>"`) and is
    /// what the candidate lines are collected under.
    pub(crate) fn multi_no_match_error(&mut self, name: &str, args: &[Value]) -> RuntimeError {
        // Rakudo binds the call against the family's proto before any
        // candidate: arguments its arity refuses die with that binding error
        // (#20269).
        if let Some(refusal) = self.named_proto_arity_refusal(name, args) {
            return refusal;
        }
        let candidates = self.collect_multi_candidates(name);
        let sig_lines: Vec<String> = candidates.iter().map(|(line, _)| line.clone()).collect();
        let call_profile = if crate::runtime::call_value_profile::signatures_have_where(&sig_lines) {
            let name = crate::qualified::last_segment(Symbol::intern(name)).as_str();
            format!("{name}({})", self.call_values_profile(args))
        } else {
            multi_call_profile(name, args)
        };
        let sig_list = if sig_lines.is_empty() {
            String::new()
        } else {
            format!(":\n{}", sig_lines.join("\n"))
        };
        let message = match self.verdict_of_read_only_arguments(&candidates, args) {
            Some(verdict) => format!("Cannot resolve caller {call_profile}; {verdict}"),
            None => format!(
                "Cannot resolve caller {call_profile}; none of these signatures matches{sig_list}"
            ),
        };
        Self::multi_no_match_exception(name, message)
    }

    /// What rakudo says of a call that one of `candidates` would take if its
    /// arguments were containers, as `is rw` asks: which ones, and which refuse
    /// it for another reason. `None` when there is no such candidate.
    // Cost: O(c) without an `is rw` parameter, c = candidates; else the match of
    // each candidate that has one.
    fn verdict_of_read_only_arguments(
        &mut self,
        candidates: &[(String, std::sync::Arc<crate::ast::FunctionDef>)],
        args: &[Value],
    ) -> Option<String> {
        let mut read_only = Vec::new();
        let mut others = Vec::new();
        for (line, def) in candidates {
            let writes = |param: &crate::ast::ParamDef| param.traits.iter().any(|t| t == "rw");
            let takes = def.param_defs.iter().any(writes) && {
                let mut params = def.param_defs.to_vec();
                for param in &mut params {
                    param.traits.retain(|t| t != "rw");
                }
                self.args_match_param_types(args, &params).unwrap_or(false)
            };
            if takes { &mut read_only } else { &mut others }.push(line.as_str());
        }
        if read_only.is_empty() {
            return None;
        }
        let mut verdict = format!(
            "the following candidates\nmatch the type but require mutable arguments:\n{}",
            read_only.join("\n")
        );
        if !others.is_empty() {
            others.sort_unstable();
            verdict.push_str("\n\nThe following do not match for other reasons:\n");
            verdict.push_str(&others.join("\n"));
        }
        Some(verdict)
    }

    /// The `X::Multi::NoMatch` of a call that passes the core multi sub `name` a
    /// named argument none of its candidates takes: `uc("a", :x)`.
    // Cost: O(a), a = arguments; with a named one, also a table lookup and the
    // message.
    pub(crate) fn core_named_refusal(name: &str, args: &[Value]) -> Option<RuntimeError> {
        let keys = || {
            args.iter().filter_map(|arg| match arg.view() {
                ValueView::Pair(key, _) => Some(key.as_str()),
                _ => None,
            })
        };
        keys().next()?;
        let Some(signatures) = crate::builtins::rakudo_protos::refused_named(name, keys()) else {
            return Self::core_operator_named_refusal(name, args, keys());
        };
        // The proto refuses the number of positionals before any candidate does.
        let positionals = args.len() - keys().count();
        if !crate::builtins::rakudo_protos::proto_arity(name)?.takes(positionals) {
            return None;
        }
        let message = format!(
            "Cannot resolve caller {}; none of these signatures matches:\n    {}",
            multi_call_profile(name, args),
            signatures.join("\n    ")
        );
        Some(Self::multi_no_match_exception(name, message))
    }

    /// [`Self::core_named_refusal`] for an operator called by its name:
    /// `prefix:<->(1, :x)`.
    // Cost: O(n) for a name that is no operator's, n = |name|; else a lookup
    // in the candidate table and the message.
    fn core_operator_named_refusal<'k>(
        name: &str,
        args: &[Value],
        mut keys: impl Iterator<Item = &'k str>,
    ) -> Option<RuntimeError> {
        // `infix:<!%%>` calls the operator it negates.
        let negated = name
            .strip_prefix("infix:<!")
            .map(|operator| format!("infix:<{operator}"));
        let name = negated.as_deref().unwrap_or(name);
        let is_operator = ["infix:<", "prefix:<", "postfix:<"]
            .iter()
            .any(|category| name.starts_with(category));
        if !is_operator {
            return None;
        }
        let signatures: Vec<&str> = crate::builtins::rakudo_candidates::core_sub_candidates(name)
            .iter()
            .map(|candidate| candidate.signature)
            .collect();
        let refused = !signatures.is_empty()
            && keys.any(|key| {
                !signatures
                    .iter()
                    .any(|signature| crate::builtins::rakudo_protos::takes_named(signature, key))
            });
        refused.then(|| Self::core_sub_no_match(name, args))
    }

    /// The `X::Multi::NoMatch` a call to a `proto` that has no candidates at
    /// all raises (mutsu#10531):
    ///
    /// ```text
    /// Cannot resolve caller foo(Int:D); Routine does not have any candidates.  Is only the proto defined?
    /// ```
    ///
    /// (Two spaces before "Is", as rakudo prints it.)
    pub(crate) fn multi_no_candidates_error(&self, name: &str, args: &[Value]) -> RuntimeError {
        let message = format!(
            "Cannot resolve caller {}; Routine does not have any candidates.  Is only the proto defined?",
            multi_call_profile(name, args)
        );
        Self::multi_no_match_exception(name, message)
    }

    /// Whether `name` is a user `{*}`-only `proto` with no candidate
    /// registered under it, i.e. a call to it can only end in
    /// [`Self::multi_no_candidates_error`]. A proto with a body of its own
    /// answers the call itself.
    // Cost: O(k), k = registered routines sharing `name`'s base name.
    pub(crate) fn is_candidate_less_proto(&mut self, name: &str) -> bool {
        self.resolve_proto_function(name)
            .is_some_and(|def| super::dispatch_proto_rewrite::is_only_star_block(&def.body))
            && !self.has_multi_candidates(name)
    }

    pub(crate) fn multi_no_match_exception(name: &str, message: String) -> RuntimeError {
        let mut err = RuntimeError::new(format!("No matching candidates for proto sub: {}", name));
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("message".to_string(), Value::str(message));
        err.exception = Some(Box::new(Value::make_instance(
            crate::sym!("X::Multi::NoMatch"),
            attrs,
        )));
        err
    }


    /// Collect formatted signature lines from multi dispatch candidates.
    pub(crate) fn collect_multi_candidate_signatures(
        &self,
        name: &str,
        _arity: usize,
    ) -> Vec<String> {
        self.collect_multi_candidates(name)
            .into_iter()
            .map(|(line, _)| line)
            .collect()
    }

    /// The candidates of the multi `name`, each with its signature line.
    // Cost: O(r + c * p), r = registered routines, c = candidates, p = their
    // parameters.
    fn collect_multi_candidates(
        &self,
        name: &str,
    ) -> Vec<(String, std::sync::Arc<crate::ast::FunctionDef>)> {
        let mut sig_lines = Vec::new();
        // Multi candidates are stored with keys like:
        //   GLOBAL::name/arity:Type
        //   Package::name/arity:Type
        //   GLOBAL::name/arity__mN
        // We need to match all of them.
        let local_prefix = format!("{}::{}/", self.current_package(), name);
        let global_prefix = format!("GLOBAL::{}/", name);
        let bare_prefix = format!("{}/", name);
        let mut seen_sigs = std::collections::HashSet::new();
        let registry = self.types.routines();
        let mut candidates: Vec<_> = registry
            .functions
            .iter_materialized()
            .filter(|(key, _)| {
                let ks = key.resolve();
                ks.starts_with(&local_prefix)
                    || ks.starts_with(&global_prefix)
                    || ks.starts_with(&bare_prefix)
            })
            .collect();
        // A compunit-scoped family the caller cannot see is not one of "these
        // signatures" (#11081, `runtime/unit_multi_scope.rs`).
        if self.module.operator_has_import_scope(name) {
            let name_sym = Symbol::intern(name);
            candidates.retain(|(_, def)| self.operator_candidate_visible(name_sym, def));
        }
        candidates.sort_by_key(|(_, def)| def.decl_order);
        let candidates: Vec<_> = candidates.into_iter().map(|(_, def)| def.clone()).collect();
        // Rendering looks subsets up in the same registry.
        drop(registry);
        for def in candidates {
            let signature = Self::build_signature_string(
                &def.param_defs,
                def.return_type.as_deref(),
                Some(self),
            );
            let sig_str = format!("    {signature}");
            // One candidate can stand under several keys; two of one signature
            // are both listed.
            if seen_sigs.insert((def.decl_order, sig_str.clone())) {
                sig_lines.push((sig_str, def));
            }
        }
        sig_lines
    }
}

/// `name(Type:D, ...)`: the call as an `X::Multi::NoMatch` message spells it.
/// A routine is named without its package (`f` for `M::f`), as rakudo does.
pub(crate) fn multi_call_profile(name: &str, args: &[Value]) -> String {
    let name = crate::qualified::last_segment(Symbol::intern(name)).as_str();
    // Rakudo lists the positional arguments first.
    let is_named = |arg: &&Value| matches!(arg.view(), ValueView::Pair(..));
    let arg_types: Vec<String> = args
        .iter()
        .filter(|arg| !is_named(arg))
        .chain(args.iter().filter(is_named))
        .map(|a| {
            let arg = match a.view() {
                ValueView::VarRef { value, .. } => value,
                _ => a,
            };
            arg.with_deref(|arg| match arg.view() {
                // A `Bool` named argument reads as its colonpair (`:k`, `:!k`).
                ValueView::Pair(key, value) if matches!(value.view(), ValueView::Bool(_)) => {
                    format!(":{}{}", if value.truthy() { "" } else { "!" }, key)
                }
                ValueView::Pair(key, value) => {
                    // A list literal is a `List` here as in the positional arm below.
                    let type_name = match value.view() {
                        ValueView::Array(_, kind) if !kind.is_real_array() => {
                            "List".to_string()
                        }
                        _ => crate::runtime::utils::message_container_name(value)
                            .unwrap_or_else(|| crate::value::what_type_name(value)),
                    };
                    format!(":{}({})", key, type_name)
                }
                _ => {
                    // `Nil` is a type object too (`match(Str:D: Nil:U)`).
                    let smiley = if matches!(
                        arg.view(),
                        ValueView::Package(_) | ValueView::ParametricRole { .. } | ValueView::Nil
                    ) {
                        ":U"
                    } else {
                        ":D"
                    };
                    let type_name = match arg.view() {
                        ValueView::Array(_, kind) if !kind.is_real_array() => {
                            "List".to_string()
                        }
                        _ => crate::runtime::utils::message_container_name(arg)
                            .unwrap_or_else(|| crate::value::what_type_name(arg)),
                    };
                    format!("{}{}", type_name, smiley)
                }
            })
        })
        .collect();
    format!("{}({})", name, arg_types.join(", "))
}
