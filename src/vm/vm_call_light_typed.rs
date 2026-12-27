use super::vm_return_check_frame::ReturningRoutine;
use super::*;
use crate::value::ValueMap;

impl Interpreter {
    /// Lightweight compiled function call that avoids the heavyweight frame
    /// management (push_call_frame/env clone, Sub value creation, block/routine
    /// push, callable_id lookup). Binds parameters directly to locals slots
    /// without touching the env HashMap, maximizing performance for hot loops.
    pub(super) fn call_compiled_function_light(
        &mut self,
        cf: &Arc<CompiledFunction>,
        args: &[Value],
        compiled_fns: &CompiledFns,
        func_name: &str,
        func_name_sym: Symbol,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        self.call_compiled_function_light_spec(
            cf,
            args,
            compiled_fns,
            (func_name, func_name_sym),
            None,
            site,
        )
    }

    /// [`Self::call_compiled_function_light`] with an optional out-of-band
    /// named-args spec (a `CallFuncNamed` site): the positions listed in the
    /// spec are named-arg VALUES (never boxed into Pairs), everything else is
    /// positional. In-band Pair args can coexist (e.g. a constant `:flag`);
    /// on a duplicate key the higher argument position wins, matching the
    /// all-in-band ordering.
    pub(super) fn call_compiled_function_light_spec(
        &mut self,
        cf: &Arc<CompiledFunction>,
        args: &[Value],
        compiled_fns: &CompiledFns,
        (func_name, func_name_sym): (&str, Symbol),
        named_spec: Option<&crate::opcode::NamedArgsSpec>,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        // ADR-0100: refuse the call while there is still stack left to raise
        // with, so deep recursion becomes a catchable exception instead of a
        // guard-page abort. Same boundary as this path's `Call` GC safepoint.
        crate::guard_native_stack!(
            self,
            self.call_compiled_function_light_spec(
                cf,
                args,
                compiled_fns,
                (func_name, func_name_sym),
                named_spec,
                site
            )
        );
        // GC safepoint (§9.2a `call`): the light-call boundary skips
        // push_call_frame, so it emits the call safepoint itself.
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::Call, 0);
        // RAII (`MarkContextGuard`,
        // `todo/deep/mark-context-flags-leak-across-live-call-boundary.md`):
        // isolate the "mark context" one-shot flag family (bind_context et
        // al.) so a caller's pending `:=` mark does not leak into this
        // callee's own vardecl/store opcodes -- restored on every exit path,
        // including a Rust panic unwind through the body loop below.
        let _mark_context_guard = crate::vm::vm_call_state_guard::MarkContextGuard::new(self);
        self.record_cf_deprecation(cf);
        // Eligibility (`is_light_call_eligible`) guarantees at least one named
        // param, which is exactly when the plan is precomputed. A hand-built
        // chunk without one takes the full named dispatch instead.
        // A plain `@x`/`%x` positional is bound as the container it is only
        // for an argument the light bind can take as it is
        // (`vm_light_aggregate_params`); any other call keeps the binder.
        // The same holds for a user-typed or coercing parameter
        // (`vm_call_light_nominal`); a call with out-of-band names asked
        // before it came here, while the names were still at hand.
        let plan = cf.named_call_plan.as_deref().filter(|plan| {
            super::vm_light_aggregate_params::named_light_aggregate_args_admitted(
                cf, args, named_spec,
            ) && (named_spec.is_some()
                || self.light_nominal_named_args_admitted(cf, plan, args, None))
        });
        let Some(plan) = plan else {
            let pkg_sym = self.current_package_sym();
            // call_compiled_function_named tracks the unit itself.
            return self.call_compiled_function_named(
                cf,
                args.to_vec(),
                compiled_fns,
                pkg_sym,
                func_name_sym,
                site,
            );
        };
        // The caller vouches that no dispatch has run the `where` clauses
        // (`is_light_call_eligible`): the prologue below runs them.
        let runs_wheres = super::vm_frame_needs::routine_frame_needs(cf)
            .any_of(crate::opcode::frame_needs::FrameNeeds::PARAM_WHERE);
        // The specializing tier's body, when the routine has one (ADR-23196
        // C3). A run it stopped continues in the frame below.
        let mut spec_resume = None;
        if !runs_wheres
            && let Some(done) = self.try_named_sub_spec(
                cf,
                (plan, args, named_spec),
                (compiled_fns, func_name_sym),
                &mut spec_resume,
            )
        {
            return done;
        }
        let saved_unit = self.enter_compilation_unit(cf);
        // Save caller locals and create callee locals
        // Open the callee's frame at its real size in one step: sizing it later
        // (an empty `push_frame` plus a `refill_slots`) cost a second
        // out-of-line `Vec::resize` per call. Nothing between here and the
        // parameter bind reads `self.locals`.
        let num_locals = cf.code.locals.len();
        let saved_locals_base = self.locals.push_frame(num_locals);
        // Isolate the caller's loop-body-local declaration scope (mirrors
        // vm_call_fast.rs / the positional-light path). Without this a callee's
        // body-local `my $x` — e.g. a recursive call from inside the caller's
        // `while` loop — registers in the caller's active loop-local scope and is
        // clobbered at the caller's loop exit. Restored on every exit path.
        let saved_loop_local_vars = self.topic_state.loop_local_vars.push_frame();
        let saved_loop_local_saved_env = self.topic_state.loop_local_saved_env.push_frame();
        // ADR-0023: isolate the caller's active-loop-param stack the same way.
        let saved_active_loop_param_names = self.topic_state.active_loop_param_names.push_frame();
        let saved_active_loop_rw_param_names =
            self.topic_state.active_loop_rw_param_names.push_frame();
        // Isolate the caller's block-scope `my`-declaration tracking (see the
        // matching comment in `call_compiled_function_positional_light`): a
        // callee's routine-level `my $x` must not register in the caller's active
        // `BlockScope` frame and be reverted at the caller's block exit.
        let saved_block_declared_vars = self.lexicals.block_declared_vars.push_frame();
        // `:=` / sigilless bind pairs are per-frame slot indices: a callee's
        // pairs must neither see the caller's nor outlive the call (they
        // accumulated once per call and made every later store scan them).
        let mut saved_local_bind_pairs = std::mem::take(&mut self.local_bind_pairs);

        // Scoped-overlay (docs/vm-dual-store.md Slice 6): install an empty
        // born-owned overlay over the caller. Param / alias / @_ env writes below
        // land in a fresh map and are discarded by dropping the overlay on return
        // (callee-local names) or merged overlay-only (captured-outer writes).
        //
        // Frame reuse (ADR-0004 J4d, mirrored from the positional-light path):
        // when the caller's live env is itself a scoped child whose overlay is
        // still the process-shared empty singleton, keep it in place — the
        // clone + scoped_child + drop round-trip is pure overhead. The shared
        // singleton doubles as a write detector: the body's first by-name write
        // un-shares it, and the unwind arm below replays the return merge in
        // place.
        // A routine whose frame skips its callers for a lexical (ADR-12529
        // phase 3) marks its own root. It reuses the caller's env only when
        // that is itself such an empty frame, which sees exactly the same
        // program scope past it -- unless it hides names of that scope
        // (`hide_unit_names_from_frame`), which needs a root of its own.
        let outer_is_unit = cf.code.links_frame_to_unit();
        // A body that touches `$/`, `$!` or `$_` reuses only a frame that
        // owns them, so they are never another frame's (`env::routine_owned`).
        let owns_state = cf.code.uses_routine_state || (cf.code.reads_topic && cf.code.is_routine);
        // A closure the body creates captures up to its frame root, so a body
        // with closures always gets a root of its own (#17497, ADR-20479).
        // A caller-frame reader (`CALLER::CALLER::`) in code this routine
        // calls counts this call as a frame (`push_light_call_caller_frame`).
        let pushed_caller_frame = self.push_light_call_caller_frame(saved_locals_base.base());
        let caller_env = if self.env().overlay_is_shared_empty()
            && !crate::vm::vm_light_closure_frame::light_body_needs_own_frame(cf)
            && (!outer_is_unit
                || (self.env().is_empty_unit_frame()
                    && cf.code.unit_hidden_lexicals.is_none()
                    && self.env().outer_is_foreign_unit()
                        == self.module.code_is_foreign_unit(&cf.code)))
            && (!owns_state || self.env().owns_routine_state())
        {
            None
        } else {
            let parent = self.env().clone();
            let mut frame = crate::env::Env::scoped_child(parent);
            if cf.code.is_routine {
                frame.mark_owns_routine_state();
            }
            Some(std::mem::replace(self.env_mut(), frame))
        };
        // A closure's `return` targets this routine (#17497).
        self.name_light_closure_frame(cf, func_name_sym);

        // Borrow-deref a possibly-VarRef-wrapped argument without cloning it.
        #[inline]
        fn deref_arg(arg: &Value) -> &Value {
            match arg.view() {
                ValueView::VarRef { value, .. } => value,
                _ => arg,
            }
        }
        // Find the last in-band argument pair whose key is `key` (with its
        // argument position, so a spec hit at a later position can win).
        #[inline]
        fn find_named_pos<'a>(args: &'a [Value], key: &str) -> Option<(usize, &'a Value)> {
            args.iter()
                .enumerate()
                .rev()
                .find_map(|(i, arg)| match deref_arg(arg).view() {
                    ValueView::Pair(k, v) if k.as_str() == key => Some((i, v)),
                    _ => None,
                })
        }
        // Named lookup over BOTH sources — in-band Pair args and the
        // out-of-band spec — with the higher argument position winning on a
        // duplicate key (Raku's last-one-wins, preserved across the split).
        // The spec compare is by `Symbol` when the caller has one interned
        // (the plan's main match key); alias keys compare by string.
        let find_named = |key_sym: Option<Symbol>, key: &str| -> Option<&Value> {
            let inband = find_named_pos(args, key);
            let spec_hit = named_spec.and_then(|s| {
                s.entries
                    .iter()
                    .rev()
                    .find(|e| match key_sym {
                        Some(sym) => e.sym == sym,
                        None => e.key == key,
                    })
                    .map(|e| (e.pos as usize, &args[e.pos as usize]))
            });
            match (inband, spec_hit) {
                (Some((ip, iv)), Some((sp, sv))) => Some(if sp > ip { sv } else { iv }),
                (Some((_, v)), None) | (None, Some((_, v))) => Some(v),
                (None, None) => None,
            }
        };
        // Whether argument position `pos` carries an out-of-band named value.
        let in_spec = |pos: usize| {
            named_spec.is_some_and(|s| s.entries.iter().any(|e| e.pos as usize == pos))
        };

        // Bind parameters to their precomputed locals slots; mirror into
        // the overlay env only when a name-based reader needs it (reflective
        // access anywhere / closure capture via needs_env_sync) or when the
        // value is `Nil` (the GetLocal handler treats a `Nil` slot as
        // possibly-undeclared and verifies via env.contains_key).
        // A deferred default runs as code of the callee's scope and reads the
        // parameters bound before it by name, so a plan with one mirrors
        // every parameter into the env, as the general binder binds them.
        let write_all_params = cf.code.mirrors_all_params()
            || (runs_wheres && cf.positional_prologue().named_call_where_reads)
            || plan
                .params
                .iter()
                .any(|pb| matches!(pb, crate::opcode::LightParamBind::Named(npb) if npb.deferred));
        let mut positional_idx = 0usize;
        let mut bind_err: Option<RuntimeError> = None;
        // Unsupplied named parameters whose defaults the prologue evaluates
        // (`NamedParamBind::deferred`), in parameter order.
        let mut deferred_defaults: Vec<usize> = Vec::new();
        'bind: for (i, pb) in plan.params.iter().enumerate() {
            // Bind this param's value into slot + (gated) env under its name.
            macro_rules! bind_value {
                ($slot:expr, $needs_env:expr, $v:expr) => {{
                    let v: Value = $v;
                    if let Some(slot) = $slot {
                        self.locals[slot] = v.clone();
                    }
                    if write_all_params || $needs_env || v.is_nil() {
                        match cf.param_name_syms.get(i) {
                            Some(sym) => {
                                self.env_mut().insert_sym(*sym, v);
                            }
                            None => {
                                self.env_mut().insert(cf.param_defs[i].name.clone(), v);
                            }
                        }
                    }
                }};
            }
            let npb = match pb {
                crate::opcode::LightParamBind::Named(npb) => npb,
                crate::opcode::LightParamBind::ArraySlurpy { slot, needs_env } => {
                    let pd = &cf.param_defs[i];
                    let surplus: Vec<Value> = (positional_idx..args.len())
                        .filter(|&pos| {
                            !in_spec(pos)
                                && !matches!(deref_arg(&args[pos]).view(), ValueView::Pair(..))
                                && !Self::is_callsite_line_marker(&args[pos])
                        })
                        .map(|pos| args[pos].clone())
                        .collect();
                    positional_idx = args.len();
                    let val = self.bind_array_slurpy(
                        &surplus,
                        pd.elems_exposed && site.static_args.bare_args.positional,
                    );
                    let sym = match cf.param_name_syms.get(i) {
                        Some(&sym) => sym,
                        None => Symbol::intern(&pd.name),
                    };
                    self.bind_light_aggregate_constraint(&pd.name, sym, &val);
                    bind_value!(*slot, *needs_env, val);
                    continue;
                }
                crate::opcode::LightParamBind::NamedSlurpy { slot, needs_env } => {
                    let pd = &cf.param_defs[i];
                    let val = super::vm_light_named_slurpy::light_named_slurpy_value(
                        plan,
                        args,
                        named_spec,
                        pd.elems_exposed,
                        site.static_args.bare_args.named,
                    );
                    let sym = match cf.param_name_syms.get(i) {
                        Some(&sym) => sym,
                        None => Symbol::intern(&pd.name),
                    };
                    self.bind_light_aggregate_constraint(&pd.name, sym, &val);
                    bind_value!(*slot, *needs_env, val);
                    continue;
                }
                crate::opcode::LightParamBind::Positional(ppb) => {
                    // Advance past named args — in-band Pairs and out-of-band
                    // spec positions — plus the synthetic callsite-line marker
                    // (a parenthesized Pair compiles to ValuePair and stays
                    // positional).
                    while positional_idx < args.len()
                        && (in_spec(positional_idx)
                            || matches!(
                                deref_arg(&args[positional_idx]).view(),
                                ValueView::Pair(..)
                            )
                            || Self::is_callsite_line_marker(&args[positional_idx]))
                    {
                        positional_idx += 1;
                    }
                    if positional_idx < args.len()
                        && i < 64
                        && cf.aggregate_positional_params & (1u64 << i) != 0
                    {
                        // A plain `@x`/`%x`, admitted above for this argument:
                        // the caller's container itself, de-itemized, as on
                        // the positional-light path.
                        let raw = &args[positional_idx];
                        positional_idx += 1;
                        let source = raw
                            .as_varref()
                            .filter(|(_, _, index)| index.is_none())
                            .map(|(name, _, _)| name);
                        let mut val = deref_arg(raw).clone().deitemize_for_sigil_bind();
                        let name = &cf.param_defs[i].name;
                        let sym = match cf.param_name_syms.get(i) {
                            Some(&sym) => sym,
                            None => Symbol::intern(name),
                        };
                        self.bind_light_aggregate_constraint(name, sym, &val);
                        val.name_attribute_container(source.map(|s| s.as_str()));
                        bind_value!(ppb.slot, ppb.needs_env, val);
                    } else if positional_idx < args.len() {
                        // Decont as the positional-light binder does: an
                        // `is rw` routine's result arrives as its
                        // `ContainerRef` cell (#22826).
                        let mut val =
                            crate::vm::vm_call_light::arg_binding_value(&args[positional_idx])
                                .into_owned();
                        positional_idx += 1;
                        // A `Proxy` argument (an `is rw` AT-KEY result) is read
                        // through, as the general binder does for a parameter
                        // that does not bind the caller's container (#22876).
                        if !cf.param_defs[i].binds_caller_container()
                            && let Some(proxy) = crate::vm::vm_call_helpers::bound_proxy(&val)
                        {
                            match self.auto_fetch_proxy(&proxy) {
                                Ok(fetched) => val = fetched,
                                Err(e) => {
                                    bind_err = Some(e);
                                    break 'bind;
                                }
                            }
                        }
                        // A native parameter takes the native value an object boxes.
                        if let Some(tc) = cf.param_defs[i].type_constraint.as_deref()
                            && let Some(held) = self.types.native_value_in_object(tc, &val)
                        {
                            val = held;
                        }
                        // The declared constraint, or the `Any` an untyped
                        // routine parameter or an `Any $x` requires (#10878).
                        let failed = match cf.param_defs[i].type_constraint.as_deref() {
                            // Checked before the frame was opened
                            // (`light_nominal_named_args_admitted`).
                            _ if matches!(
                                cf.param_fast_types.get(i),
                                Some(crate::opcode::FastParamCheck::Nominal { .. })
                            ) =>
                            {
                                None
                            }
                            Some(tc) if !self.light_type_check_by_name(&val, tc) => Some(tc),
                            // An untyped `&c` requires a `Callable`, as on the
                            // positional-light path.
                            _ if matches!(
                                cf.param_fast_types.get(i),
                                Some(crate::opcode::FastParamCheck::ImplicitCallable)
                            ) && !self.type_matches_value("Callable", &val) =>
                            {
                                Some("Callable")
                            }
                            _ if matches!(
                                cf.param_fast_types.get(i),
                                Some(crate::opcode::FastParamCheck::RequiresAny)
                            ) && !self.light_arg_is_any(&val) =>
                            {
                                Some("Any")
                            }
                            _ => None,
                        };
                        if let Some(tc) = failed {
                            // A sized native-int parameter only reaches this
                            // path since #9506; keep the general binder's error
                            // for it.
                            if tc != "int" && crate::runtime::native_types::is_native_int_type(tc) {
                                let pd = &cf.param_defs[i];
                                bind_err =
                                    Some(match crate::runtime::types::wrap_native_int_for_binding(
                                        self,
                                        tc,
                                        val.clone(),
                                    ) {
                                        // A type object: the binder's own "Cannot unbox" error.
                                        Err(e) => e,
                                        Ok(_) => self
                                            .typecheck_binding_parameter_failure(
                                                &crate::runtime::types::param_display_name(pd),
                                                tc,
                                                &val,
                                            )
                                            .with_parameter_object(pd, Some(&*self)),
                                    });
                                break 'bind;
                            }
                            // The general binder's run-time exception,
                            // promoted to the compile-time
                            // `X::TypeCheck::Argument` only for a call site
                            // whose argument types are all static (#10640).
                            let pd = &cf.param_defs[i];
                            let err = self.light_param_type_failure(pd, tc, &val, func_name);
                            bind_err = Some(self.enhance_binding_error_at_site(
                                err,
                                site,
                                cf.package_sym(),
                                func_name,
                                &cf.param_defs,
                                args,
                            ));
                            break 'bind;
                        }
                        // A native `int` param's shape check above already
                        // admitted only `Int`/`BigInt`/`Bool`; reuse the exact
                        // Bool-unbox/range-check/wrap the general binder
                        // applies (#8686 Phase 0). Can still fail on an
                        // out-of-range `BigInt`.
                        let val = if let Some(tc) = cf.param_defs[i].type_constraint.as_deref()
                            && crate::runtime::native_types::is_native_int_type(tc)
                        {
                            // Under the parameter's own spelling, so a sized
                            // type wraps to its width (#9506).
                            match crate::runtime::types::wrap_native_int_for_binding(self, tc, val)
                            {
                                Ok(v) => v,
                                Err(e) => {
                                    bind_err = Some(e);
                                    break 'bind;
                                }
                            }
                        } else {
                            val
                        };
                        // See the identical native-type env-metadata write in
                        // `vm_call_light.rs`'s positional-light bind loop for
                        // why this is needed for `int`/`str`/`num` specifically
                        // (`~~ int`-style introspection inside the body,
                        // `t/nativecall/native-value-smartmatch.t`) and why it
                        // is gated on `mentions_native_scalar_type_name` (the
                        // env deep-copy this write forces would otherwise
                        // erase most of the fast path's point for a body that
                        // never introspects the parameter).
                        if cf.code.mentions_native_scalar_type_name
                            && let Some(base) = cf.param_defs[i].type_constraint.as_deref()
                            && (matches!(base, "int" | "str" | "num")
                                || crate::runtime::native_types::is_native_int_type(base))
                        {
                            let name_sym = match cf.param_name_syms.get(i) {
                                Some(&sym) => sym,
                                None => Symbol::intern(&cf.param_defs[i].name),
                            };
                            self.bind_param_type_constraint_sym(
                                &cf.param_defs[i].name,
                                name_sym,
                                Some(base),
                            );
                        }
                        let val = self.bind_itemize_param(cf, i, val);
                        bind_value!(ppb.slot, ppb.needs_env, val);
                    } else if ppb.required {
                        let got = args
                            .iter()
                            .enumerate()
                            .filter(|(i, a)| {
                                !in_spec(*i)
                                    && !matches!(deref_arg(a).view(), ValueView::Pair(..))
                                    && !Self::is_callsite_line_marker(a)
                            })
                            .count();
                        let err = RuntimeError::new(format!(
                            "Too few positionals passed; expected {} argument{} but got {}",
                            plan.positional_count,
                            if plan.positional_count == 1 { "" } else { "s" },
                            got
                        ));
                        bind_err = Some(self.enhance_binding_error_at_site(
                            err,
                            site,
                            cf.package_sym(),
                            func_name,
                            &cf.param_defs,
                            args,
                        ));
                        break 'bind;
                    } else {
                        // Missing optional positional: shadow like the named
                        // case below, seeding the param's type object (Any/Mu
                        // for untyped) like the slow path does.
                        bind_value!(
                            ppb.slot,
                            true,
                            crate::runtime::types::missing_optional_param_value(&cf.param_defs[i])
                        );
                    }
                    continue;
                }
            };
            let mut found_val: Option<&Value> = find_named(Some(npb.match_key_sym), &npb.match_key);
            if found_val.is_none() {
                for key in &npb.alias_keys {
                    found_val = find_named(None, key);
                    if found_val.is_some() {
                        break;
                    }
                }
            }
            if found_val.is_none() {
                for key in &npb.outer_alias_keys {
                    found_val = find_named(None, key);
                    if found_val.is_some() {
                        break;
                    }
                }
            }
            // A default that reads an earlier parameter (`:$target = $n`)
            // stands in for a passed value: the same checks then apply.
            let from_earlier: Option<Value> = if found_val.is_none() {
                npb.fill_from_slot
                    .and_then(|slot| self.locals.get(slot).cloned())
            } else {
                None
            };
            let found_val = found_val.or(from_earlier.as_ref());
            let Some(v) = found_val else {
                if npb.required {
                    // Missing required named param => runtime X::AdHoc, unless
                    // the call has a positional too many: rakudo counts first.
                    // The values the call site's named spec covers are named.
                    let written: Vec<Value> = args
                        .iter()
                        .enumerate()
                        .filter(|(i, _)| !in_spec(*i))
                        .map(|(_, arg)| deref_arg(arg).clone())
                        .collect();
                    let err = crate::runtime::types::surplus_positional_error(
                        &cf.param_defs,
                        &written,
                        false,
                    )
                    .unwrap_or_else(|| {
                        RuntimeError::typed_msg(
                            "X::AdHoc",
                            crate::runtime::types::missing_required_named_message(
                                &cf.param_defs[i],
                                &cf.param_defs,
                            ),
                        )
                    });
                    bind_err = Some(self.enhance_binding_error_at_site(
                        err,
                        site,
                        cf.package_sym(),
                        func_name,
                        &cf.param_defs,
                        args,
                    ));
                    break 'bind;
                }
                // Missing optional named param: bind the param's type object
                // (Any/Mu for untyped, like the slow path) into the slot and
                // the overlay env so the param SHADOWS a same-named caller
                // lexical (the locals seed below reads through to the caller
                // otherwise).
                // A constant default (`:$flag = True`) is bound as is; a
                // rename's (`:tol(:$t) = 1e-15`) binds its leaf.
                if let Some(fill) = &npb.fill {
                    if npb.rename {
                        for (_, alias_slot, alias_sym, leaf_needs_env) in &npb.alias_binds {
                            if let Some(slot) = alias_slot {
                                self.locals[*slot] = fill.clone();
                            }
                            if alias_slot.is_none() || write_all_params || *leaf_needs_env {
                                self.env_mut().insert_sym(*alias_sym, fill.clone());
                            }
                        }
                    } else {
                        bind_value!(npb.slot, npb.needs_env, fill.clone());
                    }
                    continue;
                }
                // A default the prologue runs once the frame is up: the
                // parameter is seeded below like an unsupplied one meanwhile.
                if npb.deferred {
                    deferred_defaults.push(i);
                }
                let seed = crate::runtime::types::missing_optional_param_value(&cf.param_defs[i]);
                let pn = &cf.param_defs[i].name;
                if pn.starts_with(['@', '%']) {
                    // No type of an outer variable of the name holds for it.
                    let sym = match cf.param_name_syms.get(i) {
                        Some(&sym) => sym,
                        None => Symbol::intern(pn),
                    };
                    self.bind_light_aggregate_constraint(pn, sym, &seed);
                }
                // A `:color(:$colour)` alias chain also declares its inner
                // variable(s); when the param is unsupplied they must still be
                // in scope (undefined), else the body's `$colour` read throws.
                // A sigiled leaf (`:ssl(:tls(%tls-in))`) binds its sigil's
                // empty container instead of the outer type-object seed,
                // exactly like a plain `:%tls` (Cro::HTTP::Server.new).
                for (alias_name, alias_slot, alias_sym, _) in &npb.alias_binds {
                    let alias_seed = if alias_name.starts_with('%') {
                        Value::hash(ValueMap::default())
                    } else if alias_name.starts_with('@') {
                        Value::real_array(Vec::new())
                    } else {
                        seed.clone()
                    };
                    if let Some(slot) = alias_slot {
                        self.locals[*slot] = alias_seed.clone();
                    }
                    self.env_mut().insert_sym(*alias_sym, alias_seed);
                }
                // A rename's wrapper name (`color`) is no body variable.
                if !npb.rename {
                    bind_value!(npb.slot, true, seed);
                }
                continue;
            };
            // Extracted named values carry the same resolved VarRef as a
            // positional argument. This light plan excludes rw/raw bindings;
            // bind the supplied value rather than leaking its source cell.
            let v = crate::vm::vm_call_light::arg_binding_value(v)
                .into_owned()
                .into_deref();
            // An untyped named parameter is implicitly `Any` too (#10878).
            if matches!(
                cf.param_fast_types.get(i),
                Some(crate::opcode::FastParamCheck::RequiresAny)
            ) && !self.light_arg_is_any(&v)
            {
                let pd = &cf.param_defs[i];
                bind_err = Some(
                    self.typecheck_binding_parameter_failure(
                        &crate::runtime::types::param_display_name(pd),
                        "Any",
                        &v,
                    )
                    .with_parameter_object(pd, Some(&*self)),
                );
                break 'bind;
            }
            let v = match cf.param_defs[i].type_constraint.as_deref() {
                Some(tc) => self.types.native_value_in_object(tc, &v).unwrap_or(v),
                None => v,
            };
            // A fast-typed named parameter (`Bool :$flag`) checks what it was given.
            // A coercing one was given a value of the target type.
            if npb.typed
                && !npb.coerces
                && let Some(tc) = cf.param_defs[i].type_constraint.as_deref()
                && !self.light_type_check_by_name(&v, tc)
            {
                let pd = &cf.param_defs[i];
                let err = self.light_param_type_failure(pd, tc, &v, func_name);
                bind_err = Some(self.enhance_binding_error_at_site(
                    err,
                    site,
                    cf.package_sym(),
                    func_name,
                    &cf.param_defs,
                    args,
                ));
                break 'bind;
            }
            let v = self.bind_itemize_param(cf, i, v);
            // A sub_signature rename (`:color(:$colour)`) binds every inner
            // name to the value as well.
            // Each leaf follows `bind_value!`'s env rule: mirrored only when a
            // name-based reader exists (or the value is `Nil`, which `GetLocal`
            // verifies through the env), so the common case allocates no
            // overlay table for the call (#7573).
            for (_, alias_slot, alias_sym, leaf_needs_env) in &npb.alias_binds {
                if let Some(slot) = alias_slot {
                    self.locals[*slot] = v.clone();
                }
                if alias_slot.is_none() || write_all_params || *leaf_needs_env || v.is_nil() {
                    self.env_mut().insert_sym(*alias_sym, v.clone());
                }
            }
            // A rename's wrapper name (`color`) is no body variable: only the
            // leaves above are bound, as by the general binder
            // (`bind_named_rename_sub_signature`).
            if npb.rename {
                continue;
            }
            // A supplied `@`/`%` named param must also refresh the env entry: a
            // previous call of this sub may have left its UNSUPPLIED seed (the
            // "element"-tagged fresh container) there via the miss arm's forced
            // env write, and env-reading ops in the body (`.VAR` reflection,
            // the CallMethodMut by-name re-read) would see that stale container
            // while the slot holds the real argument.
            let pn = &cf.param_defs[i].name;
            let is_container_param = pn.starts_with('@') || pn.starts_with('%');
            let v = if is_container_param {
                // Admitted by `light_named_aggregates_admitted`: the caller's
                // container itself, de-itemized, as for a plain positional
                // `@x`/`%x` above.
                let v = v.deitemize_for_sigil_bind();
                let sym = match cf.param_name_syms.get(i) {
                    Some(&sym) => sym,
                    None => Symbol::intern(pn),
                };
                self.bind_light_aggregate_constraint(pn, sym, &v);
                v
            } else {
                v
            };
            // So does a supplied `:&x`, which the body calls by name.
            let refresh_env = is_container_param || pn.starts_with('&');
            bind_value!(npb.slot, npb.needs_env || refresh_env, v);
        }
        // Surplus positional args are an arity error, all-named signatures
        // included: `sub d(:$x) {}; d(1, 2)` dies in Rakudo ("Too many
        // positionals passed; expected 0 arguments but got 2").
        if bind_err.is_none() {
            let mut idx = positional_idx;
            while idx < args.len() {
                let is_named_or_marker = in_spec(idx)
                    || matches!(deref_arg(&args[idx]).view(), ValueView::Pair(..))
                    || Self::is_callsite_line_marker(&args[idx]);
                if !is_named_or_marker {
                    let got = args
                        .iter()
                        .enumerate()
                        .filter(|(i, a)| {
                            !in_spec(*i)
                                && !matches!(deref_arg(a).view(), ValueView::Pair(..))
                                && !Self::is_callsite_line_marker(a)
                        })
                        .count();
                    let err = RuntimeError::new(
                        crate::runtime::types::arity_message::too_many_positionals(
                            crate::runtime::types::arity_message::required_positionals(
                                &cf.param_defs,
                            ),
                            plan.positional_count,
                            got,
                        ),
                    );
                    bind_err = Some(self.enhance_binding_error_at_site(
                        err,
                        site,
                        cf.package_sym(),
                        func_name,
                        &cf.param_defs,
                        args,
                    ));
                    break;
                }
                idx += 1;
            }
        }
        // A named argument no parameter answers to is an error, as in the
        // general binder (a slurpy hash took it): `sub f(:$a) {}; f(:b(1))`
        // dies in Rakudo with "Unexpected named argument 'b' passed".
        if bind_err.is_none() && !plan.named_slurpy {
            let unknown = named_spec
                .into_iter()
                .flat_map(|s| s.entries.iter().map(|e| e.key.as_ref()))
                // The call site's own line marker travels out of band as well.
                .filter(|k| *k != crate::parser::TEST_CALLSITE_LINE_KEY)
                .chain(args.iter().filter_map(|a| match deref_arg(a).view() {
                    // The call site's own line marker is a Pair, not an argument.
                    ValueView::Pair(k, _) if !Self::is_callsite_line_marker(a) => Some(k.as_str()),
                    _ => None,
                }))
                .find(|k| !plan.takes_named(k))
                .map(str::to_string);
            if let Some(key) = unknown {
                let err = RuntimeError::new(format!("Unexpected named argument '{key}' passed"));
                bind_err = Some(self.enhance_binding_error_at_site(
                    err,
                    site,
                    cf.package_sym(),
                    func_name,
                    &cf.param_defs,
                    args,
                ));
            }
        }
        if let Some(e) = bind_err {
            // Unwind: restore the caller frame exactly as the success path does.
            match caller_env {
                Some(caller_env) => self.set_env(caller_env),
                None => {
                    if !self.env().overlay_is_shared_empty() {
                        self.env_mut().retain_overlay(|_, _| false);
                    }
                }
            }
            self.locals.pop_frame(saved_locals_base);
            self.topic_state
                .loop_local_vars
                .pop_frame(saved_loop_local_vars);
            self.topic_state
                .loop_local_saved_env
                .pop_frame(saved_loop_local_saved_env);
            self.topic_state
                .active_loop_param_names
                .pop_frame(saved_active_loop_param_names);
            self.topic_state
                .active_loop_rw_param_names
                .pop_frame(saved_active_loop_rw_param_names);
            self.lexicals
                .block_declared_vars
                .pop_frame(saved_block_declared_vars);
            self.local_bind_pairs = std::mem::take(&mut saved_local_bind_pairs);
            self.current_unit = saved_unit;
            self.pop_light_call_caller_frame(pushed_caller_frame);
            // The clause of an earlier parameter comes first: nothing of the
            // user's has run yet, so the general binder starts over.
            if runs_wheres {
                let pkg_sym = self.current_package_sym();
                return self.call_compiled_function_named(
                    cf,
                    Self::args_with_named_pairs(args, named_spec),
                    compiled_fns,
                    pkg_sym,
                    func_name_sym,
                    site,
                );
            }
            return Err(e);
        }
        // The binding is done: the call site's `static_arg_types` must not
        // reach a call the body makes through a route that publishes none.
        // A slot-only parameter that was not mirrored into `env` is not recorded
        // here: a reader of this frame by name is reached through
        // `push_caller_env`, which copies the live frame's slot-only locals,
        // parameters included, when the call is made (#15048).

        // Mark parameters as readonly (eligibility excludes `is rw/copy/raw`
        // traits, so every param is immutable).
        //
        // RAII (`ReadonlyFrameGuard`,
        // `news/2026-08/readonly-param-mark-panic-unwind-raii-guard.md`):
        // this fast path bypasses `push_call_frame`, so the readonly scope
        // opened here is invisible to `recover_call_frames_after_panic` -- a
        // plain `exit_readonly_frame` statement near this function's end
        // would be skipped by a Rust panic unwinding through the body loop
        // below, permanently leaving the parameter's bare name readonly. The
        // guard closes the scope on every exit path, including that unwind.
        let _readonly_guard = crate::vm::vm_call_state_guard::ReadonlyFrameGuard::new(self);
        // A routine gets a fresh, writable `$_` — clear any readonly mark leaked
        // from the caller's topic (see vm_call_light.rs for the full rationale);
        // the param loop below re-marks `_` for an explicit `$_` param.
        if cf.code.is_routine {
            self.lexicals.unmark_readonly_topic();
        }
        // Raku: a routine gets its own `$_` = `(Any)`, not the caller's topic.
        // The frame root answers it (see vm_call_light); only a local slot
        // standing for `$_` needs the value.
        if cf.code.reads_topic
            && cf.code.is_routine
            && !cf.param_defs.iter().any(|pd| pd.name == "_")
            && let Some(slot) = cf.code.locals.iter().position(|n| n == "_")
        {
            self.locals[slot] = Value::package(crate::symbol::wk::any());
        }
        for (i, pd) in cf.param_defs.iter().enumerate() {
            // A rename (`:color(:$colour)`) marks its leaf variables, never
            // the wrapper's name, as the general binder does.
            if let Some(crate::opcode::LightParamBind::Named(npb)) = plan.params.get(i)
                && npb.rename
            {
                for (_, _, alias_sym, _) in &npb.alias_binds {
                    self.lexicals.mark_readonly_sym(*alias_sym);
                }
                continue;
            }
            if crate::vm::vm_call_eligibility::light_named_copy_param(pd) {
                self.light_named_copy_unmark(cf, i);
                continue;
            }
            // A plain `@x`/`%x`, positional or `:@x!`, is the caller's
            // container: a whole `=` stores into it, as on the
            // positional-light path.
            if pd.name.starts_with(['@', '%']) {
                match cf.param_name_syms.get(i) {
                    Some(sym) => self.lexicals.unmark_readonly_sym(*sym),
                    None => self.lexicals.unmark_readonly(&pd.name),
                }
                continue;
            }
            if !pd.name.is_empty()
                && !pd.sigilless
                && !pd.name.starts_with('!')
                && !pd.name.starts_with('.')
            {
                // `param_name_syms` is `param_defs[i].name` pre-interned; fall
                // back to interning for a chunk that never precomputed it.
                let kind = self.compiled_param_readonly_kind(cf, i);
                match cf.param_name_syms.get(i) {
                    Some(sym) => self.lexicals.mark_readonly_sym_with(*sym, kind),
                    None => self.lexicals.mark_readonly_with(&pd.name, kind),
                }
            }
        }

        // Set @_ only if the function body uses it (has a @_ local).
        if plan.uses_arg_array {
            let plain_args: Vec<Value> = args
                .iter()
                .enumerate()
                .filter(|(i, a)| {
                    !in_spec(*i) && !matches!(deref_arg(a).view(), ValueView::Pair(..))
                })
                .map(|(_, a)| deref_arg(a).clone())
                .collect();
            self.env_mut()
                .insert("@_".to_string(), Value::real_array(plain_args));
        }

        // Seed the remaining (non-param) locals by reading through to the
        // caller env, matching the prior env().get() semantics. `locals_sym`
        // is `locals` pre-interned at finalize(), so the seed hashes a `u32`
        // per local instead of the name string. A slot already bound above is
        // non-Nil unless the bound value itself was Nil — in which case the
        // param was also mirrored into the overlay env (the `is_nil` gate), so
        // the read-through finds that same value and stays coherent.
        //
        // The parameters are bound, so a frame linked to the program scope
        // (ADR-12529) is marked before the seed: a local is never one of its
        // callers' variables, and the seed reads through the link (#12478).
        if outer_is_unit && caller_env.is_some() {
            self.link_frame_to_code_unit(&cf.code);
        }
        if cf.code.locals_sym.len() == num_locals {
            for (i, sym) in cf.code.locals_sym.iter().enumerate() {
                if self.locals[i].is_nil()
                    && !cf.code.is_fresh_local(i)
                    && !crate::vm::vm_call_state_seed::is_state_slot(&cf.code, i)
                    && let Some(val) = self.env().get_sym(*sym)
                {
                    self.locals[i] = val.clone();
                }
            }
        } else {
            for (i, local_name) in cf.code.locals.iter().enumerate() {
                if self.locals[i].is_nil()
                    && let Some(val) = self.env().get(local_name)
                {
                    self.locals[i] = val.clone();
                }
            }
        }

        let saved_stack_depth = self.stack.len();
        let let_mark = self.control.let_saves_len();
        // Frame-less path: roll back the line the body's ops advanced to manually.
        let saved_line = self.cur_source_line;
        // Run the body under the routine's declaring package (set after the
        // required-param early returns above). Restored after the env merge below.
        let saved_package = self.enter_routine_package(cf);

        // Lexical pragmas (`use fatal`, `use strict`, `use MONKEY-TYPING`,
        // `use newline`) are scoped to the compilation unit where they appear.
        // Save and restore around the body so callee's `use fatal` never leaks.
        let saved_pragmas = self.save_pragma_state();
        // #9521: initialise from the callee's OWN declaration-site pragma
        // state -- see `call_compiled_function_fast`'s identical comment.
        self.module.lexical_fatal_mode = cf.captured_fatal_mode;

        // Push a routine frame for the body's duration so `routine_stack`
        // consumers (`enclosing_routine_exists()`, `CALLER::`,
        // `caller_frame_package()`, backtraces) see this call -- mirroring
        // `call_compiled_function_fast`'s push/pop pairing (see that
        // function's doc comment). Without this, a sub taking this light
        // path ran "frameless": `enclosing_routine_exists()` wrongly answered
        // `false` inside its body, so e.g. `EVAL 'return 1'` escaped uncaught
        // instead of being caught by a `CATCH` around the `EVAL` (ADR-0037
        // Slice 1). All three `Symbol`s are pre-resolved rather than interned
        // here -- see the matching push in `vm_call_light.rs` for the cost
        // that made this worth threading.
        self.push_routine_with_visibility(
            cf.package_sym(),
            func_name_sym,
            self.current_source_line(),
            self.executing_source_file_sym(),
            cf.source_file_sym(),
            cf.is_hidden_from_backtrace,
            Arc::as_ptr(&cf.code) as usize,
            cf.code.outer_is_unit,
        );
        self.bind_lexsub_call_cells(Arc::as_ptr(&cf.code) as usize, func_name_sym, None);
        let routine_frame_index = self.routine_stack_len() - 1;

        // A routine body is its own topicalizer for a bare `when`/`default`: a
        // matching `when` sets the global `when_matched` flag, which must not
        // leak to an enclosing `given`/`with` body (see vm_call_light.rs for the
        // full rationale). Reset for the body; restore the caller's value below.
        let saved_when_matched = self.topic_state.when_matched();
        if cf.code.is_routine {
            self.topic_state.set_when_matched(false);
        }
        let light_steps = self.enter_light_steps(cf, func_name_sym);
        // Execute the function body.
        //
        // Panic-unwind safety (mirrors `call_compiled_function_positional_light`
        // in `vm_call_light.rs` -- see that function's matching comment for the
        // full rationale): this fast path bypasses `push_call_frame`, so none of
        // the caller-side state saved above (`self.locals`, `self.env`/
        // `caller_env`, the loop/block-scope save sets, `when_matched`, pragmas,
        // the current package/source line, and the routine-stack push above) is
        // registered on any rollback list `recover_call_frames_after_panic`
        // knows about. Catch a panic raised inside the body loop right here,
        // restore every piece of that state exactly as the normal completion
        // path below does, then resume the unwind. Zero cost on the
        // non-panicking path. See
        // `news/2026-08/light-call-state-leak-on-panic-unwind.md`.
        let entry_given_depth = self.topic_state.inline_given_scopes.len();
        let entry_call_depth = self.call_frames.len();
        // Set when the prologue failed: the call's error is a binding error.
        let mut failed_bind = false;
        let body_outcome = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            // ADR-19820 §5: a routine a parkable frame calls may join the chain
            // of parkable frames (`vm_task_park`); a resumed one continues where
            // it parked.
            let task_claim = self.claim_routine_frame(cf, saved_stack_depth, false);
            let task_frame = !matches!(task_claim, super::vm_task_park::TaskRootClaim::No);
            let resumed = matches!(task_claim, super::vm_task_park::TaskRootClaim::Resume(_));
            let (mut ip, is_task_root) =
                self.task_frame_start(&cf.code, task_claim, saved_stack_depth);
            let mut result = Ok(());
            // The deferred named defaults and the `where` clauses run in the
            // finished frame, before the body (a resumed frame restored their
            // values with its locals).
            if (runs_wheres || !deferred_defaults.is_empty())
                && !resumed
                && let Err(e) = self.run_light_named_prologue(
                    cf,
                    plan,
                    (args, named_spec),
                    (&deferred_defaults, runs_wheres),
                )
            {
                failed_bind = runs_wheres;
                result = Err(e);
                ip = cf.code.ops.len();
            }
            let spec_resumed = spec_resume.is_some();
            if spec_resumed {
                ip = super::vm_spec_run::apply_spec_resume(self, &cf.code, spec_resume.take());
            }
            let mut explicit_return: Option<Value> = None;
            let mut fail_bypass = false;
            let mut explicit_origin = crate::value::ReturnOrigin::Routine;
            let polls = crate::vm::vm_poll::DispatchPolls::enter(&cf.code);
            let frame_caller_code = self.current_code;
            while ip < cf.code.ops.len() {
                // JIT entry (ADR-0004 J2): same hook as vm_call_light.rs — at body
                // start, run the whole body natively when the chunk is hot and
                // Tier A-compilable; the native outcome threads through the same
                // match arms below.
                let step = if ip == 0
                    && !is_task_root
                    && !spec_resumed
                    && let Some(r) =
                        crate::vm::vm_jit::try_enter(self, &cf.code, compiled_fns, polls)
                {
                    ip = cf.code.ops.len();
                    r
                } else {
                    self.exec_one_ladder_polled(
                        &cf.code,
                        &mut ip,
                        compiled_fns,
                        polls,
                        entry_given_depth,
                    )
                };
                match step {
                    Ok(()) => {}
                    Err(e)
                        if e.return_value.is_some()
                            && !e.is_yield_signal()
                            && !cf.code.lets_succeed_through(&e) =>
                    {
                        // Non-local return: if the signal targets a specific
                        // callable, only catch it if this routine is the target
                        // (mirrors `call_compiled_function_named`'s decline
                        // check; see `vm_call_light.rs`'s twin for the full
                        // rationale, including why this lookup is deferred to
                        // only the rare targeted-signal case).
                        let catch_verdict = e.catch_return_passes_frame(routine_frame_index);
                        if catch_verdict == Some(true) {
                            loan_env!(self, restore_let_saves(let_mark));
                            result = Err(e);
                            break;
                        }
                        if catch_verdict.is_none()
                            && let Some(target_id) = e.return_target_callable_id()
                        {
                            let my_id = self.registration_clone_id(&cf.package, func_name);
                            if my_id != Some(target_id) {
                                loan_env!(self, restore_let_saves(let_mark));
                                result = Err(e);
                                break;
                            }
                        }
                        explicit_origin = e.return_origin();
                        let ret_val = e.return_value.unwrap();
                        explicit_return = Some(ret_val.clone());
                        self.stack.truncate(saved_stack_depth);
                        self.stack.push(ret_val.clone());
                        self.resolve_frame_let_saves(let_mark, &ret_val);
                        result = Ok(());
                        break;
                    }
                    Err(e) if e.is_fail() => {
                        if e.fail_passes_frame(self.registration_clone_id(&cf.package, func_name)) {
                            loan_env!(self, restore_let_saves(let_mark));
                            result = Err(e);
                            break;
                        }
                        fail_bypass = true;
                        let failure = self.fail_error_to_failure_value(&e);
                        loan_env!(self, restore_let_saves(let_mark));
                        self.stack.truncate(saved_stack_depth);
                        self.stack.push(failure);
                        result = Ok(());
                        break;
                    }
                    Err(mut e) => {
                        if is_task_root
                            && self.frame_parks(&mut e, &cf.code, &mut ip, saved_stack_depth)
                        {
                            self.park_routine_frame(cf, ip);
                        }
                        loan_env!(self, restore_let_saves(let_mark));
                        result = Err(e);
                        break;
                    }
                }
                if self.control.is_halted() {
                    break;
                }
            }
            self.current_code = frame_caller_code;
            if task_frame {
                self.async_state.leave_task_frame(&result);
            }
            (result, explicit_return, fail_bypass, explicit_origin)
        }));
        let (result, explicit_return, fail_bypass, explicit_origin) = match body_outcome {
            Ok(triple) => triple,
            Err(panic_payload) => {
                self.unwind_call_frames_to(entry_call_depth);
                // Restore every piece of caller-side state this function
                // manages outside RAII, mirroring the unconditional
                // restoration below (see this block's doc comment above),
                // before re-raising so `self` is coherent again by the time
                // an enclosing `catch_unwind` boundary resumes the caller.
                self.unwind_inline_given_scopes(entry_given_depth);
                self.pop_routine();
                self.pop_light_call_caller_frame(pushed_caller_frame);
                self.unwind_light_steps(light_steps);
                if cf.code.is_routine {
                    self.topic_state.set_when_matched(saved_when_matched);
                }
                self.restore_pragma_state(saved_pragmas);
                self.stack.truncate(saved_stack_depth.min(self.stack.len()));
                self.cur_source_line = saved_line;
                self.locals.pop_frame(saved_locals_base);
                self.topic_state
                    .loop_local_vars
                    .pop_frame(saved_loop_local_vars);
                self.topic_state
                    .loop_local_saved_env
                    .pop_frame(saved_loop_local_saved_env);
                self.topic_state
                    .active_loop_param_names
                    .pop_frame(saved_active_loop_param_names);
                self.topic_state
                    .active_loop_rw_param_names
                    .pop_frame(saved_active_loop_rw_param_names);
                self.lexicals
                    .block_declared_vars
                    .pop_frame(saved_block_declared_vars);
                self.local_bind_pairs = std::mem::take(&mut saved_local_bind_pairs);
                self.finish_light_env(cf, caller_env);
                self.leave_routine_package(saved_package);
                self.current_unit = saved_unit;
                std::panic::resume_unwind(panic_payload);
            }
        };

        let ret_val = if result.is_ok() {
            if self.stack.len() > saved_stack_depth {
                self.stack.pop().unwrap_or(Value::NIL)
            } else {
                Value::NIL
            }
        } else {
            Value::NIL
        };
        self.unwind_inline_given_scopes(entry_given_depth);

        // Pop the routine frame pushed above -- see its push site for the
        // rationale. Paired unconditionally with the push: every loop exit
        // above (explicit return / fail / error / natural fall-through)
        // reaches this point, there is no early `return` between push and
        // here.
        self.leave_light_steps(cf, light_steps);
        self.pop_routine();
        self.pop_light_call_caller_frame(pushed_caller_frame);

        // Restore the caller's `when_matched` — a bare `when` inside this
        // routine body must not leak its match state to an enclosing given/with.
        if cf.code.is_routine {
            self.topic_state.set_when_matched(saved_when_matched);
        }
        // Restore the caller's pragma state (fatal/strict/newline/monkey-typing).
        self.restore_pragma_state(saved_pragmas);

        // Natural fall-through completion (no explicit return / fail / error
        // break arm): resolve the body's own `let`/`temp` saves against the
        // value it produced, so a `sub f { temp $x = ... }` with no explicit
        // return does not leak the temporized value into the caller's scope and
        // a `sub f { let $x = ...; Nil }` restores it (#7646).
        if result.is_ok() && explicit_return.is_none() && !fail_bypass {
            self.resolve_frame_let_saves(let_mark, &ret_val);
        }

        self.stack.truncate(saved_stack_depth);

        self.cur_source_line = saved_line;
        // Restore locals
        self.locals.pop_frame(saved_locals_base);
        self.topic_state
            .loop_local_vars
            .pop_frame(saved_loop_local_vars);
        self.topic_state
            .loop_local_saved_env
            .pop_frame(saved_loop_local_saved_env);
        self.topic_state
            .active_loop_param_names
            .pop_frame(saved_active_loop_param_names);
        self.topic_state
            .active_loop_rw_param_names
            .pop_frame(saved_active_loop_rw_param_names);
        self.lexicals
            .block_declared_vars
            .pop_frame(saved_block_declared_vars);
        self.local_bind_pairs = std::mem::take(&mut saved_local_bind_pairs);

        // (Readonly scope closed by `_readonly_guard`'s `Drop`.)

        // Restore the caller env, dropping the callee's own bindings (nothing
        // is copied back, ADR-12529 §3 slice 41). Shared with the
        // panic-recovery arm above via `finish_light_env` so a Rust panic
        // mid-body cannot leave the caller's env pointed at the callee's own
        // overlay.
        let cached_return = self.light_cached_return_spec(cf, result.is_ok());
        self.finish_light_env(cf, caller_env);
        self.leave_routine_package(saved_package);

        self.current_unit = saved_unit;
        let finished = match &cached_return {
            Some(spec) => self.light_finish_cached_return(
                cf,
                spec,
                fail_bypass,
                (&explicit_return, explicit_origin),
                &ret_val,
            ),
            None => self.light_finish_return(
                cf,
                result.is_ok(),
                &explicit_return,
                &ret_val,
                fail_bypass,
                explicit_origin,
            ),
        };
        let definite_value = self.with_returning_frame(finished, || {
            ReturningRoutine::of_function(cf, func_name_sym)
        })?;
        match result {
            Ok(()) if fail_bypass => Ok(ret_val),
            Ok(()) => {
                if let Some(v) = definite_value {
                    Ok(v)
                } else if let Some(v) = explicit_return {
                    Ok(v)
                } else {
                    Ok(ret_val)
                }
            }
            Err(e) if failed_bind => Err(self.enhance_binding_error_at_site(
                e,
                site,
                cf.package_sym(),
                func_name,
                &cf.param_defs,
                &Self::args_with_named_pairs(args, named_spec),
            )),
            Err(e) => Err(e),
        }
    }
}
