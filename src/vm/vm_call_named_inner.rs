use super::*;

impl Interpreter {
    pub(super) fn call_compiled_function_named_inner(
        &mut self,
        cf: &Arc<CompiledFunction>,
        mut args: Vec<Value>,
        compiled_fns: &CompiledFns,
        (fn_package_sym, fn_name_sym): (Symbol, Symbol),
        activation: Option<super::vm_call_named::HeldRoutine<'_>>,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        // ADR-0100: refuse the call while there is still stack left to raise
        // with, so deep recursion becomes a catchable exception instead of a
        // guard-page abort. Same boundary as this path's `Call` GC safepoint.
        crate::guard_native_stack!(
            self,
            self.call_compiled_function_named_inner(
                cf,
                args,
                compiled_fns,
                (fn_package_sym, fn_name_sym),
                activation,
                site,
            )
        );
        // Slice 6.3 step 2: signal env_dirty *precisely* (like
        // call_compiled_function_fast) instead of relying on a blanket post-call
        // mark at the call site. Save the caller's incoming dirtiness; the body's
        // own nested-call dirtiness is about the callee env (subsumed by the merge
        // below), so it is reset before the body and recomputed from what the
        // merge actually wrote back to the caller env.
        // Slice F: the rw-writeback list is drained by the call-site op right
        // after each dispatch returns, so it must hold *only* this call's
        // sources on return. Clear any leftover from a sibling whose call site
        // did not drain (a non-rw path), so it can never be written into the
        // wrong slot. Nested calls in the body self-drain via their own call opcode
        // ops, leaving the list empty before this frame records its own sources.
        self.coherence.pending_rw_writeback_sources.clear();
        // RAII (`MarkContextGuard`,
        // `todo/deep/mark-context-flags-leak-across-live-call-boundary.md`):
        // isolate the "mark context" one-shot flag family (bind_context et
        // al.) so a caller's pending `:=` mark does not leak into this
        // callee's own vardecl/store opcodes -- restored on every exit path,
        // including a Rust panic unwind through the body loop below.
        let _mark_context_guard = crate::vm::vm_call_state_guard::MarkContextGuard::new(self);
        let arg_sources: Option<&[Option<String>]> = match &site.arg_sources {
            Some(sources) => sources.as_ref().map(|sources| sources.as_slice()),
            None => self.dispatch.pending_call_arg_sources().map(Vec::as_slice),
        };
        self.seat_captured_arguments(&cf.param_defs, &mut args, arg_sources);
        let (args, callsite_line) = self.sanitize_call_args_owned(args);
        if callsite_line.is_some() {
            loan_env!(self, set_pending_callsite_line(callsite_line));
        }
        // The package and routine name arrive already interned (#7766 unit 2):
        // every caller holds the symbol, either as a callsite string constant's
        // `CompiledCode::const_sym` entry, as a `FunctionDef`'s own `package` /
        // `name`, or as the atomic `current_package_sym` mirror. Interning them
        // here instead cost a thread-local string-keyed hash lookup per call —
        // twice, since both are pushed on three frames below (the
        // `callframe().code` Sub, the routine frame, the state scope).
        //
        // `as_str` is the reverse direction: an indexed read out of the
        // per-thread resolve cache, with no hashing, for the handful of places
        // in this function that still want the text.
        //
        // A qualified call (`P::tick(1)`) hands over the calling package with
        // the whole spelling; the routine belongs to its own package, which is
        // what its frame, its `state` and a non-local `return` are keyed by.
        let fn_package_sym = if crate::qualified::is_qualified(fn_name_sym)
            && !cf.package.is_empty()
            && !cf.package_is_routine_scoped()
        {
            cf.package_sym()
        } else {
            fn_package_sym
        };
        let fn_package = fn_package_sym.as_str();
        let fn_name = fn_name_sym.as_str();
        // Record deprecation for cached compiled functions
        self.record_cf_deprecation(cf);
        // An END phaser registered inside this call closes over this frame's
        // lexicals; the frame dies on return, so its final values have to be
        // frozen into the phaser's capture before the env is restored. Recorded
        // here so the return path can tell "registered during this call" from
        // "registered earlier" with one integer compare.
        let end_phaser_mark_before = self.control.end_phaser_capture_mark();
        // Inject callsite line BEFORE push_call_frame so the parent env
        // contains the updated ?LINE. This avoids triggering Arc::make_mut
        // deep clone after the env Arc is shared with the call frame.
        loan_env!(self, inject_pending_callsite_line());
        self.push_call_frame();
        let saved_stack_depth = self.call_frames.last().unwrap().saved_stack_depth;
        // A routine gets a fresh, writable `$_` — clear any readonly mark leaked
        // from the caller's topic (see vm_call_light.rs for the full rationale);
        // param binding below re-marks `_` for an explicit `$_` parameter.
        let caller_topic_readonly = self.lexicals.is_readonly("_");
        if cf.code.is_routine {
            self.lexicals.unmark_readonly_topic();
        }
        let return_spec = cf.return_type.clone();

        loan_env!(self, push_caller_env_in_call_frame(cf.code.uses_callframe));

        // The frame's code object for callframe().code / &?ROUTINE, recorded
        // lazily: the `Sub` (and the flatten of the caller env its full
        // lexical view needs) is built only when something reads it, which
        // almost no call does. The env handle is an `Arc` bump of the caller's
        // env as it is right now; later caller writes copy-on-write away from
        // it, so a read sees exactly the snapshot the eager `clone_env()` took.
        // See `crate::runtime::CodeFrame`.
        self.push_lazy_block(crate::runtime::LazyRoutineCode::new(
            fn_package_sym,
            fn_name_sym,
            Arc::clone(cf),
            self.env().clone(),
        ));

        // Scoped-overlay (docs/vm-dual-store.md Slice 6): install an empty
        // born-owned overlay over the caller now that sub_val / push_caller_env
        // captured the flat caller. Callee setup/body env writes land in the
        // overlay; on return the merge iterates it overlay-only into the restored
        // caller env. frame.saved_env holds the flat caller for restoration.
        {
            let parent = self.env().clone();
            self.set_env(crate::env::Env::scoped_child(parent));
            // A frame that skips its callers for a lexical (ADR-12529 phase 3).
            // The binder below still resolves each argument's source variable
            // in the caller's scope, so it runs with links suppressed.
            if let Some(capture) = activation.and_then(|held| held.capture) {
                // A code object of its declaring activation: that capture is
                // the frame's lexical outer, answering ahead of the per-routine
                // stores (`Env::frame_capture_holds`).
                self.env_mut().set_capture_fallback(capture.capture_view());
                self.env_mut().link_static_outer_to_unit(true, true, None);
            } else if cf.code.links_frame_to_unit() {
                self.link_frame_to_code_unit(&cf.code);
            }
            // A routine owns its `$/`: a match-state lookup that misses the
            // frame does not reach the caller's (ADR-12529, `env::routine_owned`).
            if cf.code.is_routine {
                self.env_mut().mark_owns_routine_state();
            }
        }

        // Always push a routine frame so that &?ROUTINE works inside anonymous
        // subs too. Use "<anon>" as a sentinel name when fn_name is empty.
        let routine_push_name = if fn_name.is_empty() {
            crate::symbol::wk::anon_routine()
        } else {
            fn_name_sym
        };
        // The frame of a nested sub is one of the package that declares it, as
        // on the light calls: its variables are kept under that package
        // (`LexSubOwner`), and a caller can pass another one. Any other routine
        // keeps the package it is called by, which the lookup of a block's
        // variables goes by (`active_unit_lexical_entry`).
        let frame_package = if cf.code.declared_in_routine && !cf.package.is_empty() {
            cf.package_sym()
        } else {
            fn_package_sym
        };
        self.push_routine_with_visibility(
            frame_package,
            routine_push_name,
            self.current_source_line(),
            self.executing_source_file_sym(),
            cf.source_file_sym(),
            cf.is_hidden_from_backtrace,
            Arc::as_ptr(&cf.code) as usize,
            cf.code.outer_is_unit,
        );
        self.bind_lexsub_call_cells(Arc::as_ptr(&cf.code) as usize, routine_push_name, None);
        let routine_frame_index = self.routine_stack_len() - 1;
        let mut callable_id: Option<u64> = None;
        if !fn_name.is_empty() {
            // Memoized per (package, name) symbol pair: the key is fixed for
            // the routine, and the `format!` + intern of its ~40-byte string
            // used to run on every named call (#7573).
            let callable_key = crate::runtime::runtime_var_meta::called_routine_id_key(
                fn_package_sym,
                fn_name_sym,
            );
            // A routine called as a code object runs as the registration the
            // object was made in, by whatever name it is called.
            let held_id = activation.and_then(|held| held.callable_id);
            let resolved_callable_id = match held_id {
                Some(id) => id,
                None => self.frame_callable_id(cf, callable_key),
            };
            callable_id = (resolved_callable_id != 0).then_some(resolved_callable_id as u64);
            // Only bound when non-zero; readers handle the missing case.
            if resolved_callable_id != 0 {
                self.env_mut().set_callable_id(resolved_callable_id);
                self.bind_top_invocation();
            }
        }
        let is_test_assertion = if fn_name.is_empty() {
            false
        } else {
            loan_env!(self, routine_is_test_assertion_by_name(fn_name, &args))
        };
        let pushed_assertion = self.push_test_assertion_context(is_test_assertion);

        if cf.empty_sig && !args.is_empty() {
            self.pop_routine();
            self.io.pop_test_assertion_context(pushed_assertion);
            self.pop_caller_env();
            self.stack.truncate(saved_stack_depth);
            let frame = self.pop_call_frame();
            // Drop the scoped overlay, restoring the caller env.
            self.set_env(frame.saved_env);
            return Err(self.enhance_binding_error_at_site(
                Interpreter::reject_args_for_empty_sig(&args),
                site,
                cf.package_sym(),
                fn_name,
                &cf.param_defs,
                &args,
            ));
        }

        // Set current_package to the function's defining package so that default
        // value expressions can resolve package-scoped functions (e.g. &double)
        // AND package-scoped variables (`our $x`, a `package { my $x }` lexical)
        // are resolvable from inside the sub on every call. Callers pass the
        // *caller's* package as `fn_package`, which is wrong for a by-name call
        // into another package (`P::inc()` from `GLOBAL`); the authoritative
        // declaring package lives on the CompiledFunction. Only the first OTF
        // compile previously set it correctly (via `def.package`), so a 2nd+
        // call read/wrote package vars under `GLOBAL` and silently lost them.
        // Skip a mangled state-scope package (`Pkg::&sub/arity`, used for nested
        // subs) and fall back to the passed name in that case.
        // Carried as a `(name, symbol)` pair so the package switch below does
        // not re-intern it: `CompiledFunction::package_sym` is interned once per
        // routine, and `fn_package_sym` once per call above (#7736).
        let (def_package, def_package_sym): (&str, Symbol) =
            if let Some(scope) = self.composition_scope_of(cf, fn_package_sym) {
                (scope.as_str(), scope)
            } else if !cf.package.is_empty() && !cf.package_is_routine_scoped() {
                (cf.package.as_str(), cf.package_sym())
            } else {
                (fn_package, fn_package_sym)
            };
        // RAII (`CurrentPackageGuard`, `todo/deep/panic-unwind-leaks-side-channel-call-state.md`):
        // restores `current_package` on drop -- including on a Rust panic
        // unwind through the body loop below, or through an early `return`
        // on a param-binding error -- rather than the manual
        // `self.set_current_package(saved)` calls this replaced, which a
        // panic unwind would skip entirely.
        // The guard takes the package as a `Symbol` (#8686 Phase 1): the
        // `def_package.to_string()` this passed was a per-call allocation of a
        // string the symbol already resolves to, and the guard skips both the
        // switch and its restore while the callee's package is the one already
        // current — the shape of every same-package sibling call.
        // From GLOBAL into GLOBAL there is nothing to enter; from a module's
        // package (a block passed to its routine called this one) there is.
        let pkg_guard = (!crate::qualified::is_global_package(def_package_sym)
            || !crate::qualified::is_global_package(self.current_package_sym()))
        .then(|| self.enter_package_guarded_sym(def_package_sym));
        // A class-body `my` static is the whole scope of its name for the class's
        // routines, a class-scoped `sub` included: a same-named lexical of the
        // calling frame (visible only because the env is flattened) must not
        // shadow it. Methods get the same injection on entry; it runs before
        // the parameters are bound, so a parameter of that name still wins.
        // The displaced bindings are put back before the call's env merge below,
        // so the static is not written over the caller's same-named lexical.
        let mut shadowed_by_statics: Vec<(Symbol, Option<Value>)> = Vec::new();
        if pkg_guard.is_some() && self.lexicals.class_has_package_lexicals(def_package) {
            let (routine, block) = (&cf.code.routine_scoped_free, &cf.code.body_block_free);
            // Nor does the class's variable stand for one of a block in its body.
            let mut nearer = std::borrow::Cow::Borrowed(routine.as_slice());
            if !block.is_empty() {
                nearer.to_mut().extend_from_slice(block);
            }
            if !cf.code.eval_routine_scoped_names.is_empty() {
                nearer.to_mut().extend(cf.code.evalled_outer_names());
            }
            self.inject_class_body_statics_saving_except(
                def_package,
                &mut shadowed_by_statics,
                &nearer,
            );
            // Code that looks names up when it runs (in a regex, an `EVAL`)
            // finds the block's.
            for &name in block {
                if let Some(cell) = self.body_block_cell(&cf.code, name) {
                    shadowed_by_statics.push((name, self.env().overlay_get_sym(name).cloned()));
                    self.env_mut().insert_sym(name, cell);
                }
            }
        }
        if pkg_guard.is_some() {
            self.show_package_variables(&cf.code, &mut shadowed_by_statics);
        }
        // When the function has where constraints and there is a &name Sub in
        // env (which carries closure env), merge the Sub's captured variables
        // into the current env so where-constraint expressions can access them.
        if !fn_name.is_empty() && cf.param_defs.iter().any(|pd| pd.where_constraint.is_some()) {
            let ampname = format!("&{}", fn_name);
            if let Some(ValueView::Sub(sub_data)) =
                self.env().get(&ampname).cloned().as_ref().map(Value::view)
            {
                for (k, v) in &sub_data.env {
                    // Skip internal variables, parameters, and sigiled variables
                    // that belong to the calling scope. Only merge simple lexical
                    // variables that the where constraint might reference.
                    if !k.starts_with("__mutsu_")
                        && !k.starts_with("?")
                        && !k.starts_with("!")
                        && *k != crate::sym!("_")
                        && *k != crate::sym!("@_")
                        && *k != crate::sym!("%_")
                    {
                        self.env_mut().insert_sym(*k, v.clone());
                    }
                }
            }
        }
        // Skip bind_function_args_values for 0-arg functions with no params,
        // avoiding the @_ env insert that triggers Arc::make_mut deep clone.
        self.request_call_capture(cf.code.uses_capture, None);
        let rw_bindings = if args.is_empty() && cf.param_defs.is_empty() && cf.params.is_empty() {
            vec![]
        } else {
            self.preset_function_invocant(&cf.param_defs, &cf.params, &args);
            let bound = crate::env::with_static_links_suppressed(|| {
                loan_env!(
                    self,
                    // `cf.param_name_syms` is `cf.param_defs[i].name` interned at
                    // registration time, so the binder names each parameter
                    // without re-hashing it per call (#7766).
                    bind_function_args_values_with_syms(
                        &cf.param_defs,
                        &cf.params,
                        &args,
                        crate::runtime::types::CalleeArgsUsage {
                            reads: Some((cf.code.reads_args_array, cf.code.reads_args_hash)),
                            is_block: false,
                            caller_topic_readonly,
                            skip_constraint_recheck: site.skip_constraint_recheck,
                            arg_sources: site.arg_sources_for_bind(),
                            bare_args: site.static_args.bare_args,
                        },
                        &cf.param_name_syms,
                        &[]
                    )
                )
            });
            match bound {
                Ok(bindings) => bindings,
                Err(e) => {
                    // `pkg_guard` restores `current_package` when dropped by
                    // this early return -- see its construction above.
                    self.pop_routine();
                    self.io.pop_test_assertion_context(pushed_assertion);
                    self.pop_caller_env();
                    self.stack.truncate(saved_stack_depth);
                    let frame = self.pop_call_frame();
                    *self.env_mut() = frame.saved_env;
                    // What the message shows of a routine without a written
                    // signature: its placeholders.
                    let of_placeholders = (cf.param_defs.is_empty() && !cf.params.is_empty())
                        .then(|| crate::ast::placeholder_params(&cf.params, false));
                    return Err(self.enhance_binding_error_at_site(
                        e,
                        site,
                        cf.package_sym(),
                        fn_name,
                        of_placeholders.as_deref().unwrap_or(&cf.param_defs),
                        &args,
                    ));
                }
            }
        };
        self.arm_rw_param_rebinds(&cf.code, &rw_bindings);
        // The binder resolved the parameter types in this frame's scope: keep
        // that resolution for the light path's later calls (ADR-22584 §2.4).
        self.warm_light_nominal_params(cf);
        self.finish_call_capture(&args);
        // The binding is done: the call site's `static_arg_types` must not
        // reach a call the body makes through a route that publishes none.
        self.prepare_definite_return_slot(return_spec.as_deref());

        // Raku: $! is scoped per routine — fresh Nil on entry.
        // Only insert if $! isn't already Nil, to avoid triggering
        // Arc::make_mut deep clone on the CoW env. A routine's frame root owns
        // its `$!` and `$_` (`env::routine_owned`): a lookup that misses the
        // frame answers `Nil` and `Any` there, so it needs neither reset.
        if !fn_name.is_empty() && !cf.code.is_routine {
            let needs_reset = self
                .env()
                .get_sym(crate::symbol::wk::error_var())
                .is_some_and(|v| !v.is_nil());
            if needs_reset {
                self.env_mut()
                    .insert_sym(crate::symbol::wk::error_var(), Value::NIL);
            }
        }

        self.locals.refill_slots(cf.code.locals.len());
        self.record_bound_sigilless_verdicts(&cf.code, &cf.param_defs);
        // `locals_sym` is the pre-interned twin of `locals` (empty only for a
        // hand-built chunk that never ran `compute_locals_sym`); reading the
        // seed values through it saves one string intern per local per call.
        let seeded_by_name = cf.code.locals_sym.len() != cf.code.locals.len();
        if !seeded_by_name {
            for (i, local_sym) in cf.code.locals_sym.iter().enumerate() {
                if cf.code.is_fresh_local(i)
                    || crate::vm::vm_call_state_seed::is_state_slot(&cf.code, i)
                {
                    continue;
                }
                if let Some(val) = self.env().get_sym(*local_sym) {
                    self.locals[i] = val.clone();
                }
            }
        } else {
            for (i, local_name) in cf.code.locals.iter().enumerate() {
                if let Some(val) = self.env().get(local_name) {
                    self.locals[i] = val.clone();
                }
            }
        }
        // A method run as a function (`my method`/`sub` with a leading implicit
        // `self`) has its invocant in the frame's record, not in an env key.
        let adopted = self.adopt_function_invocant(&cf.param_defs, &cf.params, &args);
        if let Some(invocant) = adopted
            && let Some(&slot) = cf.code.local_slots_of(crate::symbol::wk::self_()).first()
        {
            self.locals[slot as usize] = invocant;
        }
        // #8452: a plain `sub` nested directly in a method body may bind an
        // attributive parameter (`sub s($!t) { ... }`) — Raku's rule is
        // lexical, so it closes over the same `self` the enclosing method's
        // attribute cell belongs to. Mirror it in, exactly like a method's own
        // attributive parameter (`mirror_attributive_params_to_cell`, called
        // from `call_compiled_method`): a no-op when `self` is unavailable, and
        // for every `sub` NOT nested in a method the parser already rejects any
        // such parameter at parse time (`reject_attr_params_in_sub`).
        self.mirror_attributive_params_to_cell(&cf.code, &cf.param_defs);
        // A named sub's `state` scope is its REGISTRATION clone id (refreshed
        // on every RegisterSub execution): a nested named sub re-registers per
        // enclosing call, and raku re-initializes its `state` per clone, while
        // a top-level sub registers once so its state persists. Setting the
        // ambient scope here also makes the body's StateVarInit/Guard and the
        // cached-closure dispatch path (which resolves the same registration
        // id) agree on ONE key shape — the cold path used raw keys before,
        // which diverged exactly for nested subs (Cro::ConnectionConditional).
        // RAII (`StateScopeGuard`, `todo/deep/panic-unwind-leaks-side-channel-call-state.md`):
        // restores `state_scope_id` on drop, including on a Rust panic
        // unwind through the body loop below.
        // A `multi` candidate is one clone, whatever registered it.
        let state_scope = match cf.code.single_clone {
            0 => callable_id,
            clone => Some(clone),
        };
        let state_scope_guard = state_scope
            .map(|id| crate::vm::vm_call_state_guard::StateScopeGuard::new(self, Some(id.into())));
        // Load persisted state variable values (and seed a not yet
        // initialized one by name, which the seed above skipped).
        self.load_routine_state_locals(&cf.code, seeded_by_name);

        let let_mark = self.control.let_saves_len();
        // A routine body is its own topicalizer for a bare `when`/`default`: a
        // matching `when` sets the global `when_matched` flag, which must not
        // leak to an enclosing `given`/`with` body (see vm_call_light.rs for the
        // full rationale). Reset for the body; restore the caller's value below.
        // RAII (`WhenMatchedGuard`, `todo/deep/panic-unwind-leaks-side-channel-call-state.md`):
        // restores `when_matched` on drop, including on a Rust panic unwind
        // through the body loop below.
        let when_matched_guard = cf
            .code
            .is_routine
            .then(|| crate::vm::vm_call_state_guard::WhenMatchedGuard::new(self, false));
        // Body-internal env_dirty (from nested calls) concerns the callee env,
        // which the return merge reconciles; reset so the post-merge value
        // reflects only what was actually written back to the caller.
        // ADR-19820 §5: a routine a parkable frame calls may join the chain
        // of parkable frames (`vm_task_park`); a resumed one continues where
        // it parked.
        let given_base = self.topic_state.inline_given_scopes.len();
        let task_claim = self.claim_routine_frame(cf, saved_stack_depth, true);
        let task_frame = !matches!(task_claim, super::vm_task_park::TaskRootClaim::No);
        let (mut ip, is_task_root) = self.task_frame_start(&cf.code, task_claim, saved_stack_depth);
        let mut result = Ok(());
        let mut explicit_return: Option<Value> = None;
        let mut explicit_origin = crate::value::ReturnOrigin::Routine;
        let mut fail_bypass = false;
        let polls = crate::vm::vm_poll::DispatchPolls::enter(&cf.code);
        let frame_caller_code = self.current_code;
        while ip < cf.code.ops.len() {
            // JIT entry (ADR-0004 J2): same hook as vm_call_light.rs — at body
            // start, run the whole body natively when the chunk is hot and
            // Tier A-compilable; the native outcome threads through the same
            // match arms below.
            let step = if ip == 0
                && !is_task_root
                && let Some(r) = crate::vm::vm_jit::try_enter(self, &cf.code, compiled_fns, polls)
            {
                ip = cf.code.ops.len();
                r
            } else {
                self.exec_one_ladder_polled(&cf.code, &mut ip, compiled_fns, polls, given_base)
            };
            match step {
                Ok(()) => {}
                Err(mut e) if e.is_leave => {
                    let routine_key = crate::qualified::qualified(fn_package_sym, fn_name_sym);
                    let matches_frame = if let Some(target_id) = e.leave_callable_id() {
                        Some(target_id) == callable_id
                    } else if let Some(target_routine) = e.leave_routine() {
                        target_routine == routine_key.as_str()
                    } else {
                        e.label.is_none()
                    };
                    if matches_frame {
                        e.is_leave = false;
                        e.control = None;
                        let ret_val = e.return_value.unwrap_or(Value::NIL);
                        explicit_return = Some(ret_val.clone());
                        self.stack.truncate(saved_stack_depth);
                        self.stack.push(ret_val.clone());
                        self.resolve_frame_let_saves(let_mark, &ret_val);
                        result = Ok(());
                        break;
                    }
                    loan_env!(self, restore_let_saves(let_mark));
                    result = Err(e);
                    break;
                }
                // A `succeed` from a routine body with no `when`/`default` of
                // its own is not this routine's return: it unwinds to the
                // caller's `given` (see `CompiledCode::succeed_passes_through`).
                Err(e) if cf.code.lets_succeed_through(&e) => {
                    loan_env!(self, restore_let_saves(let_mark));
                    result = Err(e);
                    break;
                }
                Err(e) if e.return_value.is_some() && !e.is_yield_signal() => {
                    // Non-local return: if the signal targets a specific callable,
                    // only catch it if this routine is the target.
                    if e.catch_return_passes_frame(routine_frame_index)
                        .unwrap_or_else(|| {
                            e.return_target().is_some_and(|target| {
                                !target.names(callable_id, self.invocation_at(routine_frame_index))
                            })
                        })
                    {
                        loan_env!(self, restore_let_saves(let_mark));
                        result = Err(e);
                        break;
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
                    if e.fail_passes_frame(callable_id, self.invocation_at(routine_frame_index)) {
                        loan_env!(self, restore_let_saves(let_mark));
                        result = Err(e);
                        break;
                    }
                    // fail() — restore let saves and return a Failure value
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

        // Restore the caller's `when_matched` — a bare `when` inside this
        // routine body must not leak its match state to an enclosing
        // given/with. Explicit drop (not left to fall out of scope) so it
        // happens at exactly the point the old manual restore ran; on a Rust
        // panic mid-loop above, the guard's `Drop` still runs during unwind
        // even though this line is never reached.
        drop(when_matched_guard);

        let mut ret_val = if result.is_ok() {
            if self.stack.len() > saved_stack_depth {
                self.stack.pop().unwrap_or(Value::NIL)
            } else {
                Value::NIL
            }
        } else {
            Value::NIL
        };

        // Natural fall-through completion (no explicit return / fail / error
        // break arm): resolve the body's own `let`/`temp` saves against the
        // value it produced, so a `sub f { temp $x = ... }` with no explicit
        // return does not leak the temporized value into the caller's scope and
        // a `sub f { let $x = ...; Nil }` restores it (#7646).
        if result.is_ok() && explicit_return.is_none() && !fail_bypass {
            self.resolve_frame_let_saves(let_mark, &ret_val);
        }
        // Raku semantics: `sub foo(...) { ... }` as the last statement
        // of a block returns the Sub.
        if result.is_ok()
            && let Some(sub) = self.trailing_sub_decl_value(&cf.code, &ret_val, compiled_fns)
        {
            ret_val = sub;
        }

        self.stack.truncate(saved_stack_depth);

        // The body is done: what follows carries values back to the caller
        // (state, rw parameters, the return merge), reading them where they
        // are rather than what a name means in this routine's scope, so the
        // frame stops skipping its callers (ADR-12529 phase 3).
        if cf.code.links_frame_to_unit() {
            self.env_mut().unmark_outer_is_unit();
        }
        // Sync state variables back to persistent storage.
        // Read from env first (methods like push update env directly),
        // falling back to locals.
        self.sync_routine_state_locals(&cf.code);
        // Explicit drop (not left to fall out of scope) so `state_scope_id`
        // restores at exactly the point the old manual restore ran.
        drop(state_scope_guard);

        // A scalar `is rw` / `is raw` parameter (`$a is rw`, stored sigil-less as
        // `a`) is bound to a slot-only local in the body (read/written via
        // GetLocal/SetLocal), so a `$a = …` write never reaches env
        // (`flush_local_to_env` skips it: needs_env_sync is false).
        // `apply_rw_bindings_to_env` (below) reads the param's value from env to
        // write it back to the caller's variable, so flush the scalar rw-param
        // slots into env now — while `self.locals` is still the callee's array,
        // before `pop_call_frame` restores the caller's locals. `@`/`%` container
        // params are intentionally excluded: their in-place mutations (`@x.push`,
        // `@x.splice`, ...) go *through* env by name already, so the local slot
        // holds a stale copy and flushing it would clobber the live container.
        if !rw_bindings.is_empty() {
            for (param_name, _source) in &rw_bindings {
                if param_name.starts_with(['@', '%', '&']) {
                    continue;
                }
                if let Some(slot) = cf.code.locals.iter().position(|n| n == param_name) {
                    // A body that rebound the param (`$p := ...`) detached it
                    // from the caller: write back its pre-rebind value (#10361).
                    let final_val = self
                        .rw_param_detached_value(slot)
                        .unwrap_or_else(|| self.locals[slot].clone());
                    self.env_mut().insert(param_name.clone(), final_val);
                }
            }
        }
        // ADR-0019 C6e-2: flush a sigilless scalar param's (`\x`) final slot
        // value through its `__mutsu_sigilless_alias::` chain into the callee
        // env, so the caller-env merge below carries the write to the caller —
        // including an interpreter-frame caller (an EVAL body), which the
        // Slice F slot drain cannot repair (it writes compiled caller slots
        // only; the merge dropped the write because the alias-target env entry
        // was still the stale pre-call value at merge time). The interpreter
        // arm gets the same effect from its alias-aware writeback merge
        // (t/sigilless-params.t test 3 pins the EVAL case). The (target, value)
        // pairs are also collected and re-applied to `restored_env` after the
        // merge below: the merge skips callee-local names, which silently drops
        // the writeback when the caller's variable has the same bare name as
        // the parameter (`sub rts(\x) {...}; my $x = 1; rts($x)`).
        let mut sigilless_writebacks: Vec<(String, Value)> = Vec::new();
        if crate::env::closure_meta_keys_possible() {
            for pd in cf.param_defs.iter() {
                if !pd.sigilless || pd.slurpy || pd.name.is_empty() {
                    continue;
                }
                // The binding's term key (ADR-12441).
                let storage = pd.storage_name();
                if let Some(slot) = cf.code.locals.iter().position(|n| *n == storage) {
                    let final_val = self.locals[slot].clone();
                    // A parameter that still holds the very aggregate its
                    // caller's variable holds was bound to that variable's node
                    // (ADR-19693 D1): every write through it already landed
                    // there, so there is nothing to carry back by name.
                    if self.sigilless_param_shares_callers_aggregate(&storage, &final_val, &args) {
                        continue;
                    }
                    // Collect every alias-chain hop before propagating, so the
                    // post-merge re-apply sees the same targets.
                    let mut seen = std::collections::HashSet::new();
                    let mut alias = self
                        .env()
                        .get_sym(crate::runtime::sigilless_alias_key(&storage))
                        .and_then(|v| match v.view() {
                            ValueView::Str(s) => Some(s.to_string()),
                            _ => None,
                        });
                    while let Some(target) = alias {
                        if !seen.insert(target.clone()) {
                            break;
                        }
                        sigilless_writebacks.push((target.clone(), final_val.clone()));
                        alias = self
                            .env()
                            .get_sym(crate::runtime::sigilless_alias_key(&target))
                            .and_then(|v| match v.view() {
                                ValueView::Str(s) => Some(s.to_string()),
                                _ => None,
                            });
                    }
                    self.propagate_sigilless_alias_chain(
                        &cf.code, &storage, None, &final_val, true,
                    );
                }
            }
        }

        // Explicit drop (not left to fall out of scope) to restore
        // `current_package` here, at exactly the point the old manual
        // `self.set_current_package(saved_package)` ran -- everything below
        // runs under the caller's package, matching prior behavior. On a
        // Rust panic mid-loop above, the guard's `Drop` still runs during
        // unwind even though this line is never reached.
        drop(pkg_guard);
        self.restore_class_body_statics(shadowed_by_statics.into_iter());
        self.pop_routine();
        self.io.pop_test_assertion_context(pushed_assertion);
        self.pop_block();
        // A plan-compiled module sub can still carry the declaration's bare
        // return type here even though registration has installed a
        // package-qualified signature on its FunctionDef. Resolve against the
        // callee's declaring package before restoring the caller package;
        // otherwise a return such as `PinterestURL:D` is checked from GLOBAL
        // and is compared as an unknown type name.
        let (mut effective_return_spec, mut return_memo) = match return_spec.as_deref() {
            Some(spec) => {
                let (resolved, memo, _) =
                    self.resolve_routine_return_spec(cf, def_package, def_package_sym, spec);
                (Some(resolved), memo)
            }
            None => (None, None),
        };
        // A spec that names a type the calling block may declare too.
        let mut reads_spec_in_unit = self.unit_hides_type_of(&cf.code, cf.return_type.as_deref());
        if reads_spec_in_unit && let Some(spec) = cf.return_type.as_deref() {
            let written = cf.code.return_written_type.as_deref();
            // Resolved to what the compiler saw it name, it names that anywhere.
            if written.is_some_and(|own| self.written_type_spelling(own, spec).is_some()) {
                reads_spec_in_unit = false;
            } else if spec.contains('[')
                && let Some(own) = self.package_type_spelling(spec)
            {
                effective_return_spec =
                    Some(super::vm_method_finalize::ResolvedReturnSpec::Owned(own));
                return_memo = None;
                reads_spec_in_unit = false;
            }
        }

        let frame = self.pop_call_frame();
        let restored_env = frame.saved_env;
        // Slice 6.3 step 2: track whether the merge actually wrote a *caller-slot-
        // aliasing* value back, so env_dirty (a caller locals re-sync) is set only
        // when needed. A plain-lexical writeback (captured-outer mutation) or an
        // `is rw` param writeback can alias a caller local slot; dynamic-var
        // writeback (pop_caller_env_with_writeback) targets `$*x` names that have
        // no compiled slot, so it never obliges a pull.
        // Fast path: if the env wasn't mutated during the call (Arc still shared),
        // we can skip the expensive env merge and just restore directly.
        //
        // `ptr_eq` compares the overlay only, and every empty overlay is the one
        // shared singleton: the callee's frame root (a `scoped_child` that wrote
        // nothing, e.g. `sub noop { }`) then equals a caller env that is itself
        // an empty tier -- the block tier of a `do { }` in a `for` body. Taking
        // the fast path would leave the callee's frame root (which owns `$_`)
        // installed in the caller, and the caller's `$_` would read `Any`
        // (#15955). The callee's env is only the caller's when it is no frame
        // root of its own.
        if restored_env.ptr_eq(self.env()) && !self.env().is_frame_root() && rw_bindings.is_empty()
        {
            self.pop_caller_env();
        } else {
            let mut restored_env = restored_env;
            self.pop_caller_env_with_writeback(&mut restored_env);
            let mut rw_bindings = rw_bindings;
            loan_env!(
                self,
                drop_shared_aggregate_rw_bindings(&mut rw_bindings, &restored_env)
            );
            loan_env!(
                self,
                apply_rw_bindings_to_env(&rw_bindings, &mut restored_env)
            );
            // Include each source's `$*`-twigil dynamic-var alias (`*OUT` <->
            // `$*OUT`) alongside the source itself: `apply_rw_bindings_to_env`
            // (via `mirror_twigil_alias_writeback`) just wrote the returned
            // value into BOTH spellings when the source is a dynamic var, but
            // this set gates the merge loop below that copies the callee's own
            // (unmirrored, still-stale) view of any caller-visible key back
            // over `restored_env`. Without the alias here, that loop finds the
            // callee's stale `$*OUT` unchanged and copies it straight back
            // over the freshly mirrored value, undoing the writeback the
            // caller is about to see (issue #8645, Case A).
            let rw_sources: std::collections::HashSet<String> = rw_bindings
                .iter()
                .flat_map(|(_, source)| {
                    std::iter::once(source.clone())
                        .chain(crate::runtime::utils::twigil_dynamic_alias(source))
                })
                .collect();
            // Slice F: record the caller-source names just written back so the
            // call-site op (which holds the caller's `code`) can write each value
            // straight through to the caller's local slot, keeping it coherent
            // without relying on the reverse `sync_locals_from_env` pull.
            if !rw_sources.is_empty() {
                self.coherence
                    .pending_rw_writeback_sources
                    .extend(rw_sources.iter().cloned());
                // Slice F (carrier completeness, open-question #2): when this sub
                // runs *inside a carrier* (an interpreter routine like
                // `lives-ok { f(@a, $x) }` executing it), the rw writeback above
                // mutated a caller lexical (`$x`) by name through a path the
                // carrier does not otherwise log (`set_env_with_main_alias`). Log
                // it into the active carrier set too, so the carrier's
                // `writeback_carrier_writes` reconciles the carrier-caller's slot
                // — otherwise the write is invisible to the carrier and the slot
                // stays stale once the reverse pull is gone.
                if self.coherence.carrier_writes.is_some() {
                    for source in &rw_sources {
                        self.coherence.note_caller_env_write(source);
                    }
                }
            }
            // Nothing else the callee bound is copied back (ADR-12529 §3,
            // slice 41): an outer lexical is reached through the static link
            // and written through its shared cell, a write whose name exists
            // only at run time (or a rebind of a caller's dynamic) is carried
            // by `propagate_pending_caller_writes`, and the rest -- the
            // callee's own lexicals, its `$!`, its compile-time contextuals,
            // its sigilless aliases, a `my enum` -- are its own.
            // Freeze any END phaser registered during this call against the
            // frame that is about to die. `restored_env` is the caller's env
            // after the writeback merge, so a name the callee env holds that
            // `restored_env` does not is exactly a name this frame takes with
            // it — the captured copy is its last surviving binding. Names that
            // do propagate stay unfrozen, so a later mutation of the caller's
            // variable is still what the phaser reads.
            if self.control.end_phaser_capture_mark() > end_phaser_mark_before {
                let current = self.clone_env();
                let dying: crate::runtime::NameSet = current
                    .keys()
                    .filter(|k| !restored_env.contains_key_sym(**k))
                    .copied()
                    .collect();
                self.control
                    .update_end_phaser_envs(end_phaser_mark_before, &current, &dying);
            }
            // ADR-0019 C6e-2: re-apply the sigilless-alias writebacks collected
            // before the merge. The merge's callee-local exclusion drops an
            // alias target whose bare name matches the parameter name
            // (`sub rts(\x) {...}; my $x = 1; rts($x)` — caller `$x` and param
            // `x` share the env key "x"), so the final value is inserted
            // unconditionally, mirroring the interpreter arm's alias-aware
            // writeback merge.
            for (target, val) in &sigilless_writebacks {
                if target == "_" || target == "@_" || target == "%_" {
                    continue;
                }
                // The record's names are no caller variables (ADR-14843).
                if matches!(target.as_str(), "?CLASS" | "?ROLE") {
                    continue;
                }
                // A sigilless param aliasing an `@`/`%` variable stores through
                // that variable's own shape (`\c := @a; c = LIST` is
                // `@a.STORE(LIST)`), as in `apply_rw_bindings_to_env`.
                // A sigilless param aliasing an `@`/`%` variable stores through
                // that variable's own shape (`\c := @a; c = LIST` is
                // `@a.STORE(LIST)`), as in `apply_rw_bindings_to_env`. Every
                // entry here comes from a `pd.sigilless` parameter already.
                restored_env.insert(
                    target.clone(),
                    crate::runtime::utils::shape_value_written_back(target, val),
                );
            }
            // A by-name write whose target name only exists at run time
            // (`$::($n) = v`, an `EVAL`'d `$a = 32`) is invisible to the
            // `contains_key`-gated merge and to `free_var_writes` alike, so it
            // would die with this frame. Carry it into the caller env; the call
            // site's `apply_pending_caller_var_writeback` then refreshes the slot
            // in whichever frame actually declares the lexical.
            {
                let callee_private =
                    |n: &str| cf.is_callee_local_sym(crate::symbol::Symbol::intern(n));
                self.propagate_pending_caller_writes(&mut restored_env, &callee_private);
                // A name this frame declares was its own: the write has reached
                // its binding, so there is nothing left to carry further up
                // (ADR-12529 §3, slice 40).
                if !self.coherence.pending_runtime_name_writes.is_empty() {
                    self.coherence
                        .pending_runtime_name_writes
                        .retain(|n| !callee_private(n));
                }
            }
            *self.env_mut() = restored_env;
        }

        match result {
            Ok(()) if fail_bypass => Ok(ret_val),
            Ok(()) => {
                let operand = |v: Value| {
                    Self::native_return_operand(
                        v,
                        effective_return_spec.as_deref(),
                        cf.returns_container(),
                    )
                };
                let base_result = if let Some(v) = explicit_return {
                    let v = operand(v);
                    let mut e = RuntimeError::new("return");
                    e.return_value = Some(v);
                    e.set_return_origin(explicit_origin);
                    Err(e)
                } else if effective_return_spec.is_some() {
                    // An explicit `return` hands its Proxy on unfetched (rakudo
                    // FETCHes that one in the check and again at the caller).
                    loan_env!(
                        self,
                        fetch_checked_proxy_return(operand(ret_val), cf.returns_container())
                    )
                } else {
                    Ok(ret_val)
                };
                // The spec names the type the routine's own unit sees, not one
                // of that spelling the calling block declares (#23541).
                if reads_spec_in_unit {
                    let caller_env = self.take_env();
                    self.set_env(crate::env::Env::scoped_child(caller_env.clone()));
                    self.link_frame_to_code_unit(&cf.code);
                    let checked = loan_env!(
                        self,
                        finalize_return_with_spec(base_result, cf.return_type.as_deref())
                    );
                    self.set_env(caller_env);
                    return self.with_returning_frame(checked, || {
                        super::vm_return_check_frame::ReturningRoutine::of_function(
                            cf,
                            routine_push_name,
                        )
                    });
                }
                let finished = loan_env!(
                    self,
                    finalize_return_with_spec_memo(
                        base_result,
                        effective_return_spec.as_deref(),
                        return_memo
                    )
                );
                self.with_returning_frame(finished, || {
                    super::vm_return_check_frame::ReturningRoutine::of_function(
                        cf,
                        routine_push_name,
                    )
                })
            }
            Err(e) => Err(e),
        }
    }
}
