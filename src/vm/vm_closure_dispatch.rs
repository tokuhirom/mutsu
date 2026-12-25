use super::*;

/// What the caller of a closure knows about the block's implicit `$_`.
#[derive(Default)]
pub(crate) struct ClosureTopic {
    /// For Pair-shaped source elements of the native `.map` loop: a positional
    /// `Pair` passed to the general call machinery is bound as a *named*
    /// argument (and skipped when setting the implicit `$_`), so the block
    /// would see no topic. When `Some`, the topic `$_` (and a lone positional
    /// param) is force-bound to the element value regardless of its pair-ness.
    pub(crate) explicit: Option<Value>,
    /// The native `.map` loop wants the block's final `$_` stashed in
    /// `self.async_state.rw_map_topic_capture` (read from the live frame just
    /// after the body runs), to implement `@a.map({ $_++ })` writing back.
    pub(crate) capture_rw: bool,
    /// What a value-call site knew about the argument.
    pub(crate) site: TopicArgSite,
}

impl ClosureTopic {
    pub(crate) fn from_loop(explicit: Option<Value>, capture_rw: bool) -> Self {
        ClosureTopic {
            explicit,
            capture_rw,
            site: TopicArgSite::default(),
        }
    }

    pub(crate) fn from_site(site: TopicArgSite) -> Self {
        ClosureTopic {
            site,
            ..ClosureTopic::default()
        }
    }
}

/// What a value-call site (`$b(...)`, `&b(...)`) knows about its arguments,
/// for a bare block's implicit `$_`. Every other caller passes the default.
#[derive(Default)]
pub(crate) struct TopicArgSite {
    /// Every positional argument is a container-less expression, so the
    /// implicit `$_` has nothing behind it to assign to: raku's `{ $_ = 5 }(7)`
    /// is "Cannot assign to an immutable value".
    pub(crate) bare: bool,
    /// The caller's variable name behind the sole positional argument, when it
    /// is a plain scalar lexical: raku binds the implicit `$_` raw, so `my $b =
    /// { $_ = 9 }; $b($v)` leaves `$v` at 9.
    pub(crate) source: Option<String>,
    /// A container among the arguments reaches the call as one, so `$_` is
    /// bound to a bare value when the argument is none
    /// (`Interpreter::topic_value_decides`).
    pub(crate) value_decides: bool,
    /// The arguments that fill a slurpy with bare values
    /// ([`crate::opcode::StaticArgTypes::with_bare_args`]). Narrower than
    /// `bare`, which also holds for a list or a read-only parameter.
    pub(crate) bare_slurpy: crate::opcode::BareArgs,
    /// The arguments are the ones the call was written with, so a `Pair` among
    /// them is a named argument (a callback's caller, `.map` say, hands over a
    /// `Pair` element the same way).
    pub(crate) written_call: bool,
}

/// The error of a named argument passed to a block without a written signature
/// (`{ $_ }(foo => 1)`): only one that reads `%_` takes it.
// Cost: O(a), a = arguments; O(1) for any other callee.
pub(crate) fn refuse_named_for_topic_block(
    data: &crate::value::SubData,
    cc: &CompiledCode,
    args: &[Value],
) -> Result<(), RuntimeError> {
    if !data.is_bare_block
        || !data.params.is_empty()
        || !data.param_defs.is_empty()
        || cc.reads_args_hash
    {
        return Ok(());
    }
    let named = args.iter().find_map(|arg| match arg.view() {
        ValueView::Pair(key, _) if !key.is_empty() => Some(key),
        _ => None,
    });
    match named {
        Some(key) => Err(RuntimeError::new(format!(
            "Unexpected named argument '{key}' passed"
        ))),
        None => Ok(()),
    }
}

/// Whether `$_` is the one parameter (`-> $_ { ... }`).
// Cost: O(1).
fn uses_topic_alone(params: &[String]) -> bool {
    matches!(params, [name] if name == "_")
}

/// The error of a second positional argument passed to a block without a
/// written signature: its implicit one is `$_?`, whether the body reads `$_`
/// or not. A block that reads `@_` takes them all.
// Cost: O(a), a = arguments; O(1) for any other callee.
fn refuse_surplus_for_topic_block(
    data: &crate::value::SubData,
    cc: &CompiledCode,
    args: &[Value],
) -> Result<(), RuntimeError> {
    if args.len() < 2
        || !data.is_bare_block
        || data.empty_sig
        || !data.params.is_empty()
        || !data.param_defs.is_empty()
        || cc.reads_args_array
    {
        return Ok(());
    }
    let given = args
        .iter()
        .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
        .count();
    if given < 2 {
        return Ok(());
    }
    Err(RuntimeError::new(
        crate::runtime::types::arity_message::too_many_positionals(0, 1, given),
    ))
}

impl Interpreter {
    fn restore_forced_outer_scalar_params(
        &mut self,
        data: &crate::gc::Gc<crate::value::SubData>,
        cc: &CompiledCode,
    ) {
        for pd in data.param_defs.iter() {
            if !pd.sigilless {
                continue;
            }
            let sym = crate::symbol::Symbol::intern(&pd.name);
            if !is_forced_outer_scalar_param(cc, sym) {
                continue;
            }
            let Some(&slot) = cc.local_slots_of(sym).first() else {
                continue;
            };
            let parameter = self.env().get_sym(sym).cloned().unwrap_or(Value::NIL);
            if let Some(captured) = data.env.get_sym(sym).cloned() {
                self.env_mut().insert_sym(sym, captured);
            }
            self.locals[slot as usize] = parameter;
        }
    }

    /// Find the first positional argument that is a Junction and whose corresponding
    /// parameter type constraint does not accept Junction (i.e., needs auto-threading).
    /// Returns the index of that argument, or None if no auto-threading is needed.
    fn find_junction_autothread_arg_with_pointy(
        &self,
        data: &crate::value::SubData,
        args: &[Value],
        is_pointy_block: bool,
    ) -> Option<usize> {
        // Collect positional param_defs (skip named)
        let positional_params: Vec<&crate::ast::ParamDef> = data
            .param_defs
            .iter()
            .filter(|pd| !pd.named && !pd.slurpy && !pd.double_slurpy && !pd.onearg)
            .collect();

        // Also filter out named args from the args list to get positional args
        let mut positional_idx = 0usize;
        for (i, arg) in args.iter().enumerate() {
            // Skip named args (pairs where key matches a named param). Tag
            // probes first: a `view()` of a lazy Match argument (a subst
            // replacement block's `$/`) would materialize it on every call.
            if arg.is_any_pair_value()
                && let ValueView::Pair(_, _) = arg.view()
            {
                // Check if this is a named argument
                let is_named = data.param_defs.iter().any(|pd| {
                    pd.named
                        && if let ValueView::Pair(key, _) = arg.view() {
                            pd.name.trim_start_matches('$').trim_start_matches(':') == key.as_str()
                        } else {
                            false
                        }
                });
                if is_named {
                    continue;
                }
            }

            if arg.is_junction_value() {
                // Check if the corresponding param accepts Junction
                if let Some(pd) = positional_params.get(positional_idx) {
                    if self.closure_param_threads_junction(pd, is_pointy_block) {
                        return Some(i);
                    }
                }
                // If no param_def found (extra args), implicit Any rejects Junction
                else if positional_idx >= positional_params.len() {
                    // Slurpy or extra - don't auto-thread
                }
            }
            positional_idx += 1;
        }
        args.iter().position(|arg| {
            arg.is_any_pair_value()
                && matches!(arg.view(), ValueView::Pair(key, value)
                if value.is_junction_value()
                    && data.param_defs.iter().any(|pd| {
                        pd.named
                            && !pd.slurpy
                            && !pd.double_slurpy
                            && crate::value::signature::collect_named_names(pd, &pd.name, false)
                                .iter()
                                .any(|name| name == key)
                            && self.closure_param_threads_junction(pd, is_pointy_block)
                    }))
        })
    }

    /// Whether a junction passed for the parameter `pd` of a closure is
    /// threaded over: its type does not take a `Junction`.
    // Cost: O(d), d = the subsets between the type and its base.
    fn closure_param_threads_junction(
        &self,
        pd: &crate::ast::ParamDef,
        is_pointy_block: bool,
    ) -> bool {
        let constraint_raw = pd.type_constraint.as_deref().unwrap_or(
            if is_pointy_block || pd.name.starts_with('@') || pd.name.starts_with('%') {
                "Mu" // pointy blocks and array/hash sigils: implicit Mu
            } else {
                "Any" // scalar params ($x stored as "x"): implicit Any
            },
        );
        // For coercion types like `Bool(Mu)`, the nominal type is the
        // inner type (Mu) — autothreading is based on the nominal type.
        // `Junction:D` / `Mu:U` bind a Junction whole like the bare type.
        let constraint =
            crate::runtime::types::strip_type_smiley(nominal_type_for_closure(constraint_raw)).0;
        if matches!(constraint, "Mu" | "Junction") {
            return false;
        }
        // A subset of `Mu` or `Junction` takes one too.
        !matches!(
            self.types.resolve_subset_base_type(constraint).as_str(),
            "Mu" | "Junction"
        )
    }

    /// Call a compiled closure (a `Sub` value with compiled_code).
    pub(crate) fn call_compiled_closure(
        &mut self,
        data: &crate::gc::Gc<crate::value::SubData>,
        cc: &CompiledCode,
        args: Vec<Value>,
        compiled_fns: &CompiledFns,
    ) -> Result<Value, RuntimeError> {
        let site = TopicArgSite {
            bare_slurpy: std::mem::take(&mut self.dispatch.value_call_bare_args),
            ..TopicArgSite::default()
        };
        self.call_compiled_closure_at(data, cc, args, compiled_fns, site)
    }

    /// Run `call`, a call of a code object, telling it which of its arguments
    /// are values without a container.
    // Cost: the call's.
    pub(crate) fn with_bare_call<R>(
        &mut self,
        bare: crate::opcode::BareArgs,
        call: impl FnOnce(&mut Self) -> R,
    ) -> R {
        self.dispatch.call_site_bare_args = bare;
        self.dispatch.value_call_bare_args = bare;
        let result = call(self);
        self.dispatch.value_call_bare_args = crate::opcode::BareArgs::NONE;
        result
    }

    /// [`Self::call_compiled_closure`] from a value-call site that knows what
    /// its sole argument is ([`TopicArgSite`]).
    pub(crate) fn call_compiled_closure_at(
        &mut self,
        data: &crate::gc::Gc<crate::value::SubData>,
        cc: &CompiledCode,
        args: Vec<Value>,
        compiled_fns: &CompiledFns,
        site: TopicArgSite,
    ) -> Result<Value, RuntimeError> {
        self.dispatch.value_call_bare_args = crate::opcode::BareArgs::NONE;
        if site.written_call {
            refuse_named_for_topic_block(data, cc, &args)?;
        }
        refuse_surplus_for_topic_block(data, cc, &args)?;
        // RAII (`PragmaGuard`, `todo/deep/panic-unwind-leaks-side-channel-call-state.md`):
        // restores pragma state on drop -- including on a Rust panic unwind
        // through `call_compiled_closure_with_topic` below -- rather than a
        // manual `self.restore_pragma_state(saved)` call at this function's
        // end, which an unwind would skip. This function is short enough
        // that every subsequent `self.*` access below is rewritten to go
        // through `guard` instead, so the guard can hold a plain safe
        // `&mut Interpreter` borrow (no raw pointer needed).
        let mut guard = crate::vm::vm_call_state_guard::PragmaGuard::new(self);
        // Initialise fatal_mode (and other pragmas) from the closure's captured
        // state so that `use fatal` propagates into lazily-evaluated sub-closures
        // (e.g. a WhateverCode created inside a `use fatal` block still throws
        // when evaluated after the block has returned).
        guard.module.fatal_mode = data.captured_fatal_mode;
        // #9521: the explicit-`use fatal`-only channel (see
        // `Interpreter::lexical_fatal_mode`'s doc comment) needs the same
        // creation-time capture, so an argument-explosion check running
        // inside this closure's body is gated on ITS OWN lexical state too,
        // not the caller's.
        guard.module.lexical_fatal_mode = data.captured_fatal_mode;
        guard.call_compiled_closure_with_topic(
            data,
            cc,
            args,
            ClosureTopic::from_site(site),
            compiled_fns,
        )
    }

    /// Like [`Self::call_compiled_closure`], with what the caller knows about
    /// the block's implicit `$_` ([`ClosureTopic`]: the native `.map` loop's
    /// explicit topic and rw-topic capture, or a value-call site's
    /// [`TopicArgSite`]). The rw capture reads the topic from the live frame
    /// rather than relying on the `__mutsu_rw_map_topic__` signal, so it also
    /// covers `$_++`/`$_--` (which the signal-based writeback misses).
    ///
    /// Enter the closure's own compilation unit for the duration of the call.
    ///
    /// A block is lexical to the unit it was WRITTEN in, so a block from the
    /// main script keeps the script's user-declared operators even when a
    /// module routine is what invokes it (`Test.rakumod`'s
    /// `lives-ok { $a + $b }` is the motivating case), and a block from a
    /// module keeps the module's. See `Interpreter::user_infix_override`.
    pub(super) fn call_compiled_closure_with_topic(
        &mut self,
        data: &crate::gc::Gc<crate::value::SubData>,
        cc: &CompiledCode,
        args: Vec<Value>,
        topic: ClosureTopic,
        compiled_fns: &CompiledFns,
    ) -> Result<Value, RuntimeError> {
        let unit = self.io.unit_of_source_sym(data.source_file);
        let saved_unit = std::mem::replace(&mut self.current_unit, unit);
        // The body's `exec_one` points `current_code` at `cc`, which the
        // caller may free as soon as this returns (a `where * > 3` WhateverCode
        // built and dropped by the binder). Hand the caller's frame back so a
        // later `running_code()` never dereferences freed bytecode.
        let saved_code = self.current_code;
        // A closure created on another execution context resolves its names
        // through that context's routine tables (#18135).
        let saved_routines = self.enter_closure_routine_context(&data.routine_ctx);
        // A block called with an argument binds that argument as its own
        // `$_`: the caller's topic source (a `given $x` or `grep` loop running
        // the call) is not the container this `$_` names. Left visible, the
        // callee's `nqp::push($buf, $_)` captured the caller's loop element
        // and rebound its own `$_` to it (#20044). A block called without one
        // keeps the outer topic, and its source with it.
        let saved_topic_source =
            (!cc.is_routine && !args.is_empty()).then(|| self.topic_state.take_topic_source());
        let pushed_samewith = cc.uses_samewith
            && !cc.is_routine
            && self.dispatch.push_captured_samewith_context(&data.env);
        let result = self.call_compiled_closure_in_unit(data, cc, args, topic, compiled_fns);
        self.dispatch.pop_captured_samewith_context(pushed_samewith);
        if let Some(saved) = saved_topic_source {
            self.topic_state.restore_topic_source(saved);
        }
        if let Some(saved) = saved_routines {
            self.leave_closure_routine_context(saved);
        }
        self.current_code = saved_code;
        self.current_unit = saved_unit;
        result
    }

    fn call_compiled_closure_in_unit(
        &mut self,
        data: &crate::gc::Gc<crate::value::SubData>,
        cc: &CompiledCode,
        args: Vec<Value>,
        topic: ClosureTopic,
        compiled_fns: &CompiledFns,
    ) -> Result<Value, RuntimeError> {
        let ClosureTopic {
            explicit: explicit_topic,
            capture_rw: capture_rw_topic,
            site,
        } = topic;
        // ADR-0100: refuse the call while there is still stack left to raise
        // with, so deep recursion becomes a catchable exception instead of a
        // guard-page abort. Same boundary as this path's `Call` GC safepoint.
        crate::guard_native_stack!(
            self,
            self.call_compiled_closure_in_unit(
                data,
                cc,
                args,
                ClosureTopic {
                    explicit: explicit_topic,
                    capture_rw: capture_rw_topic,
                    site,
                },
                compiled_fns,
            )
        );
        // RAII (`MarkContextGuard`,
        // `todo/deep/mark-context-flags-leak-across-live-call-boundary.md`):
        // isolate the "mark context" one-shot flag family (bind_context et
        // al.) so a caller's pending `:=` mark does not leak into this
        // callee's own vardecl/store opcodes -- restored on every exit path,
        // including a Rust panic unwind through the body loop below. Also
        // covers the junction-autothreading recursive re-entry below (each
        // level gets its own isolated flag family).
        let _mark_context_guard = crate::vm::vm_call_state_guard::MarkContextGuard::new(self);
        // One-shot: consumed here so a nested call inside the body does not
        // inherit the carrier's raw-binding-error request.
        let suppress_bind_enhance =
            std::mem::take(&mut self.dispatch.suppress_binding_error_enhance);
        // Taken at entry, whichever path the call then takes (light or full),
        // so a nested call in the body can never find it still armed. Only a
        // bind of exactly the verified winner may use it
        // (`DispatchState::nominal_verified_candidate`).
        let nominal_verified = self
            .dispatch
            .nominal_verified_candidate
            .is_some_and(|id| id == data.id)
            && self.dispatch.nominal_verified_candidate.take().is_some();
        // The same for the winner's constraint predicates
        // (`DispatchState::constraint_verified_candidate`).
        let constraints_verified = self
            .dispatch
            .constraint_verified_candidate
            .is_some_and(|id| id == data.id)
            && self.dispatch.constraint_verified_candidate.take().is_some();
        // A body that can observe nothing below runs light (#8335).
        if explicit_topic.is_none()
            && !capture_rw_topic
            && let Some(out) = self.try_call_closure_light(data, cc, &args, compiled_fns, false)
        {
            return out;
        }
        // What the call site knew about the argument (see [`TopicArgSite`]).
        let topic_arg_is_bare = site.bare;
        // A bare block's `$_` is bound to the argument itself, so an argument
        // variable that is a read-only binding (a plain parameter, a `for`
        // loop alias) makes `$_` read-only too. Read in the CALLER's readonly
        // state, before this call's frame opens its own.
        // `Symbol::lookup` does not intern: a name nothing ever interned cannot
        // be a key of the readonly registry (and this runs on every call).
        let topic_source_readonly = site
            .source
            .as_ref()
            .and_then(|source| Symbol::lookup(source))
            .and_then(|sym| self.lexicals.readonly_kind_sym(sym));
        let topic_alias_source = site
            .source
            .filter(|_| !cc.is_routine && explicit_topic.is_none() && !capture_rw_topic);
        // Resolve an existing source cell while the caller's env is still
        // current. The closure may later install its captured `$_` over that
        // key, which is a different lexical binding from the caller's topic.
        let mut topic_alias_cell = topic_alias_source
            .as_ref()
            .and_then(|source| self.env().get(source))
            .filter(|value| value.is_container_ref())
            .cloned();
        // The caller's slot of a slot-only source variable, for binding the
        // topic to that variable's own container through the call-frame
        // record once the frame is pushed (ADR-19693 §1.2).
        // An argument that carries no `VarRef` slot is named by the call
        // site's slot map.
        let topic_source_slot = topic_alias_source
            .as_ref()
            .filter(|_| topic_alias_cell.is_none())
            .and_then(|source| {
                args.first().and_then(Value::varref_slot).or_else(|| {
                    Symbol::lookup(source)
                        .and_then(|sym| self.dispatch.call_arg_source_slots.get(&sym).copied())
                })
            });
        let (mut args, callsite_line) = self.sanitize_call_args_owned(args);
        if callsite_line.is_some() {
            loan_env!(self, set_pending_callsite_line(callsite_line));
        }
        // Slice F: clear any rw-writeback sources left undrained by a sibling
        // call so this dispatch's call site only sees this call's own sources
        // (see call_compiled_function_named for the full rationale).
        self.coherence.pending_rw_writeback_sources.clear();

        // Apply assumed args from .assuming().
        args = Self::merge_assumed_args(data, args);

        // Junction auto-threading: if any positional argument is a Junction and the
        // corresponding parameter's type constraint does not accept Junction (i.e., is
        // not Mu or Junction), call the closure once per eigenvalue and collect results
        // into a new Junction of the same kind.
        // For pointy blocks (-> { }), untyped params have implicit Mu, so skip
        // auto-threading when the param has no type constraint.
        if let Some(junction_idx) =
            self.find_junction_autothread_arg_with_pointy(data, &args, cc.is_pointy_block)
            && let Some((kind, values, named)) =
                Self::extract_junction_from_arg(&args[junction_idx])
        {
            let mut results = Vec::with_capacity(values.len());
            for eigenvalue in values.iter() {
                let mut threaded_args = args.clone();
                threaded_args[junction_idx] = match &named {
                    Some(name) => Value::pair(name.clone(), eigenvalue.clone()),
                    None => eigenvalue.clone(),
                };
                results.push(self.call_compiled_closure_with_topic(
                    data,
                    cc,
                    threaded_args,
                    ClosureTopic::from_loop(explicit_topic.clone(), capture_rw_topic),
                    compiled_fns,
                )?);
            }
            return Ok(Value::junction(kind, results));
        }

        // Check for "backdoor" private attribute access:
        // A free-standing method object (package != class) that has $!attr locals
        // (local names starting with '!') being called on an instance should throw.
        // In Raku, $!attr in a method is only valid inside the class that owns it.
        {
            let method_pkg = data.package.as_str();
            let invocant = args.first();
            // Only a body with `$!attr` locals can fail this check, so ask that
            // (a scan of the closure's own locals) before viewing the first
            // argument: `view()` materializes a lazy Match, and every subst
            // replacement block is called with one.
            let is_attr_local = |name: &String| {
                let bare = name.strip_prefix(['@', '%']).unwrap_or(name);
                bare.len() > 1 && bare.starts_with('!')
            };
            let has_attr_locals = cc.locals.iter().any(is_attr_local);
            // `@!a` / `%!a` on a value that has no attributes: the read of a
            // `$!a` reports that itself.
            if has_attr_locals
                && cc.locals.iter().any(|name| name == "self")
                && crate::qualified::is_global_package(data.package)
                && let Some(invocant) = invocant
                && !matches!(
                    invocant.view(),
                    ValueView::Instance { .. } | ValueView::Mixin(..)
                )
            {
                return Err(RuntimeError::new(format!(
                    "Cannot look up attributes in a {} type object. Did you forget a '.new'?",
                    crate::value::types::what_type_name(invocant)
                )));
            }
            if has_attr_locals
                && let Some(ValueView::Instance { class_name, .. }) = invocant.map(Value::view)
            {
                let class = class_name.as_str();
                // Only check free-standing methods (not defined in a class, or defined
                // in a different class than the invocant).
                // A closure written in a ROLE method carries the role as its
                // package (`lexical_closure_package_sym`); the role's `$!attr`s
                // are its composer's, so that is not a foreign method.
                let is_foreign = method_pkg != class
                    && (crate::qualified::is_global_package(data.package)
                        || (!self.types.has_class(method_pkg)
                            && !self.types.registry().roles.contains_key(method_pkg)));
                if is_foreign {
                    return Err(RuntimeError::new(format!(
                        "Cannot access private attribute from outside class {}",
                        class
                    )));
                }
            }
        }

        // The set of parameter names — these are strictly local to the
        // function call and must never leak back to the caller's env, even
        // when they share a name with a captured outer variable.
        // Keyed by interned Symbol so the per-entry membership checks in the
        // writeback scan below compare Symbols directly (a u32 compare + hash)
        // instead of resolving every env key back to a &str via `with_str` --
        // that Symbol-to-string churn dominated the writeback profile.
        // FxHashSet, not the default SipHash: the caller-writeback scan below
        // probes these Symbol sets against EVERY env key (~100) on every closure
        // call, so a cryptographic hash over the small integer key dominated the
        // profile (~5% of mzef-ctor self time in `SipHasher::hash_one<Symbol>`).
        //
        // Built ONCE per code object (`SubData::param_name_syms`), not per call:
        // a signature is immutable after construction, so re-interning each
        // parameter name and re-filling a fresh `FxHashSet` on every call bought
        // nothing but a thread-local string hash per parameter plus an
        // allocation. That was the single largest `Symbol::intern` bucket in the
        // #8302 closure-call profile.
        let param_name_syms = data.param_name_syms();
        let param_names = &param_name_syms.call_local;

        self.push_call_frame();
        // See the same capture in `call_compiled_function_named_inner`: an END
        // registered inside this call closes over a frame that dies on return,
        // so the return path freezes its capture. Only the main return path can
        // have registered one; the two early exits above it are argument-binding
        // failures that never run the body.
        let end_phaser_mark_before = self.control.end_phaser_capture_mark();
        let saved_stack_depth = self.call_frames.last().unwrap().saved_stack_depth;
        // Only resolved when the body has state variables, to keep the common
        // dispatch free of `sub_state_scope_id`'s env probe.
        let new_state_scope = Some(if cc.state_locals.is_empty() {
            data.id
        } else {
            self.sub_state_scope_id(data)
        });
        // RAII (`StateScopeGuard`, `todo/deep/panic-unwind-leaks-side-channel-call-state.md`):
        // restores `state_scope_id` on drop, including on a Rust panic unwind
        // through the body loop below -- a manual `self.lexicals.state_scope_id =
        // saved;` statement near this function's end would be skipped by an
        // unwind.
        let state_scope_guard = crate::vm::vm_call_state_guard::StateScopeGuard::new(
            self,
            new_state_scope
                .map(|id| crate::state_scope::StateScopeId::for_callable(id, data.is_bare_block)),
        );

        loan_env!(self, inject_pending_callsite_line());

        // Scoped-overlay (docs/vm-dual-store.md Slice 6): install an empty
        // born-owned overlay over the (flat) caller so the captured-env merge,
        // per-instance state, &?BLOCK / callable_id setup, param binding and the
        // body's writes all land in a fresh map instead of forking the caller env.
        // `frame.saved_env` holds the flat caller for restoration; the exit
        // writeback iterates this overlay (overlay-only) = exactly the closure's
        // own mutations, which is what it must propagate back to the caller.
        // The caller's frame entry is the caller's env, pushed before this
        // frame's overlay exists: a name the closure owns (`$/` of a routine)
        // or captures must not answer `CALLER::` / `nqp::getlexcaller` for the
        // caller (EEL's exported `&make`, #16888), as for a named routine.
        loan_env!(self, push_caller_env_in_call_frame(cc.uses_callframe));
        {
            let parent = self.env().clone();
            self.set_env(crate::env::Env::scoped_child(parent));
            // A routine owns its `$/`; a block reads its lexical scope's
            // through the capture installed below (`env::routine_owned`).
            if cc.is_routine {
                self.env_mut().mark_owns_routine_state();
            }
        }

        // Install the captured env as a TIER below this frame's whole chain
        // (ADR-0092): `overlay -> caller chain -> GLOBAL_BASE -> capture`.
        //
        // That is precedence-identical to the per-key `entry_or_insert_sym_with`
        // merge this replaces — its default was "don't overwrite anything
        // already visible", so the caller chain and the base already beat every
        // captured name — but it is one `Arc` bump instead of ~31 chain-walking
        // `contains_key_sym` probes per call, which #8019 measured inserting
        // *nothing*: the capture had been filtered out of the very chain it was
        // then compared against. Worth ~1 000 instructions per closure call
        // over the ~12-entry capture a `use Test` leaves after #8079 moved the
        // built-in dynamics into a per-interpreter base tier; ADR-0092 §7.5
        // records what that nets out to once the tier's own cost is paid.
        //
        // The block below is now only the OVERWRITE exceptions, which still
        // have to land in the overlay (above the chain, not below it).
        let capture_tier = data.env.capture_view();
        self.env_mut()
            .set_capture_fallback(std::sync::Arc::clone(&capture_tier));
        // A reflective closure's frame skips its callers for a lexical
        // (ADR-12529 phase 3, `env::static_link`). Created at program scope,
        // the live program scope is its outer; created in a call frame, its
        // capture (that frame's scope) answers first.
        // A named sub's code object taken in its declaring activation
        // (#12692) links the same way, its capture (that activation's cells)
        // first wherever it was taken.
        let activation_capture = data.env.is_activation_capture();
        // Created in an `EVAL`'d unit's mainline: the capture is that unit's
        // outermost scope, ahead of the program scope (ADR-12529 A1 (c)).
        let eval_unit = data.env.is_eval_unit_capture();
        if cc.static_name_lookup || activation_capture {
            let program_scope = data.env.is_program_scope_capture();
            let capture_first = activation_capture || eval_unit || !program_scope;
            // Created at program scope inside a nested block: that block's
            // lexicals still answer from the capture (#13595).
            let capture_names = (program_scope && !capture_first)
                .then(|| data.env.program_scope_block_names())
                .flatten();
            self.env_mut().link_static_outer_to_unit(
                capture_first,
                activation_capture,
                capture_names,
            );
        } else {
            // Every other closure resolves a lexical through its capture and
            // the program scope before its callers, which still answer a name
            // neither binds (#18175, `Env::mark_outer_is_capture`).
            self.env_mut().mark_outer_is_capture();
        }
        // EXCEPTION: a `ContainerRef` captured value is a *shared container cell*
        // (box-on-capture, lever C Slice 2). It is the single source of truth for
        // that lexical, so it must OVERWRITE any stale plain value the caller env
        // currently holds (e.g. a later loop iteration's slot re-injection) — the
        // don't-overwrite default would otherwise hide this closure's own cell.
        //
        // This walks `Tier::container_ref_keys`'s memoized subset rather than
        // every entry: `ContainerRef`-ness is a property of each value, not of
        // its key, so it cannot ride the key-set `capture_candidates` memo, but
        // it needs no invalidation of its own either — see that memo's own doc
        // comment for why. Ablated, this scan alone was ~1.5-2% of a closure
        // call over a `use Test` capture (#7565).
        for k in capture_tier.container_ref_keys() {
            // Superset index: look the key up rather than assume it is still
            // present or still bound to a `ContainerRef` (defensive only —
            // `container_ref_keys`'s doc comment is why this tier can never
            // actually go stale in practice).
            // A routine owns its `$_`, `$/` and `$!`: the cell a block shares
            // with the scope that created this routine is not its own.
            if cc.is_routine && k.is_routine_owned() {
                continue;
            }
            let Some(v) = capture_tier.get(&k) else {
                continue;
            };
            if !v.is_container_ref() {
                continue;
            }
            // But a *dynamic* variable (`$*x`) is dynamic-scope: its live value
            // is whatever the current dynamic frame set (e.g. `indir` binds
            // `$*CWD` for its block), NOT the cell the escaping closure captured
            // from its creator. Overwriting here clobbers that dynamic binding
            // (indir.t: `start indir :!d, $p, { ...; $*CWD = 42 }` read the
            // creator's `my $*CWD` instead of the indir-set path). Dynamics are
            // already excluded from `authoritative_free_vars` below for the same
            // reason; do the same for the box-on-capture cell — don't overwrite,
            // so the live dynamic binding stands.
            // A dynamic keeps the don't-overwrite default, which the
            // fallback tier installed above already implements: it provides
            // the captured cell only when no live dynamic frame has one.
            if !k.is_dynamic_var_env_key() {
                // The overwrite only matters when the env resolves `k` to
                // something else: when the frame already answers with this
                // very cell (the common case for an `our` or outer lexical
                // the caller shares with the closure), the insert changes
                // nothing a read can see, and cost ~1.5k Ir per captured
                // cell per call (#7565).
                // `cur` can be the `$/` Match a subst publishes per
                // occurrence: the tag probe keeps it from being materialized.
                let already_this_cell = self.env().get_sym(k).is_some_and(|cur| {
                    cur.is_container_ref()
                        && matches!(
                            (cur.view(), v.view()),
                            (ValueView::ContainerRef(a), ValueView::ContainerRef(b))
                                if crate::gc::Gc::ptr_eq(&a, &b)
                        )
                });
                if !already_this_cell {
                    self.env_mut().insert_sym(k, v.clone());
                }
            }
        }
        // `$_` (the topic) and `$!` (the last error) are LEXICAL in a
        // block: a block lexically captures them from its creation
        // scope and must see those values when called from another
        // routine. The don't-overwrite default (`entry_or_insert_sym`,
        // which checks the chain-walking `contains_key_sym`) hides
        // them because the caller (a `sub`) already reset its OWN
        // `$_`/`$!` before calling this block, so the closure's
        // freshly-empty overlay sees the CALLER's fresh reset via the
        // parent chain and treats that as "already present" — losing
        // the closure's own captured value entirely:
        //
        //     given 42 { my &b = { say $_ }; call-block(&b) }
        //     sub f(&code) { my $d=1; try { code(); $d=0 } }
        //     try { 1+1 }; f { $!.message }   # dies-ok's own shape
        //
        // Without this, `$_`/`$!` inside the block are the callee
        // routine's fresh `Any`/`Nil` instead of the creation scope's
        // real values — `f { $!.message }` above silently returned
        // `Nil` instead of dying, since `Nil.message` doesn't raise
        // the way `Any.message` does (`t/exception-methods.t`).
        // Routines reset both explicitly (`$_` at the `is_routine &&
        // !param` guard in `call_compiled_function_named_inner`; `$!`
        // just below in this function), so this overwrite is safe for
        // non-routine blocks only. Two well-known keys, so this is a
        // direct lookup each rather than a fold into the scan above (#7565).
        if !cc.is_routine {
            for k in [crate::symbol::wk::topic(), crate::symbol::wk::error_var()] {
                if let Some(v) = capture_tier.get(&k) {
                    self.env_mut().insert_sym(k, v.clone());
                }
            }
        }
        // A closure's free variables are lexically bound in its captured env, so an
        // *authoritative* capture must OVERWRITE whatever the caller env happens to
        // hold under the same name. The frame env is a scoped child of the
        // *caller's* env, so without this a caller lexical that merely shares a
        // name shadows the closure's own binding — lexical scoping degrading into
        // dynamic scoping. It bites whenever one closure calls another built by a
        // sibling invocation of the same factory (both frames declare `$me`), e.g.
        // a grammar-actions AST of nested closures: the callee re-read the caller's
        // `@args`, which holds the callee itself, and recursed until the Rust stack
        // blew (roast integration/99problems-41-to-50.t P46).
        //
        // Only `authoritative_free_vars` — plain lexicals the creating frame
        // declares and never mutates after capture — can be installed this way. A
        // capture the creator DOES mutate has a possibly-stale snapshot (mutsu
        // captures by value), so its live value must keep coming from the shared
        // `ContainerRef` cell or, when the escape analysis left it unboxed, the env
        // chain: `my $s = 0; for 1..3 { @cb.push({ $s }) }; $s = 42` must still see
        // 42. Dynamics, the topic, `self` and `__mutsu_*` metadata are excluded for
        // the same reason — they are resolved against the live caller by design.
        for sym in &cc.authoritative_free_vars {
            if let Some(val) = data.env.get_sym(*sym).cloned() {
                self.env_mut().insert_sym(*sym, val);
            }
        }
        // ADR-0055 slice 2: the whole plain-lexical capture beats a same-named
        // binding of the caller (not for a closure whose outer is the live
        // program scope, which reads names through the static link).
        if !(cc.static_name_lookup && data.env.is_program_scope_capture()) {
            let keys: Vec<(Symbol, Value)> =
                capture_tier.collect_unshared(|k| k.with_str(crate::env::is_plain_user_lexical));
            for (k, v) in keys {
                if cc.is_routine && k.is_routine_owned() {
                    continue;
                }
                // A named routine's capture is taken when the routine is
                // registered, before a file-scope `my %h` / `my @a` declared
                // after it has run; the aggregate it holds is then whichever
                // same-named one was visible at that point (another compunit's
                // `%seen{Hash}` for a module's `my %seen{Any}`, #12907). An
                // aggregate is a shared container the live binding already
                // reaches, so a routine keeps that rather than the snapshot.
                if cc.is_routine && k.with_str(|n| n.starts_with(['@', '%'])) {
                    continue;
                }
                self.env_mut().insert_sym(k, v);
            }
        }
        // An enum key this closure read is lexical to the scope that declared it,
        // so the captured binding beats a same-named key the caller sees (a
        // routine's `enum M2 <Normal>` against the caller's `Volume::Normal`).
        if crate::runtime::enum_bare_names::enum_bare_keys_in_use() {
            for key in cc.free_enum_bare_keys() {
                if let Some(val) = data.env.get_sym(*key).cloned() {
                    self.env_mut().insert_sym(*key, val);
                }
            }
        }
        // Runtime transitive vouching (see `SubData::authoritative_captures` and
        // `Interpreter::frame_authoritative`): free vars this closure inherited as
        // authoritative from its creating frame. Same overwrite-install as
        // `authoritative_free_vars` above — a never-written, lexically-authoritative
        // value that a same-named caller lexical must not shadow.
        // `data.authoritative_captures` is installed like `authoritative_free_vars`
        // above. #14573's ablation found the whole-capture loop does NOT subsume
        // it: removing this install fails
        // `t/concurrency/supply/supply-block-reinstantiated.t`,
        // `supply-block-captured-lexical.t`,
        // `supply-whenever-container-parameter-capture.t` and
        // `whenever-callback-recompile-semantics.t` -- a `supply`/`whenever`
        // callback runs in a frame whose `Env` the whole-capture loop does not
        // reach.
        for sym in &data.authoritative_captures {
            if let Some(val) = data.env.get_sym(*sym).cloned() {
                self.env_mut().insert_sym(*sym, val);
            }
        }
        // Per-iteration loop captures (Raku fresh-binding semantics): these free
        // variables were declared in an enclosing loop body when this closure was
        // created, so each iteration's closure froze a distinct value in its
        // captured `data.env` (copy-on-write). Overwrite the caller's current
        // value with this closure's own captured value, so calling the closure
        // *after* the loop reads its iteration's value rather than the loop's
        // final value (which the don't-overwrite merge + dual-store slot
        // re-injection would otherwise leak in). Applied *before* the
        // per-instance-state override below so a mutating loop closure's
        // accumulated state still wins on later calls. See PLAN.md lever C.
        for sym in &data.owned_captures {
            if let Some(val) = data.env.get_sym(*sym).cloned() {
                self.env_mut().insert_sym(*sym, val);
            }
        }
        // `readonly_vars` is keyed by bare name and follows the CALLER's frames,
        // so a readonly parameter of whoever calls this closure must not decide
        // whether its own captured `$x` may be assigned: restore the readonly
        // state those variables had where the closure was created. The call
        // frame pushed above journals the change, so the caller's marks come
        // back on return (#10389).
        self.lexicals
            .reconcile_captured_readonly(data.captured_readonly.as_ref(), cc);

        // Push Sub value to block_stack for callframe().code
        // Also set &?BLOCK as a weak self-reference (mirrors resolution.rs).
        // The caller's Gc is reused directly (refcount bump) — building a fresh
        // SubData here cloned params/env/captures per call, the single largest
        // allocation in closure-call setup.
        self.env_mut().insert_sym(
            crate::symbol::wk::block_var(),
            Value::weak_sub(crate::gc::Gc::downgrade(data)),
        );
        self.push_block(Value::sub_value(data.clone()));

        // Push routine info for leave/return/when targeting.
        // For pointy blocks, we push a special marker name so that
        // &?ROUTINE can skip it and see the enclosing routine.
        // Record the routine-stack depth *before* this frame is pushed: every
        // exit path below restores to it (truncate, not single pop) so that an
        // anonymous bare-block callframe leaked by a body that threw past its
        // own `PopBlockFrame` is reclaimed here — otherwise a single `pop_routine`
        // would remove the leaked block frame and leave *this* routine frame
        // behind, corrupting later backtraces.
        let routine_base = self.routine_stack_len();
        let call_line = self.current_source_line();
        let call_file = self.executing_source_file_sym();
        let def_file = data.source_file;
        if cc.is_pointy_block || data.is_bare_block {
            // Bare blocks and pointy blocks are NOT routine boundaries.
            // Push a marker name so &?ROUTINE skips them and finds the
            // enclosing sub/method.
            self.push_called_block_frame(
                data,
                crate::symbol::wk::pointy_block(),
                call_line,
                call_file,
                cc.is_whatever_code,
            );
        } else if cc.is_routine {
            // A genuine routine (a named `sub`/`my sub`, or an anonymous one
            // declared with `sub`) invoked indirectly through its code value
            // (`&name`, `.map(&name)`, a stored callback, ...) is still a real
            // routine boundary, exactly like a direct by-name call — the
            // `return`-catching branch below already treats it that way via
            // `cc.is_routine` rather than the pushed frame's `is_block`. Every
            // OTHER consumer of `RoutineFrame.is_block`
            // (`Interpreter::running_package_candidates`,
            // `enclosing_routine_exists`, `&?ROUTINE` frame-skipping, dynamic-
            // variable scope walks) trusts the frame itself, so pushing it as
            // `is_block: true` here made every indirect call misreport the
            // callee as an anonymous block — in particular making
            // `running_package_candidates` skip straight past the callee's own
            // module and anchor bareword/constant resolution on whatever
            // named routine happened to be calling it (#8905).
            // The body's address tells same-named routines apart, as a
            // by-name call records it (`RoutineFrame::code`, #17944).
            self.push_routine_with_visibility(
                data.package,
                crate::vm::frame_name(data.name),
                call_line,
                call_file,
                def_file,
                false,
                cc as *const CompiledCode as usize,
                false,
            );
            self.bind_lexsub_call_cells(
                cc as *const CompiledCode as usize,
                data.name,
                Some(&data.env),
            );
            // An anonymous `sub` has no registry entry to resolve its id
            // from, so stamp it on the frame: `return_target_is_live` must be
            // able to tell that a `return` aimed at it (e.g. from an inline
            // CATCH handler) still has its routine on the stack.
            self.set_top_routine_callable_id(data.id);
            if let Some(kind) = data.env.get("__mutsu_callable_type") {
                self.show_top_routine_as_declared(kind);
            }
            if cc.is_hidden_from_backtrace {
                self.hide_top_routine_from_backtrace();
            }
        } else {
            self.push_called_block_frame(
                data,
                data.name,
                call_line,
                call_file,
                cc.is_whatever_code,
            );
        }
        self.attach_closure_fixtures(data);
        if !cc.is_routine {
            crate::runtime::return_target::record_block_return_target(
                self.env_mut(),
                &data.env,
                data.id,
            );
        }
        self.env_mut().set_callable_id(data.id as i64);

        if data.empty_sig && !args.is_empty() {
            self.truncate_routine_stack(routine_base);
            self.pop_block();
            self.pop_caller_env();
            self.stack.truncate(saved_stack_depth);
            let frame = self.pop_call_frame();
            *self.env_mut() = frame.saved_env;
            let err = Interpreter::reject_args_for_empty_sig(&args);
            return Err(self.binder_error_in_closure(err, data, cc));
        }

        // Bind parameters. A signature of nothing but plain positional `$`
        // scalars — a single-parameter pointy block, `-> $a { … }` — takes the
        // light bind (#8335, `vm_closure_light_bind.rs`), which reproduces the
        // single general-binder branch such a signature can reach without its
        // four per-call `Vec`s or its two `@_` arrays. It declines (and the
        // general binder runs, keeping its own diagnostics) for anything else,
        // an arity mismatch included.
        self.request_call_capture(cc.uses_capture, None);
        // A capture-reading body needs the general binder, which records the
        // call's capture with the caller's containers.
        let light_bound = !cc.uses_capture && self.closure_light_bind(data, param_name_syms, &args);
        let mut rw_bindings = if light_bound {
            // No rw binding can arise from a plain positional `$` parameter:
            // it is a readonly item binding with no caller container behind it.
            Vec::new()
        } else {
            // A routine's parameter defaults are written in its own package: a
            // name there (an enum its module declares, `HashAlg(dflt())`)
            // resolves from it, whichever package the caller imported the
            // routine into.
            let _default_package_guard = (cc.is_routine
                && !crate::qualified::is_global_package(data.package))
            .then(|| self.enter_package_guarded_sym(data.package));
            // Armed right before the bind, which takes it at its entry.
            self.dispatch.pending_nominal_verified = nominal_verified;
            // The binder reads the caller's argument sources by name (a `|c`
            // capture's cells, an `is rw` alias), so it runs with static links
            // suppressed, as a named routine's bind does: the closure frame's
            // capture-first lookup (`mark_outer_is_capture`) would otherwise
            // answer a caller's `my $e` from the closure's capture or the
            // program scope. A parameter default still follows the frame's
            // static link (`with_static_links_honoured`).
            let bound = crate::env::with_static_links_suppressed(|| {
                loan_env!(
                    self,
                    // `param_name_syms` holds `data.params` and `data.param_defs`'
                    // names interned once per code object, so neither binding
                    // path re-hashes a parameter name per call (#8302).
                    bind_function_args_values_with_syms(
                        &data.param_defs,
                        &data.params,
                        &args,
                        crate::runtime::types::CalleeArgsUsage {
                            reads: Some((cc.reads_args_array, cc.reads_args_hash)),
                            is_block: !cc.is_routine,
                            caller_topic_readonly: false,
                            skip_constraint_recheck: constraints_verified,
                            arg_sources: crate::runtime::types::ArgSourcesFrom::Pending,
                            bare_args: site.bare_slurpy,
                        },
                        &param_name_syms.param_defs,
                        &param_name_syms.params
                    )
                )
            });
            match bound {
                Ok(bindings) => bindings,
                Err(e) => {
                    self.truncate_routine_stack(routine_base);
                    self.pop_block();
                    self.pop_caller_env();
                    self.stack.truncate(saved_stack_depth);
                    let frame = self.pop_call_frame();
                    *self.env_mut() = frame.saved_env;
                    // A value call is never compile-time-diagnosable: when the
                    // interpreter carrier delegated here (C6d-4), return the raw
                    // binding error so it keeps its runtime X::TypeCheck::Binding
                    // identity, exactly as the carrier's own bind path did.
                    if suppress_bind_enhance {
                        return Err(self.binder_error_in_closure(e, data, cc));
                    }
                    return Err(self.enhance_binding_error_at_site(
                        e,
                        &crate::runtime::call_site::CallSite::none(),
                        data.package,
                        data.name.as_str(),
                        &data.param_defs,
                        &args,
                    ));
                }
            }
        };
        self.arm_rw_param_rebinds(cc, &rw_bindings);
        self.finish_call_capture(&args);

        // Placeholder parameters (`{ $^x = ... }`) are readonly aliases in
        // Raku, just like ordinary non-rw scalar parameters. They use the
        // legacy parameter binder, so the ordinary ParamDef readonly marking
        // does not see them. Mark at the call site while this call's readonly
        // frame is active; putting a MarkReadonly in the body would leak from
        // native map/grep/first loops that execute the body without a call
        // frame.
        self.adopt_function_invocant(&data.param_defs, &data.params, &args);
        self.lexicals.mark_placeholder_params_readonly(&data.params);

        // A plain `$`-sigiled single pointy-block parameter (`-> $v { }`,
        // `cc.pointy_alias_param`) reached `bind_function_args_values`'s
        // legacy path above (empty `param_defs`), which carries no trait
        // information and so cannot mark it readonly itself -- unlike a
        // multi-param/traited pointy block (a real `ParamDef`, marked by
        // `binding_signature.rs`'s "correct" branch). Marked HERE (the call
        // site), not via a body-prologue statement: `push_call_frame` above
        // already opened this call's readonly scope, so the mark is properly
        // journaled and rolled back by `pop_call_frame` on every exit path
        // (see `Compiler::compile_expr_lambda`'s `pointy_alias_param` comment
        // for why a prologue statement is unsound here — it would also run
        // inside several `push_call_frame`-bypassing "fast native loop" paths
        // and leak permanently).
        if cc.pointy_alias_param
            && let Some(sym) = param_name_syms.params.first().copied()
        {
            // The binder took a `$_` for the topic, which aliases its source.
            if sym == crate::symbol::wk::topic()
                && let Some(value) = self.env().get_sym(sym).cloned()
                && !value.is_container_ref()
            {
                let item = Self::itemize_scalar_store_value(value);
                self.env_mut().insert_sym(sym, item);
            }
            // Pre-interned (#8302): `mark_readonly(&str)` interns the name on
            // every call, and a single-`$`-param pointy block is exactly the
            // shape a hot `.map`/`$block(...)` loop calls a hundred thousand
            // times.
            self.lexicals.mark_readonly_sym(sym);
        }

        // Handle implicit $_ for bare blocks (no explicit params, single arg)
        let uses_positional = data.params.iter().any(|p| p != "_" && !p.starts_with(':'));
        // A plain bare block (`data.params` empty, no placeholder/pointy
        // params at all) that reads `@_` in its body wants the positional
        // args left as `@_`, not aliased onto `$_` too — matching the
        // tree-walk `call_sub_value` branch (`resolution_call_sub.rs`),
        // which already runs this same `auto_signature_uses` scan. Without
        // this, `{ say "@_[]" }.(1,2,3)` bound `$_` to the first arg even
        // though the body never reads `$_`.
        let body_uses_positional = data.params.is_empty()
            && crate::method_signature_shared::auto_signature_uses(&data.body).0;
        // An explicitly declared coercive `$_` (`sub f(Str:D() $_)`) holds the
        // coerced value the binder stored; the raw implicit-topic binding
        // below would put the argument back over it.
        let topic_param_coerces = data.param_defs.iter().any(|pd| {
            pd.name == "_"
                && pd
                    .type_constraint
                    .as_deref()
                    .is_some_and(crate::runtime::types::is_coercion_constraint)
        });
        let declares_topic = cc.pointy_alias_param && uses_topic_alone(&data.params);
        if topic_param_coerces || declares_topic {
            // Bound by `bind_function_args_values` above.
        } else if !uses_positional
            && !data.params.is_empty()
            && data.params.iter().all(|p| p.starts_with('$'))
        {
            // Named params with placeholders: handled by bind_function_args_values
        } else if !uses_positional
            && !body_uses_positional
            // A signature that declares `$_` itself (`sub f(Str:D() $_)`)
            // had the binder above bind it, coercion included; the raw
            // argument must not replace that.
            && !data.param_defs.iter().any(param_def_binds_topic)
            && !args.is_empty()
            && let Some(first) = args
                .iter()
                .find(|v| !(v.is_any_pair_value() && matches!(v.view(), ValueView::Pair(_, _))))
        {
            // raku binds a bare block's implicit `$_` RAW to its argument,
            // so `my $b = { $_ = 9 }; $b($v)` writes the CALLER's `$v`. The
            // topic therefore has to be the caller's container, and the
            // recipe is the one `binding_signature.rs` already uses for an
            // `is rw` parameter aliasing a plain scalar caller variable:
            // reuse the caller's live cell when it has one, otherwise box
            // the value and install the cell under the source name so the
            // exit writeback (`apply_rw_bindings_to_env`) and the call
            // site's slot resync hand the caller back the SAME cell.
            //
            // An argument that already arrives as a container (an element
            // cell from `@a.values`, a `:=`-bound alias) needs none of this
            // — it IS the caller's location — and neither does a topic the
            // call site proved container-less, which must stay refused.
            //
            // A block that never writes `$_` needs none of it either, and
            // paying it anyway is observable, not merely wasteful: the
            // recipe installs a cell in the CALLER's env under the
            // argument's source name and registers an exit writeback, and
            // `Log::Timeline`'s nested `Task.log: { ... }` blocks (which
            // never touch `$_`) had an outer task's state re-published over
            // the inner one's. Hence `cc.writes_topic`.
            // A warning about an undefined topic names the caller's variable.
            // The call's caller restores the outer topic's source.
            if let Some(source) = topic_alias_source.as_ref()
                && !topic_arg_is_bare
                && first.is_package_value()
                && !source.contains("__")
                && !source.starts_with(['@', '%', '&', '\\'])
            {
                self.topic_state.topic_owner = Some(format!("${source}").into());
            }
            // A slot-only caller variable is bound in place: its slot becomes
            // the shared cell the topic aliases, so `{ $_ }($a) =:= $a` and
            // nothing is installed in the caller's env or written back by
            // name (ADR-19693 §1.2, #17134).
            let mut topic_slot_bound = false;
            // A captured caller variable is a cell already; `$_.VAR.name` in
            // the block reports its name.
            if let Some(source) = topic_alias_source.as_ref()
                && first.is_container_ref()
                && !source.starts_with(['@', '%', '&', '\\', '!', '.'])
            {
                crate::value::name_container_cell(first, source);
            }
            if let (Some(source), Some(slot)) = (topic_alias_source.as_ref(), topic_source_slot)
                && !first.is_container_ref()
                && !topic_arg_is_bare
                && !cc.immutable_topic
                && let Some(cell) = self.caller_slot_promote(source, slot, first)
            {
                // The topic IS the caller's variable, whose container names it
                // (`$_.VAR.name` is `$x`).
                crate::value::name_container_cell(&cell, source);
                // A write through `$_` checks the caller variable's type.
                self.register_container_cell_constraint_for_name(&cell, source);
                topic_alias_cell = Some(cell);
                topic_slot_bound = true;
            }
            let topic = match topic_alias_source {
                Some(ref source)
                    if cc.writes_topic
                        && !first.is_container_ref()
                        && !topic_arg_is_bare
                        && !cc.immutable_topic =>
                {
                    let cell = match topic_alias_cell.as_ref() {
                        Some(existing) => existing.clone(),
                        None => {
                            let cell = Value::container_ref(crate::gc::Gc::new(
                                crate::value::ContainerCell::new(first.clone()),
                            ));
                            self.env_mut().insert(source.clone(), cell.clone());
                            cell
                        }
                    };
                    if !topic_slot_bound {
                        rw_bindings.push(("_".to_string(), source.clone()));
                    }
                    cell
                }
                // A block that only reads `$_` still binds it raw (#11298):
                // a write made to the caller's variable while the block runs
                // must be visible through `$_`. When the variable already
                // lives in a shared cell the topic IS that cell. When it does
                // not, the only writer that can reach it during the call is
                // the block itself, by name through its capture; then the
                // variable is boxed under the source name here, which the
                // block's by-name write stores through. The write then left
                // the binding unchanged, so the free-variable writeback skips
                // it and the topic writeback hands the caller its new value.
                // A block that touches neither `$_` nor the variable gets
                // neither, so it publishes nothing back.
                Some(ref source)
                    if !first.is_container_ref()
                        && !topic_arg_is_bare
                        && !cc.immutable_topic
                        && (topic_alias_cell.is_some()
                            || (source.starts_with('*') && cc.has_calls)
                            || cc
                                .free_var_writes
                                .contains(&crate::symbol::Symbol::intern(source))) =>
                {
                    match topic_alias_cell.as_ref() {
                        Some(existing) => existing.clone(),
                        None => {
                            let cell = Value::container_ref(crate::gc::Gc::new(
                                crate::value::ContainerCell::new(first.clone()),
                            ));
                            self.env_mut().insert(source.clone(), cell.clone());
                            rw_bindings.push(("_".to_string(), source.clone()));
                            cell
                        }
                    }
                }
                _ => first.clone(),
            };
            self.env_mut().insert_sym(crate::symbol::wk::topic(), topic);
            // raku binds a bare block's implicit `$_` to the argument
            // itself: `{ $_ = 5 }(7)` is X::AdHoc "Cannot assign to an
            // immutable value", while `{ $_ = 9 }($v)` / `(@a[0])` write
            // through the caller's container. `topic_arg_is_bare` is the
            // call site's own syntactic verdict (see
            // `Compiler::expr_yields_container_less_value`) and
            // `cc.immutable_topic` the `.map`/`.grep`-over-a-literal one;
            // both are conservative, so an unrecognised shape keeps the
            // topic writable rather than inventing a throw.
            //
            // `explicit_topic`/`capture_rw_topic` mean the native `.map`
            // loop supplied this topic from a real container it will write
            // back to (`@a.map({ $_ *= 10 })`), which must stay writable —
            // and `explicit_topic` overwrites the bind above further down,
            // so it must be excluded here, not merely below.
            //
            // Set in BOTH directions: `readonly_vars` is keyed by bare
            // name, so a writable topic must also CLEAR a mark an
            // enclosing construct left on `$_` -- `for 1, 2 { @a.map({ $_
            // = 5 }) }` (whose native rw-map topic IS a writable element)
            // wrongly threw. `push_call_frame` above journals either way.
            if (topic_arg_is_bare || cc.immutable_topic || site.value_decides)
                && !capture_rw_topic
                && explicit_topic.is_none()
                && !Self::holds_container(first)
            {
                let kind = if first.is_package_value() || first.is_nil() {
                    crate::ast::ReadonlyKind::TypeObject
                } else {
                    crate::ast::ReadonlyKind::Immutable
                };
                self.lexicals.mark_readonly_with("_", kind);
            } else if let Some(kind) = topic_source_readonly
                && !capture_rw_topic
                && explicit_topic.is_none()
                && !first.is_container_ref()
            {
                self.lexicals.mark_readonly_with("_", kind);
            } else {
                self.lexicals.unmark_readonly_topic();
            }
        }
        // A block called with no argument reads the `$_` of its creation
        // scope, which its frame root answers from the capture
        // (`env::routine_owned`), never its caller's.

        // Raku: routines get their own $_ initialized to (Any). A *block* with
        // placeholder params (`{ $^a }`) is still a block, not a routine, so it
        // keeps the enclosing lexical `$_` (mutsu compiles such a bare block as a
        // routine for `return`/`&?ROUTINE` purposes, but its topic must still be
        // the outer `$_`). Skip the reset when an explicit `$_` param is present
        // or when the signature is made of placeholder params (`$^x`). A
        // WhateverCode (`*.foo`) is likewise a placeholder block: its `*` compiles
        // to a synthetic `__wc_N` positional param, and any `$_` in its body must
        // still refer to the caller's topic (S02 "no scoping issues when using
        // topic variables": `do { $_ = 42; (Int).map(*.new($_)) }` -> `Int.new(42)`).
        let has_placeholder_param = data.param_defs.iter().any(|pd| {
            pd.name.starts_with('^') || pd.name.starts_with("@^") || pd.name.starts_with("%^")
        });
        let is_whatever_code = matches!(
            data
                .env
                .get_sym(crate::symbol::well_known::callable_type())
                .map(Value::view),
            Some(ValueView::Str(kind)) if kind.as_str() == "WhateverCode"
        );
        //
        // The frame root of a routine answers its fresh `$_`
        // (`env::routine_owned`), so the reset is no env write. A placeholder
        // block or a WhateverCode is marked as an owner too, so one that reads
        // `$_` binds its caller's in its own frame, which the lookup used to
        // read through to.
        let binds_topic_param = data.param_defs.iter().any(param_def_binds_topic);
        if cc.is_routine
            && (has_placeholder_param || is_whatever_code)
            && !binds_topic_param
            && cc.reads_topic
            && let Some(topic) = self
                .call_frames
                .last()
                .and_then(|f| f.saved_env.get_sym(crate::symbol::wk::topic()))
                .cloned()
        {
            self.env_mut().insert_sym(crate::symbol::wk::topic(), topic);
        }
        if cc.is_routine && !has_placeholder_param && !is_whatever_code && !binds_topic_param {
            // ...and that fresh `$_` is WRITABLE, whatever the caller's topic
            // was. `readonly_vars` is keyed by bare name, so a construct that
            // marked its own topic immutable (a `for 1, 2` alias, a
            // `.map`/`.grep` over a literal) would otherwise have that mark
            // still in force inside an unrelated routine called from the body:
            // `for 1, 2 { f() }` with `sub f() { $_ = 5 }` wrongly threw
            // "Cannot assign to an immutable value". `push_call_frame` above
            // journals the unmark, so the caller's marking is restored on
            // return.
            self.lexicals.unmark_readonly_topic();
        }

        // Raku: $! is scoped per routine — fresh Nil on entry. A routine's
        // frame root answers it (`env::routine_owned`), so this is no env
        // write; a bare block keeps the `$!` its capture installed above.

        // Explicit topic override (native `.map` over Pair-shaped elements). The
        // general call machinery binds a positional Pair as a named argument and
        // skips the implicit `$_`, so force the topic — and a lone positional
        // param — to the element value. Applied after the routine-`$_` reset so
        // it wins, and before the locals load so the slot picks it up.
        if let Some(topic) = explicit_topic {
            // A signature that binds `$_` itself (`-> ($_, $path?) { when … }`,
            // Temp::Path's `whenever` body) already owns the topic: the binder
            // above set it from the argument, and forcing the whole element
            // over it would make every `when` test the wrong value.
            let binds_topic = data.param_defs.iter().any(param_def_binds_topic);
            let env = self.env_mut();
            if !binds_topic {
                env.insert_sym(crate::symbol::wk::topic(), topic.clone());
                env.insert_sym(crate::symbol::wk::topic_sigiled(), topic.clone());
            }
            // A single simple positional param consumes the topic too (e.g.
            // `-> $p { $p.key }`, which the native map call site stores as
            // `params == ["p"]` with empty `param_defs`). The call site only
            // passes a topic for blocks with no placeholder/special params, so a
            // lone plain positional is the only param to force-bind here.
            let pos_param = if let [pd] = data.param_defs.as_slice() {
                (!pd.named
                    && !pd.slurpy
                    && !pd.is_invocant
                    && !pd.name.is_empty()
                    && !pd.name.starts_with(':'))
                .then(|| pd.name.clone())
            } else if data.param_defs.is_empty() {
                match data.params.as_slice() {
                    [p] if is_plain_positional_param(p) => Some(p.clone()),
                    _ => None,
                }
            } else {
                None
            };
            if let Some(name) = pos_param {
                env.insert(name, topic);
            }
        }

        self.locals.refill_slots(cc.locals.len());
        self.record_bound_sigilless_verdicts(cc, &data.param_defs);
        for (i, local_name) in cc.locals.iter().enumerate() {
            // An attribute local (`$!t`) reads `self`'s attribute cell
            // (`read_self_attr_cell_slot`), and a capture never holds one. Past
            // this frame's own overlay the env is the callers' frames, whose
            // `$!t` -- a cell a caller's `my $x := $!t` published -- belongs to
            // another invocant; seeded into the slot, it would shadow the cell
            // read for good (#12478).
            if cc.local_attr_key(i).is_some() {
                if let Some(sym) = cc.local_sym(i)
                    && let Some(val) = self.env().overlay_get_sym(sym)
                {
                    self.locals[i] = val.clone();
                }
                continue;
            }
            // Pre-interned seed probe (#8302): `cc.local_sym(i)` is the name's
            // Symbol from the chunk's own table, so this costs a `u32` hash per
            // local instead of re-interning the name string on every call.
            // The fixed names are the frame record's, which has no env key
            // (ADR-14843).
            if let Some(sym) = cc.local_sym(i)
                && let Some(val) = self.frame_fixture_value(sym)
            {
                self.locals[i] = val;
                continue;
            }
            if let Some(val) = self.env().get_for(local_name, cc.local_sym(i)) {
                self.locals[i] = val.clone();
            }
        }
        // A sigilless parameter and an enclosing scalar can share the same
        // runtime key. The binder necessarily uses that key while it builds the
        // parameter value, but the body has two source-level bindings: the
        // parameter is slot-backed while the scalar is the captured env value.
        // Move the parameter back to its slot and restore the captured env entry
        // before executing the body.
        self.restore_forced_outer_scalar_params(data, cc);
        // Install this closure's captured upvalue array for `GetUpvalue` reads.
        // (`push_call_frame` saved the caller's array; `pop_call_frame` restores
        // it.) Out-of-range `GetUpvalue` indices fall back to env by name, so a
        // mismatched/empty array is always safe.
        self.upvalues = data.upvalues.clone();
        // Runtime transitive vouching: record the free-var names this frame
        // vouches for so a closure created inside its body inherits authoritative
        // (overwrite) capture (see `Interpreter::frame_authoritative` and
        // `frame_authoritative_set`), letting the vouch cascade arbitrarily deep —
        // the compile-time `propagate_authoritative_down` does not reach a closure
        // created inside a `.map`/`.grep`-invoked block. (`push_call_frame` saved
        // the caller's set; `pop_call_frame` restores it.)
        self.frame_authoritative = crate::runtime::resolution_map_grep::frame_authoritative_set(
            cc,
            &data.authoritative_captures,
            &data.own_cell_captures,
        );
        // ADR-0027: record this closure's own owned (loop-frozen)
        // captures — force-installed just above from `data.env` — so a
        // closure created inside this frame's body can inherit the vouch,
        // gated per-name on the live value kind (`compute_owned_captures`).
        // (`push_call_frame` saved the caller's set; `pop_call_frame`
        // restores it.)
        self.frame_owned = data.owned_captures.clone();
        // Load persisted state variable values using scoped keys
        // (state_scope_id is set to data.id above, so scoped_state_key
        // will generate closure-instance-specific keys automatically).
        for (slot, key) in &cc.state_locals {
            let scoped_key = self.lexicals.scoped_state_key(*key);
            if let Some(val) = self.lexicals.get_state_var(scoped_key) {
                self.locals[*slot] = val.clone();
            }
        }

        // Snapshot the values of this closure's free variables so the writeback
        // below can tell whether the body actually changed anything the caller
        // cares about. The only outer state a closure can mutate is a free
        // variable -- directly (SetGlobal in its body) or transitively (a nested
        // closure that captured it from this frame and wrote it back). Both leave
        // the variable's value in this frame's env differing from entry. This is
        // a handful of values, and unlike comparing the env Arc it is immune to
        // the per-statement `?LINE` bookkeeping write that always dirties env.
        let free_at_entry: Vec<Option<Value>> = cc
            .free_var_syms
            .iter()
            .map(|k| self.env().get_sym(*k).cloned())
            .collect();
        // A captured variable that lives in a local slot is flushed to env on
        // exit (above) rather than written through env during the body, so its
        // change is not visible via `free_at_entry`; force the writeback then.
        // Probed by the chunk's pre-interned slot symbols, not by name.
        let has_captured_local = cc.locals.iter().enumerate().any(|(i, n)| {
            !n.is_empty()
                && match cc.locals_sym.get(i) {
                    Some(&sym) => data.env.contains_key_sym(sym),
                    None => data.env.contains_key(n),
                }
        });
        // A resume-safe CONTROL handler run inline at a warn raise site inside
        // this body writes the *installing* frame's lexicals into this frame's
        // env, with no call opcode to mark the mutation. Snapshot the write
        // generation so the return path can force the caller-writeback scan a
        // leaf closure would otherwise skip, and keep the END-phaser refresh
        // below from narrowing to this frame's own writes. See
        // `ControlState::inline_env_write_gen`.
        let inline_control_writes_at_entry = self.control.inline_env_write_gen;

        let let_mark = self.control.let_saves_len();
        // Package-scoped name resolution: run the body under the closure's
        // declaring package so nested-class short names and `our`-vars resolve
        // when the Sub value is invoked from a foreign frame (mirrors
        // `enter_routine_package` on the named-call paths).
        // RAII (`CurrentPackageGuard`, `todo/deep/panic-unwind-leaks-side-channel-call-state.md`):
        // restoring `current_package` on drop -- rather than via a manual
        // `self.set_current_package(p)` statement near this function's end --
        // means the restore also runs when a Rust panic unwinds through the
        // body loop below, not just on normal completion.
        let pkg_guard = self.enter_closure_package(data);
        // `samewith` is lexical to the routine containing it. An anonymous
        // `sub` has no registry name to restart through, so retain the
        // callable value for the duration of this routine frame. Bare and
        // pointy blocks are not routine boundaries: their `samewith` belongs
        // to the enclosing routine, as it does in Rakudo.
        // A multi candidate run by its family's dispatcher value keeps the
        // dispatcher's context (`call_captured_multi_winner`): its `samewith`
        // re-dispatches the family, not this one candidate.
        let pushed_samewith_context = cc.is_routine
            && !cc.is_pointy_block
            && !data.is_bare_block
            && !self.samewith_context_is_family_of(data.name);
        if pushed_samewith_context {
            self.dispatch
                .push_samewith_callable_context(Value::sub_value(data.clone()));
        }
        let mut result = Ok(());
        let mut explicit_return: Option<Value> = None;
        let mut fail_bypass = false;
        // Track whether a break arm already resolved this frame's `let`/`temp`
        // saves, so the natural fall-through completion below can restore any
        // `temp` bindings the body introduced (e.g. `sub f { temp $x = ... }`
        // with no explicit return) instead of leaking them into the caller.
        let mut handled_let_saves = false;
        let polls = crate::vm::vm_poll::DispatchPolls::enter(cc);
        let frame_caller_code = self.current_code;
        // ADR-17790: a `start` body's own frame may park on an `await`
        // (`vm_task_park`); a resumed one continues where it parked.
        let claim = self.claim_task_root(data, cc, saved_stack_depth);
        let task_frame = !matches!(claim, super::vm_task_park::TaskRootClaim::No);
        let (mut ip, is_task_root) = self.task_frame_start(cc, claim, saved_stack_depth);
        let given_base = self.topic_state.inline_given_scopes.len();
        while ip < cc.ops.len() {
            // JIT entry (ADR-0004 J2): same hook as vm_call_named_inner.rs — at
            // body start, run the whole body natively when the chunk is hot and
            // Tier A-compilable; the native outcome threads through the same
            // match arms below. Closure bodies (pointy blocks, reduce/map
            // lambdas) are dispatched here rather than through the named-call
            // paths, so without this hook a closure-shaped hot loop never
            // entered the JIT at all.
            let step = if ip == 0
                && !is_task_root
                && let Some(r) = crate::vm::vm_jit::try_enter(self, cc, compiled_fns, polls)
            {
                ip = cc.ops.len();
                r
            } else {
                self.exec_one_ladder_polled(cc, &mut ip, compiled_fns, polls, given_base)
            };
            match step {
                Ok(()) => {}
                Err(mut e) if e.is_leave => {
                    let routine_key = crate::qualified::qualified(data.package, data.name);
                    let matches_frame = if let Some(target_id) = e.leave_callable_id() {
                        target_id == data.id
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
                        handled_let_saves = true;
                        result = Ok(());
                        break;
                    }
                    loan_env!(self, restore_let_saves(let_mark));
                    handled_let_saves = true;
                    result = Err(e);
                    break;
                }
                Err(e) if e.is_succeed() && !cc.lets_succeed_through(&e) => {
                    // `when`/`default` succeed signals are caught at the
                    // enclosing block boundary (sub, method, or pointy block)
                    // that lexically contains the `when`; any other body lets
                    // the signal reach the caller's `given` (see
                    // `CompiledCode::succeed_passes_through`).
                    let ret_val = e.return_value.unwrap_or(Value::NIL);
                    explicit_return = Some(ret_val.clone());
                    self.stack.truncate(saved_stack_depth);
                    self.stack.push(ret_val.clone());
                    self.resolve_frame_let_saves(let_mark, &ret_val);
                    handled_let_saves = true;
                    result = Ok(());
                    break;
                }
                Err(e) if e.is_supply_body_done() => {
                    // The `supply { ... }` desugar's own `done` terminator
                    // (`ast::Stmt::SupplyBodyDone`) always ends just the
                    // closure that raised it — the on-demand body lambda
                    // itself, or a nested `whenever` closure within it —
                    // regardless of whether that closure was created inside a
                    // sub or a method. Unlike a routine `return`, it never
                    // consults a target callable id.
                    let ret_val = Value::NIL;
                    explicit_return = Some(ret_val.clone());
                    self.stack.truncate(saved_stack_depth);
                    self.stack.push(ret_val);
                    // A `supply` body's own `done` terminator is not a failed
                    // exit; its Nil is a terminator, not a result value.
                    self.resolve_let_saves_on_success(let_mark, true);
                    handled_let_saves = true;
                    result = Ok(());
                    break;
                }
                Err(mut e)
                    if e.return_value.is_some()
                        && !e.is_yield_signal()
                        && !cc.lets_succeed_through(&e) =>
                {
                    // Non-routine closures (bare blocks, pointy blocks) are NOT
                    // return boundaries.  `return` inside them propagates up to
                    // the lexically enclosing routine (sub/method).
                    if !cc.is_routine {
                        // Only propagate if we can identify the target routine.
                        // If no target exists (e.g., supply block done+return),
                        // catch it locally.
                        let has_target = e.return_target_callable_id().is_some()
                            || data.env.callable_id().is_some();
                        if has_target {
                            if e.return_target_callable_id().is_none()
                                && let Some(id) =
                                    crate::runtime::return_target::return_target_in_env(&data.env)
                            {
                                e.set_return_target_callable_id(Some(id));
                            }
                            loan_env!(self, restore_let_saves(let_mark));
                            handled_let_saves = true;
                            result = Err(e);
                            break;
                        }
                        // No target: fall through to catch locally
                    }
                    // Routine closures: check if the return targets a specific
                    // callable; if so, only catch if it matches this closure.
                    if let Some(target_id) = e.return_target_callable_id()
                        && target_id != data.id
                    {
                        loan_env!(self, restore_let_saves(let_mark));
                        handled_let_saves = true;
                        result = Err(e);
                        break;
                    }
                    let ret_val = e.return_value.unwrap();
                    explicit_return = Some(ret_val.clone());
                    self.stack.truncate(saved_stack_depth);
                    self.stack.push(ret_val.clone());
                    self.resolve_frame_let_saves(let_mark, &ret_val);
                    handled_let_saves = true;
                    result = Ok(());
                    break;
                }
                Err(mut e) if e.is_fail() => {
                    if !cc.is_routine && e.fail_target_callable_id().is_none() {
                        e.set_fail_target_callable_id(
                            crate::runtime::return_target::return_target_in_env(&data.env),
                        );
                    }
                    if !cc.is_routine || e.fail_passes_frame(Some(data.id)) {
                        loan_env!(self, restore_let_saves(let_mark));
                        handled_let_saves = true;
                        result = Err(e);
                        break;
                    }
                    fail_bypass = true;
                    let failure = self.fail_error_to_failure_value(&e);
                    loan_env!(self, restore_let_saves(let_mark));
                    handled_let_saves = true;
                    self.stack.truncate(saved_stack_depth);
                    self.stack.push(failure);
                    result = Ok(());
                    break;
                }
                Err(mut e) => {
                    if is_task_root && self.frame_parks(&mut e, cc, &mut ip, saved_stack_depth) {
                        self.park_task_root_frame(data, cc, ip);
                    }
                    loan_env!(self, restore_let_saves(let_mark));
                    handled_let_saves = true;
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

        // Explicit drop (not left to fall out of scope) to restore
        // `current_package` here, at exactly the point the old manual
        // `self.set_current_package(saved)` ran -- everything below runs
        // under the caller's package, matching prior behavior. On a Rust
        // panic mid-loop above, the guard's `Drop` still runs during unwind
        // even though this line is never reached.
        if pushed_samewith_context {
            self.dispatch.pop_samewith_context();
        }
        let mut ret_val = if result.is_ok() {
            if self.stack.len() > saved_stack_depth {
                self.stack.pop().unwrap_or(Value::NIL)
            } else {
                Value::NIL
            }
        } else {
            Value::NIL
        };
        // A body ending in a `sub` declaration returns that Sub, as on the
        // named call path (#13040): a named routine called through its code
        // object (`&pw()`) runs here. Still under the callee's package, so
        // the declared routine's registry key resolves.
        if result.is_ok()
            && let Some(sub) = self.trailing_sub_decl_value(cc, &ret_val, compiled_fns)
        {
            ret_val = sub;
        }
        drop(pkg_guard);

        // Natural fall-through completion (no explicit return / break arm): a
        // body that ends with `temp $x = ...` must restore the `temp` binding
        // here, otherwise it leaks into the caller's scope, and a `let` whose
        // block produced an undefined value must be restored too (#7646).
        if !handled_let_saves {
            self.resolve_frame_let_saves(let_mark, &ret_val);
        }

        self.stack.truncate(saved_stack_depth);

        // Capture the block's final `$_` for the native rw-`.map` writeback. Read
        // it here — right after the body ran, before the env/locals re-sync below
        // and the frame pop — so `$_++`/`$_=`/`s///` mutations are visible. The
        // local slot is authoritative when `$_` compiled to a local; otherwise the
        // env carries it (SetGlobal `_` / the `__mutsu_rw_map_topic__` signal).
        if capture_rw_topic {
            let local_topic = cc
                .locals
                .iter()
                .position(|n| n == "_")
                .map(|i| self.locals[i].clone());
            self.async_state.rw_map_topic_capture = local_topic
                .or_else(|| self.env().get("_").cloned())
                .or_else(|| self.env().get("__mutsu_rw_map_topic__").cloned());
        }

        // Sync state variables back using scoped keys. Under the (B) per-store
        // env-write policy a plain-lexical `state $s = $s + 10` skips its env
        // mirror, so an env-first read would persist the pre-update value and the
        // state would never accumulate — read the live SLOT first (seeded from the
        // state store on entry, updated by the body's writes). A state var that IS
        // env-synced (folded into `needs_env_sync` — e.g. this frame runs a dynamic
        // `s///` whose replacement bumps the state by name) keeps its env mirror
        // current, and that env value is the one the replacement actually wrote;
        // read it env-first so the bump is not lost (its slot stays at the
        // pre-replacement value — roast state.t #16).
        for (slot, key) in &cc.state_locals {
            let local_name = &cc.locals[*slot];
            let slot_authoritative = !cc.needs_env_sync.get(*slot).copied().unwrap_or(false);
            let val = if slot_authoritative {
                self.locals
                    .get(*slot)
                    .cloned()
                    .unwrap_or_else(|| self.env().get(local_name).cloned().unwrap_or(Value::NIL))
            } else {
                self.env()
                    .get(local_name)
                    .cloned()
                    .unwrap_or_else(|| self.locals[*slot].clone())
            };
            let scoped_key = self.lexicals.scoped_state_key(*key);
            loan_env!(self, sync_state_var(scoped_key, val));
        }

        // Restore the previous state scope. Explicit drop (not left to fall
        // out of scope) so it happens at exactly the point the old manual
        // restore ran; on a Rust panic mid-loop above, the guard's `Drop`
        // still runs during unwind even though this line is never reached.
        drop(state_scope_guard);

        self.truncate_routine_stack(routine_base);
        self.pop_block();

        // Sync locals back to env so captured variable changes are visible.
        // Only captured variables that also occupy a local slot need this: a
        // non-captured local is strictly frame-local and is discarded when the
        // env is restored to `saved_env` below, while a captured variable not in
        // a slot is mutated through the env directly (SetGlobal). Restricting the
        // writeback to captured locals avoids an O(env) copy-on-write deep copy
        // per call for the common read-only closure (which has no captured
        // locals to flush at all).
        //
        // A forced outer capture (`forced_free_var_syms`) never owns a slot of
        // its name: the slot is a sigilless parameter or a nested block's own
        // `my` that merely shares the name (`{ { my $b = 3 }; $b }`), and the
        // captured binding is the env entry itself, written by name (#13396).
        for (i, local_name) in cc.locals.iter().enumerate() {
            // Pre-interned on both halves (#8302): the by-name form re-interned
            // the local's name for the probe AND allocated a fresh `String` for
            // the insert, per captured local, per call.
            let local_sym = cc.local_sym(i);
            if !local_name.is_empty()
                && data.env.contains_key_for(local_name, local_sym)
                && !local_sym.is_some_and(|sym| cc.forced_free_var_syms.contains(&sym))
            {
                let __v = self.locals[i].clone();
                self.env_mut().insert_for(local_name, local_sym, __v);
            }
        }

        // A scalar `is rw`/`is raw` parameter is bound to a slot-only local in
        // the body, so a `$x = ...` write never reaches env, and the
        // `apply_rw_bindings_to_env` below (which reads the param's value from
        // env to write it back to the caller's variable) would write the stale
        // bind-time value. Flush the scalar rw-param slots into env now, while
        // `self.locals` is still the callee's array — the same flush
        // `call_compiled_function_named_inner` does for the by-name call path.
        // `@`/`%` container params are excluded for the same reason as there:
        // their in-place mutations go through env by name already.
        if !rw_bindings.is_empty() {
            for (param_name, _source) in &rw_bindings {
                if param_name.starts_with(['@', '%', '&']) {
                    continue;
                }
                if let Some(slot) = cc.locals.iter().position(|n| n == param_name) {
                    // A body that rebound the param (`$p := ...`) detached it
                    // from the caller: write back its pre-rebind value (#10361).
                    let final_val = self
                        .rw_param_detached_value(slot)
                        .unwrap_or_else(|| self.locals[slot].clone());
                    // When the binder installed the param as a shared cell (an
                    // rw alias of the caller's container — the mechanism that
                    // lets a wrap chain's wrapper param, the callee param, and
                    // the caller variable all observe one write), store the
                    // body's final value THROUGH the cell rather than replacing
                    // it: a plain insert would sever every other alias, which is
                    // exactly how a callsame'd original's write went invisible
                    // to its wrapper's same-source rw param.
                    if let Some(ValueView::ContainerRef(cell)) =
                        self.env().get(param_name).map(Value::view)
                    {
                        let cell = cell.clone();
                        if !matches!(final_val.view(), ValueView::ContainerRef(ref incoming) if crate::gc::Gc::ptr_eq(&cell, incoming))
                        {
                            let updated = final_val.into_deref();
                            Value::store_through_cell(&cell, &updated);
                        }
                    } else {
                        self.env_mut().insert(param_name.clone(), final_val);
                    }
                }
            }
        }

        // An rw-argument call can update a captured lexical only by its source
        // name. Argument evaluation installs the dereferenced value in this
        // closure's overlay, hiding the ContainerRef stored in `data.env`; the
        // call-site drain has no local slot here from which to recover the cell.
        // Rejoin the overlay to the captured cell before merging the closure
        // state so both this closure's next invocation and its creator observe
        // the writeback.
        let pending_sources: rustc_hash::FxHashSet<Symbol> = self
            .coherence
            .pending_rw_writeback_sources
            .iter()
            .map(|name| Symbol::intern(name))
            .chain(self.coherence.pending_caller_var_writeback.iter().copied())
            .collect();
        for source in pending_sources {
            // Dynamic variables belong to the live dynamic frame, never to the
            // closure's lexical capture.
            if source.with_str(crate::env::is_dynamic_var_name) {
                continue;
            }
            // Only a lexical this body actually CAPTURED can be the source of
            // such a writeback. Both pending lists are process-wide and
            // retain-on-miss: `pending_caller_var_writeback` keeps a name until
            // some frame's `code` owns a local slot for it, and a name that no
            // frame can ever own (the implicit topic `_`, `$/`, `@_`, a package
            // or enum constant) is therefore retained for the rest of the run.
            // Without this gate every later closure call re-ran the rejoin for
            // those stale names, storing the CALLING frame's ambient value
            // through whatever cell the closure's captured env happened to hold
            // under that name -- a write the closure never performed.
            //
            // The topic is how that bites: a `.map`/`.grep` block's `$_` is the
            // source element's own container, so a closure created inside the
            // block (`Proxy.new(FETCH => method () { $v })` in URI::Query)
            // captures `_` bound to that element cell. Calling it later, from a
            // frame whose ambient `$_` is undefined, wrote `Any` straight into
            // the source array element. `data.env` alone cannot tell the two
            // apart: it is the whole captured enclosing env, not the set of
            // names this body reads. `free_var_syms` is exactly that set -- the
            // same gate the per-instance persistence loop below already uses.
            if !cc.capture_free_var_set().contains(&source) {
                continue;
            }
            let Some(updated) = self.env().get_sym(source).cloned() else {
                continue;
            };
            let Some(captured) = data.env.get_sym(source) else {
                continue;
            };
            // A capture that is not a cell has no state that outlives this
            // call (ADR-0055 slice 5): only a cell is rejoined.
            if let ValueView::ContainerRef(cell) = captured.view() {
                let cell = cell.clone();
                // A DIFFERENT cell in the live env means a nested callee
                // legitimately REBOUND the name (`$alias := $var` promotes /
                // rebinds it to the source's shared cell). The new binding
                // wins: re-installing the capture-time cell here severed the
                // fresh `:=` bind from every later source write (the
                // `lives-ok { bindit() }` chain in
                // t/bind-source-tracks-through-call-chain.t). Only a plain
                // (deref'd) overlay value is rejoined to the captured cell.
                match updated.view() {
                    // Same cell: nothing to rejoin. Different cell: the new
                    // binding stays.
                    ValueView::ContainerRef(_) => {}
                    _ => {
                        Value::store_through_cell(&cell, &updated);
                        self.env_mut()
                            .insert_sym(source, Value::container_ref(cell));
                    }
                }
            }
        }

        // A matching bare block is lexical, not a routine boundary: publish its
        // final match into the `$/` cell it captured from the scope where it was
        // written. A block without its own match must not publish a nested
        // routine's match into that scope.
        if !cc.is_routine
            && cc.sets_routine_state
            && let Some(captured) = data.env.get("/")
            && let ValueView::ContainerRef(cell) = captured.view()
            && let Some(current) = self.env().get("/").cloned()
        {
            Value::store_through_cell(&cell, &current.deref_container());
        }

        // A type capture named by the return type (`sub f(::T \t, $v --> T)`
        // called through its code object) is bound in this frame's env, so
        // resolve the spec before the caller's env comes back, as the named
        // call path does.
        let effective_return_spec = data
            .env
            .get_sym(crate::symbol::well_known::return_type())
            .and_then(|v| match v.view() {
                ValueView::Str(s) => Some(s.to_string()),
                _ => None,
            })
            .map(|spec| {
                self.resolve_return_spec_in(
                    data.package.as_str(),
                    &spec,
                    cc.return_written_type.as_deref(),
                )
            });

        // Environment writeback: merge changes back to caller
        let frame = self.pop_call_frame();
        let mut restored_env = frame.saved_env;
        self.pop_caller_env_with_writeback(&mut restored_env);
        loan_env!(
            self,
            drop_shared_aggregate_rw_bindings(&mut rw_bindings, &restored_env)
        );
        loan_env!(
            self,
            apply_rw_bindings_to_env(&rw_bindings, &mut restored_env)
        );
        // Slice F: record the caller-source names this `is rw` writeback touched
        // so the call-site op (which holds the caller's `code`) writes each new
        // value straight through to the caller's local slot, keeping it coherent
        // without the reverse `sync_locals_from_env` pull. The values land in
        // `restored_env`, which becomes `self.env` before this function returns.
        if !rw_bindings.is_empty() {
            self.coherence
                .pending_rw_writeback_sources
                .extend(rw_bindings.iter().map(|(_, source)| source.clone()));
        }

        // The full-env writeback below scans the entire working env (~100
        // entries) to propagate the closure's mutations back to the caller. It
        // is only needed when the closure actually changed something visible to
        // the caller: a free variable changed value (direct or transitive write),
        // it dirtied the env with a non-bookkeeping write (e.g. a sigilless
        // alias), it has rw parameters, or it modified a captured local. A
        // read-only *leaf* closure (the common map/grep/sort block) trips none of
        // these and skips the whole scan.
        //
        // The skip is only sound for a leaf closure (one that makes no calls,
        // i.e. `!cc.has_calls`). Once the body makes a call we cannot reason
        // locally about what got mutated: a nested method/closure call can write
        // *any* captured variable back into this frame's env -- including one that
        // is captured here but is not a free variable of this closure (so it is
        // invisible to the `free_changed` check). Two regressing shapes:
        //   * `{ $*OUT.write($buf) }` (advent2011) mutates the enclosing `$output`
        //     through the dynamically-dispatched `$*OUT.write` method closing over
        //     it.
        //   * `-> $blk, $v { $blk($v) }` forwards a call to a closure that mutates
        //     an outer lexical the forwarder never names.
        // `cc.has_calls` covers *every* call opcode (CallFunc/CallMethod/
        // CallOnValue/CallOnCodeVar/Hyper.../CallDefined/...) -- unlike
        // `has_env_writes`, which lists only some of them and so missed
        // `CallOnCodeVar` (the `$blk($v)` case).
        let free_changed = cc
            .free_var_syms
            .iter()
            .zip(free_at_entry.iter())
            .any(|(k, old)| free_var_changed(old.as_ref(), self.env().get_sym(*k)));
        // A writable parameter (sigilless `\a`, `is rw`, or `is raw`) bound to a
        // caller-provided container writes the mutation into this frame's env
        // under the *source container's* name (e.g. the synthetic `__mutsu_*`
        // var a hyper function-op injects, or a `$x` the caller passed by
        // reference). That source name is neither a free variable nor a
        // parameter, so the `free_changed`/`rw_bindings` checks miss it; the
        // env-scan below is what propagates it back to the caller. Force the
        // scan whenever the closure has such a parameter so the write-back is
        // not silently dropped for a non-mutating-looking frame (env_dirty may
        // be clear if a prior call reset it).
        let has_writable_params = data
            .param_defs
            .iter()
            .any(|pd| pd.sigilless || pd.traits.iter().any(|t| t == "rw" || t == "raw"));
        // `cc.has_env_writes` catches a body that writes a captured-outer lexical
        // by name (a `SetGlobal`/`AssignExpr` to a var that is captured but not
        // tracked in `free_var_syms`, e.g. an anonymous role-method `gist` doing
        // `$seen = 1`) — `free_changed` misses it, so without this the writeback
        // is silently dropped. A read-only leaf block (the common map/grep body)
        // has no env-write opcode and still skips the scan.
        let needs_caller_writeback = free_changed
            || has_captured_local
            || has_writable_params
            || !rw_bindings.is_empty()
            || cc.has_calls
            || cc.has_env_writes
            || self.control.inline_env_write_gen != inline_control_writes_at_entry;
        // Whether any closure-writeback metadata key (sigilless readonly/alias,
        // state-var, predictive-seq) may exist in any env. The common program
        // creates none, so this stays false and the per-call metadata scans
        // (and the `__mutsu_*` prefix checks below) are skipped entirely.
        let meta_possible = crate::env::closure_meta_keys_possible();
        if needs_caller_writeback {
            let underscore_sym = crate::symbol::wk::topic();
            let at_underscore_sym = crate::symbol::wk::positional_slurpy();
            // Nothing the closure bound is copied back (ADR-12529 §3, slice
            // 46): every write to a captured variable reaches it through a
            // shared cell -- a closure created while a match-time expression
            // runs gets its cell from `eval_block_value_inner`.
            // Slice F (env<->locals coherence): a closure that mutated a captured
            // outer variable (`@a.map({ $sum += $_ })`, `$blk()` closing over a
            // lexical) has just written the new value into `restored_env` (which
            // becomes `self.env` below). Record the changed free-var names that
            // are genuine caller lexicals so the call-site op — which holds the
            // caller's `code` — writes each value straight through to the caller's
            // local slot (`apply_pending_rw_writeback`), dropping the dependency on
            // the reverse `sync_locals_from_env` pull. Only changed free vars that
            // the caller actually has are recorded (a slot-less name is a harmless
            // no-op in the drain; a captured-only var is filtered out).
            if free_changed {
                for (k, old) in cc.free_var_syms.iter().zip(free_at_entry.iter()) {
                    if *k != underscore_sym
                        && *k != at_underscore_sym
                        && !param_names.contains(k)
                        && restored_env.contains_key_sym_through_callers(*k)
                        && free_var_changed(old.as_ref(), self.env().get_sym(*k))
                    {
                        self.coherence
                            .pending_rw_writeback_sources
                            .push(k.resolve().to_string());
                    }
                }
            }
        }
        // Write back readonly/alias metadata for captured variables that were
        // modified inside the closure (e.g. `$a := $arg` where `$a` is captured).
        // Only free variables can be modified by the body, so restrict the
        // (format!-heavy) metadata scan to them instead of the whole captured env.
        // Skipped wholesale when no sigilless/alias/predictive metadata has ever
        // been created (the common case) -- `meta_possible` gates the per-free-var
        // `format!`s and the env-wide `merge_sigilless_alias_writes` scan.
        if meta_possible {
            for captured_sym in &cc.free_var_syms {
                // Both keys are memoized per name symbol, so this probe costs a
                // `Symbol -> Symbol` lookup instead of two `format!`s and their
                // malloc/free pair per free variable per call (#7571).
                //
                // `insert_sym` skips `env::note_env_key`, which is sound here:
                // a key only reaches the insert after `get_sym` FOUND it in a
                // live env, so whoever created it already flipped the
                // `CLOSURE_META_KEY_SEEN` / `SIGILLESS_READONLY_KEY_SEEN`
                // latches — and this whole block is gated on the first of them
                // being set (`meta_possible`) in the first place.
                // A name no env ever held a marker for is skipped without
                // building its key or probing the env (the per-name bitsets of
                // `env::sigilless_readonly_key_possible_for` and
                // `sigilless_alias_index`, #21149).
                if crate::env::sigilless_readonly_key_possible_for(*captured_sym) {
                    let readonly_key =
                        crate::runtime::runtime_var_meta::sigilless_readonly_key_for_sym(
                            *captured_sym,
                        );
                    if let Some(v) = self.env().get_sym(readonly_key).cloned() {
                        restored_env.insert_sym(readonly_key, v);
                    }
                }
                let alias_key =
                    crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(*captured_sym);
                if crate::sigilless_alias_index::alias_key_possible(alias_key)
                    && let Some(v) = self.env().get_sym(alias_key).cloned()
                {
                    restored_env.insert_sym(alias_key, v);
                    self.lexicals.mark_sigilless_alias_seen();
                }
            }
            self.merge_sigilless_alias_writes(&mut restored_env, self.env());
        }

        // Only run the state-variable sync and cleanup when the closure
        // references captured variables that may be state vars.  This avoids the
        // per-call overhead for simple closures in hot loops.  The `meta_possible`
        // gate skips the per-free-var `__mutsu_state_key::<name>` lookups
        // entirely for programs with no state variables.
        if meta_possible && crate::env::state_meta_keys_possible() && !cc.free_var_syms.is_empty() {
            // Update state variable storage when closures modify captured
            // state variables.  The metadata key "__mutsu_state_key::<name>"
            // maps the variable name to its state storage key (set by
            // StateVarInit in the declaring scope).
            for k in &cc.free_var_syms {
                let meta_key = crate::runtime::runtime_var_meta::state_meta_key_for_sym(*k);
                let state_key = self.env().get_sym(meta_key).and_then(|v| match v.view() {
                    ValueView::Str(s) => Some(Self::state_key_from_display(&s)),
                    _ => None,
                });
                if let Some(state_key) = state_key
                    && let Some(val) = self.env().get_sym(*k).cloned()
                {
                    loan_env!(self, set_state_var(state_key, val));
                }
            }
        }

        // The closure's own locals need no clean-up from the caller's env. A
        // local is removed only when no tier of `restored_env` holds it
        // (`contains_key_sym_through_callers` is false): a visible name is the
        // caller's own binding, which removing would delete (#8540). A name no
        // tier holds has nothing to remove, so the removal is a no-op, and the
        // per-local probes cost ~2k instructions per local on every closure
        // call (a NativeCall `$!do` call paid ~20k). Debug builds still run
        // the probes and assert the removal changes nothing, so a tier the
        // probe misses would surface in the test suite.
        #[cfg(debug_assertions)]
        for (idx, local_name) in cc.locals.iter().enumerate() {
            if local_name.is_empty() || local_name.starts_with("__mutsu_") {
                continue;
            }
            let removed = match cc.local_sym(idx) {
                Some(sym) => (!data.env.contains_key_sym(sym)
                    && !param_names.contains(&sym)
                    && !restored_env.contains_key_sym_through_callers(sym))
                .then(|| restored_env.remove_sym(sym))
                .flatten(),
                None => (!data.env.contains_key(local_name)
                    && restored_env.get_through_callers(local_name).is_none())
                .then(|| restored_env.remove(local_name))
                .flatten(),
            };
            debug_assert!(
                removed.is_none(),
                "closure local `{local_name}` was visible to remove although no caller tier held it"
            );
        }

        // Freeze any END phaser registered during this call against the frame
        // that is about to die: a name the callee env holds that `restored_env`
        // does not is one this frame takes with it, so the phaser's captured
        // copy is its last surviving binding. Names that propagate stay
        // unfrozen and keep reading live. This runs before the `_for_keys`
        // refresh below, which covers the complementary case (a *captured* outer
        // name the body mutated, which stays live in the caller).
        if self.control.end_phaser_capture_mark() > end_phaser_mark_before {
            let current = self.clone_env();
            let dying: crate::runtime::NameSet = current
                .keys()
                .filter(|k| !restored_env.contains_key_sym_through_callers(**k))
                .copied()
                .collect();
            self.control
                .update_end_phaser_envs(end_phaser_mark_before, &current, &dying);
        }

        // A by-name write whose target name only exists at run time (`$::($n) = v`,
        // an `EVAL`'d `$a = 32`) is invisible to every filter of the writeback loop
        // above, so it would die with this frame. Carry it into the caller env; the
        // call site's `apply_pending_caller_var_writeback` then refreshes the slot in
        // whichever frame actually declares the lexical.
        {
            let callee_private =
                |n: &str| cc.locals.iter().any(|l| l == n) && !data.env.contains_key(n);
            self.propagate_pending_caller_writes(&mut restored_env, &callee_private);
        }

        // The names the END-phaser refresh below has to consider: the captured
        // names this call can have CHANGED in the caller. Collected here, while
        // `self.env()` is still the callee frame, because the refresh itself has
        // to read the restored caller env.
        //
        // Every caller-visible write a closure call makes passes through this
        // frame's own overlay tier — the writeback loop above is an iteration of
        // exactly that tier, and a value that never reached it cannot have
        // reached `restored_env` either. So the overlay's own keys bound the
        // set, and after a `use Test` that is ~6 names against the capture's
        // ~35 (#7565). Three things widen it back:
        //
        // * `cc.free_var_syms`, because a slot-authoritative write to a free
        //   variable need not have mirrored into `env` at all (the `(B)`
        //   per-store skip in `vm_var_assign_set_local.rs`);
        // * a by-name write whose target only exists at run time (an `EVAL`'d
        //   `$a = 32`), which `propagate_pending_caller_writes` merges from a
        //   side channel rather than from the overlay;
        // * a resume-safe CONTROL handler's write into an ancestor frame.
        //
        // The last two fall back to the whole capture, as does a frame whose
        // env is not a scoped overlay at all (then `keys()` is the whole env,
        // so the narrowing would cost more than it saves).
        let end_refresh_keys: Vec<Symbol> =
            if self.control.has_end_phasers() && data.env.len_upper_bound() > 0 {
                if self.coherence.pending_runtime_name_writes.is_empty()
                    && self.control.inline_env_write_gen == inline_control_writes_at_entry
                    && self.env().len() < data.env.len_upper_bound()
                {
                    let captured = data.env.inner();
                    // Not sized up front: almost every call keeps no name at
                    // all (a `use Test` file's closure calls do not), and an
                    // empty `Vec` allocates nothing, where a pre-sized one paid
                    // an allocation and a free per closure return (#7565).
                    let mut keys = Vec::new();
                    // The same set either way: the captured names this frame's
                    // overlay or free variables name. Walk the smaller side,
                    // since each step is a hash probe of the other; a closure
                    // created in a routine captures a name or two against an
                    // overlay holding its parameters and `$_`/`$/`/`$!`
                    // (#7565).
                    let env = self.env();
                    if captured.len() < env.len() + cc.free_var_syms.len() {
                        keys.extend(captured.keys().copied().filter(|k| {
                            env.keys_contain_sym(*k)
                                || (!cc.free_var_syms.is_empty()
                                    && cc.capture_free_var_set().contains(k))
                        }));
                    } else {
                        keys.extend(
                            env.keys()
                                .copied()
                                .chain(cc.free_var_syms.iter().copied())
                                .filter(|k| captured.contains_key(k)),
                        );
                    }
                    keys
                } else {
                    data.env.written_name_candidates()
                }
            } else {
                Vec::new()
            };

        *self.env_mut() = restored_env;

        // After a closure returns, update captured envs of END phasers for
        // variables that the closure captures (and may have modified).  This
        // ensures END phasers see the final values rather than stale copies.
        // Only update keys matching the closure's captured variable names to
        // avoid overwriting unrelated captured lexicals in other END phasers.
        // `end_phasers_watch_any` is the guard, not an optimization detail: the
        // update itself is a no-op unless some phaser captured one of these
        // names, and asking first is what keeps the `clone_env()` flatten below
        // off every closure return in a program that merely declares an `END`
        // (#7565).
        if !end_refresh_keys.is_empty() && self.control.end_phasers_watch_any(&end_refresh_keys) {
            // The refresh reads the live env ONE KEY AT A TIME
            // (`current_env.get_sym`), and a scoped env's `get_sym` already
            // walks its parent chain — so it needs the full lexical *view*, not
            // a flat *map*. Loaning the live env out and back is O(1) where the
            // `clone_env()` flatten that used to stand here was a whole-scope
            // map clone (plus its drop) on every closure return: 5.6k
            // instructions per iteration of a loop in a file that had done
            // nothing but `use Test` (#7565).
            let current = self.take_env();
            self.control
                .update_end_phaser_envs_for_keys(&end_refresh_keys, &current);
            self.set_env(current);
        }

        match result {
            Ok(()) if fail_bypass => Ok(ret_val),
            Ok(()) => {
                // For closures, absorb `return` — don't re-propagate as error.
                // It still reaches the finalizer as a `return`: a definite
                // return value (`sub (--> False) { if $x { return True } }`)
                // replaces only a body that falls off its end (#20536).
                let result = match explicit_return {
                    Some(value) => Err(RuntimeError::return_signal(value)),
                    None => Ok(ret_val),
                };
                let finished = loan_env!(
                    self,
                    finalize_return_with_spec(result, effective_return_spec.as_deref())
                );
                if !cc.is_routine {
                    return finished;
                }
                self.with_returning_frame(finished, || {
                    super::vm_return_check_frame::ReturningRoutine::of_closure(data, cc)
                })
            }
            Err(e) => Err(e),
        }
    }
}

fn is_forced_outer_scalar_param(cc: &CompiledCode, sym: crate::symbol::Symbol) -> bool {
    cc.forced_free_var_syms.contains(&sym) && cc.param_locals.contains(&sym)
}

/// Extract nominal type from a coercion-type string (e.g. `"Bool(Mu)"` → `"Mu"`).
fn nominal_type_for_closure(tc: &str) -> &str {
    crate::type_smiley::split_coercion(tc).map_or(tc, |(_, source)| source)
}

/// Whether a captured free variable's binding CHANGED across a closure call,
/// comparing its value at entry with its value at exit.
///
/// Plain `!=` is the wrong test. `Value`'s equality is Raku's *semantic*
/// equality, and a `does` mixin is equal to the value it wraps — so
/// `$x does R` inside the closure left `entry=Hash now=Mixin` reported as
/// **unchanged**, the name landed in `unchanged_free`, and the writeback
/// skipped it. `lives-ok { $a does role { has $.cool } }` therefore never
/// reached the caller (`roast/S14-roles/anonymous.t`,
/// `S14-roles/parameterized-mixin.t`).
///
/// A change of *representation* is a change even when the two compare equal,
/// so the discriminant is checked first. That only ever adds writebacks the
/// old test missed, and each of them is a genuine mutation.
fn free_var_changed(entry: Option<&Value>, now: Option<&Value>) -> bool {
    match (entry, now) {
        (None, None) => false,
        // The same binding is unchanged; checking it first also keeps a
        // lazy Match (a substitution block's `$0`) unforced, as `view()`
        // would materialize it.
        (Some(a), Some(b)) if a.same_binding(b) => false,
        (Some(a), Some(b)) => {
            std::mem::discriminant(&a.view()) != std::mem::discriminant(&b.view()) || a != b
        }
        _ => true,
    }
}

/// True when `p` is a plain positional parameter name as stored in
/// `SubData::params` for a pointy/bare block — a bare identifier with no sigil,
/// twigil, or placeholder/named prefix. Such a param is bound by position and
/// can be force-set to the map topic; placeholder (`^a`) / named (`:x`) /
/// aggregate (`@a`,`%h`) params cannot and must fall back to the interpreter.
pub(super) fn is_plain_positional_param(p: &str) -> bool {
    p.chars()
        .next()
        .is_some_and(|c| c.is_ascii_alphabetic() || c == '_')
        && p != "_"
}

/// Whether a declared parameter — or one nested in its sub-signature — binds
/// the topic `$_` (`-> ($_, $n)`, `-> $_`).
fn param_def_binds_topic(pd: &crate::ast::ParamDef) -> bool {
    pd.name == "_"
        || pd.name == "$_"
        || pd
            .sub_signature
            .iter()
            .chain(pd.outer_sub_signature.iter())
            .flatten()
            .any(param_def_binds_topic)
}
