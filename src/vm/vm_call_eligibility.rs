use super::*;
use crate::value::ValueMap;

impl Interpreter {
    /// Switch `current_package` to a compiled routine's declaring package for the
    /// duration of its body, returning the previous package to restore on exit
    /// (`None` when no switch was needed). This is what makes package-scoped
    /// variable resolution (`our $x` / a `package { my $x }` lexical read or
    /// written from inside the routine) work on EVERY dispatch path — fast, light,
    /// positional-light — not just the OTF/named path that already set it. The
    /// gate (real, non-mangled, non-GLOBAL package) keeps the hot GLOBAL-function
    /// path (fib, ...) free of any lock/string churn: it returns `None` cheaply.
    ///
    /// Only the cheap half of that gate is inlined here (the routine's memoized
    /// package symbol against the two "no package" ids); the `"::&"` check and the two
    /// `String` clones live in the outlined slow half, so a GLOBAL routine's
    /// call site does not even pay a call.
    #[inline]
    pub(super) fn enter_routine_package(&mut self, cf: &CompiledFunction) -> RoutinePackageSave {
        // ADR-20766: a unit-level routine sees the unit's routines, not a
        // mainline block's (`runtime/block_routine_shadow.rs`).
        let view = self.enter_routine_view(&cf.code);
        if crate::qualified::is_global_package(cf.package_sym()) {
            return RoutinePackageSave {
                view,
                ..RoutinePackageSave::default()
            };
        }
        RoutinePackageSave {
            view,
            ..self.enter_routine_package_outlined(cf)
        }
    }

    /// The saved package is carried as a `Symbol`, not a `String`: reading the
    /// current one is then a relaxed atomic load off the `current_package_sym`
    /// mirror instead of a `RwLock` read plus a `String` clone, and the target
    /// comes from `CompiledFunction::package_sym`, interned once per routine.
    /// This used to go through the by-name `set_current_package`, which
    /// re-hashed the declaring package — `Bench::Light::Path`, `JSON::Fast` —
    /// on entry AND again on the restore, so a light call into any module sub
    /// paid two `Symbol::intern`s and four `String` allocations for a value
    /// both sides already had interned (#8686 Phase 1).
    ///
    /// **Entering the package that is already current costs nothing.** The
    /// switch is skipped, and so is the restore below while nothing has moved
    /// it — the dominant hot shape is a routine calling a sibling in its own
    /// package, where both writes put back the value that was already there.
    #[inline(never)]
    fn enter_routine_package_outlined(&mut self, cf: &CompiledFunction) -> RoutinePackageSave {
        // Memoized on the routine rather than re-scanned per call: with the
        // redundant `current_package` writes gone, this substring scan over
        // the declaring package name was all that remained of this function's
        // cost -- see `CompiledFunction::package_is_routine_scoped`.
        if cf.package_is_routine_scoped() {
            return RoutinePackageSave::default();
        }
        let saved = self.current_package_sym();
        debug_assert_eq!(
            saved.as_str(),
            self.current_package(),
            "current_package and its `current_package_sym` mirror diverged; the \
             restore below rebuilds the string from the symbol, so the two must \
             agree (see #7576)"
        );
        let target = cf.package_sym();
        if target != saved {
            self.set_current_package_sym(target);
        }
        // A class-body `my` static is the whole scope of its name for the
        // class's routines, a class-scoped `sub` included: a same-named
        // lexical of the calling frame (visible only because the env is
        // flattened) must not shadow it, as it must not for a method (see
        // `inject_class_body_statics`). The previous bindings are handed back
        // for `leave_routine_package` to restore.
        let statics = if self.class_has_package_lexicals(&cf.package) {
            let mut shadowed = Vec::new();
            self.inject_class_body_statics_saving(&cf.package, &mut shadowed);
            Some(shadowed.into_boxed_slice())
        } else {
            None
        };
        RoutinePackageSave {
            package: Some(saved),
            statics,
            view: Default::default(),
        }
    }

    /// Restore the package saved by [`Self::enter_routine_package`].
    ///
    /// Writes only when the package actually differs from the saved one, which
    /// covers both the skipped switch above and a body that never moved it.
    /// The restore itself is unconditional in effect — if the body *did* move
    /// `current_package`, this puts it back exactly as before — so no caller
    /// has to know whether the entry switched anything.
    #[inline]
    pub(super) fn leave_routine_package(&mut self, saved: RoutinePackageSave) {
        self.leave_routine_view(saved.view);
        if let Some(shadowed) = saved.statics {
            self.restore_class_body_statics(shadowed.into_vec().into_iter());
        }
        if let Some(sym) = saved.package
            && sym != self.current_package_sym()
        {
            self.set_current_package_shared_sym(sym);
        }
    }

    /// Install the `state` scope a named routine's body must run under, matching
    /// `call_compiled_function_named_inner`: its REGISTRATION clone id, so a
    /// nested named sub re-initializes per enclosing call while a top-level
    /// one's state persists. Returns the previous scope for
    /// [`Self::leave_routine_state_scope`].
    ///
    /// Free for a state-free body (the overwhelmingly common case) — the env
    /// probe only runs when the routine actually has `state` variables, which is
    /// what keeps this affordable on the fast call path.
    pub(super) fn enter_routine_state_scope(
        &mut self,
        cf: &CompiledFunction,
        fn_name: &str,
        fn_name_sym: crate::symbol::Symbol,
    ) -> Option<Option<crate::state_scope::StateScopeId>> {
        if cf.code.state_locals.is_empty() || fn_name.is_empty() {
            return None;
        }
        // Both halves are already interned (the routine's cached package
        // symbol, the call site's name symbol): re-interning their text cost
        // two string hashes per call of a routine with a `state` (#7573).
        debug_assert!(fn_name_sym == crate::symbol::Symbol::intern(fn_name));
        let key = crate::meta_ns::MetaNs::CallableId.key_pair(cf.package_sym(), fn_name_sym);
        let id = self
            .registration_callable_id(key)
            .map(|i| (i as u64).into());
        let saved = self.lexicals.state_scope_id.get();
        if id.is_some() {
            self.lexicals.state_scope_id.set(id);
        }
        Some(saved)
    }

    /// Restore the scope saved by [`Self::enter_routine_state_scope`].
    pub(super) fn leave_routine_state_scope(
        &mut self,
        saved: Option<Option<crate::state_scope::StateScopeId>>,
    ) {
        if let Some(prev) = saved {
            self.lexicals.state_scope_id.set(prev);
        }
    }

    /// Check if a compiled function is eligible for the fast call path.
    /// Returns true for simple functions that don't need the full call machinery.
    pub(super) fn is_fast_call_eligible(cf: &CompiledFunction, fn_name: &str) -> bool {
        cf.params.is_empty()
            && cf.param_defs.is_empty()
            && !cf.is_cached
            // A return type that names nothing an activation binds is
            // resolved through the routine's own cache and checked on the
            // way out (ADR-21102 §2.5, `finish_fast_return`). Any other
            // spec keeps the full call path.
            && (cf.return_type.is_none() || Self::fast_return_spec_ok(cf))
            && !fn_name.is_empty()
            // NOTE: `state` variables are allowed here. A `state` store key is
            // scoped by the routine's REGISTRATION clone id (a nested named sub
            // must re-initialize per enclosing call), which this path now
            // resolves and installs itself — see `enter_routine_state_scope`.
            // Excluding them instead was affordable while only an explicit
            // `state` reached it; a bare `$` is one too, so the exclusion
            // demoted every routine containing a `$` to the full call path.
            // A `once` needs the clone-id setup only the full call path performs.
            && !cf.code.has_once
            // A body observing its caller frame (callframe / CALLER::) needs the
            // frame-pushing path, or introspection resolves to the grand-caller.
            && !cf.code.uses_callframe
            // `samewith` needs the samewith context only the full path pushes.
            && !cf.code.uses_samewith
            // `nqp::usecapture` needs the capture only the full paths record.
            && !cf.code.uses_capture
            // A body that declares an inner sub (`my sub`, `proto`, ...)
            // relies on the full call path's routine-registry
            // snapshot/restore to take the declaration away again on return;
            // the fast path skips that entirely, which otherwise permanently
            // leaks the inner routine's registration into the enclosing
            // scope after the very first call (issue #9080). A body whose inner
            // code is closures (or calls on code values) gets a root of its own
            // named after the routine (`name_light_closure_frame`, ADR-20479).
            && (!cf.has_inner_subs || cf.inner_subs_are_closures)
    }

    /// Whether the fast path may serve `cf`'s declared return type: one that
    /// names nothing an activation binds (`return_spec_capture_free`,
    /// ADR-21102 §2.1), so the routine's per-generation cache resolves it,
    /// declared in a package the routine itself names (the full path falls
    /// back to the caller's package otherwise). The check itself runs in
    /// [`Self::finish_fast_return`].
    // Cost: O(1).
    #[inline]
    pub(super) fn fast_return_spec_ok(cf: &CompiledFunction) -> bool {
        cf.return_spec_capture_free && !cf.package.is_empty() && !cf.package_is_routine_scoped()
    }

    /// Check if a compiled function is eligible for the light call path.
    /// The light call skips the heavyweight env clone/restore, Sub value
    /// creation, block/routine push, and callable_id lookup. It does inline
    /// argument binding (via the precomputed `NamedCallPlan`) with minimal
    /// overhead.
    ///
    /// Covers signatures with at least one named parameter — all-named or
    /// mixed positional+named. (All-positional signatures take the
    /// positional-light path instead; keeping them out of this one preserves
    /// the existing routing.) Positional parameters are held to the
    /// positional-light rules (no optionals/sub-signatures, fast-checkable
    /// type constraints, plain `$` scalars only); named parameters to the
    /// prior all-named light rules. Legacy placeholder params (`cf.params`)
    /// never coexist with a non-empty `param_defs`, so they stay excluded.
    /// Whether named parameter `pd` is a plain rename onto scalar variables:
    /// `:color(:$colour)`, `:color($c)`, or a chain of them
    /// (`:m(:matrix(:$c))`), with no type, default, `where`, trait or
    /// destructuring anywhere in it. The light named bind handles exactly
    /// that shape (`NamedParamBind::rename`); anything else in a
    /// sub-signature needs the general binder.
    // Cost: O(d), d = parameters in the rename chain.
    fn is_plain_scalar_rename(pd: &crate::ast::ParamDef) -> bool {
        fn plain(p: &crate::ast::ParamDef) -> bool {
            p.type_constraint.is_none()
                && p.default.is_none()
                && p.where_constraint.is_none()
                && p.no_traits()
                && !p.slurpy
                && !p.double_slurpy
                && !p.optional_marker
                && !p.sigilless
                && !p.is_invocant
                && p.code_signature.is_none()
                && p.captured_type_name().is_none()
                && p.outer_sub_signature.is_none()
        }
        pd.named_alias
            && pd.type_constraint.is_none()
            && pd.default.is_none()
            // `:x($r) ($a, $b)` also destructures the value.
            && pd.outer_sub_signature.is_none()
            && pd.sub_signature.as_ref().is_some_and(|sub| {
                sub.len() == 1
                    && sub.iter().all(|p| {
                        plain(p)
                            && match &p.sub_signature {
                                // A further rename level of the chain.
                                Some(_) => p.named && Self::is_plain_scalar_rename(p),
                                // The leaf: a plain `$` variable, whose name
                                // the AST keeps without its sigil.
                                None => {
                                    !p.name.is_empty()
                                        && !p
                                            .name
                                            .starts_with(['@', '%', '&', '*', '!', '.', ':', '$'])
                                        && Self::attr_twigil_base(&p.name).is_none()
                                }
                            }
                    })
            })
    }

    pub(super) fn is_light_call_eligible(cf: &CompiledFunction, fn_name: &str) -> bool {
        !fn_name.is_empty()
            // The return spec is finished by `light_finish_return`, which only
            // knows a fast type or a definite constant (as the positional-light
            // gate below).
            && (cf
                .return_type
                .as_deref()
                .is_none_or(Self::is_fast_return_type_name)
                || cf.return_definite_const.is_some()
                // A capture-free spec goes through the routine's return-spec
                // cache (`light_cached_return_spec`, ADR-21102 §2.5).
                || Self::fast_return_spec_ok(cf))
            && !cf.is_cached
            && cf.code.state_locals.is_empty()
            && !cf.is_rw
            && !cf.is_raw
            && !cf.empty_sig
            // A `once` needs the clone-id setup only the full call path performs.
            && !cf.code.has_once
            // callframe / CALLER:: need the frame-pushing path (see fast path).
            && !cf.code.uses_callframe
            // `samewith` needs the samewith context only the full path pushes.
            && !cf.code.uses_samewith
            // `nqp::usecapture` needs the capture only the full paths record.
            && !cf.code.uses_capture
            // A body that declares an inner sub (`my sub`, `proto`, ...)
            // relies on the full call path's routine-registry
            // snapshot/restore to take the declaration away again on return;
            // the light path skips that entirely, which otherwise
            // permanently leaks the inner routine's registration into the
            // enclosing scope after the very first call (issue #9080).
            // A body whose only inner code is closures gets a light frame
            // of its own (`name_light_closure_frame`, ADR-20479 D1), as on
            // the positional-light path (#17497).
            && (!cf.has_inner_subs || cf.inner_subs_are_closures)
            && !cf.param_defs.is_empty()
            && cf.param_defs.iter().any(|pd| pd.named)
            // A `$self` parameter binds the reserved `LEX_SELF` lexical, which
            // the light named bind (keyed by the parameter's own name) cannot
            // reach; the general binder does.
            && !cf.param_defs.iter().any(|pd| pd.declares_self_lexical())
            && cf.param_defs.iter().all(|pd| {
                // A named parameter may carry a fast type and a constant
                // default: `NamedFast` is the plan the method fast path uses
                // for exactly that shape, and the light bind below applies it.
                let named_fast = if pd.named {
                    crate::runtime::named_fast_fill(pd)
                } else {
                    None
                };
                let common = pd.where_constraint.is_none()
                    && !pd.slurpy
                    && !pd.double_slurpy
                    && (pd.default.is_none()
                        || named_fast.as_ref().is_some_and(|fill| fill.is_some())
                        // A default that is an earlier positional (`:$t = $n`)
                        // binds that slot's value, checked like a passed one.
                        || (named_fast.is_some()
                            && crate::ast::default_reads_earlier_positional(&cf.param_defs, pd)
                                .is_some()))
                    && pd.code_signature.is_none()
                    && !pd.sigilless
                    && !pd.is_invocant
                    // A `::T` capture has to be BOUND, which only the general
                    // binder does. It used to be excluded by the
                    // `is_fast_type_name` test below, because the capture lived
                    // in `type_constraint` as `"::T"`; now it is its own field
                    // and the gate has to name it (#7984).
                    && pd.captured_type_name().is_none()
                    && pd.no_traits()
                    // An attributive parameter (`$!x`/`$.x`/`:$!x`, #8452)
                    // binds straight to `self`'s attribute cell, which only
                    // the general binder's post-bind mirror step performs
                    // (`mirror_attributive_params_to_cell`, called from
                    // `call_compiled_function_named_inner`). Excluded here so
                    // such a sub always takes that path.
                    && Self::attr_twigil_base(&pd.name).is_none();
                if !common {
                    return false;
                }
                if pd.named {
                    // Named aggregate destructuring (`:@a [$first, *@rest]`)
                    // needs the general binder to unpack the value. The light
                    // named plan only binds alias leaves to the whole value,
                    // which would make every destructured scalar see the
                    // original array and would skip inner slurpies.
                    // Named container parameters (`:@a`, `:%h`, `:&cb`) also
                    // need the general binder: `%h` materializes nested named
                    // pairs into a Hash, while the light path would bind the
                    // nested Pair itself.
                    // A dynamic named parameter (`:$*x`) must be published
                    // where a callee's `$*x` lookup finds it, which only the
                    // general binder does -- as for a positional `$*x` below.
                    // A plain rename (`:color(:$colour)`) is no destructuring:
                    // the named plan binds its scalar leaves to the value
                    // (`NamedParamBind::rename`).
                    (pd.type_constraint.is_none() || named_fast.is_some())
                        && (pd.sub_signature.is_none() || Self::is_plain_scalar_rename(pd))
                        && !pd.name.starts_with(['@', '%', '&', '*'])
                } else {
                    // Positional params in a mixed signature: the
                    // positional-light constraints (see
                    // `is_positional_light_call_eligible`).
                    !pd.optional_marker
                        && pd.sub_signature.is_none()
                        && pd
                            .type_constraint
                            .as_deref()
                            .is_none_or(Self::is_fast_type_name)
                        && !pd.name.starts_with('@')
                        && !pd.name.starts_with('%')
                        // A plain `&c` binds its Callable into the sigiled
                        // slot, checked as `ImplicitCallable`; a typed one
                        // (`Int &x`) constrains the routine's return type,
                        // which only the general binder checks.
                        && !(pd.name.starts_with('&') && pd.type_constraint.is_some())
                        && !pd.name.starts_with("__")
                        && !pd.name.starts_with('*')
                        && pd.name != "_"
                }
            })
    }

    /// The positional argument count an owned argument vector presents to the
    /// light bind: its length minus the synthetic `__mutsu_test_callsite_line`
    /// marker the parser appends to a parenthesized zero-argument call, which
    /// [`Interpreter::call_compiled_function_positional_light`] filters out
    /// before binding. Only the cold call sites that hold such a vector need
    /// this; the hot cached dispatch already knows from its own argument scan
    /// whether a marker is present.
    pub(crate) fn positional_light_argc(args: &[Value]) -> usize {
        args.iter()
            .filter(|v| !Self::is_callsite_line_marker(v))
            .count()
    }

    /// Whether this call supplies every positional of a routine that the
    /// light paths may serve *only* at full arity
    /// ([`CompiledFunction::light_full_arity_only`]).
    ///
    /// Kept as one function because two very different call sites must agree
    /// on it: [`Interpreter::is_positional_light_call_eligible`], which decides
    /// whether to install a `pos_light_call_cache` entry, and the cached
    /// dispatch itself, which re-checks per call because that cache is keyed by
    /// NAME — one entry serves every arity the call sites use, so a routine
    /// admitted by `f(1, 2)` would otherwise be served at `f(1)` too, where the
    /// light bind has no value to give the omitted parameter and would raise
    /// "Too few positionals" for a call the general binder defaults happily.
    ///
    /// `argc` excludes the synthetic callsite-line marker; see
    /// [`Interpreter::call_compiled_function_positional_light_at`]'s
    /// precondition. `args` is the call's argument slice, which may still
    /// carry that marker — a marker-bearing call is by construction a
    /// parenthesized ZERO-argument call, so it fails the arity test first and
    /// never reaches the `Pair` scan below.
    ///
    /// The `Pair` scan is what keeps this admission from changing any answer.
    /// The light bind takes every argument positionally, so it binds a named
    /// argument to a positional parameter where rakudo rejects the call:
    /// `sub f($x, $y = 2) { }; f(1, :verbose)` answers `1/verbose` here and
    /// "Unexpected named argument" in rakudo. That bug predates this admission
    /// and is not widened by it — a routine with a non-constant default has
    /// always taken the general binder, which gets the call right, so refusing
    /// a `Pair`-carrying call leaves its behaviour exactly as it was. The scan
    /// cannot distinguish `f(1, :verbose)` from a legitimate positional `Pair`
    /// (`f(1, (y => 2))`), so it conservatively refuses both; the second merely
    /// forgoes a speedup. Run only for a flagged routine, and only once arity
    /// matches.
    #[inline]
    pub(super) fn positional_light_full_arity_call(
        cf: &CompiledFunction,
        argc: usize,
        args: &[Value],
    ) -> bool {
        cf.light_full_arity_only
            && cf
                .param_local_slots
                .as_ref()
                .is_some_and(|slots| slots.len() == argc)
            && !args
                .iter()
                .any(|v| matches!(v.view(), ValueView::Pair(..) | ValueView::ValuePair(..)))
    }

    /// ADR-0109 (#8686 Phase 2) §2: whether every `is rw` positional
    /// parameter's argument at THIS call is a shape the positional-light
    /// path may actually alias. A signature-level check
    /// (`is_positional_light_call_eligible`'s trait clause) cannot answer
    /// this — the same routine can be called with a plain lexical in one
    /// place and a subscript/literal/method result in another — so this is
    /// re-derived per call, exactly like `positional_light_full_arity_call`:
    /// both the two cold eligibility call sites AND the hot name-keyed
    /// `pos_light_call_cache` dispatch (which serves every call shape a
    /// call site uses for the same name) must agree on it.
    ///
    /// Admits only:
    /// - a plain lexical read or plain-assignment-expression argument whose
    ///   target the compiler resolved to a local of the CALLER's own frame
    ///   (`Value::varref_slot()` is `Some` and not the `u32::MAX`
    ///   "known not a local of this frame" sentinel), or
    /// - an argument that is already a shared cell (`ContainerRef`/
    ///   `HashEntryRef`) relayed from an outer `is rw` parameter.
    ///
    /// A parameter typed with one of the three native scalar spellings
    /// (`int`/`str`/`num`) is admitted only when the argument's value
    /// already has the exact matching native shape and needs no coercion:
    /// binding an `is rw` argument must never run the general binder's
    /// `Bool`->`Int`/... coercion (ADR-0109 §4), because coercion would fork
    /// a fresh value away from the caller's own storage and silently break
    /// write-visibility through the shared cell. A boxed nominal type
    /// (`Int $x is rw`, `Str`, ...) is out of this slice's scope entirely —
    /// it needs the general binder's type-check-then-box ordering — so any
    /// `is rw` parameter with a non-native, non-empty type constraint always
    /// declines here, permanently, for every call to that routine.
    ///
    /// Declining costs only a speedup, never correctness: the call falls
    /// through to the general binder exactly as it did before this ADR.
    pub(super) fn positional_light_rw_args_admitted(cf: &CompiledFunction, args: &[Value]) -> bool {
        if !cf.has_rw_positional_param {
            return true;
        }
        cf.param_defs.iter().enumerate().all(|(i, pd)| {
            if pd.named || !pd.traits.iter().any(|t| t == "rw") {
                return true;
            }
            let native_kind = match pd.type_constraint.as_deref() {
                None => None,
                Some("int") => Some("int"),
                Some("str") => Some("str"),
                Some("num") => Some("num"),
                Some(_) => return false,
            };
            let Some(arg) = args.get(i) else {
                return false;
            };
            match arg.view() {
                // A relayed alias already IS a shared cell: it carries no
                // name/slot to re-derive a native-shape check from, and the
                // light path that first captured it (or the general binder,
                // for a call this ADR does not touch) already validated
                // whatever shape it needed to. Admit it for an untyped
                // parameter, where no native shape check ever applies;
                // decline for a native one rather than trust a shape this
                // call site cannot re-verify.
                // A read-only cell (a routine's plain parameter returned bare,
                // #17094) is no writable alias: the general binder refuses it
                // (#20137).
                ValueView::ContainerRef(cell) if cell.is_readonly() => false,
                ValueView::ContainerRef(_) | ValueView::HashEntryRef { .. } => {
                    native_kind.is_none()
                }
                // An `@`/`%` variable holds an Array/Hash, no Scalar: the
                // general binder refuses it with `X::Parameter::RW` (#20838).
                _ if Self::is_sigilless_assignable_aggregate(
                    &arg.unwrap_varref().deref_container(),
                ) =>
                {
                    false
                }
                _ => match arg.varref_slot() {
                    Some(slot) if slot != u32::MAX => match native_kind {
                        Some("int") => {
                            matches!(arg.unwrap_varref().view(), ValueView::Int(_))
                        }
                        // `str`/`num` need no exactness re-check: unlike
                        // `int`, mutsu's native `str`/`num` fast-path type
                        // check (`fast_type_check_tagged`) admits only an
                        // exact `Str`/`Num` value in the first place -- there
                        // is no Bool/BigInt-style coercion arm for either.
                        _ => true,
                    },
                    _ => false,
                },
            }
        })
    }

    /// Check if eligible for the positional light call path.
    /// This path avoids push_call_frame, Sub value creation, block/routine push,
    /// callable_id lookup, and full bind_function_args_values. Parameters are
    /// bound to pre-computed local slots and written to env.
    ///
    /// `argc` is the call's positional argument count with any synthetic
    /// callsite-line marker already excluded. It is a parameter rather than a
    /// per-callee property because a signature whose optional parameters the
    /// const-fill precompute could not represent is still light-servable for
    /// the calls that supply everything — see
    /// [`CompiledFunction::light_full_arity_only`].
    pub(super) fn is_positional_light_call_eligible(
        &self,
        cf: &CompiledFunction,
        fn_name: &str,
        argc: usize,
        args: &[Value],
        caller_code: Option<&CompiledCode>,
    ) -> bool {
        self.is_positional_light_call_eligible_where(
            cf,
            fn_name,
            argc,
            args,
            caller_code,
            LightBindTrust::None,
        )
    }

    /// [`Self::is_positional_light_call_eligible`] for the winner of a
    /// value-dependent `multi` whose resolution just ran every one of its
    /// `where` clauses against these exact arguments (`trust` is
    /// [`LightBindTrust::Wheres`] or wider): the
    /// light bind never runs a `where`, and here none is left to run -- except
    /// a regex `where`, whose match is the body's `$/` and so must run at bind
    /// time (#12915). #8697's `pending_skip_constraint_recheck` is the general
    /// binder's equivalent of the same trust.
    pub(crate) fn is_positional_light_call_eligible_where(
        &self,
        cf: &CompiledFunction,
        fn_name: &str,
        argc: usize,
        args: &[Value],
        caller_code: Option<&CompiledCode>,
        trust: LightBindTrust,
    ) -> bool {
        !fn_name.is_empty()
            // A `Proxy` argument is FETCHed by the general binder; the light
            // binders would type-check the Proxy itself.
            && !args
                .iter()
                .any(|a| super::vm_call_helpers::bound_proxy(a).is_some())
            && if trust == LightBindTrust::None {
                *cf.light_signature_cache
                    .get_or_init(|| Self::light_signature_static_ok(cf, LightBindTrust::None))
            } else {
                Self::light_signature_static_ok(cf, trust)
            }
            // A call that may OMIT a defaulted / `?`-optional positional is
            // admitted only when the precompute could reduce every one of them
            // to a constant fill and they form a suffix
            // (`light_required_positionals`) — an omitted parameter otherwise
            // needs `eval_param_default`, an arbitrary expression evaluated
            // with the parameter shadowed, which only the general binder
            // performs. A call that supplies every positional omits nothing and
            // so is admitted regardless (`positional_light_full_arity_call`).
            && (cf.light_required_positionals.is_some()
                || Self::positional_light_full_arity_call(cf, argc, args))
            // ADR-0109 (#8686 Phase 2): a signature with an `is rw` positional
            // parameter is admitted only when this specific call's argument at
            // that position is actually alias-capable AND a caller `CompiledCode`
            // is on hand to promote it -- see `positional_light_rw_args_admitted`
            // and `Interpreter::capture_var_cell`, which indexes the CALLER's own
            // locals and so needs the caller's compiled code, not the callee's.
            // Cheap no-op for the overwhelming majority of routines, which carry
            // no `is rw` positional parameter at all (`has_rw_positional_param`).
            && (!cf.has_rw_positional_param
                || (caller_code.is_some() && Self::positional_light_rw_args_admitted(cf, args)))
            && Self::positional_light_aggregate_args_admitted(cf, args)
            // A sigilless `\x` argument this path cannot classify, or whose
            // caller variable it would have to promote without the caller's
            // code, keeps the general binder (one bool test for a routine
            // without a sigilless parameter).
            && self.positional_light_sigilless_args_admitted(cf, args, caller_code)
    }

    /// The signature-level half of [`Self::is_positional_light_call_eligible_where`]:
    /// every condition that reads only the routine itself (flags, return type,
    /// parameter shapes), none that looks at this call's arguments. Memoized per
    /// routine for [`LightBindTrust::None`] (`CompiledFunction::light_signature_cache`),
    /// which is what every call but a verified-`where` multi winner asks.
    // Cost: O(p), p = parameters; O(1) once memoized.
    fn light_signature_static_ok(cf: &CompiledFunction, trust: LightBindTrust) -> bool {
        let where_verified = trust != LightBindTrust::None;
        cf.code.state_locals.is_empty()
            && !cf.is_cached
            // `is raw` is admitted: its raw return is compiled into the body
            // (`compile_routine_closure_body`'s `rw` flag) and the call site's
            // Proxy FETCH decision reads `returns_container`, both shared with
            // the general path, and a sigilless parameter already binds the
            // caller's container on this path (`vm_call_light_sigilless.rs`).
            // `is rw` stays out: its lvalue-return contract
            // (`rw_return_context`) is only set up by the full path.
            && !cf.is_rw
            && !cf.empty_sig
            && cf.param_local_slots.is_some()
            // Exclude functions that declare inner routines (the routine
            // registry snapshot). A body whose inner code is closures, or that
            // calls a code value, is served in a frame of its own
            // (`name_light_closure_frame`, #17497, ADR-20479).
            && (!cf.has_inner_subs || cf.inner_subs_are_closures)
            // A `once` needs the clone-id setup only the full call path performs.
            && !cf.code.has_once
            // callframe / CALLER:: need the frame-pushing path (see fast path).
            && !cf.code.uses_callframe
            // `samewith` needs the samewith context only the full path pushes.
            && !cf.code.uses_samewith
            // `nqp::usecapture` needs the capture only the full paths record.
            && !cf.code.uses_capture
            // Only allow return types that light_return_type_check can handle,
            // or a definite constant return (`--> Nil`, `--> True`), which the
            // light path serves by returning the constant (#9074).
            && (cf
                .return_type
                .as_deref()
                .is_none_or(Self::is_fast_return_type_name)
                || cf.return_definite_const.is_some()
                // A capture-free spec goes through the routine's return-spec
                // cache (`light_cached_return_spec`, ADR-21102 §2.5).
                || Self::fast_return_spec_ok(cf))
            && !cf.param_defs.is_empty()
            && cf.param_defs.iter().enumerate().all(|(i, pd)| {
                !pd.named
                    && (pd.where_constraint.is_none()
                        || (where_verified && !pd.where_is_regex_match()))
                    && !pd.slurpy
                    && !pd.double_slurpy
                    && pd.code_signature.is_none()
                    // A sigilless `\x` binds through
                    // `vm_call_light_sigilless.rs` (#17335).
                    && (!pd.sigilless || (i < 64 && Self::light_sigilless_param_ok(pd)))
                    && !pd.is_invocant
                    // ADR-0109 (#8686 Phase 2): a positional `$`-scalar
                    // parameter whose only trait is `rw` is admitted at the
                    // SIGNATURE level -- the per-call argument-shape and
                    // native-coercion restrictions live in
                    // `positional_light_rw_args_admitted` above, which is the
                    // per-call gate this signature-level check cannot express
                    // (whether THIS call's argument is actually a caller
                    // lexical). `copy` on a plain `$` scalar is admitted too:
                    // the value is bound by value (the itemize mode already
                    // follows `scalar_param_bind`) and the parameter stays
                    // writable. Every other trait (`raw`, ...) keeps the
                    // general binder, matching the ADR's declared scope.
                    && (pd.no_traits()
                        || (!pd.does_target
                            && pd.traits.len() == 1
                            && (pd.traits[0] == "rw" || pd.traits[0] == "copy")
                            && Self::is_plain_scalar_param_name(&pd.name)))
                    && pd.sub_signature.is_none()
                    // Only allow basic type constraints that fast_type_check handles.
                    // Excludes subset types, parametric roles, etc.
                    // A typed `&` parameter (`Int &x`) constrains the passed
                    // routine's RETURN type, which only the general binder
                    // checks; the fast check would test the routine itself.
                    && !(pd.name.starts_with('&') && pd.type_constraint.is_some())
                    && pd.type_constraint.as_deref().is_none_or(|tc| {
                        Self::is_fast_type_name(tc)
                            // A plain type name a keyed stage program has
                            // checked (a subset, a user class; ADR-18580 D2),
                            // which the verified bind does not check again.
                            || (trust == LightBindTrust::Constraints
                                && !tc.is_empty()
                                && !tc.contains([':', '(', '[', '{']))
                    })
                    // A `::T` type capture needs the general binder to bind it
                    // (#7984); the `is_fast_type_name` test above used to reject
                    // it only because the capture was spelled into
                    // `type_constraint`.
                    && pd.captured_type_name().is_none()
                    // Exclude @/% params which need special collection semantics.
                    // A plain `&` parameter is a scalar Callable binding: the
                    // positional binder already installs its value in the
                    // sigiled local slot, so it can use this path too.  Keeping
                    // it out forced every `sub f(&c)` call through full
                    // name/type resolution, even when `c` was never invoked.
                    // Code-signature params remain excluded above.
                    // A plain `@x`/`%x` binds the caller's container itself
                    // (`light_aggregate_sigil`); every other `@`/`%` shape --
                    // typed, defaulted, twigilled, `is copy` -- keeps the
                    // general binder, as do arguments the per-call
                    // `positional_light_aggregate_args_admitted` gate refuses.
                    && (!pd.name.starts_with(['@', '%'])
                        || (i < 64 && cf.aggregate_positional_params & (1u64 << i) != 0))
                    // Exclude internal/anonymous params (__ANON_STATE#, __type_only__, etc.)
                    && !pd.name.starts_with("__")
                    // Exclude dynamic variable params ($*var)
                    && !pd.name.starts_with('*')
                    // Exclude $_ topic param (used implicitly by regex, ff, etc.)
                    && pd.name != "_"
                    // An attributive parameter (`$!x`/`$.x`, #8452) binds
                    // straight to `self`'s attribute cell, which only the
                    // general binder's post-bind mirror step performs
                    // (`mirror_attributive_params_to_cell`, called from
                    // `call_compiled_function_named_inner`). Excluded here so
                    // such a sub always takes that path.
                    && Self::attr_twigil_base(&pd.name).is_none()
            })
    }

    /// True when `arg` is a varref-capture for an `@`/`%` *array/hash variable*
    /// holding an `Array`/`Hash`. Only an `@`/`%` source needs the cell-promotion:
    /// the fast paths copy the array out of the `@`-variable into the param slot
    /// and detach it. A `$`-scalar source (`my $aref = [0]; f($aref)`) already
    /// shares the array by reference (`$aref[0]++` propagates without promotion),
    /// and a non-variable literal (`f([1,2])`) has no caller to share with — both
    /// must keep the fast path. A variable arg reaches the binder as a `VarRef`,
    /// so peek inside without cloning.
    ///
    /// Inlined: this runs per argument on every call, and for the ordinary
    /// non-varref argument the whole answer is one tag test -- as an outlined
    /// call it cost more to reach than to compute.
    #[inline]
    pub(super) fn arg_is_container_value(arg: &Value) -> bool {
        let ValueView::VarRef { name, value, .. } = arg.view() else {
            return false;
        };
        (name.starts_with("@") || name.starts_with("%"))
            && matches!(value.view(), ValueView::Array(..) | ValueView::Hash(..))
    }

    /// True when
    /// an array/hash *variable* argument is passed into a plain readonly scalar
    /// `$` param of a method. Raku binds the same mutable container, so such a
    /// call must take the slow `bind_function_args_values` path (which promotes
    /// the param to a shared cell and writes it back) instead of the slot-only
    /// fast path that detaches a copy. The alignment differs from the sub case:
    /// a method's `param_defs` include the invocant, but `args` do not — so we
    /// skip invocant (and named) params and align positional params to `args`
    /// by an independent counter.
    pub(super) fn method_shares_container_into_scalar_param(
        &self,
        method_def: &crate::runtime::MethodDef,
        args: &[Value],
    ) -> bool {
        // Unlike the sub path, method-call arguments are NOT wrapped in varref
        // captures — the source variable name lives in the separate
        // `arg_sources` table (`set_pending_call_arg_sources`). So a plain
        // `Array`/`Hash` value paired with an `@`/`%` source name in that table
        // is the method-call equivalent of the sub path's varref container arg.
        let arg_sources = self.pending_call_arg_sources();
        let mut arg_idx = 0usize;
        for pd in method_def.param_defs.iter() {
            if pd.is_invocant || pd.named {
                continue;
            }
            // Skip named (string-keyed Pair) arguments when aligning positional
            // params to args — the binder does not consume them positionally.
            // (Reached with Pair args now that the fast path accepts simple
            // named-param methods, S6.)
            while args
                .get(arg_idx)
                .is_some_and(|a| a.unwrap_varref().is_string_pair_value())
            {
                arg_idx += 1;
            }
            let Some(arg) = args.get(arg_idx) else {
                break;
            };
            let src = arg_sources
                .and_then(|s| s.get(arg_idx))
                .and_then(|n| n.as_ref());
            arg_idx += 1;
            let eligible_scalar_param = Self::is_plain_scalar_param_name(&pd.name)
                && !pd.slurpy
                && !pd.double_slurpy
                && !pd.sigilless
                && pd.no_traits()
                && pd.sub_signature.is_none();
            if !eligible_scalar_param {
                continue;
            }
            // A varref capture carries its own `@`/`%` source name; a plain
            // container value needs the source name from `arg_sources`. Either
            // way the binder promotes the bound value to a shared cell.
            let varref_container = Self::arg_is_container_value(arg);
            let plain_container_with_source =
                matches!(arg.view(), ValueView::Array(..) | ValueView::Hash(..))
                    && src.is_some_and(|n| n.starts_with('@') || n.starts_with('%'));
            if varref_container || plain_container_with_source {
                return true;
            }
        }
        false
    }

    /// True when a `Seq`/`LazyList` argument meets a method that has a
    /// non-slurpy `@` parameter. Only the full binder
    /// (`check_and_coerce_param_type`) binds such an argument the way Rakudo
    /// does, through `.cache` (the shared `SeqBody` is kept re-readable and
    /// `@c.WHAT` is `List`); the cached fast method path binds the Seq itself,
    /// so the callee's first consuming method (`@c.map`) found it spent.
    // Cost: O(a + p), a = argument count, p = parameter count.
    pub(super) fn method_binds_seq_into_array_param(
        method_def: &crate::runtime::MethodDef,
        args: &[Value],
    ) -> bool {
        // The signature first: it is usually decisive, and viewing an
        // argument would materialize a lazy Match (a grammar action's `$/`).
        method_def.param_defs.iter().any(|pd| {
            !pd.is_invocant && !pd.slurpy && !pd.double_slurpy && pd.name.starts_with('@')
        }) && args.iter().any(|a| {
            let a = a.unwrap_varref();
            !a.is_lazy_match_value()
                && matches!(a.view(), ValueView::Seq(..) | ValueView::LazyList(..))
        })
    }

    /// A plain readonly scalar (`$`) parameter is stored sigil-less in
    /// `ParamDef::name` (e.g. `$n` -> `"n"`), unlike `@`/`%`/`&` params which
    /// keep their sigil. Detect it by a leading identifier char, excluding the
    /// twigil/dynamic forms (`$!x` -> `"!x"`, `$*x` -> `"*x"`, `$.x` -> `".x"`)
    /// and the `$_` topic.
    pub(super) fn is_plain_scalar_param_name(name: &str) -> bool {
        name != "_"
            && name
                .as_bytes()
                .first()
                .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
    }

    /// True when an `@`/`%` *variable* is passed by name to a plain readonly
    /// scalar `$` *named* param (`sub f(:$n) { $n.push }` called as
    /// `f(n => @a)`). Raku binds the same mutable container; the slot-only
    /// named light-call path binds a copy whose `.push` COW-detaches, so such a
    /// call must take the slow `bind_function_args_values` path (which promotes
    /// the bound value to a shared cell and registers the rw writeback — see the
    /// named branch in binding.rs). The source variable name is encoded
    /// "key=source" in `arg_sources` (`positional_arg_source_name`); a
    /// `$`-scalar source (`:$n` over `my $n = @a`) is excluded (it shares by
    /// reference already, like the positional scalar source).
    pub(super) fn call_shares_container_into_named_scalar_param(
        cf: &CompiledFunction,
        args: &[Value],
        arg_sources: Option<&[Option<String>]>,
    ) -> bool {
        let Some(sources) = arg_sources else {
            return false;
        };
        args.iter().enumerate().any(|(i, arg)| {
            let ValueView::Pair(key, val) = arg.unwrap_varref().view() else {
                return false;
            };
            if !matches!(val.view(), ValueView::Array(..) | ValueView::Hash(..)) {
                return false;
            }
            let has_container_source = sources
                .get(i)
                .and_then(|s| s.as_ref())
                .and_then(|enc| enc.split_once('='))
                .is_some_and(|(_, src)| src.starts_with('@') || src.starts_with('%'));
            if !has_container_source {
                return false;
            }
            cf.param_defs.iter().any(|pd| {
                pd.named
                    && Self::named_param_share_match_key(pd) == key.as_str()
                    && Self::is_eligible_named_scalar_share_param(pd)
            })
        })
    }

    /// The Pair key a named param matches (`:$n` -> "n", `:foo($x)` -> "foo").
    /// Scalar named params are stored sigil-less, so this strips a leading `:`.
    fn named_param_share_match_key(pd: &crate::ast::ParamDef) -> &str {
        pd.name.strip_prefix(':').unwrap_or(&pd.name)
    }

    /// Eligibility mirror of binding.rs `named_scalar_container_share_eligible`:
    /// a plain readonly scalar named param (not `@`/`%`/`&`, no attr twigil, not
    /// `$_`, no `is copy`/`is rw`/`is raw`, not slurpy, no sub-signature).
    fn is_eligible_named_scalar_share_param(pd: &crate::ast::ParamDef) -> bool {
        let bare = Self::named_param_share_match_key(pd);
        !pd.traits
            .iter()
            .any(|t| t == "copy" || t == "rw" || t == "raw")
            && !pd.slurpy
            && !pd.double_slurpy
            && pd.sub_signature.is_none()
            && bare != "_"
            && !bare.starts_with(['@', '%', '&', '!', '.'])
            && bare
                .as_bytes()
                .first()
                .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
    }

    /// Method analogue of [`Self::call_shares_container_into_named_scalar_param`]:
    /// true when an `@`/`%` *variable* is passed by name into a plain readonly
    /// scalar `$` named param of a method (`method m(:$n) { $n.push }` called as
    /// `$o.m(n => @a)`). Raku binds the same mutable container; the slot-only
    /// fast path binds a copy whose `.push` COW-detaches, so such a call must
    /// take the slow `bind_function_args_values` path (which promotes the bound
    /// value to a shared cell and registers the rw writeback). The source
    /// variable name arrives as the "key=source" encoding in `arg_sources`,
    /// exactly like the sub side.
    pub(super) fn method_shares_container_into_named_scalar_param(
        &self,
        method_def: &crate::runtime::MethodDef,
        args: &[Value],
    ) -> bool {
        let Some(sources) = self.pending_call_arg_sources() else {
            return false;
        };
        args.iter().enumerate().any(|(i, arg)| {
            let ValueView::Pair(key, val) = arg.unwrap_varref().view() else {
                return false;
            };
            if !matches!(val.view(), ValueView::Array(..) | ValueView::Hash(..)) {
                return false;
            }
            let has_container_source = sources
                .get(i)
                .and_then(|s| s.as_ref())
                .and_then(|enc| enc.split_once('='))
                .is_some_and(|(_, src)| src.starts_with('@') || src.starts_with('%'));
            if !has_container_source {
                return false;
            }
            method_def.param_defs.iter().any(|pd| {
                pd.named
                    && Self::named_param_share_match_key(pd) == key.as_str()
                    && Self::is_eligible_named_scalar_share_param(pd)
            })
        })
    }

    /// The caller-side Pair key a NAMED parameter matches on the compiled-method
    /// fast path — mirroring the slow binder's named arm (binding_signature.rs):
    /// strip an optional container sigil (`@`/`%`), then an attribute twigil
    /// (`!`/`.`). Returns `None` for named shapes the fast path does not model:
    /// `:name`-literal / `@:`/`%:` placeholder forms, `&`-sigiled callables,
    /// plain (non-attributive) `@`/`%` container named params (container-alias
    /// semantics live only on the full path), the topic `_`, and `self`.
    pub(crate) fn named_param_fast_match_key(pd: &crate::ast::ParamDef) -> Option<&str> {
        let name = pd.name.as_str();
        let bare = if let Some(rest) = name
            .strip_prefix("@!")
            .or_else(|| name.strip_prefix("@."))
            .or_else(|| name.strip_prefix("%!"))
            .or_else(|| name.strip_prefix("%."))
        {
            // Attributive container form (`:@!a` / `:%.h`).
            rest
        } else if let Some(rest) = name.strip_prefix('!').or_else(|| name.strip_prefix('.')) {
            // Attributive scalar form (`:$!x` / `:$.x`).
            rest
        } else if name
            .as_bytes()
            .first()
            .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
        {
            // Plain scalar named param (`:$x` — stored sigil-less).
            name
        } else {
            return None;
        };
        if bare == "_" || bare == "self" {
            return None;
        }
        bare.as_bytes()
            .first()
            .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
            .then_some(bare)
    }

    /// S6 (bench-ctor): whether a NAMED parameter is simple enough for the
    /// compiled-method fast path to bind directly. Conservative allow-list:
    /// a plain readonly scalar named param (`:$x`) or an attributive named
    /// param (`:$!x` / `:@!a` / `:%!h` — bound through the invocant's live
    /// attribute cell), with no traits, no type constraint, no
    /// where/sub-signature/coercion, and no default needing evaluation. A
    /// defaulted or required named param is eligible only when the call
    /// actually supplies its key — otherwise the full path evaluates the
    /// default expression / raises the proper "required named parameter not
    /// passed" error.
    pub(super) fn named_param_fast_eligible(
        pd: &crate::ast::ParamDef,
        args: &[Value],
        base_is_instance: bool,
        named_fast: Option<&crate::runtime::NamedFast>,
    ) -> bool {
        // A typed parameter, or an unsupplied one with a constant default, is
        // admitted by its precomputed plan (`MethodDef::named_fast`) alone.
        if let Some(plan) = named_fast {
            let key = pd.name.as_str();
            let supplied = args
                .iter()
                .rev()
                .find_map(|a| match a.unwrap_varref().view() {
                    ValueView::Pair(k, v) if k.as_str() == key => Some(v.clone()),
                    _ => None,
                });
            return match supplied {
                Some(v) => plan.accepts(&plan.supplied_value(pd, v)),
                None => plan.fill.is_some() || plan.binds_type_object_when_omitted(pd),
            };
        }
        if pd.has_traits()
            || pd.slurpy
            || pd.double_slurpy
            || pd.onearg
            || pd.sigilless
            || pd.where_constraint.is_some()
            || pd.sub_signature.is_some()
            || pd.outer_sub_signature.is_some()
            || pd.code_signature.is_some()
            || pd.type_constraint.is_some()
            || pd.captured_type_name().is_some()
            || pd.literal_value.is_some()
            || pd.shape_constraints.is_some()
        {
            return false;
        }
        let Some(key) = Self::named_param_fast_match_key(pd) else {
            return false;
        };
        if crate::value::attr_twigil_base(&pd.name).is_some() && !base_is_instance {
            return false;
        }
        if pd.default.is_some() || pd.required {
            let supplied = args.iter().any(
                |a| matches!(a.unwrap_varref().view(), ValueView::Pair(k, _) if k.as_str() == key),
            );
            if !supplied {
                return false;
            }
        }
        true
    }

    /// Ultra-fast call for simple positional-only functions (e.g. `sub fib($n)`).
    /// Avoids push_call_frame, Sub value creation, block/routine push,
    /// callable_id lookup, and full bind_function_args_values. Parameters are
    /// bound directly to pre-computed local slots AND written to env so that
    /// closures and dynamic lookups work correctly.
    /// Build the common `X::TypeCheck::Argument` attribute map (message,
    /// objname, signature, arguments) shared by the positional-light arity and
    /// type-mismatch error paths. Type-mismatch callers additionally insert
    /// `expected`/`got`. Mirrors the interpreter path in
    /// `Interpreter::enhance_binding_error`.
    pub(super) fn type_check_argument_attrs(
        func_name: &str,
        param_defs: &[crate::ast::ParamDef],
        args: &[Value],
        message: String,
    ) -> ValueMap {
        let mut attrs = ValueMap::default();
        attrs.insert("message".to_string(), Value::str(message));
        attrs.insert("objname".to_string(), Value::str(func_name.to_string()));
        attrs.insert(
            "signature".to_string(),
            Value::str(crate::runtime::Interpreter::build_signature_string(
                param_defs,
            )),
        );
        let arg_type_values: Vec<Value> = crate::runtime::Interpreter::arg_type_names(args)
            .into_iter()
            .map(Value::str)
            .collect();
        attrs.insert("arguments".to_string(), Value::array(arg_type_values));
        attrs
    }
}

/// What [`Interpreter::enter_routine_package`] displaced, for
/// [`Interpreter::leave_routine_package`] to put back: the previous
/// `current_package` (when a switch was possible) and the env bindings that
/// the declaring class's body statics replaced.
/// An env name and the binding a class static displaced.
type ShadowedBinding = (Symbol, Option<Value>);

#[derive(Default)]
pub(super) struct RoutinePackageSave {
    package: Option<Symbol>,
    statics: Option<Box<[ShadowedBinding]>>,
    view: crate::runtime::block_routine_shadow::RoutineViewSave,
}

/// What the caller of a positional light bind has already checked against the
/// call's arguments, so the bind may admit (and skip) it.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum LightBindTrust {
    /// Nothing: the bind checks every constraint it admits.
    None,
    /// Every `where` clause (a value-dependent multi winner the resolver
    /// just checked); type constraints are still the bind's to check.
    Wheres,
    /// Every parameter constraint, nominal and value: a winner a keyed stage
    /// program picked (ADR-18580 D2), bound by
    /// `call_compiled_function_positional_light_verified`.
    Constraints,
}
