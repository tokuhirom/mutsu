use super::vm_frame_needs::routine_frame_needs;
pub(crate) use super::vm_named_param_keys::{
    named_alias_inner, named_arg_value, named_param_takes_key, named_traits_fast_ok,
    plain_aggregate_named_key,
};
use super::*;
use crate::opcode::frame_needs::FrameNeeds;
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
        // A unit-level routine called back from a module's routine (a block passed
        // to it calls the routine) leaves the module's package too.
        if crate::qualified::is_global_package(cf.package_sym())
            && crate::qualified::is_global_package(self.current_package_sym())
        {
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
        // A role body's scope in a class (`C::&role:R`) reads like one too, but
        // it is the package of the body's own subs, `my` statics included.
        if cf.package_is_routine_scoped()
            && !(cf.code.declared_in_role && self.is_composition_scope(cf.package_sym()))
        {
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
        // Called from its composition scope, it stays there, and the role
        // body's `my` variables are that scope's statics.
        let scope = (target != saved)
            .then(|| self.composition_scope_of(cf, saved))
            .flatten();
        if target != saved && scope.is_none() {
            self.set_current_package_sym(target);
        }
        // A class-body `my` static is the whole scope of its name for the
        // class's routines, a class-scoped `sub` included: a same-named
        // lexical of the calling frame (visible only because the env is
        // flattened) must not shadow it, as it must not for a method (see
        // `inject_class_body_statics`). The previous bindings are handed back
        // for `leave_routine_package` to restore.
        let home = scope.map_or(cf.package.as_str(), |scope| scope.as_str());
        let mut statics = if self.lexicals.class_has_package_lexicals(home) {
            let mut shadowed = Vec::new();
            // The parameters are bound already, and are nearer; so are the
            // leaves of a rename or a sub-signature (`:l(:$low)`).
            let mut bound = if cf.param_defs.iter().any(|pd| pd.sub_signature.is_some()) {
                std::borrow::Cow::Owned(signature_syms(cf))
            } else {
                std::borrow::Cow::Borrowed(&cf.param_name_syms[..])
            };
            // So are the variables of a routine around a nested sub.
            if !cf.code.routine_scoped_free.is_empty() {
                bound
                    .to_mut()
                    .extend_from_slice(&cf.code.routine_scoped_free);
            }
            if !cf.code.eval_routine_scoped_names.is_empty() {
                bound.to_mut().extend(cf.code.evalled_outer_names());
            }
            self.inject_class_body_statics_saving_except(home, &mut shadowed, &bound);
            Some(shadowed.into_boxed_slice())
        } else {
            None
        };
        let mut shown = Vec::new();
        self.show_package_variables(&cf.code, &mut shown);
        if !shown.is_empty() {
            let mut all = statics.map_or_else(Vec::new, <[_]>::into_vec);
            all.append(&mut shown);
            statics = Some(all.into_boxed_slice());
        }
        RoutinePackageSave {
            package: scope.is_none().then_some(saved),
            statics,
            view: Default::default(),
        }
    }

    /// Put back the bindings that [`Self::enter_routine_package`] displaced in
    /// the env of the routine's frame. A light frame runs in an env of its own,
    /// so this comes before [`Self::finish_light_env`]: the entries are the
    /// frame's, and the caller's env may have its own under the same names.
    // Cost: O(s), s = displaced bindings.
    #[inline]
    pub(super) fn leave_routine_statics(&mut self, saved: &mut RoutinePackageSave) {
        if let Some(shadowed) = saved.statics.take() {
            self.restore_class_body_statics(shadowed.into_vec().into_iter());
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
    pub(super) fn leave_routine_package(&mut self, mut saved: RoutinePackageSave) {
        self.leave_routine_statics(&mut saved);
        self.leave_routine_view(saved.view);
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
    /// [`crate::runtime::lexical_state::LexicalState::leave_routine_state_scope`].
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
        if (cf.code.state_locals.is_empty() && !cf.code.has_once) || fn_name.is_empty() {
            return None;
        }
        // Both halves are already interned (the routine's cached package
        // symbol, the call site's name symbol): re-interning their text cost
        // two string hashes per call of a routine with a `state` (#7573).
        debug_assert!(fn_name_sym == crate::symbol::Symbol::intern(fn_name));
        if cf.code.single_clone != 0 {
            let saved = self.lexicals.state_scope_id.get();
            self.lexicals
                .state_scope_id
                .set(Some(cf.code.single_clone.into()));
            return Some(saved);
        }
        let key =
            crate::runtime::runtime_var_meta::called_routine_id_key(cf.package_sym(), fn_name_sym);
        let id = self
            .registration_callable_id(key)
            .map(|i| (i as u64).into());
        let saved = self.lexicals.state_scope_id.get();
        if id.is_some() {
            self.lexicals.state_scope_id.set(id);
        }
        Some(saved)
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
    /// time (#12915). #8697's `CallSite::skip_constraint_recheck` is the general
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
            // binders would type-check the Proxy itself. A named argument is no
            // positional: a call site without one can still pass one out of a
            // slip (`f(|%h)`).
            && !args.iter().any(|a| {
                super::vm_call_helpers::bound_proxy(a).is_some()
                    || (a.is_string_pair_value() && !Self::is_callsite_line_marker(a))
            })
            && positional_light_routine_ok(cf, trust)
            // A call that may OMIT a defaulted / `?`-optional positional is
            // admitted only when the precompute could reduce every one of them
            // to a constant fill and they form a suffix
            // (`light_required_positionals`) — an omitted parameter otherwise
            // needs `eval_param_default`, an arbitrary expression evaluated
            // with the parameter shadowed, which only the general binder
            // performs. A call that supplies every positional omits nothing and
            // so is admitted regardless (`positional_light_full_arity_call`).
            && (cf.light_required_positionals.is_some()
                || positional_light_full_arity_call(cf, argc, args))
            // ADR-0109 (#8686 Phase 2): a signature with an `is rw` positional
            // parameter is admitted only when this specific call's argument at
            // that position is actually alias-capable AND a caller `CompiledCode`
            // is on hand to promote it -- see `positional_light_rw_args_admitted`
            // and `Interpreter::capture_var_cell`, which indexes the CALLER's own
            // locals and so needs the caller's compiled code, not the callee's.
            // Cheap no-op for the overwhelming majority of routines, which carry
            // no `is rw` positional parameter at all (`has_rw_positional_param`).
            && (!cf.has_rw_positional_param
                || (caller_code.is_some() && positional_light_rw_args_admitted(cf, args)))
            && crate::vm::vm_light_aggregate_params::positional_light_aggregate_args_admitted(cf, args)
            // A sigilless `\x` argument this path cannot classify, or whose
            // caller variable it would have to promote without the caller's
            // code, keeps the general binder (one bool test for a routine
            // without a sigilless parameter).
            && self.positional_light_sigilless_args_admitted(cf, args, caller_code)
            // A user-typed positional needs its resolution cached by the
            // general binder and the memo's answer for this argument
            // (ADR-22584 §2.4); a keyed winner's types are already checked.
            && (trust == LightBindTrust::Constraints || self.light_nominal_args_admitted(cf, args, true))
    }

    /// Method analogue of [`Self::named_light_call_needs_binder`]:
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
        let Some(sources) = self.dispatch.pending_call_arg_sources() else {
            return false;
        };
        args.iter().enumerate().any(|(i, arg)| {
            let ValueView::Pair(key, val) = arg.unwrap_varref().view() else {
                return false;
            };
            if !matches!(val.view(), ValueView::Array(..) | ValueView::Hash(..))
                || crate::vm::vm_light_aggregate_params::named_container_arg_shared_as_is(val)
            {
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
                    && named_param_share_match_key(pd) == key.as_str()
                    && is_eligible_named_scalar_share_param(pd)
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
        if bare == "_" || bare == "self" || crate::ast::is_anonymous_param_name(name) {
            return None;
        }
        bare.as_bytes()
            .first()
            .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
            .then_some(bare)
    }
}

/// What the frameless fast path of a parameterless routine does not provide.
/// `state` is not here: its store is scoped by the routine's registration
/// clone id, which the path installs itself (`enter_routine_state_scope`).
/// Closures are not either: such a body gets a root of its own
/// (`name_light_closure_frame`, ADR-20479).
const FAST_REFUSES: FrameNeeds = LIGHT_FRAME_REFUSES
    .with(FrameNeeds::PARAMS)
    .with(FrameNeeds::PLACEHOLDER_PARAMS)
    // The samewith context.
    .with(FrameNeeds::SAMEWITH)
    .with(FrameNeeds::CACHED)
    // The spec goes through the routine's cache (`finish_fast_return`).
    .with(FrameNeeds::RETURN_UNCACHED);

/// The body features no light frame provides; the full call path does.
const LIGHT_FRAME_REFUSES: FrameNeeds = FrameNeeds::NONE
    // A pushed frame: introspection would resolve to the grand-caller.
    .with(FrameNeeds::CALLER_FRAME)
    // The recorded argument capture.
    .with(FrameNeeds::CALL_CAPTURE)
    // The registry snapshot that takes the declaration away on return
    // (#9080).
    .with(FrameNeeds::REGISTERS_DECL)
    // The frame's env, which the full path drops on return (#23541).
    .with(FrameNeeds::ENUM_DECL);

/// What neither light path with parameters provides.
const LIGHT_REFUSES: FrameNeeds = LIGHT_FRAME_REFUSES
    .with(FrameNeeds::CACHED)
    // The lvalue-return contract (a container handed back).
    .with(FrameNeeds::RW_RESULT)
    .with(FrameNeeds::EMPTY_SIGNATURE)
    // `light_finish_return` knows a fast type, a definite constant and a
    // capture-free spec (ADR-21102 §2.5).
    .with(FrameNeeds::RETURN_GENERAL);

/// What the light named-call path does not provide.
const NAMED_LIGHT_REFUSES: FrameNeeds = LIGHT_REFUSES
    .with(FrameNeeds::RAW_RESULT)
    .with(FrameNeeds::PARAM_UNPLANNED)
    .with(FrameNeeds::PARAM_WHERE_GENERAL);

/// What the positional-light path does not provide when the dispatch vouches
/// for every constraint. `is raw` is admitted: its raw return is compiled into
/// the body, and the call site's Proxy FETCH decision reads
/// `returns_container`, both shared with the general path.
const POSITIONAL_LIGHT_REFUSES_CHECKED: FrameNeeds = LIGHT_REFUSES
    .with(FrameNeeds::PARAM_SLOTS_UNKNOWN)
    .with(FrameNeeds::PARAM_NAMED)
    .with(FrameNeeds::PARAM_NOT_POSITIONAL_LIGHT)
    // The match is the body's `$/`, so it runs at bind time (#12915).
    .with(FrameNeeds::PARAM_WHERE_MATCH);

/// The same when only the `where` clauses are vouched for.
const POSITIONAL_LIGHT_REFUSES_WHERES: FrameNeeds = POSITIONAL_LIGHT_REFUSES_CHECKED
    .with(FrameNeeds::PARAM_TYPE_BY_DISPATCH)
    .with(FrameNeeds::PARAM_NAMELESS);

/// The same for an `only` routine, whose `where` clauses the prologue runs.
const POSITIONAL_LIGHT_REFUSES_ONLY: FrameNeeds =
    POSITIONAL_LIGHT_REFUSES_WHERES.with(FrameNeeds::PARAM_WHERE_GENERAL);

/// The same for a call nothing has checked.
const POSITIONAL_LIGHT_REFUSES: FrameNeeds =
    POSITIONAL_LIGHT_REFUSES_WHERES.with(FrameNeeds::PARAM_WHERE);

/// Whether the fast call path may serve `cf`: a routine without parameters
/// that needs nothing of [`FAST_REFUSES`].
// Cost: O(1) once the routine's needs are memoized.
pub(super) fn is_fast_call_eligible(cf: &CompiledFunction, fn_name: &str) -> bool {
    !fn_name.is_empty() && !routine_frame_needs(cf).any_of(FAST_REFUSES)
}

/// Whether the light call path may serve `cf`. It skips the env clone and
/// restore, the `Sub` value, the block and routine stacks and the callable-id
/// lookup, and binds inline through the precomputed `NamedCallPlan`.
///
/// It takes signatures with at least one named parameter or a `*%o`, all-named
/// or mixed; an all-positional one takes the positional-light path.
///
/// The bind runs the `where` clauses, so only a caller that knows no dispatch
/// has run them (`trust` is [`LightBindTrust::OnlyRoutine`]) may call a routine
/// with one.
// Cost: O(1) once the routine's needs are memoized.
pub(super) fn is_light_call_eligible(
    cf: &CompiledFunction,
    fn_name: &str,
    trust: LightBindTrust,
) -> bool {
    let needs = routine_frame_needs(cf);
    !fn_name.is_empty()
        && needs.any_of(FrameNeeds::PARAM_NAMED.with(FrameNeeds::PARAM_NAMED_SLURPY))
        && !needs.any_of(NAMED_LIGHT_REFUSES)
        && (trust == LightBindTrust::OnlyRoutine || !needs.any_of(FrameNeeds::PARAM_WHERE))
}

/// The routine's half of
/// [`crate::runtime::Interpreter::is_positional_light_call_eligible_where`]:
/// everything that does not look at this call's arguments.
// Cost: O(1) once the routine's needs are memoized.
fn positional_light_routine_ok(cf: &CompiledFunction, trust: LightBindTrust) -> bool {
    let needs = routine_frame_needs(cf);
    needs.any_of(FrameNeeds::PARAMS)
        && !needs.any_of(match trust {
            LightBindTrust::None => POSITIONAL_LIGHT_REFUSES,
            LightBindTrust::OnlyRoutine => POSITIONAL_LIGHT_REFUSES_ONLY,
            LightBindTrust::Wheres => POSITIONAL_LIGHT_REFUSES_WHERES,
            LightBindTrust::Constraints => POSITIONAL_LIGHT_REFUSES_CHECKED,
        })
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
        let constraint = pd.type_constraint.as_deref();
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
            ValueView::ContainerRef(_) | ValueView::HashEntryRef { .. } => constraint.is_none(),
            // An `@`/`%` variable holds an Array/Hash, no Scalar: the
            // general binder refuses it with `X::Parameter::RW` (#20838).
            _ if crate::runtime::Interpreter::is_sigilless_assignable_aggregate(
                &arg.unwrap_varref().deref_container(),
            ) =>
            {
                false
            }
            _ => match arg.varref_slot() {
                // Promoting the alias bypasses the ordinary parameter
                // type check for every native family (#24491).
                Some(slot) if slot != u32::MAX => match constraint {
                    None => true,
                    Some("int") => matches!(arg.unwrap_varref().view(), ValueView::Int(_)),
                    Some("str") => matches!(arg.unwrap_varref().view(), ValueView::Str(_)),
                    Some("num") => matches!(arg.unwrap_varref().view(), ValueView::Num(_)),
                    Some(_) => false,
                },
                _ => false,
            },
        }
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
    method_def
        .param_defs
        .iter()
        .any(|pd| !pd.is_invocant && !pd.slurpy && !pd.double_slurpy && pd.name.starts_with('@'))
        && args.iter().any(|a| {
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
/// Whether named `pd` is a plain `$` scalar whose only trait is `is copy`,
/// which the light named-call plan binds into a container of its own.
// Cost: O(t), t = traits.
pub(crate) fn light_named_copy_param(pd: &crate::ast::ParamDef) -> bool {
    pd.named
        && pd.sub_signature.is_none()
        && pd.has_traits()
        && named_traits_fast_ok(pd)
        && is_plain_scalar_param_name(&pd.name)
}

pub(super) fn is_plain_scalar_param_name(name: &str) -> bool {
    name != "_"
        && name
            .as_bytes()
            .first()
            .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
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
    let bare = named_param_share_match_key(pd);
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
    // A plain `:@x`/`:%x` is bound to the supplied `Array`/`Hash` itself, as
    // a plain positional `@x`/`%x` is (`light_aggregate_arg_admitted`): an
    // in-place store reaches the caller's container with no writeback. An
    // omitted one binds a container of the call's own. A
    // required one (`:@x!`) is admitted only when the call supplies the key
    // (the lookup below), so the general binder still raises the error for
    // a call that omits it. So is one with a default, which only the default
    // prologue makes (`MethodDef::default_prologue`).
    if let Some((_, key)) = plain_aggregate_named_key(pd) {
        return named_traits_fast_ok(pd)
            && (pd.type_constraint.is_none()
                || crate::opcode::FastParamCheck::typed_named_aggregate(pd).is_some())
            && pd.where_constraint.is_none()
            && pd.sub_signature.is_none()
            && pd.shape_constraints.is_none()
            && pd.captured_type_name().is_none()
            && args
                .iter()
                .rev()
                .find_map(|a| match a.unwrap_varref().view() {
                    ValueView::Pair(k, v) if k.as_str() == key => Some(
                        crate::vm::vm_light_aggregate_params::aggregate_arg_admitted_for(pd, v),
                    ),
                    _ => None,
                })
                // The element type of an omitted `Int :@x` is the general
                // binder's to give.
                .unwrap_or(!pd.required && pd.default.is_none() && pd.type_constraint.is_none());
    }
    // A plain `:&x` binds the code object it is given, or `Callable`. Another
    // value (a type object, an object that does `Callable`) is the general
    // binder's to check.
    if crate::opcode::FastParamCheck::plain_named_sigil(pd) == Some('&') {
        return match named_arg_value(pd, args) {
            Some(v) => v.is_sub_value(),
            None => !pd.required && pd.default.is_none(),
        };
    }
    // A typed parameter, or an unsupplied one with a constant default, is
    // admitted by its precomputed plan (`MethodDef::named_fast`) alone.
    if let Some(plan) = named_fast {
        return match named_arg_value(pd, args) {
            Some(v) => plan.accepts(&plan.supplied_value(pd, v)),
            None => plan.fill.is_some() || plan.binds_type_object_when_omitted(pd),
        };
    }
    if !named_traits_fast_ok(pd)
        || pd.slurpy
        || pd.double_slurpy
        || pd.onearg
        || pd.sigilless
        || pd.where_constraint.is_some()
        || (pd.sub_signature.is_some() && named_alias_inner(pd).is_none())
        || pd.outer_sub_signature.is_some()
        || pd.code_signature.is_some()
        || pd.type_constraint.is_some()
        || pd.captured_type_name().is_some()
        || pd.literal_value.is_some()
        || pd.shape_constraints.is_some()
    {
        return false;
    }
    if crate::runtime::Interpreter::named_param_fast_match_key(pd).is_none() {
        return false;
    }
    if crate::value::attr_twigil_base(&pd.name).is_some() && !base_is_instance {
        return false;
    }
    if (pd.required
        || (pd.default.is_some() && crate::runtime::AttributiveFill::of_param(pd).is_none()))
        && named_arg_value(pd, args).is_none()
    {
        return false;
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
            param_defs, None, None,
        )),
    );
    let arg_type_values: Vec<Value> = crate::runtime::Interpreter::arg_type_names(args)
        .into_iter()
        .map(Value::str)
        .collect();
    attrs.insert("arguments".to_string(), Value::array(arg_type_values));
    attrs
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
    /// Nothing, and the routine may be a multi candidate, whose `where` the
    /// dispatch has run: a routine with one is refused.
    None,
    /// Nothing, for a routine that is no multi candidate: the light frame's
    /// prologue runs its `where` clauses.
    OnlyRoutine,
    /// Every `where` clause (a value-dependent multi winner the resolver
    /// just checked); type constraints are still the bind's to check.
    Wheres,
    /// Every parameter constraint, nominal and value: a winner a keyed stage
    /// program picked (ADR-18580 D2), or one recorded for these very argument
    /// type keys in a family no parameter of which reads a value; bound by
    /// `call_compiled_function_positional_light_verified`.
    Constraints,
}

impl crate::runtime::lexical_state::LexicalState {
    /// Restore the scope saved by [`crate::runtime::Interpreter::enter_routine_state_scope`].
    pub(super) fn leave_routine_state_scope(
        &mut self,
        saved: Option<Option<crate::state_scope::StateScopeId>>,
    ) {
        if let Some(prev) = saved {
            self.state_scope_id.set(prev);
        }
    }
}

impl Interpreter {
    /// Whether this call of a routine the named light path serves by shape
    /// ([`is_light_call_eligible`]) must take the general binder for its
    /// arguments: a plain `:@x!` / `:%x!` is given a value that is not a
    /// container the light bind may share, a `*%o` would hold a variable whose
    /// container did not arrive (`light_named_slurpy_args_admitted`), or an
    /// `@`/`%` *variable* is passed by name to a plain readonly scalar `$`
    /// *named* param (`sub f(:$n) { $n.push }` called as `f(n => @a)`). Raku
    /// binds the same mutable container; the slot-only named light-call path
    /// binds a copy whose `.push` COW-detaches, so such a call must take the
    /// slow `bind_function_args_values` path (which promotes the bound value
    /// to a shared cell and registers the rw writeback -- see the named branch
    /// in binding.rs). The source variable name is encoded "key=source" in
    /// `arg_sources` (`positional_arg_source_name`); a `$`-scalar source
    /// (`:$n` over `my $n = @a`) is excluded (it shares by reference already,
    /// like the positional scalar source).
    ///
    /// With `caller_code`, a variable given to a `\x` is taken too, and the
    /// call site owes the light call [`Self::bind_named_term_args`].
    // Cost: O(a * p), a = arguments, p = parameters.
    pub(super) fn named_light_call_needs_binder(
        &self,
        cf: &CompiledFunction,
        args: &[Value],
        arg_sources: Option<&[Option<String>]>,
        caller_code: Option<&CompiledCode>,
    ) -> bool {
        if !crate::vm::vm_light_aggregate_params::light_named_aggregates_admitted(cf, args)
            || !crate::vm::vm_light_aggregate_params::named_light_aggregate_args_admitted(
                cf,
                args,
                None,
                |pd, arg| self.named_term_arg_admitted(cf, pd, arg, caller_code),
            )
            || !self.light_named_slurpy_args_admitted(cf, args, None, arg_sources)
        {
            return true;
        }
        let Some(sources) = arg_sources else {
            return false;
        };
        args.iter().enumerate().any(|(i, arg)| {
            let ValueView::Pair(key, val) = arg.unwrap_varref().view() else {
                return false;
            };
            if !matches!(val.view(), ValueView::Array(..) | ValueView::Hash(..))
                || crate::vm::vm_light_aggregate_params::named_container_arg_shared_as_is(val)
            {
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
                    && named_param_share_match_key(pd) == key.as_str()
                    && is_eligible_named_scalar_share_param(pd)
            })
        })
    }
}

/// Every name the signature of `cf` binds, those in sub-signatures included.
// Cost: O(p), p = the parameters, sub-signatures included.
fn signature_syms(cf: &CompiledFunction) -> Vec<crate::symbol::Symbol> {
    let mut names = std::collections::HashSet::new();
    for pd in cf.param_defs.iter() {
        crate::compile_shared::collect_sub_signature_names(&pd.sub_signature, &mut names);
    }
    let nested = names.iter().map(|name| crate::symbol::Symbol::intern(name));
    cf.param_name_syms.iter().copied().chain(nested).collect()
}
