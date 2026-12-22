//! A bare multi call whose winner is a function of its argument types goes
//! straight to the winner's positional light bind (#10109, ADR-12529 §2.4).
//!
//! A `multi` name is kept out of the name-keyed light-call caches, since one
//! entry would serve every argument shape (#10107). Each call therefore took
//! the whole generic dispatch: argument normalization, the resolution and
//! compiled-body probes of `dispatch_func_call_inner`, and a dozen memoized
//! "is this a multi / a proto / declared" predicates, about 1.4x a plain sub
//! call with the same signature.
//!
//! `multi_light_cache` keys the whole dispatch the way
//! `func_multi_resolve_cache` keys the winner: (package, name, argument type
//! keys). The generic path fills it when a call of a type-deterministic family
//! took the positional light bind; a later call with the same argument types
//! re-checks only what can differ per call (the light bind's admissions, a
//! wrapper, the mainline-capture block) and then runs exactly what the
//! generic path's light branch runs: the dispatch frame `nextsame`/`callsame`
//! read, the samewith context, and the light bind.

use super::*;
use crate::compiled_lazy::RoutineBodySlot;
use crate::value::FunctionDefHostExt;

impl Interpreter {
    /// The cached multi call at a `CallFunc` site, or `false` (stack untouched)
    /// when the call is not one: not a multi name, a named or `|` argument, a
    /// junction or proxy argument, a key the cache does not hold, or a winner
    /// the light bind does not admit for these arguments.
    // Cost: O(a + p), a = arguments (the type keys and one hash probe),
    // p = the winner's parameters (the light bind's admissions), plus the call.
    /// Whether a named argument carries an Array or Hash: the light named
    /// bind would bind a detached copy where Raku shares the container.
    // Cost: one view check per argument.
    fn passes_container_by_name(args: &[Value]) -> bool {
        args.iter().any(|arg| {
            matches!(
                arg.unwrap_varref().view(),
                ValueView::Pair(_, val) if matches!(val.view(), ValueView::Array(..) | ValueView::Hash(..))
            )
        })
    }

    pub(super) fn try_multi_light_call(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        compiled_fns: &CompiledFns,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<bool, RuntimeError> {
        let name_sym = code.const_sym(name_idx);
        // The empty test first: a program that never took a multi's light
        // path pays one load per call here, not the multi-name probe.
        if (self.caches.multi_light_cache.is_empty()
            && self.caches.multi_plan_light_cache.is_empty())
            || self.in_lvalue_assignment
            || !self.has_multi_candidates_cached_sym(name_sym)
        {
            return Ok(false);
        }
        let arity = arity as usize;
        if self.stack.len() < arity {
            return Ok(false);
        }
        let start = self.stack.len() - arity;
        // The generic path drops the parser's callsite-line marker (always the
        // last argument) before it resolves, and auto-fetches a proxy; the
        // keys must be those of the arguments it would have resolved with.
        let mut cl: Option<i64> = None;
        for (i, v) in self.stack[start..].iter().enumerate() {
            let view = v.view();
            if matches!(view, ValueView::Junction { .. } | ValueView::Proxy { .. }) {
                return Ok(false);
            }
            if let Some(line) = Self::callsite_line_of_view(&view) {
                if i + 1 != arity {
                    return Ok(false);
                }
                cl = Some(line);
            }
        }
        let end = self.stack.len() - usize::from(cl.is_some());
        let args: Vec<Value> = self.stack[start..end].to_vec();
        let Some(keys) = self.multi_arg_type_keys_at(&args, site) else {
            return Ok(false);
        };
        let key = (self.current_package_sym(), name_sym, keys);
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let typed = self
            .caches
            .multi_light_cache
            .get(self.caches.fn_resolve_gen, &key, || {
                self.dispatch.fn_family_gens.of_name(name_sym)
            });
        // A type-deterministic family's winner comes from the key alone; a
        // value-dependent one's from its stage program, which has already
        // checked the winner's `where` clauses (`vm_multi_plan_light_call`).
        // A program-picked winner's constraints were all checked by its stage
        // program, so it binds without checking them again (ADR-18580 D2).
        let (hit, trust) = match typed {
            Some(Some(hit)) => (hit, super::vm_call_eligibility::LightBindTrust::None),
            Some(None) => return Ok(false),
            None => {
                match self.multi_plan_light_winner(code, name, name_sym, &args, &key, compiled_fns)
                {
                    Some(hit) => (hit, super::vm_call_eligibility::LightBindTrust::Constraints),
                    None => return Ok(false),
                }
            }
        };
        // A winner resolved through a `{*}` proto stands only while that proto
        // is the visible one: an inner scope's proto shadows it.
        if let Some(guard) = &hit.proto
            && !self.proto_guard_holds(name, guard, &args)
        {
            return Ok(false);
        }
        // A registry-resolved winner carries its own body (and nested-sub
        // table); it runs light only inside the caller's own compilation unit,
        // as `compile_and_call_function_def_named`'s light branch requires.
        let owned = hit.body.as_ref();
        let caller_fns = compiled_fns;
        let Some(cf) = (match owned {
            Some(body) => (self.io.unit_of_source_sym(body.source_file_sym()) == self.current_unit)
                .then_some(body),
            None => compiled_fns
                .get(&hit.key)
                .filter(|cf| cf.fingerprint == hit.fingerprint),
        }) else {
            return Ok(false);
        };
        let compiled_fns = match owned {
            Some(body) => body.compiled_fns.as_deref().unwrap_or(compiled_fns),
            None => compiled_fns,
        };
        if loan_env!(self, routine_is_test_assertion_by_name(name, &args))
            || self.routine_is_wrapped_mut(name)
        {
            return Ok(false);
        }
        if !self.is_positional_light_call_eligible_where(
            cf,
            name,
            Self::positional_light_argc(&args),
            &args,
            Some(code),
            trust,
        ) {
            // A registry-resolved winner the light bind does not take (a
            // named parameter, a default, `is copy`) still skips the
            // resolution: it enters through the by-definition call the
            // generic path would make with it (#22600).
            if owned.is_none() || !Self::def_binds_without_arg_sources(&hit.def) {
                return Ok(false);
            }
            self.stack.truncate(start);
            loan_env!(self, set_pending_callsite_line(cl));
            // Named parameters with fast types and constant defaults bind
            // through the named light bind, as an `only` sub's do. Without
            // the arg-source table, an `@`/`%` passed by name could be one
            // that must share its container, so such a call stays general.
            if super::vm_call_eligibility::is_light_call_eligible(cf, name)
                && !Self::passes_container_by_name(&args)
            {
                let pushed_dispatch = loan_env!(
                    self,
                    push_multi_dispatch_frame_with_winner_sym(
                        name,
                        name_sym,
                        &args,
                        Some(&hit.def),
                        site
                    )
                );
                self.dispatch.push_samewith_context(name, None, None);
                let result = self.call_compiled_function_light(
                    cf,
                    &args,
                    compiled_fns,
                    name,
                    name_sym,
                    site,
                );
                self.dispatch.pop_samewith_context();
                if pushed_dispatch {
                    self.dispatch.pop_multi_dispatch();
                }
                let result = match result {
                    Ok(v) => loan_env!(self, maybe_fetch_rw_proxy(v, cf.fetches_returned_proxy()))?,
                    Err(e) => {
                        self.apply_pending_rw_writeback(code);
                        return Err(e);
                    }
                };
                self.stack.push(result);
                self.drain_and_reconcile_after_cached_call(code);
                return Ok(true);
            }
            let fetches_proxy = Self::def_fetches_returned_proxy(&hit.def);
            let result = self.compile_and_call_function_def_named(
                &hit.def, args, caller_fns, None, name_sym, site,
            );
            let result = match result {
                Ok(v) => loan_env!(self, maybe_fetch_rw_proxy(v, fetches_proxy))?,
                Err(e) => {
                    self.apply_pending_rw_writeback(code);
                    return Err(e);
                }
            };
            self.stack.push(result);
            self.drain_and_reconcile_after_cached_call(code);
            return Ok(true);
        }
        // The winner runs on the tier an `only` sub with its body gets, with
        // the dispatch frames only when something can read them
        // (`vm_multi_trir_call`).
        if cl.is_none()
            && let Some(result) =
                self.try_multi_winner_trir(
                    code,
                    cf,
                    compiled_fns,
                    (name, name_sym),
                    &args,
                    (&hit.def, site),
                )
        {
            let result = match result {
                Ok(v) => loan_env!(self, maybe_fetch_rw_proxy(v, cf.fetches_returned_proxy()))?,
                Err(e) => {
                    self.apply_pending_rw_writeback(code);
                    return Err(e);
                }
            };
            self.stack.push(result);
            self.drain_and_reconcile_after_cached_call(code);
            return Ok(true);
        }
        self.stack.truncate(start);
        loan_env!(self, set_pending_callsite_line(cl));
        let pushed_dispatch = loan_env!(
            self,
            push_multi_dispatch_frame_with_winner_sym(name, name_sym, &args, Some(&hit.def), site)
        );
        self.dispatch.push_samewith_context(name, None, None);
        let result = if trust == super::vm_call_eligibility::LightBindTrust::Constraints {
            self.call_compiled_function_positional_light_verified(
                cf,
                &args,
                compiled_fns,
                (name, name_sym),
                Some(code),
                site,
            )
        } else {
            self.call_compiled_function_positional_light(
                cf,
                &args,
                compiled_fns,
                (name, name_sym),
                Some(code),
                site,
            )
        };
        self.dispatch.pop_samewith_context();
        if pushed_dispatch {
            self.dispatch.pop_multi_dispatch();
        }
        let result = match result {
            Ok(v) => loan_env!(self, maybe_fetch_rw_proxy(v, cf.fetches_returned_proxy()))?,
            Err(e) => {
                // The callee's UNDO/LEAVE writes reach the caller's slots on
                // an exceptional exit too, as on the generic path.
                self.apply_pending_rw_writeback(code);
                return Err(e);
            }
        };
        self.stack.push(result);
        self.drain_and_reconcile_after_cached_call(code);
        Ok(true)
    }

    /// Record a multi call the generic path is about to run through the
    /// positional light bind, for [`Self::try_multi_light_call`]: only for a
    /// family whose winner is a pure function of the argument type keys
    /// (`func_multi_dispatch_type_cacheable`), resolved as such, with a
    /// compiled body in `compiled_fns`.
    // Cost: O(a) for a key already recorded, a = arguments; else O(a + f),
    // f = `compiled_fns` entries (finding the body's key), once per key.
    pub(super) fn note_multi_light_call(
        &mut self,
        (name, name_sym): (&str, Symbol),
        args: &[Value],
        winner: Option<&Arc<crate::ast::FunctionDef>>,
        cf: &CompiledFunction,
        compiled_fns: &CompiledFns,
        site: &crate::runtime::CallSite,
    ) {
        let Some(def) = winner else {
            return;
        };
        let pkg_sym = self.current_package_sym();
        if self.module.operator_has_import_scope_sym(name_sym) {
            return;
        }
        if !self.func_multi_dispatch_type_cacheable(pkg_sym, name_sym, name) {
            self.note_multi_plan_light_call((name, name_sym), args, def, cf, compiled_fns, site);
            return;
        }
        let Some(keys) = self.multi_arg_type_keys_at(args, site) else {
            return;
        };
        let generation = self.caches.fn_resolve_gen;
        let key = (pkg_sym, name_sym, keys);
        if self
            .caches
            .multi_light_cache
            .get(generation, &key, || {
                self.dispatch.fn_family_gens.of_name(name_sym)
            })
            .is_some()
        {
            return;
        }
        let entry = compiled_fns
            .iter()
            .find(|(_, f)| std::ptr::eq(Arc::as_ptr(f), cf))
            .map(
                |(k, _)| crate::runtime::resolution_caches::MultiLightWinner {
                    def: Arc::clone(def),
                    key: *k,
                    fingerprint: cf.fingerprint,
                    body: None,
                    proto: None,
                },
            );
        self.caches.multi_light_cache.insert(
            generation,
            self.caches.fn_resolve_gen,
            || self.dispatch.fn_family_gens.of_name(name_sym),
            key,
            entry,
        );
    }

    /// Record a multi call whose winner the generic path resolved through the
    /// registry -- not one of the caller's `compiled_fns` -- so the next call
    /// with the same argument types takes [`Self::try_multi_light_call`]
    /// instead of resolving and entering `compile_and_call_function_def_named`
    /// again (#22600). The entry owns the winner's compiled body. Only for a
    /// family whose winner is a pure function of the argument type keys, a
    /// winner in the caller's compilation unit, and a call the positional
    /// light bind admits.
    // Cost: O(a + p) for a key already recorded, a = arguments, p = the
    // winner's parameters; once per key also the winner's (cached) compile.
    pub(super) fn note_multi_light_def_call(
        &mut self,
        code: &CompiledCode,
        (name, name_sym): (&str, Symbol),
        args: &[Value],
        def: &Arc<crate::ast::FunctionDef>,
        proto: Option<Arc<crate::runtime::resolution_caches::ProtoGuard>>,
        site: &crate::runtime::CallSite,
    ) {
        if self.in_lvalue_assignment || self.module.operator_has_import_scope_sym(name_sym) {
            return;
        }
        let pkg_sym = self.current_package_sym();
        if !self.func_multi_dispatch_type_cacheable(pkg_sym, name_sym, name) {
            // A value-dependent family: its keyed plan picks the winner per
            // call (ADR-18580), once the light bind admits every candidate.
            self.note_multi_plan_light_def_call((name, name_sym), args, def, proto, site);
            return;
        }
        let Some(keys) = self.multi_arg_type_keys_at(args, site) else {
            return;
        };
        let generation = self.caches.fn_resolve_gen;
        let key = (pkg_sym, name_sym, keys);
        if self
            .caches
            .multi_light_cache
            .get(generation, &key, || {
                self.dispatch.fn_family_gens.of_name(name_sym)
            })
            .is_some()
        {
            return;
        }
        if def.dispatchee().is_some() {
            return;
        }
        let cf = match def.compiled_fn() {
            Some(compiled) => Arc::clone(compiled),
            None => self.otf_compile_function_def(def),
        };
        if self.io.unit_of_source_sym(cf.source_file_sym()) != self.current_unit
            || !(self.is_positional_light_call_eligible_where(
                &cf,
                name,
                Self::positional_light_argc(args),
                args,
                Some(code),
                super::vm_call_eligibility::LightBindTrust::None,
            ) || Self::def_binds_without_arg_sources(def))
            || loan_env!(self, routine_is_test_assertion_by_name(name, args))
            || self.routine_is_wrapped_mut(name)
        {
            return;
        }
        let entry = crate::runtime::resolution_caches::MultiLightWinner {
            def: Arc::clone(def),
            key: def.name,
            fingerprint: cf.fingerprint,
            body: Some(cf),
            proto,
        };
        self.caches.multi_light_cache.insert(
            generation,
            self.caches.fn_resolve_gen,
            || self.dispatch.fn_family_gens.of_name(name_sym),
            key,
            Some(entry),
        );
    }

    /// Whether `def`'s binder never reads the call site's argument sources
    /// (which only the generic path hands over): no `is raw`/`is rw`
    /// parameter and no sigilless one, which bind the caller's variable.
    // Cost: O(p), p = parameters.
    fn def_binds_without_arg_sources(def: &crate::ast::FunctionDef) -> bool {
        def.param_defs
            .iter()
            .all(|pd| !pd.sigilless && !pd.traits.iter().any(|t| t == "raw" || t == "rw"))
    }

    /// Whether a cached winner's `{*}` proto still stands for this call: it is
    /// the visible proto of `name` (an inner scope's proto shadows it without
    /// moving the family's generation), and its value gate, if any, admits
    /// the arguments.
    // Cost: O(1) expected (the proto memo) plus the gate's comparisons.
    pub(super) fn proto_guard_holds(
        &mut self,
        name: &str,
        guard: &crate::runtime::resolution_caches::ProtoGuard,
        args: &[Value],
    ) -> bool {
        self.resolve_proto_function_memoized(name)
            .is_some_and(|current| Arc::ptr_eq(&current, &guard.proto))
            && guard
                .gate
                .as_ref()
                .is_none_or(|gate| self.proto_gate_holds(gate, args))
    }

    /// Whether the closure's captured `&name` binding (upvalue `index`) is a
    /// multi dispatcher of the family `name` whose candidate set is the one a
    /// by-name call of `name` resolves right now: built under the current
    /// registry generation (the declaring block is still live, or its exact
    /// map is back) for the running package. Such a `&name(...)` call
    /// (ADR-12529 phase 2, slice 6) then takes the `CallFunc` path, whose
    /// call-site caches the dispatcher value's own call path lacks.
    // Cost: O(1): one upvalue read and two env probes of the dispatcher.
    pub(super) fn family_dispatcher_is_current(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        index: u32,
    ) -> bool {
        let Some(Some(value)) = self.upvalues.get(index as usize) else {
            return false;
        };
        let value = value.clone().into_deref();
        let ValueView::Sub(data) = value.view() else {
            return false;
        };
        data.package == self.current_package_sym()
            && matches!(
                data.env.get("__mutsu_multi_dispatch_gen").map(Value::view),
                Some(ValueView::Int(g)) if g == self.caches.fn_resolve_gen as i64
            )
            && Self::is_family_dispatcher_of(
                &value,
                crate::vm::vm_value_helpers::const_str(code, name_idx),
            )
    }
}
