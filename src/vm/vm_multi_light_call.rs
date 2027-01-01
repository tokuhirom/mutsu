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
//!
//! A call that passes a named argument, and a winner with a named parameter,
//! take the lane too, through the named light bind an `only` sub gets
//! (#22600): a named argument keys by its name and its value's type.

use super::*;
use crate::compiled_lazy::RoutineBodySlot;

impl Interpreter {
    /// Whether a named argument carries an Array or Hash the light named bind
    /// would bind as a detached copy where Raku shares the container: a typed,
    /// shaped or lazy one. An untyped one binds as the caller's own node
    /// ([`super::vm_light_aggregate_params::named_container_arg_shared_as_is`]).
    // Cost: O(a), a = arguments; one view check each.
    pub(super) fn passes_unshared_container_by_name(args: &[Value]) -> bool {
        args.iter().any(|arg| {
            matches!(
                arg.unwrap_varref().view(),
                ValueView::Pair(_, val)
                    if matches!(val.view(), ValueView::Array(..) | ValueView::Hash(..))
                        && !super::vm_light_aggregate_params::named_container_arg_shared_as_is(val)
            )
        })
    }

    /// The cached multi call of `name_sym` at a `CallFunc` site, or `false` (stack untouched)
    /// when the call is not one: not a multi name, a `|` argument, a
    /// junction or proxy argument, a key the cache does not hold, or a winner
    /// the light bind does not admit for these arguments.
    ///
    /// `framed`: the caller, whose code is `code`, has its frame open. A
    /// compiled body (`vm_spec_sub_named`) has none: what the callee writes
    /// back to its caller then stays pending.
    // Cost: O(a + p), a = arguments (the type keys and one hash probe),
    // p = the winner's parameters (the light bind's admissions), plus the call.
    pub(super) fn try_multi_light_call(
        &mut self,
        (code, framed): (Option<&CompiledCode>, bool),
        name_sym: Symbol,
        arity: u32,
        compiled_fns: &CompiledFns,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<bool, RuntimeError> {
        // The caller's code when its frame is open.
        let frame = code.filter(|_| framed);
        let call_has_named = site.arg_kinds.named;
        // The empty test first: a program that never took a multi's light
        // path pays one load per call here, not the multi-name probe.
        if (self.caches.multi_light_cache.is_empty()
            && self.caches.multi_plan_light_cache.is_empty())
            || self.in_lvalue_assignment
            // A qualified name (`Mod::f`) is no multi name to that probe, which
            // looks for candidates of the bare name in the visible packages.
            || !(crate::qualified::is_qualified(name_sym)
                || self.has_multi_candidates_cached_sym(name_sym))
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
            if v.passes_junction() || matches!(view, ValueView::Proxy { .. }) {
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
        // A named argument keys by its name and value type, as the resolution
        // itself is cached (`resolve_function_multi_cached_sym`).
        let keys = if call_has_named {
            if Self::passes_unshared_container_by_name(&args) {
                return Ok(false);
            }
            self.multi_arg_type_keys_with_named_at(&args, site)
        } else {
            self.multi_arg_type_keys_at(&args, site)
        };
        let Some(keys) = keys else {
            return Ok(false);
        };
        let key = (self.current_package_sym(), name_sym, keys);
        let name = name_sym.as_str();
        let typed = self
            .caches
            .multi_light_cache
            .get(self.caches.fn_resolve_gen, &key, || {
                self.dispatch.fn_family_gens.of_name(name_sym)
            });
        // A type-deterministic family's winner comes from the key alone; a
        // value-dependent one's from its stage program, which has already
        // checked the winner's `where` clauses (`vm_multi_plan_light_call`).
        // Either way the winner's constraints hold: its stage program checked
        // them, or the resolution recorded under this key did and only the
        // type and the definedness of an argument decide them. So it binds
        // without checking them again (ADR-18580 D2).
        let (hit, trust) = match typed {
            Some(Some(hit)) => (hit, super::vm_call_eligibility::LightBindTrust::Constraints),
            Some(None) => return Ok(false),
            None => {
                match self.multi_plan_light_winner(
                    code,
                    (name, name_sym),
                    &args,
                    &key,
                    compiled_fns,
                    site,
                ) {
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
        // table); it runs light only from a unit the light binds enter, as
        // `compile_and_call_function_def_named`'s light branch requires.
        // A caller without a table of its own (a code value's call) has the
        // body of the winner's declaration.
        let owned = match &hit.body {
            None if compiled_fns.is_empty() => hit
                .def
                .compiled_fn()
                .filter(|cf| cf.fingerprint == hit.fingerprint),
            body => body.as_ref(),
        };
        let caller_fns = compiled_fns;
        let Some(cf) = (match owned {
            Some(body) => (hit.caller_unit == self.current_unit
                && self.unit_admits_light_body(body))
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
        // The routine runs under its own name, not the qualified one the site
        // spells, as `compile_and_call_function_def_named` runs it.
        let site_name_sym = name_sym;
        let (name, name_sym) = if owned.is_some() && hit.def.name != name_sym {
            let own = hit.def.name;
            if self.routine_is_wrapped_mut(own.as_str()) {
                return Ok(false);
            }
            (own.as_str(), own)
        } else {
            (name, name_sym)
        };
        if call_has_named
            || !self.is_positional_light_call_eligible_where(
                cf,
                name,
                Self::positional_light_argc(&args),
                &args,
                frame,
                trust,
            )
        {
            // Named parameters with fast types and constant defaults bind
            // through the named light bind, as an `only` sub's do.
            let named_light = self.multi_named_light_bind_admits(cf, name, &args, code);
            // A registry-resolved winner the light binds do not take (a
            // default, `is copy`) still skips the resolution: it enters
            // through the by-definition call the generic path would make
            // with it (#22600).
            // (Which of the two needs argument sources differs: see
            // `def_takes_named_light`.)
            let named_light = named_light && Self::def_takes_named_light(&hit.def);
            let by_definition =
                owned.is_some() && !call_has_named && Self::def_binds_without_arg_sources(&hit.def);
            if !named_light && !by_definition {
                return Ok(false);
            }
            self.stack.truncate(start);
            loan_env!(self, set_pending_callsite_line(cl));
            if named_light {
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
                let mut args = args;
                self.bind_named_term_args(cf, &mut args, None, code);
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
                        if let Some(code) = frame {
                            self.apply_pending_rw_writeback(code);
                        }
                        return Err(e);
                    }
                };
                self.stack.push(result);
                if let Some(code) = frame {
                    self.drain_and_reconcile_after_cached_call(code);
                }
                return Ok(true);
            }
            let fetches_proxy = Self::def_fetches_returned_proxy(&hit.def);
            // By the name the site spells: this call may cache the routine
            // under it, which the bare name of a `Mod::f` must not get.
            let result = self.compile_and_call_function_def_named::<true>(
                &hit.def,
                args,
                caller_fns,
                None,
                site_name_sym,
                site,
            );
            let result = match result {
                Ok(v) => loan_env!(self, maybe_fetch_rw_proxy(v, fetches_proxy))?,
                Err(e) => {
                    if let Some(code) = frame {
                        self.apply_pending_rw_writeback(code);
                    }
                    return Err(e);
                }
            };
            self.stack.push(result);
            if let Some(code) = frame {
                self.drain_and_reconcile_after_cached_call(code);
            }
            return Ok(true);
        }
        // The winner runs on the tier an `only` sub with its body gets, with
        // the dispatch frames only when something can read them
        // (`vm_multi_trir_call`).
        if cl.is_none()
            && let Some(result) = self.try_multi_winner_trir(
                frame,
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
                    if let Some(code) = frame {
                        self.apply_pending_rw_writeback(code);
                    }
                    return Err(e);
                }
            };
            self.stack.push(result);
            if let Some(code) = frame {
                self.drain_and_reconcile_after_cached_call(code);
            }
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
                frame,
                site,
            )
        } else {
            self.call_compiled_function_positional_light(
                cf,
                &args,
                compiled_fns,
                (name, name_sym),
                frame,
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
                if let Some(code) = frame {
                    self.apply_pending_rw_writeback(code);
                }
                return Err(e);
            }
        };
        self.stack.push(result);
        if let Some(code) = frame {
            self.drain_and_reconcile_after_cached_call(code);
        }
        Ok(true)
    }

    /// Whether the light binds may run `cf` from here: a body of the running
    /// compilation unit, or of a settled loaded module, whose unit they enter
    /// (#22850). An `EVAL` unit's routine keeps the general binder, which
    /// links it to the code around the `EVAL`.
    // Cost: O(1).
    pub(super) fn unit_admits_light_body(&self, cf: &CompiledFunction) -> bool {
        let unit = self.io.unit_of_source_sym(cf.source_file_sym());
        unit == self.current_unit || self.module.unit_is_settled_loaded_module(unit)
    }

    /// Whether the named light bind takes this call of a multi winner.
    /// Without the arg-source table, an `@`/`%` passed by name could be one
    /// that must share its container, so such a call stays general.
    /// `caller_code` is as for `named_light_call_needs_binder`.
    // Cost: O(a + p), a = arguments, p = parameters (the shape is memoized).
    pub(super) fn multi_named_light_bind_admits(
        &self,
        cf: &CompiledFunction,
        name: &str,
        args: &[Value],
        caller_code: Option<&CompiledCode>,
    ) -> bool {
        super::vm_light_named_slurpy::multi_named_light_shape(cf, name)
            && !Self::passes_unshared_container_by_name(args)
            && super::vm_light_aggregate_params::light_named_aggregates_admitted(cf, args)
            && super::vm_light_aggregate_params::named_light_aggregate_args_admitted(
                cf,
                args,
                None,
                |pd, arg| self.named_term_arg_admitted(cf, pd, arg, caller_code),
            )
    }

    /// Run `cf`, the winner of a captured family with a named parameter,
    /// through the named light bind; the dispatch frame and samewith context
    /// are the caller's. `None`, having done nothing, when that bind does not
    /// take these arguments.
    // Cost: O(a + p), a = arguments, p = parameters, plus the call.
    pub(crate) fn call_captured_winner_named_light(
        &mut self,
        cf: &Arc<CompiledFunction>,
        param_defs: &[crate::ast::ParamDef],
        name: (&str, Symbol),
        args: &[Value],
        compiled_fns: &CompiledFns,
    ) -> Option<Result<Value, RuntimeError>> {
        let general = args.iter().any(|a| {
            let value = a.unwrap_varref();
            (value.is_any_pair_value() && !value.is_string_pair_value())
                || super::vm_call_helpers::bound_proxy(a).is_some()
        });
        if general
            || !Self::params_take_named_light(param_defs)
            || !self.multi_named_light_bind_admits(cf, name.0, args, None)
        {
            return None;
        }
        let site = crate::runtime::call_site::CallSite::none();
        Some(self.call_compiled_function_light(cf, args, compiled_fns, name.0, name.1, &site))
    }

    /// Whether `def`'s binder never reads the call site's argument sources
    /// (which only the generic path hands over): no `is raw`/`is rw`
    /// parameter and no sigilless one, which bind the caller's variable.
    // Cost: O(p), p = parameters.
    pub(super) fn def_binds_without_arg_sources(def: &crate::ast::FunctionDef) -> bool {
        Self::params_bind_without_arg_sources(&def.param_defs)
    }

    /// [`Self::def_binds_without_arg_sources`] of a signature.
    // Cost: O(p), p = parameters.
    fn params_bind_without_arg_sources(param_defs: &[crate::ast::ParamDef]) -> bool {
        param_defs
            .iter()
            .all(|pd| !pd.sigilless && !pd.traits.iter().any(|t| t == "raw" || t == "rw"))
    }

    /// Whether the named light bind may run `def` without the call site's
    /// argument sources: no `is raw`/`is rw` parameter. A `\x` is no obstacle
    /// here, unlike for the general binder: that bind takes one only when the
    /// argument itself shows that no variable stands behind it
    /// ([`super::vm_call_light_sigilless::light_term_value_arg`]).
    // Cost: O(p), p = parameters.
    pub(super) fn def_takes_named_light(def: &crate::ast::FunctionDef) -> bool {
        Self::params_take_named_light(&def.param_defs)
    }

    /// [`Self::def_takes_named_light`] of a signature.
    // Cost: O(p), p = parameters.
    fn params_take_named_light(param_defs: &[crate::ast::ParamDef]) -> bool {
        param_defs
            .iter()
            .all(|pd| !pd.traits.iter().any(|t| t == "raw" || t == "rw"))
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
