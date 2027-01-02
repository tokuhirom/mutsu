//! Subs with named parameters in the specializing tier (ADR-23196 C3).
//!
//! The named light bind (`vm_call_light_typed`) opens a frame, looks every
//! parameter up and marks it before the body starts. A routine whose body the
//! tier has compiled needs none of that: its arguments, named and positional,
//! are put in parameter order here, and the body reads each as it reads a
//! positional sub's (`vm_spec_sub`). The signature the tier sees is that of
//! the positional twin: a rename (`:degree(:$d)`) is its leaf `$d`.
//!
//! A call that is not a plain match of names to parameters (an unknown or
//! repeated name, a missing required one) is left to the light bind, which
//! reports it; so is an argument a parameter's type refuses.

use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_run::{SpecResume, SpecStores};
use super::*;
use crate::ast::ParamDef;
use crate::opcode::inline_param_admission::identity_coercion_base;
use crate::opcode::{LightParamBind, NamedArgsSpec, NamedCallPlan, NamedParamBind};
use crate::runtime::MethodDef;
use crate::runtime::StaticCallSite;
use crate::runtime::call_site::CallSite;
use crate::vm::CallArgKinds;

/// The names of a call that passes none.
static NO_NAMES: NamedArgsSpec = NamedArgsSpec {
    entries: Vec::new(),
    keys: Vec::new(),
};

/// The name `npb`'s value has in the body, when it has exactly one.
// Cost: O(1).
fn body_name<'a>(pd: &'a ParamDef, npb: &'a NamedParamBind) -> Option<&'a str> {
    match (npb.rename, npb.alias_binds.as_slice()) {
        (false, []) => Some(&pd.name),
        (true, [(leaf, Some(_), ..)]) => Some(leaf),
        _ => None,
    }
}

/// The signature of `cf`, bound through `plan`, with every parameter a
/// positional one under its body name; `None` when a parameter is of a user
/// type or takes more than one argument.
// Cost: O(p), p = parameters.
pub(super) fn positional_twin_def(
    cf: &CompiledFunction,
    plan: &NamedCallPlan,
) -> Option<MethodDef> {
    if plan.uses_arg_array
        || plan.named_slurpy
        || plan.array_slurpy
        || plan.params.len() != cf.param_defs.len()
    {
        return None;
    }
    let mut param_defs = Vec::with_capacity(plan.params.len());
    for (i, (pd, pb)) in cf.param_defs.iter().zip(&plan.params).enumerate() {
        let twin = match pb {
            LightParamBind::Positional(_) => pd.clone(),
            LightParamBind::Named(npb) => {
                if pd.where_constraint.is_some()
                    || (!npb.coerces && super::vm_call_light_nominal::is_nominal_param(cf, i))
                {
                    return None;
                }
                // The light gate admits only a value a coercion hands back
                // unchanged, so the body sees a parameter of the target type.
                let type_constraint = match pd.type_constraint.as_deref() {
                    Some(tc) if npb.coerces => Some(identity_coercion_base(tc)?.to_string()),
                    _ => pd.type_constraint.clone(),
                };
                let name = body_name(pd, npb)?.to_string();
                // A body that stores into an `is copy` scalar stops there,
                // and the frame, which binds it so, goes on.
                let copied_scalar = !name.starts_with(['@', '%']);
                ParamDef {
                    traits: pd
                        .traits
                        .iter()
                        .filter(|t| !(copied_scalar && *t == "copy"))
                        .cloned()
                        .collect(),
                    type_constraint,
                    name,
                    slurpy: false,
                    multi_invocant: pd.multi_invocant,
                    ..crate::runtime::implicit_named_slurpy_param()
                }
            }
            LightParamBind::NamedSlurpy { .. } | LightParamBind::ArraySlurpy { .. } => return None,
        };
        param_defs.push(twin);
    }
    let names: Vec<String> = param_defs.iter().map(|pd| pd.name.clone()).collect();
    Some(super::vm_spec_sub::sub_def(
        cf,
        Arc::new(names),
        Arc::new(param_defs),
    ))
}

/// The arguments `args` (the named ones by position in `spec`, or Pairs) in
/// the order of `plan`'s parameters, an omitted optional one filled in; one
/// whose default `arithmetic` says is computed first is entered in `computed`.
/// `None` when they do not match the parameters one to one.
// Cost: O(a * p), a = arguments, p = parameters, both a handful.
fn in_param_order(
    cf: &CompiledFunction,
    plan: &NamedCallPlan,
    args: &[Value],
    spec: Option<&NamedArgsSpec>,
    (arithmetic, computed): (&[bool], &mut Vec<usize>),
) -> Option<Vec<Value>> {
    let mut out: Vec<Option<Value>> = vec![None; plan.params.len()];
    let mut positionals = plan
        .params
        .iter()
        .enumerate()
        .filter(|(_, pb)| matches!(pb, LightParamBind::Positional(_)))
        .map(|(i, _)| i);
    for (pos, arg) in args.iter().enumerate() {
        let given = spec.and_then(|s| s.entries.iter().find(|e| e.pos as usize == pos));
        let named = |sym: Option<Symbol>, key: &str| {
            plan.params.iter().position(|pb| match pb {
                LightParamBind::Named(n) => {
                    (match sym {
                        Some(sym) => n.match_key_sym == sym,
                        None => n.match_key == key,
                    }) || n.alias_keys.iter().any(|k| k == key)
                        || n.outer_alias_keys.iter().any(|k| k == key)
                }
                _ => false,
            })
        };
        let plain = |v: &Value| v.unwrap_varref().clone().into_deref();
        let (at, value) = match given {
            Some(e) => (named(Some(e.sym), &e.key)?, plain(arg)),
            None => match arg.unwrap_varref().view() {
                ValueView::Pair(key, value) => (named(None, key.as_str())?, plain(value)),
                _ => (
                    positionals.next()?,
                    super::vm_call_light::arg_binding_value(arg).into_owned(),
                ),
            },
        };
        let slot = out.get_mut(at)?;
        if slot.is_some() {
            return None;
        }
        *slot = Some(value);
    }
    for (i, pb) in plan.params.iter().enumerate() {
        if out[i].is_some() {
            continue;
        }
        let LightParamBind::Named(npb) = pb else {
            return None;
        };
        if npb.deferred && arithmetic.get(i) == Some(&true) {
            computed.push(i);
            out[i] = Some(Value::NIL);
            continue;
        }
        // Any other default that runs code is the light bind's.
        if npb.required || npb.deferred {
            return None;
        }
        out[i] = Some(match (&npb.fill, npb.fill_from_slot) {
            (Some(fill), _) => fill.clone(),
            // The value of an earlier parameter, by its slot.
            (None, Some(from)) => plan
                .params
                .iter()
                .position(|pb| match pb {
                    LightParamBind::Positional(p) => p.slot == Some(from),
                    LightParamBind::Named(n) => n.slot == Some(from),
                    _ => false,
                })
                .and_then(|j| out.get(j)?.clone())?,
            (None, None) if body_name(&cf.param_defs[i], npb)?.starts_with(['@', '%']) => {
                return None;
            }
            (None, None) => crate::runtime::types::missing_optional_param_value(&cf.param_defs[i]),
        });
    }
    out.into_iter().collect()
}

impl Interpreter {
    /// The specialized run of the named light call of `cf` (bound through
    /// `plan`) on `args`. `Some`: the call's result. `None`: the light frame
    /// runs the call, from the start or from `resume`.
    // Cost: O(a * p + n), a = arguments, p = parameters, n = body ops, plus
    // the calls it makes; the first run after the feedback settles adds the
    // O(n) compile.
    #[inline]
    pub(super) fn try_named_sub_spec(
        &mut self,
        cf: &CompiledFunction,
        (plan, args, spec): (&NamedCallPlan, &[Value], Option<&NamedArgsSpec>),
        (compiled_fns, func_name_sym): (&CompiledFns, Symbol),
        resume: &mut Option<Box<SpecResume>>,
    ) -> Option<Result<Value, RuntimeError>> {
        #[cfg(feature = "jit")]
        let settled = cf.code.jit.spec.settled();
        #[cfg(not(feature = "jit"))]
        let settled = false;
        if !settled || !super::vm_spec_tier::spec_tier_enabled() {
            return None;
        }
        let sub = self.sub_spec_entry(cf);
        let entry = sub.entry()?;
        if entry.given_up() {
            return None;
        }
        let mut computed = Vec::new();
        let mut args = in_param_order(
            cf,
            plan,
            args,
            spec,
            (&entry.arithmetic_defaults, &mut computed),
        )?;
        if !computed.is_empty() && !self.spec_sub_defaults(cf, func_name_sym, &computed, &mut args)
        {
            return None;
        }
        self.run_sub_spec(
            cf,
            entry,
            &args,
            (compiled_fns, func_name_sym, false),
            resume,
        )
    }

    /// The `only` sub that a call of `name` with named arguments runs through
    /// the named light bind, as the name-keyed caches have it: one of this
    /// unit, or one of another unit, which the call op finds in
    /// `otf_call_cache`.
    // Cost: O(1), the caches' probes.
    pub(super) fn named_light_callee(
        &mut self,
        name: Symbol,
        fns: &CompiledFns,
    ) -> Option<Arc<CompiledFunction>> {
        // The body's arguments are plain values: a `\x` that binds the caller's
        // `$` variable could not tell that it was given one.
        let takes_values = |cf: &CompiledFunction| !cf.has_raw_positional_param;
        let key = (name, self.current_package_sym());
        let (cached, fingerprint) = self
            .caches
            .light_call_cache
            .get(self.caches.fn_resolve_gen, &key)
            .copied()
            .unzip();
        if let Some(cf) = cached.and_then(|cached| fns.get(&cached))
            && Some(cf.fingerprint) == fingerprint
        {
            return takes_values(cf).then(|| Arc::clone(cf));
        }
        if self.name_caches_skipped(name) || self.has_multi_candidates_cached_sym(name) {
            return None;
        }
        let entry = self
            .caches
            .otf_call_cache
            .get(self.caches.fn_resolve_gen, &(key.0, key.1, None))?;
        // A `multi` was refused above, as at the call op's own admission.
        super::vm_call_eligibility::is_light_call_eligible(
            &entry.cf,
            name.as_str(),
            super::vm_call_eligibility::LightBindTrust::OnlyRoutine,
        )
        .then(|| Arc::clone(&entry.cf))
        .filter(|cf| takes_values(cf))
    }

    /// `Some` when no routine of the name that the `CallFunc` at body op `at`
    /// calls binds a caller's variable: whichever of a `multi`'s candidates
    /// wins, its parameters take the arguments' values.
    // Cost: O(c * p), c = registered routines of the name, p = parameters.
    pub(super) fn spec_named_sub_takes_values(&mut self, run: &SpecRun<'_>, at: u16) -> Option<()> {
        let Some(OpCode::CallFunc { name_idx, .. }) = run.body.ops.get(usize::from(at)) else {
            return None;
        };
        let name = run.body.const_sym(*name_idx);
        let any = crate::opcode::RWARG_POSITIONAL_UNKNOWN as usize;
        (self.registered_routine_binds_container_at_sym(name.as_str(), name, any) == Some(false))
            .then_some(())
    }

    /// `CallSub` of a call with named arguments, or of a `multi`: the call at
    /// body op `at` on the top `n` values of `stack`. A cached light call of
    /// an `only` sub takes the names out of band; a `multi` is called through
    /// its light-call cache with the names in Pairs, as the frame's call op
    /// does. The arguments are plain values: neither lane binds a caller's
    /// variable. `None` before the callee ran, with the stack as it was.
    // Cost: O(a * p) beyond the callee, a = arguments, p = its parameters.
    pub(super) fn spec_call_by_name(
        &mut self,
        run: &SpecRun<'_>,
        at: u16,
        fns: &CompiledFns,
        (stack, n): (&mut SpecStack, usize),
        (stores, effected): (&mut SpecStores, &mut bool),
    ) -> Option<Step> {
        let (name_idx, sources, literals, types, spec) = match run.body.ops.get(usize::from(at))? {
            OpCode::CallFunc {
                name_idx,
                arg_sources_idx,
                literal_native_args,
                static_arg_types,
                ..
            } => (
                *name_idx,
                *arg_sources_idx,
                *literal_native_args,
                *static_arg_types,
                None,
            ),
            OpCode::CallFuncNamed {
                name_idx,
                spec_idx,
                arg_sources_idx,
                literal_native_args,
                static_arg_types,
                ..
            } => (
                *name_idx,
                *arg_sources_idx,
                *literal_native_args,
                *static_arg_types,
                run.body.named_arg_specs.get(*spec_idx as usize),
            ),
            _ => return None,
        };
        self.sync_world_wraps();
        self.sync_world_tokens();
        let name = run.body.const_sym(name_idx);
        let reaches = self.name_reaches_light_caches(run.body, name_idx);
        let qualified = crate::qualified::is_qualified(name);
        // The named call op asks its own cache for a qualified name too.
        let qualified_named =
            spec.is_some() && qualified && !self.lexicals.amp_param_shadowed_names.contains(&name);
        if !(reaches || qualified_named)
            || stack.top(n)?.iter().any(|a| {
                a.is_any_pair_value()
                    || a.passes_junction()
                    || a.is_proxy_value()
                    || matches!(a.view(), ValueView::Slip(_))
            })
        {
            return None;
        }
        let mut static_args = StaticCallSite::of(run.body, types);
        // The result is read from the body's own stack, where no later call
        // settles a Scalar it still owes.
        static_args.owed_arg_result = false;
        let site = CallSite::of_op(
            static_args,
            sources,
            CallArgKinds {
                named: spec.is_some(),
                slip: false,
            },
            literals,
        );
        // A call that names nothing binds here too, for a sub whose named
        // parameters can all be omitted.
        let given = spec.map_or(&NO_NAMES, |spec| &**spec);
        let only = self.named_light_callee(name, fns).and_then(|cf| {
            let plan = cf.named_call_plan.as_deref();
            let named = |pb: &LightParamBind| matches!(pb, LightParamBind::Named(_));
            ((spec.is_some() || plan.is_some_and(|p| p.params.iter().any(named)))
                && plan.is_none_or(|p| !p.named_slurpy && !p.array_slurpy)
                && self.named_light_admits(&cf, stack.top(n)?, given, None))
            .then_some(cf)
        });
        if only.is_none() && !(reaches && (qualified || self.has_multi_candidates_cached_sym(name)))
        {
            return None;
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        self.sync_source_line(run.body, usize::from(at));
        self.set_pending_callsite_line(None);
        if let Some(cf) = only {
            let args = stack.pop_n(n)?;
            // A sub of another unit runs against its own nested subs' table.
            let own_fns = cf.compiled_fns.as_deref();
            let done = self.call_compiled_function_light_spec(
                &cf,
                &args,
                own_fns.unwrap_or(fns),
                (name.as_str(), name),
                Some(given),
                &site,
            );
            return self.spec_sub_done(done, stack);
        }
        let base = self.stack.len();
        self.stack.extend(stack.top(n)?.iter().cloned());
        for e in spec.iter().flat_map(|s| &s.entries) {
            let key = run.body.constants.get(e.key_idx as usize);
            if let (Some(key), Some(slot)) = (key, self.stack.get_mut(base + e.pos as usize)) {
                let value = std::mem::replace(slot, Value::NIL);
                *slot = Value::pair_str_key(key, value);
            }
        }
        let called = self.try_multi_light_call(
            (Some(run.body), false),
            name,
            u32::try_from(n).ok()?,
            fns,
            &site,
        );
        let done = match called {
            Ok(false) => {
                self.stack.truncate(base);
                return None;
            }
            Ok(true) => Ok(self.stack.pop().unwrap_or(Value::NIL)),
            Err(e) => Err(e),
        };
        self.stack.truncate(base);
        stack.pop_n(n)?;
        self.spec_sub_done(done, stack)
    }
}
