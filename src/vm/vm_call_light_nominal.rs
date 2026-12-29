//! A sub's user-typed positional parameter on the positional-light path
//! (ADR-22584 §2.4).
//!
//! `sub f(Trie $t)` used to leave the light path for the general binder
//! (~22k instructions per call) because no shape test answers a user type.
//! The routine's parameter type cache (`routine_param_type_keys`, shared with
//! the method fast binder) holds each constraint's resolution and the instance
//! memo's key for one registry generation and declaring package.
//!
//! The light path runs in a frame whose env is not the one the general binder
//! resolves a constraint in: a caller's lexical `my class C` may be visible
//! there. So the light path never resolves a name itself. The general binder
//! fills the cache right after it binds, in the callee's own scope
//! ([`Interpreter::warm_light_nominal_params`]); the light gate then admits a
//! call only when that entry is current and the instance memo already holds a
//! `True` answer for every user-typed argument
//! ([`Interpreter::light_nominal_args_admitted`]), both pure reads. Any other
//! call takes the general binder, which answers it and fills what is missing.
//!
//! A core container type (`Positional:D $w`) and a coercion to a core scalar
//! type (`Real() $v`), and a subset of one integer comparison (`subset P of
//! Int where * > 0`), go the same way, with the argument's shape in place of
//! the memo ([`InlineParamAdmission`]). On the named light path
//! ([`Interpreter::light_nominal_named_args_admitted`]) the same admission
//! covers the positionals among the named arguments and the named parameters
//! that coerce.

use super::vm_call_light::arg_binding_value;
use super::*;
use crate::opcode::inline_param_admission::InlineParamAdmission;

/// Whether the per-site type cache may serve a check (ADR-22584 §2.8):
/// `MUTSU_TYPE_SITE_CACHE=off` keeps every user-typed parameter on the
/// general binder, for bisecting a suspected miscompile. Read once.
// Cost: O(1) after the first call.
pub(super) fn type_site_cache_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var("MUTSU_TYPE_SITE_CACHE").map_or(true, |v| v != "off"))
}

/// Whether parameter `i` of `cf` is a [`crate::opcode::FastParamCheck::Nominal`] one.
// Cost: O(1).
#[inline]
pub(super) fn is_nominal_param(cf: &CompiledFunction, i: usize) -> bool {
    matches!(
        cf.param_fast_types.get(i),
        Some(crate::opcode::FastParamCheck::Nominal { .. })
    )
}

/// Whether `cf` has a [`crate::opcode::FastParamCheck::Nominal`] parameter.
// Cost: O(p), p = parameters.
#[inline]
fn has_nominal_params(cf: &CompiledFunction) -> bool {
    cf.param_fast_types
        .iter()
        .any(|check| matches!(check, crate::opcode::FastParamCheck::Nominal { .. }))
}

/// Whether the parameter in slot `from`, whose value is the default of
/// parameter `i`, is a coercing one of the same type: what it holds then needs
/// no conversion for parameter `i` either.
// Cost: O(p), p = parameters.
fn fills_from_twin(
    cf: &CompiledFunction,
    plan: &crate::opcode::NamedCallPlan,
    i: usize,
    from: usize,
) -> bool {
    use crate::opcode::LightParamBind;
    plan.params
        .iter()
        .zip(&cf.param_defs[..])
        .any(|(bind, pd)| {
            matches!(bind, LightParamBind::Named(npb) if npb.coerces && npb.slot == Some(from))
                && pd.type_constraint == cf.param_defs[i].type_constraint
        })
}

impl Interpreter {
    /// After the general binder bound a call of `cf`, fill the routine's
    /// parameter type cache if it is not current, in the scope the binder
    /// resolved the constraints in. A no-op for a routine with no user-typed
    /// positional the light path could take.
    // Cost: O(p) for the scan; one lock on a current entry; else one
    // resolution and memo admission per typed parameter.
    pub(super) fn warm_light_nominal_params(&mut self, cf: &CompiledFunction) {
        if !cf.code.param_types_capture_free
            || !has_nominal_params(cf)
            || !type_site_cache_enabled()
        {
            return;
        }
        crate::env::with_static_links_honoured(|| {
            self.routine_param_type_keys(&cf.code, cf.package_sym(), &cf.param_defs)
        });
    }

    /// Whether a call of the typed-chunk routine `cf` should take the general
    /// binder once instead of its chunk. The chunk binds without the routine's
    /// parameter type cache, so a routine that only ever ran its chunk left
    /// the cache empty, the light gate refused it, and no call was ever
    /// remembered at its site.
    // Cost: O(p) for the scan; one lock for a routine with user-typed
    // positionals.
    pub(super) fn nominal_params_unwarmed(&self, cf: &CompiledFunction) -> bool {
        cf.code.param_types_capture_free
            && has_nominal_params(cf)
            && type_site_cache_enabled()
            && cf
                .code
                .param_type_cache
                .get(self.types.registry_write_generation(), cf.package_sym())
                .is_none()
    }

    /// The per-call half of the light gate for `cf`'s user-typed positionals:
    /// the routine's cache entry is current and the instance memo answers
    /// `True` for each such argument in `args` (positional, in order). Pure
    /// reads; `true` for a routine with none. `convert`: the caller's bind
    /// converts an argument a coercing parameter takes
    /// ([`Self::convert_light_args`]), so one that is still to be converted
    /// is admitted too.
    // Cost: O(p) for the scan; for a routine with user-typed positionals one
    // lock and one memo probe per such parameter.
    pub(super) fn light_nominal_args_admitted(
        &self,
        cf: &CompiledFunction,
        args: &[Value],
        convert: bool,
    ) -> bool {
        if !has_nominal_params(cf) {
            return true;
        }
        let generation = self.types.registry_write_generation();
        let Some(keys) = cf.code.param_type_cache.get(generation, cf.package_sym()) else {
            return false;
        };
        cf.param_fast_types.iter().enumerate().all(|(i, check)| {
            if !matches!(check, crate::opcode::FastParamCheck::Nominal { .. }) {
                return true;
            }
            let Some(arg) = args.get(i) else {
                // The prologue runs and checks the default. A dispatch that
                // has run it already leaves the call to the general binder,
                // which knows whether that value is this call's.
                return self.dispatch.matched_defaults.is_empty()
                    && cf.param_defs.get(i).is_some_and(|pd| pd.default.is_some());
            };
            let Some(Some(key)) = keys.get(i) else {
                return false;
            };
            self.light_nominal_arg_admitted(key, arg)
                || (convert
                    && key.inline.is_some_and(|inline| {
                        super::vm_core_coercion::converts(inline, &arg_binding_value(arg))
                    }))
        })
    }

    /// [`Self::warm_light_nominal_params`] for a closure the light closure
    /// call could take but for its user-typed parameters: in the scope the
    /// binder just bound in, the closure's own package current.
    // Cost: O(1) for a closure without one; else one lock on a current entry,
    // or one resolution and memo admission per typed parameter.
    pub(super) fn warm_light_closure_types(
        &mut self,
        data: &crate::value::SubData,
        cc: &CompiledCode,
        param_syms: &crate::value::ParamNameSyms,
    ) {
        let typed = |params: &[crate::vm::LightDefParam]| {
            params.iter().any(|param| param.user_type().is_some())
        };
        if !cc.param_types_capture_free
            || !(param_syms.light_call_params.as_deref().is_some_and(typed)
                || param_syms
                    .light_fill_params
                    .as_ref()
                    .is_some_and(|fill| typed(&fill.params))
                || param_syms
                    .light_slurpy_params
                    .as_ref()
                    .is_some_and(|slurpy| typed(&slurpy.params)))
            || !type_site_cache_enabled()
        {
            return;
        }
        let _package = (!crate::qualified::is_global_package(data.package))
            .then(|| self.enter_package_guarded_sym(data.package));
        crate::env::with_static_links_honoured(|| {
            self.routine_param_type_keys(cc, data.package, &data.param_defs)
        });
    }

    /// The keys [`Self::warm_light_closure_types`] filled for the closure
    /// `data`, when they are current.
    // Cost: one lock.
    pub(super) fn light_closure_type_keys(
        &self,
        data: &crate::value::SubData,
        cc: &CompiledCode,
    ) -> Option<crate::opcode::ParamTypeKeys> {
        cc.param_type_cache
            .get(self.types.registry_write_generation(), data.package)
    }

    /// Whether `arg` is known to satisfy the parameter type `key`: by its
    /// shape, or by the instance memo.
    // Cost: O(1) expected.
    #[inline]
    pub(super) fn light_nominal_arg_admitted(
        &self,
        key: &crate::opcode::ParamTypeKey,
        arg: &Value,
    ) -> bool {
        let val = arg_binding_value(arg);
        key.inline.is_some_and(|inline| {
            inline.admits(&val)
                && !(matches!(inline, InlineParamAdmission::IntCompare(_))
                    && super::vm_jit::user_infix_declared())
        }) || key.memo.is_some_and(|memo| {
            self.remembered_keyed_match(&key.resolved, &val, memo) == Some(true)
                || self.remembered_type_object_match(&val, memo)
        })
    }

    /// The value the named parameter `param_idx` of `cf`, a
    /// [`crate::opcode::FastParamCheck::Nominal`] one, binds when omitted.
    // Cost: one lock.
    pub(super) fn light_nominal_omitted(
        &self,
        cf: &CompiledFunction,
        param_idx: usize,
    ) -> Option<Value> {
        let generation = self.types.registry_write_generation();
        let keys = cf.code.param_type_cache.get(generation, cf.package_sym())?;
        keys.get(param_idx)?.as_ref()?.omitted.clone()
    }

    /// The value of the default of parameter `param_idx` of `cf`, checked as
    /// an argument is. A user type is asked by its key first: a name lookup
    /// in this frame may find a type of the caller's.
    // Cost: O(1) expected for a value the memo knows; else a full type match,
    // and a coercion or a subset runs user code.
    pub(super) fn checked_light_default(
        &mut self,
        cf: &CompiledFunction,
        param_idx: usize,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let pd = &cf.param_defs[param_idx];
        if !is_nominal_param(cf, param_idx) {
            return self.checked_default_param_value(pd, value);
        }
        let value = self.materialize_default_parametric_role(value)?;
        let generation = self.types.registry_write_generation();
        if let Some(keys) = cf.code.param_type_cache.get(generation, cf.package_sym())
            && let Some(Some(key)) = keys.get(param_idx)
            && (self.light_nominal_arg_admitted(key, &value)
                || self.type_matches_value(&key.resolved, &value))
        {
            return Ok(value);
        }
        self.checked_default_param_value(pd, value)
    }

    /// [`Self::light_nominal_args_admitted`] for a call of the named light
    /// path, whose arguments interleave the positionals with named ones; also
    /// whether every value given for a coercing named parameter is already of
    /// the target type.
    // Cost: O(p) for a routine with neither; else O(a * (s + p)) more,
    // a = arguments, s = the out-of-band spec's entries, p = parameters.
    pub(super) fn light_nominal_named_args_admitted(
        &self,
        cf: &CompiledFunction,
        plan: &crate::opcode::NamedCallPlan,
        args: &[Value],
        named_spec: Option<&crate::opcode::NamedArgsSpec>,
    ) -> bool {
        use crate::opcode::LightParamBind;
        let coerces = plan
            .params
            .iter()
            .any(|bind| matches!(bind, LightParamBind::Named(npb) if npb.coerces));
        let nominal = has_nominal_params(cf);
        if !coerces && !nominal {
            return true;
        }
        // A subset declared under a core scalar's name means something else.
        if coerces && self.types.core_scalar_name_subset {
            return false;
        }
        let keys = if nominal {
            let generation = self.types.registry_write_generation();
            match cf.code.param_type_cache.get(generation, cf.package_sym()) {
                Some(keys) => Some(keys),
                None => return false,
            }
        } else {
            None
        };
        let key_of = |i: usize| keys.as_ref()?.get(i)?.as_ref();
        // The user-typed named parameters some argument names.
        let given = std::cell::Cell::new(0u64);
        // The value given under `key` fits every coercing or user-typed
        // parameter it names.
        let named_ok = |key: &str, val: &Value| {
            plan.params
                .iter()
                .zip(cf.param_defs.iter())
                .enumerate()
                .all(|(i, (bind, pd))| {
                    let LightParamBind::Named(npb) = bind else {
                        return true;
                    };
                    let user_typed = nominal && is_nominal_param(cf, i);
                    if !(npb.coerces || user_typed)
                        || !(npb.match_key == key
                            || npb.alias_keys.iter().any(|k| k == key)
                            || npb.outer_alias_keys.iter().any(|k| k == key))
                    {
                        return true;
                    }
                    if user_typed {
                        given.set(given.get() | 1u64.checked_shl(i as u32).unwrap_or(0));
                        return key_of(i)
                            .is_some_and(|key| self.light_nominal_arg_admitted(key, val));
                    }
                    pd.type_constraint
                        .as_deref()
                        .and_then(InlineParamAdmission::of)
                        .is_some_and(|inline| inline.admits(&arg_binding_value(val)))
                })
        };
        let mut positionals = cf
            .param_defs
            .iter()
            .enumerate()
            .filter(|(_, pd)| !pd.named)
            .map(|(i, _)| i);
        args.iter().enumerate().all(|(pos, arg)| {
            let spec_key = named_spec
                .and_then(|s| s.entries.iter().find(|e| e.pos as usize == pos))
                .map(|e| e.key.as_ref());
            if let Some(key) = spec_key {
                return named_ok(key, arg);
            }
            if Self::is_callsite_line_marker(arg) {
                return true;
            }
            if let ValueView::Pair(key, val) = arg.unwrap_varref().view() {
                return named_ok(key.as_str(), val);
            }
            // A surplus positional is the light bind's own error to raise.
            let Some(i) = positionals.next() else {
                return true;
            };
            if !matches!(
                cf.param_fast_types.get(i),
                Some(crate::opcode::FastParamCheck::Nominal { .. })
            ) {
                return true;
            }
            key_of(i).is_some_and(|key| self.light_nominal_arg_admitted(key, arg))
        }) && (!nominal
            || plan.params.iter().enumerate().all(|(i, bind)| match bind {
                // An omitted one binds its constant default (verified against
                // the type when the plan was made) or its type object, or
                // runs its default (checked then). An earlier parameter's
                // value (`K :$q = $p`) is the general binder's to check,
                // unless that parameter's type is this one's.
                LightParamBind::Named(npb) if is_nominal_param(cf, i) => {
                    i < 64
                        && (given.get() & (1 << i) != 0
                            || npb.required
                            || npb.deferred
                            || npb.fill.is_some()
                            || match npb.fill_from_slot {
                                Some(from) => npb.coerces && fills_from_twin(cf, plan, i, from),
                                None => key_of(i).is_some_and(|key| key.omitted.is_some()),
                            })
                }
                _ => true,
            }))
    }

    /// The admission by shape of the resolved constraint `tc`, when it means
    /// the core type of that name in the running scope.
    // Cost: O(n), n = the spelling's length, plus one admission lookup and
    // one scope lookup for a name shape can answer.
    pub(super) fn inline_param_admission(&mut self, tc: &str) -> Option<InlineParamAdmission> {
        let Some(inline) = InlineParamAdmission::of(tc) else {
            let base = tc.strip_suffix(":D").unwrap_or(tc);
            let Some(key) = self.resolve_enum_type_key(base) else {
                let (of, cmp) = self.int_compare_subset(base)?;
                let every_int_is = matches!(&*of, "Int" | "Real" | "Numeric" | "Cool" | "Any")
                    && self.core_type_names_itself(Symbol::intern(&of));
                return every_int_is.then_some(InlineParamAdmission::IntCompare(cmp));
            };
            let key = Symbol::intern(&key);
            return Some(InlineParamAdmission::Enum {
                key,
                type_object: base.len() == tc.len(),
            });
        };
        let base = match inline {
            InlineParamAdmission::Identity(_) => {
                crate::opcode::inline_param_admission::identity_coercion_base(tc)?
            }
            _ => tc.strip_suffix(":D").unwrap_or(tc),
        };
        self.core_type_names_itself(Symbol::intern(base))
            .then_some(inline)
    }

    /// Check `val` against positional parameter `param_idx` of `cf`, a
    /// [`crate::opcode::FastParamCheck::Nominal`] parameter: the debug
    /// build's re-check of what the gate (`light_nominal_args_admitted`)
    /// admitted. One probe when the gate's entry is there; the full check
    /// otherwise. `Ok(true)` is a pass, `Ok(false)` a failure, `Err` an
    /// exception the check raised.
    // Cost: one lock and one memo probe; the fallback is the full check.
    #[cfg(debug_assertions)]
    pub(super) fn light_nominal_param_check(
        &mut self,
        cf: &CompiledFunction,
        param_idx: usize,
        val: &Value,
    ) -> Result<bool, RuntimeError> {
        let generation = self.types.registry_write_generation();
        let keys = cf.code.param_type_cache.get(generation, cf.package_sym());
        let key = keys
            .as_deref()
            .and_then(|keys| keys.get(param_idx))
            .and_then(Option::as_ref);
        if let Some(key) = key {
            if matches!(key.inline, Some(inline @ InlineParamAdmission::Enum { .. })
                if inline.admits(val))
            {
                return Ok(true);
            }
            // A coercion's spelling is no type to match against.
            if matches!(key.inline, Some(inline @ InlineParamAdmission::Identity(_))
                if inline.admits(val))
            {
                return Ok(true);
            }
            if let Some(memo) = key.memo
                && self.remembered_keyed_match(&key.resolved, val, memo) == Some(true)
            {
                return Ok(true);
            }
            let resolved = std::sync::Arc::clone(&key.resolved);
            return match key.memo {
                Some(memo) => self.type_matches_keyed(&resolved, val, memo),
                None => self.type_matches_value_checked(&resolved, val),
            };
        }
        let pd = &cf.param_defs[param_idx];
        let tc = pd.type_constraint.as_deref().unwrap_or("Any");
        let resolved = self.resolved_param_constraint_cow(pd, tc).into_owned();
        self.type_matches_value_checked(&resolved, val)
    }
}
