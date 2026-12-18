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

use super::vm_call_light::arg_binding_value;
use super::*;

/// Whether the per-site type cache may serve a check (ADR-22584 §2.8):
/// `MUTSU_TYPE_SITE_CACHE=off` keeps every user-typed parameter on the
/// general binder, for bisecting a suspected miscompile. Read once.
// Cost: O(1) after the first call.
pub(super) fn type_site_cache_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var("MUTSU_TYPE_SITE_CACHE").map_or(true, |v| v != "off"))
}

/// Whether `cf` has a [`crate::opcode::FastParamCheck::Nominal`] parameter.
// Cost: O(p), p = parameters.
#[inline]
fn has_nominal_params(cf: &CompiledFunction) -> bool {
    cf.param_fast_types
        .iter()
        .any(|check| matches!(check, crate::opcode::FastParamCheck::Nominal { .. }))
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

    /// The per-call half of the light gate for `cf`'s user-typed positionals:
    /// the routine's cache entry is current and the instance memo answers
    /// `True` for each such argument in `args` (positional, in order). Pure
    /// reads; `true` for a routine with none.
    // Cost: O(p) for the scan; for a routine with user-typed positionals one
    // lock and one memo probe per such parameter.
    pub(super) fn light_nominal_args_admitted(
        &self,
        cf: &CompiledFunction,
        args: &[Value],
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
            let (Some(Some(key)), Some(arg)) = (keys.get(i), args.get(i)) else {
                return false;
            };
            let Some(memo) = key.memo else {
                return false;
            };
            self.remembered_keyed_match(&key.resolved, &arg_binding_value(arg), memo) == Some(true)
        })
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
