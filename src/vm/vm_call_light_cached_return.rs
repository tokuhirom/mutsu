//! The light call paths' check of a return type the light tag check cannot
//! classify (`sub f($x --> Foo)`), through the routine's per-generation
//! return-spec cache (ADR-21102 §2.5).
//!
//! The light gates admit such a routine only when its spec names nothing an
//! activation binds (`fast_return_spec_ok`). The spec is resolved while the
//! callee's package and env are still current, as the full call path does
//! ([`Interpreter::light_cached_return_spec`]), and the result is finished
//! the way `call_compiled_function_named_inner` finishes it
//! ([`Interpreter::light_finish_cached_return`]).
use super::vm_method_finalize::RoutineReturnSpec;
use super::*;

/// A return spec resolved through the routine's cache, with the instance
/// memo's type key and definiteness (see `resolve_routine_return_spec`).
pub(super) type CachedReturnSpec = RoutineReturnSpec;

impl Interpreter {
    /// The resolved return spec of light-path routine `cf`, when its spec is
    /// one the light tag check cannot answer and the body completed
    /// (`live`). `None` for no spec, a fast type, or a definite
    /// constant, which [`Self::light_finish_return`] answers itself.
    // Cost: O(1) when it answers `None`; else one cache probe
    // (`resolve_routine_return_spec`).
    #[inline(always)]
    pub(super) fn light_cached_return_spec(
        &mut self,
        cf: &CompiledFunction,
        live: bool,
    ) -> Option<CachedReturnSpec> {
        // The guard stays inline: it runs on every light call, and a routine
        // with no return type or a core one the tag check classified at
        // registration (`return_fast_type`, `sub fib(Int $n --> Int)`)
        // answers here.
        if !live || cf.return_type.is_none() || cf.return_fast_type.is_some() {
            return None;
        }
        self.light_cached_return_spec_probe(cf)
    }

    /// The out-of-line rest of [`Self::light_cached_return_spec`].
    // Cost: O(|spec|) for the fast-name test, then one cache probe.
    #[inline(never)]
    fn light_cached_return_spec_probe(
        &mut self,
        cf: &CompiledFunction,
    ) -> Option<CachedReturnSpec> {
        let rt = cf.return_type.as_deref()?;
        if cf.return_definite_const.is_some()
            || crate::vm::vm_call_light::is_fast_return_type_name(rt)
        {
            return None;
        }
        debug_assert!(
            crate::vm::vm_call_eligibility::fast_return_spec_ok(cf),
            "a light path admitted a return type that is not capture-free"
        );
        Some(self.resolve_routine_return_spec(cf, &cf.package, cf.package_sym(), rt))
    }

    /// Check a light call's result against its cached return spec, as the
    /// full call path does: a `fail` hands its Failure back unchecked, an
    /// explicit `return` reaches the check as the same `return` signal with
    /// its origin, and a natural completion that ends in a `Proxy` is FETCHed
    /// once first. Answers the value the call must return instead of its own
    /// result (a definite spec's value, a FETCHed Proxy, a coercing subset's
    /// coerced value), or `None` when the check handed the result back
    /// unchanged. The caller only asks for a body that completed
    /// (`light_cached_return_spec`'s `live`).
    // Cost: O(1) plus the return-type check (a memo probe on a hit).
    pub(super) fn light_finish_cached_return(
        &mut self,
        cf: &CompiledFunction,
        resolved: &CachedReturnSpec,
        fail_bypass: bool,
        (explicit_return, explicit_origin): (&Option<Value>, crate::value::ReturnOrigin),
        ret_val: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        if fail_bypass {
            return Ok(None);
        }
        let (spec, memo, definite) = resolved;
        let base_result = match explicit_return {
            Some(v) => {
                let mut e = RuntimeError::new("return");
                e.return_value = Some(v.clone());
                e.set_return_origin(explicit_origin);
                Err(e)
            }
            None => loan_env!(
                self,
                fetch_checked_proxy_return(ret_val.clone(), cf.returns_container())
            ),
        };
        let checked = loan_env!(
            self,
            finalize_return_resolved(base_result, spec, *memo, *definite)
        )?;
        let own = explicit_return.as_ref().unwrap_or(ret_val);
        Ok((!own.same_binding(&checked)).then_some(checked))
    }
}
