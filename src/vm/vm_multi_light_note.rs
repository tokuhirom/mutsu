//! Recording the winners [`Interpreter::try_multi_light_call`] serves: the
//! generic dispatch calls these once it holds a winner, so the next call with
//! the same argument types skips it (#10109, #22600; the lane itself is
//! `vm_multi_light_call`).

use super::*;
use crate::compiled_lazy::RoutineBodySlot;
use crate::value::FunctionDefHostExt;

impl Interpreter {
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
        let keys = if site.arg_kinds.named {
            self.multi_arg_type_keys_with_named_at(args, site)
        } else {
            self.multi_arg_type_keys_at(args, site)
        };
        let Some(keys) = keys else {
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
                    caller_unit: self.current_unit,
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

    /// Record a multi call whose winner (a body of the caller's
    /// `compiled_fns`) only the named light bind takes -- it has a named
    /// parameter, passed or not -- so the next call with these argument types
    /// skips the resolution and the general binder ([`Self::try_multi_light_call`]).
    // Cost: O(1) for a winner the bind refuses, else as
    // [`Self::note_multi_light_call`].
    pub(super) fn note_multi_named_light_call(
        &mut self,
        (name, name_sym): (&str, Symbol),
        args: &[Value],
        winner: Option<&Arc<crate::ast::FunctionDef>>,
        cf: &CompiledFunction,
        compiled_fns: &CompiledFns,
        site: &crate::runtime::CallSite,
    ) {
        if super::vm_light_named_slurpy::multi_named_light_shape(cf, name)
            && winner.is_some_and(|def| Self::def_binds_without_arg_sources(def))
            && self.has_multi_candidates_cached_sym(name_sym)
            && !Self::passes_unshared_container_by_name(args)
        {
            self.note_multi_light_call((name, name_sym), args, winner, cf, compiled_fns, site);
        }
    }

    /// Record a multi call whose winner the generic path resolved through the
    /// registry -- not one of the caller's `compiled_fns` -- so the next call
    /// with the same argument types takes [`Self::try_multi_light_call`]
    /// instead of resolving and entering `compile_and_call_function_def_named`
    /// again (#22600). The entry owns the winner's compiled body. Only for a
    /// family whose winner is a pure function of the argument type keys, a
    /// winner whose unit the light binds enter
    /// ([`Self::unit_admits_light_body`]), and a call the positional light
    /// bind admits.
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
            if !Self::passes_unshared_container_by_name(args) {
                self.note_multi_plan_light_def_call((name, name_sym), args, def, proto, site);
            }
            return;
        }
        let keys = if site.arg_kinds.named {
            // Only a winner the named light bind takes: a call with a named
            // argument has no other bind in the lane. Asked before the keys,
            // so a family it never serves builds them once per call less.
            let bindable = def
                .compiled_fn()
                .is_none_or(|cf| super::vm_light_named_slurpy::multi_named_light_shape(cf, name));
            if !bindable || Self::passes_unshared_container_by_name(args) {
                return;
            }
            self.multi_arg_type_keys_with_named_at(args, site)
        } else {
            self.multi_arg_type_keys_at(args, site)
        };
        let Some(keys) = keys else {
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
        let bindable = if site.arg_kinds.named {
            super::vm_light_named_slurpy::multi_named_light_shape(&cf, name)
                && Self::def_binds_without_arg_sources(def)
        } else {
            self.is_positional_light_call_eligible_where(
                &cf,
                name,
                Self::positional_light_argc(args),
                args,
                Some(code),
                super::vm_call_eligibility::LightBindTrust::None,
            ) || Self::def_binds_without_arg_sources(def)
        };
        if !self.unit_admits_light_body(&cf)
            || !bindable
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
            caller_unit: self.current_unit,
        };
        self.caches.multi_light_cache.insert(
            generation,
            self.caches.fn_resolve_gen,
            || self.dispatch.fn_family_gens.of_name(name_sym),
            key,
            Some(entry),
        );
    }
}
