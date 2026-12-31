//! The winner of a `{*}`-only proto, bound through the positional light bind.
//!
//! A call through a trivial proto (`my proto sub insert(|) {*}`) resolves its
//! winner with `vm_resolve_trivial_proto_candidate`, which keeps the proto's
//! own candidate set (an inner proto hides the outer candidates). Running the
//! winner went through `compile_and_call_function_def`, which has no caller
//! `CompiledCode`: the light bind declines every sigilless parameter whose
//! argument is a caller variable (its promotion indexes the caller's locals),
//! so such a winner always took the general binder. Array::Sorted::Util's
//! `insert(@a, $pos, \value)` is one, called twice per
//! Concurrent::PriorityQueue push.
//!
//! The call site has its code, so the winner binds here as a multi winner on
//! the ordinary multi arm does: the dispatch frame `nextsame`/`callsame` read,
//! the samewith context, and the light bind. Only the binding changes; the
//! candidate choice is the proto's.

use super::*;
use crate::compiled_lazy::RoutineBodySlot;
use crate::value::FunctionDefHostExt;

/// The caller variable each argument was read from, where it is one.
type SharedArgSources = Option<Arc<crate::opcode::ArgSourceNames>>;

impl Interpreter {
    /// Run `def`, the winner `vm_resolve_trivial_proto_candidate` picked for the
    /// call of the proto `name` with `args`, and remember it for the multi
    /// light call.
    // Cost: O(a + p), a = arguments, p = the winner's parameters, plus the call.
    pub(super) fn run_trivial_proto_winner(
        &mut self,
        code: &CompiledCode,
        (name, name_sym): (&str, Symbol),
        def: &Arc<crate::ast::FunctionDef>,
        (args, arg_sources): (Vec<Value>, SharedArgSources),
        compiled_fns: &CompiledFns,
        site: &crate::runtime::call_site::CallSite,
    ) -> Result<Value, RuntimeError> {
        // The winner is recorded for the type-keyed multi light call, which
        // then skips the proto's signature match as well (#22600): a proto
        // whose own gate is a function of the argument types (no `where`,
        // literal or subset parameter) passed this key once and will again.
        // One whose parameters read a value keeps a gate of integer
        // comparisons run per call; any other value-reading proto stays here.
        if let Some(proto) = self.resolve_proto_function_memoized(name)
            && let Some(gate) = if !self.def_has_value_dependent_param(&proto) {
                Some(None)
            } else {
                self.proto_gate(&args, &proto, site).map(Some)
            }
        {
            let guard = Arc::new(crate::runtime::resolution_caches::ProtoGuard { proto, gate });
            self.note_multi_light_def_call(code, (name, name_sym), &args, def, Some(guard), site);
        }
        // The winner binds as a multi winner does: through the positional
        // light bind when its signature and these arguments qualify. The call
        // site's own code is at hand here, which a sigilless parameter's
        // promotion of a caller variable needs; `compile_and_call_function_def`
        // has none and so declined every such winner (#15786).
        let light = if site.arg_kinds.named {
            let sources = arg_sources.as_deref();
            self.try_trivial_proto_winner_named_light(
                code,
                (def, name_sym),
                (&args, sources.map(|s| s.as_slice())),
                compiled_fns,
                site,
            )
        } else {
            self.try_trivial_proto_winner_light(code, def, name_sym, &args, compiled_fns, site)
        };
        if let Some(result) = light {
            return result;
        }
        let fetches_proxy = Self::def_fetches_returned_proxy(def);
        // The binder names a raw / `is rw` parameter's caller variable from
        // these.
        self.dispatch
            .set_pending_call_arg_sources_shared(arg_sources);
        let result = self.compile_and_call_function_def_named::<true>(
            def,
            args,
            compiled_fns,
            None,
            name_sym,
            site,
        );
        self.dispatch.set_pending_call_arg_sources(None);
        let result = result?;
        loan_env!(self, maybe_fetch_rw_proxy(result, fetches_proxy))
    }

    /// Run `def`, the resolved winner of a trivial proto, through the positional
    /// light bind, or `None` (nothing done) when this call or the winner needs
    /// the general binder. The caller has already declined a call with a
    /// named argument.
    // Cost: O(a + p), a = arguments, p = the winner's parameters (the light
    // bind's admissions), plus the call.
    fn try_trivial_proto_winner_light(
        &mut self,
        code: &CompiledCode,
        def: &crate::ast::FunctionDef,
        name_sym: Symbol,
        args: &[Value],
        compiled_fns: &CompiledFns,
        site: &crate::runtime::call_site::CallSite,
    ) -> Option<Result<Value, RuntimeError>> {
        let name = name_sym.as_str();
        // The general entry runs a dispatchee and the deprecation report; a
        // winner with either keeps it.
        if def.dispatchee().is_some() || def.deprecated_message.is_some() {
            return None;
        }
        let cf = def.compiled_fn()?.clone();
        // As the multi light call: a body of the running unit or of a loaded
        // module, whose unit the bind enters.
        if !self.unit_admits_light_body(&cf)
            || !self.is_positional_light_call_eligible(
                &cf,
                name,
                Self::positional_light_argc(args),
                args,
                Some(code),
            )
            || loan_env!(self, routine_is_test_assertion_by_name(name, args))
            || self.routine_is_wrapped_mut(name)
        {
            return None;
        }
        let pushed_dispatch = loan_env!(
            self,
            push_multi_dispatch_frame_with_winner_sym(name, name_sym, args, Some(def), site)
        );
        self.dispatch.push_samewith_context(name, None, None);
        // The winner's own nested-sub table, as `compile_and_call_function_def`
        // uses: a module routine called from the importing script resolves its
        // `my sub` keys there, not in the caller's table.
        let fns = cf.compiled_fns.as_deref().unwrap_or(compiled_fns);
        let result = self.call_compiled_function_positional_light(
            &cf,
            args,
            fns,
            (name, name_sym),
            Some(code),
            site,
        );
        self.dispatch.pop_samewith_context();
        if pushed_dispatch {
            self.dispatch.pop_multi_dispatch();
        }
        Some(result.and_then(|value| {
            loan_env!(
                self,
                maybe_fetch_rw_proxy(value, cf.fetches_returned_proxy())
            )
        }))
    }

    /// As [`Self::try_trivial_proto_winner_light`], for a call with a named
    /// argument: the winner binds through the named light bind, a variable
    /// given to a `\x` by the cell this site shares first. The type-keyed lane
    /// (`vm_multi_light_call`) makes the same call without resolving, but only
    /// for a family whose winner the argument types decide.
    // Cost: O(a * p), a = arguments, p = the winner's parameters (the bind's
    // admissions), plus the call.
    fn try_trivial_proto_winner_named_light(
        &mut self,
        code: &CompiledCode,
        (def, name_sym): (&crate::ast::FunctionDef, Symbol),
        (args, arg_sources): (&[Value], Option<&[Option<String>]>),
        compiled_fns: &CompiledFns,
        site: &crate::runtime::call_site::CallSite,
    ) -> Option<Result<Value, RuntimeError>> {
        let name = name_sym.as_str();
        if def.dispatchee().is_some()
            || def.deprecated_message.is_some()
            || !Self::def_takes_named_light(def)
        {
            return None;
        }
        let cf = def.compiled_fn()?.clone();
        if !self.unit_admits_light_body(&cf)
            || !self.multi_named_light_bind_admits(&cf, name, args, Some(code))
            || self.named_light_call_needs_binder(&cf, args, arg_sources, Some(code))
            || loan_env!(self, routine_is_test_assertion_by_name(name, args))
            || self.routine_is_wrapped_mut(name)
        {
            return None;
        }
        let pushed_dispatch = loan_env!(
            self,
            push_multi_dispatch_frame_with_winner_sym(name, name_sym, args, Some(def), site)
        );
        self.dispatch.push_samewith_context(name, None, None);
        let mut args = args.to_vec();
        self.bind_named_term_args(&cf, &mut args, None, Some(code));
        let fns = cf.compiled_fns.as_deref().unwrap_or(compiled_fns);
        let result = self.call_compiled_function_light(&cf, &args, fns, name, name_sym, site);
        self.dispatch.pop_samewith_context();
        if pushed_dispatch {
            self.dispatch.pop_multi_dispatch();
        }
        Some(result.and_then(|value| {
            loan_env!(
                self,
                maybe_fetch_rw_proxy(value, cf.fetches_returned_proxy())
            )
        }))
    }
}
