//! `h(...)` through a frame's own `&h` slot or a closure's captured `&h`,
//! bound to a program-scope routine (`my &h = &g`, `sub apply(&cb) { cb($x) }`):
//! the routine runs on the positional light path straight from the stack, as a
//! direct call of it would (#9912).

use super::vm_call_func_ops::CodeVarBinding;
use super::*;

impl Interpreter {
    /// Answer a `CallOnCodeVar` whose binding is a local slot, a parameter's
    /// value, an upvalue or `self`'s own `&!name` attribute (`own_attribute`),
    /// holding a plain program-scope routine that the value-call chain would
    /// bind on the positional light path (`value_call_light_admits`). It skips
    /// what that chain does first for every target: draining the arguments
    /// into a vector, decoding the call site's argument sources, and probing
    /// the target for the shapes that never apply to such a routine. A closure
    /// the light closure call can run goes the same way
    /// (`try_code_var_closure_light`), `|slip` arguments included. `None`
    /// (stack untouched) for anything else: a multi dispatcher, a wrapped
    /// routine, a routine a CALL-ME role was composed into, a call in lvalue
    /// context, a named argument, a routine's `|slip`, or arguments the light
    /// bind does not take.
    // Cost: O(a) probes plus the light call, a = arguments.
    pub(super) fn code_var_light_routine(
        &mut self,
        code: &CompiledCode,
        (binding, own_attribute): (&CodeVarBinding, bool),
        (name_idx, arg_sources_idx): (u32, Option<u32>),
        (arity, static_arg_types): (u32, crate::opcode::StaticArgTypes),
        compiled_fns: &CompiledFns,
    ) -> Option<Result<(), RuntimeError>> {
        if self.in_lvalue_assignment {
            return None;
        }
        let target = match *binding {
            CodeVarBinding::Local(slot) => self.locals.get(slot as usize)?.clone().into_deref(),
            CodeVarBinding::Upvalue(index) => self.code_var_upvalue(code, index, name_idx)?,
            CodeVarBinding::Bound(ref value) | CodeVarBinding::Held(ref value) => value.clone(),
            _ => return None,
        };
        let ValueView::Sub(data) = target.view() else {
            return self.code_var_method_object(code, &target, arity as usize, arg_sources_idx);
        };
        let arity = arity as usize;
        if self.stack.len() < arity {
            return None;
        }
        let kinds = crate::vm::vm_call_helpers::stack_arg_kinds(code, arg_sources_idx);
        if data.env.is_activation_capture() && data.compiled_routine.is_some() {
            if kinds.named || kinds.slip {
                return None;
            }
            let start = self.stack.len() - arity;
            return self.try_activation_light_call(
                &target,
                start,
                static_arg_types,
                (code, compiled_fns),
            );
        }
        // Any other routine a binding resolved ahead of this lane is the
        // general path's, unless it was read from the object's `&!name`.
        if matches!(binding, CodeVarBinding::Bound(_)) && !own_attribute {
            return None;
        }
        // A block or closure whose body the light closure call can run.
        if data.compiled_routine.is_none() {
            // A primed Method object.
            if data.compiled_code.is_none() && !data.assumed_positional.is_empty() {
                return self.code_var_method_object(code, &target, arity, arg_sources_idx);
            }
            let start = self.stack.len() - arity;
            let result = self.try_code_var_closure_light(
                code,
                &target,
                start,
                arg_sources_idx,
                compiled_fns,
            )?;
            return Some(result.map(|value| {
                self.apply_pending_rw_writeback(code);
                self.stack.push(value);
            }));
        }
        // A routine's named argument is bound by name, and its `|slip` position
        // is spread by call-site syntax: both are the general path's.
        if kinds.named || kinds.slip || !self.code_var_target_is_plain_routine(&target) {
            return None;
        }
        let cf = data.compiled_routine.as_ref()?;
        let start = self.stack.len() - arity;
        // A parenthesized zero-argument call carries the callsite-line marker;
        // the general path strips it.
        if self.stack[start..]
            .iter()
            .any(Self::is_callsite_line_marker)
        {
            return None;
        }
        if data.assumed_positional.is_empty() && data.assumed_named.is_empty() {
            if !self.value_call_light_admits(&data, cf, &self.stack[start..]) {
                return None;
            }
        } else {
            // A primed routine: its body called with the primers in front.
            let args = super::vm_closure_light_primed::with_primers(&data, &self.stack[start..])?;
            // The general call threads a Junction over the merged arguments.
            if args
                .iter()
                .any(super::vm_lex_import_light_call::arg_needs_general_call)
            {
                return None;
            }
            if !self.value_call_light_admits(&data, cf, &args) {
                return None;
            }
            self.stack.truncate(start);
            self.stack.extend(args);
        }
        let cf = std::sync::Arc::clone(cf);
        let fetch = data.fetches_returned_proxy();
        let name_sym = data.name;
        let fns = cf.compiled_fns.as_deref().unwrap_or(compiled_fns);
        loan_env!(self, set_pending_callsite_line(None));
        let result = match self.lane_call_trir(&cf, start, None, fns) {
            Some(result) => result,
            None => self.call_compiled_function_positional_light_at(
                &cf,
                start,
                fns,
                (name_sym.as_str(), name_sym),
                None,
                &crate::runtime::call_site::CallSite::none(),
            ),
        };
        Some(result.and_then(|value| {
            let value = loan_env!(self, maybe_fetch_rw_proxy(value, fetch))?;
            self.apply_pending_rw_writeback(code);
            self.stack.push(value);
            Ok(())
        }))
    }

    /// Run `cf` on the typed tier (ADR-0110) with the arguments at
    /// `stack[start..]`, for a lane that already admitted the call to the
    /// positional light bind: no named, `|` or Junction argument, no
    /// callsite-line marker, no wrapper. `None`, with the stack untouched,
    /// leaves it to that bind.
    // Cost: O(a) binds plus the body, a = arguments.
    pub(super) fn lane_call_trir(
        &mut self,
        cf: &CompiledFunction,
        start: usize,
        caller_code: Option<&CompiledCode>,
        compiled_fns: &CompiledFns,
    ) -> Option<Result<Value, RuntimeError>> {
        if cf.trir.is_none()
            || (cf.param_defs.is_empty() && !crate::vm::vm_call_zero_param::zero_param_trir_ok(cf))
        {
            return None;
        }
        self.try_call_trir(cf, start, caller_code, compiled_fns)
    }

    /// Whether `target` is a plain program-scope routine a call through its
    /// code variable may run as a direct call of it: a `Sub` with a compiled
    /// routine that is not a block or closure, a multi dispatcher, a wrapped
    /// routine or one a CALL-ME role was composed into (#9912).
    // Cost: O(1) probes.
    pub(super) fn code_var_target_is_plain_routine(&self, target: &Value) -> bool {
        let ValueView::Sub(data) = target.view() else {
            return false;
        };
        !(data.compiled_routine.is_none()
            || data.compiled_code.is_some()
            || data.is_decl_expr_thunk
            || data
                .env
                .contains_key_sym(crate::symbol::well_known::multi_dispatch_candidates())
            || self.has_wrap_chain(&data)
            || self.routine_call_me_view(target).is_some()
            || self
                .caches
                .nextcallee_chain_template
                .as_ref()
                .and_then(Value::as_sub)
                .is_some_and(|template| std::sync::Arc::ptr_eq(&template.body, &data.body))
            || Self::sub_multi_method_dispatcher_name(&data).is_some())
    }
}
