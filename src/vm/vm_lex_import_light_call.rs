//! A call of a lexically imported plain routine (ADR-8751) binds its
//! positional arguments straight off the stack, as the registry alias's cached
//! call does (`exec_call_func_op_inner`), instead of draining them into an
//! argument vector first (#13906).

use super::*;
use crate::ast::FunctionDef;
use crate::compiled_lazy::RoutineBodySlot;

impl Interpreter {
    /// Call `def`, bound to the `CallOnCodeVar` site's name `name_idx`, with
    /// the `arity` arguments on top of the stack through the positional-light
    /// entry. `Ok(false)`, with the stack untouched, when the call needs the
    /// general entry: named, Junction or `|` arguments, a deprecated or
    /// test-assertion routine, a wrapped one, or a signature the light binder
    /// declines.
    // Cost: O(a) plus the call, a = arguments.
    pub(super) fn try_lex_import_light_call(
        &mut self,
        code: &CompiledCode,
        def: &FunctionDef,
        name_idx: u32,
        arity: usize,
        arg_sources_idx: Option<u32>,
        compiled_fns: &CompiledFns,
    ) -> Result<bool, RuntimeError> {
        let Some(cf) = def.compiled_fn() else {
            return Ok(false);
        };
        if def.deprecated_message.is_some()
            || def.is_test_assertion
            || crate::vm::vm_call_state_seed::depends_on_clone(&cf.code)
            || self.stack.len() < arity
            || crate::vm::vm_light_aggregate_params::light_slurpy_needs_bare_args(cf)
        {
            return Ok(false);
        }
        // The light binder reads no rw-source slots, so the site is asked only
        // whether it spreads a `|EXPR` (no decode, no slot-map refill); the map
        // is left empty as `decode_arg_sources_shared` leaves it for a site
        // without slotted sources.
        if crate::vm::vm_call_helpers::stack_args_have_slip(code, arg_sources_idx) {
            return Ok(false);
        }
        self.dispatch.call_arg_source_slots.clear();
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let start = self.stack.len() - arity;
        // The parser's synthetic callsite-line Pair, last when present, is
        // not an argument (`call_compiled_function_positional_light_at`).
        let marker = self.stack[start..]
            .last()
            .is_some_and(Self::is_callsite_line_marker);
        let end = self.stack.len() - marker as usize;
        let callsite_line = marker
            .then(|| Self::callsite_line_of_view(&self.stack[end].view()))
            .flatten();
        // A routine without parameters has nothing to bind and a path of its
        // own, as on a by-name call.
        if start == end && super::vm_call_zero_param::is_cached_zero_param_routine(cf, name) {
            if self.routine_is_wrapped_mut(name) {
                return Ok(false);
            }
            let cf = std::sync::Arc::clone(cf);
            let fns = cf.compiled_fns.clone();
            let fns = fns.as_deref().unwrap_or(compiled_fns);
            self.call_zero_param_routine(code, &cf, name, code.const_sym(name_idx), arity, fns)?;
            if cf.fetches_returned_proxy()
                && self.stack.last().is_some_and(|v| v.is_proxy_value())
                && let Some(result) = self.stack.pop()
            {
                let result = self.maybe_fetch_rw_proxy(result, true)?;
                self.stack.push(result);
            }
            return Ok(true);
        }
        let args = &self.stack[start..end];
        let light = !args.iter().any(arg_needs_general_call)
            && self.is_positional_light_call_eligible(cf, name, args.len(), args, Some(code))
            && !self.routine_is_wrapped_mut(name);
        if !light {
            return Ok(false);
        }
        self.set_pending_callsite_line(callsite_line);
        self.stack.truncate(end);
        let cf = std::sync::Arc::clone(cf);
        let fns = cf.compiled_fns.clone();
        let fns = fns.as_deref().unwrap_or(compiled_fns);
        let result = match self.lane_call_trir(&cf, start, Some(code), fns) {
            Some(result) => result?,
            None => self.call_compiled_function_positional_light_at(
                &cf,
                start,
                fns,
                (name, code.const_sym(name_idx)),
                Some(code),
                &crate::runtime::call_site::CallSite::none(),
            )?,
        };
        let result = self.maybe_fetch_rw_proxy(result, cf.fetches_returned_proxy())?;
        self.stack.push(result);
        Ok(true)
    }
}

/// Whether `arg` (a Pair, named or positional, or a Junction, possibly
/// behind a variable wrapper or a Scalar) sends the call to the general
/// entry. One `view()` of the unwrapped argument answers it; the Junction
/// case equals `extract_junction_from_arg(..).is_some()` without cloning
/// the eigenstates.
// Cost: O(1).
#[inline]
pub(super) fn arg_needs_general_call(arg: &Value) -> bool {
    match arg.unwrap_varref().view() {
        ValueView::Pair(..) | ValueView::ValuePair(..) | ValueView::Junction { .. } => true,
        ValueView::Scalar(inner) => matches!(inner.view(), ValueView::Junction { .. }),
        _ => false,
    }
}
