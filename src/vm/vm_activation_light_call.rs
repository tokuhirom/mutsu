//! The positional light call of a block-declared routine through its code
//! object: `foo($x)` in a closure or an `EVAL` that names a `sub` of the block
//! around it.
//!
//! Such a call reaches the code object that captured the declaring activation
//! (`vm_lexsub_capture.rs`), and the routine's free variables resolve in that
//! capture. The light frame can carry the capture as its lexical outer, as the
//! full frame of `call_compiled_function_named_in` does, so a routine that
//! needs nothing else of the full frame runs on the light one.

use super::*;
use crate::opcode::frame_needs::FrameNeeds;

impl Interpreter {
    /// Answer a `CallOnCodeVar` of `target`, a routine's code object that
    /// captured its declaring activation, on the positional light frame with
    /// the arguments at `stack[start..]`. `None`, with the stack untouched,
    /// for a call the light bind does not take: one that omits an argument,
    /// binds a caller's container, checks a `where`, or whose body depends on
    /// which clone of the routine runs or looks a name up at run time.
    // Cost: O(a + p) probes plus the light call, a = arguments, p = parameters.
    pub(super) fn try_activation_light_call(
        &mut self,
        target: &Value,
        start: usize,
        static_arg_types: crate::opcode::StaticArgTypes,
        (code, compiled_fns): (&CompiledCode, &CompiledFns),
    ) -> Option<Result<(), RuntimeError>> {
        let (data, cf) = self.activation_routine_of(target, false)?;
        let args = &self.stack[start..];
        if static_arg_types.owed_arg_result()
            || args.len() != cf.param_defs.len()
            || args.iter().any(|arg| {
                Self::is_callsite_line_marker(arg)
                    || arg.is_string_pair_value()
                    // A Junction may thread (`call_activation_routine`).
                    || super::vm_call_autothread::arg_is_junction(arg)
            })
            // The light frame puts a class body's statics over every name but
            // the parameters; the capture may bind a nearer one (#15986).
            || self.lexicals.class_has_package_lexicals(&cf.package)
            // It runs in the composition scope its code object keeps.
            || cf.code.declared_in_role
            || cf.has_rw_positional_param
            || cf.has_sigilless_positional_param
            || cf.param_defs.iter().any(|pd| pd.traits.iter().any(|t| t == "raw"))
            || super::vm_frame_needs::routine_frame_needs(&cf).any_of(FrameNeeds::NAME_LOOKUP)
            || crate::vm::vm_call_state_seed::depends_on_clone(&cf.code)
            || crate::vm::vm_light_closure_frame::light_body_needs_own_frame(&cf)
            || crate::vm::vm_light_aggregate_params::light_slurpy_needs_bare_args(&cf)
            || !self.is_positional_light_call_eligible(
                &cf,
                data.name.as_str(),
                args.len(),
                args,
                None,
            )
        {
            return None;
        }
        loan_env!(self, set_pending_callsite_line(None));
        // The routine runs under its declaring method's record.
        let fixtures_mark = data.fixtures.clone().map(|f| self.push_scoped_fixtures(f));
        self.rearm_task_root_call_as_routine();
        // A container context of the caller is not the routine's (#21250).
        let saved_rw_context = std::mem::replace(&mut self.rw_return_context, false);
        let saved_view = self.enter_routine_view(&cf.code);
        let site = crate::runtime::call_site::CallSite::with_static(
            crate::runtime::StaticCallSite::of(code, static_arg_types),
        );
        let fns = cf.compiled_fns.as_deref().unwrap_or(compiled_fns);
        let result = self.run_activation_light_call((&site, &cf), start, fns, &data);
        self.leave_routine_view(saved_view);
        self.rw_return_context = saved_rw_context;
        if let Some(mark) = fixtures_mark {
            self.end_scoped_fixtures(mark);
        }
        Some(result.and_then(|value| {
            let value = loan_env!(
                self,
                maybe_fetch_rw_proxy(value, data.fetches_returned_proxy())
            )?;
            self.apply_pending_rw_writeback(code);
            self.stack.push(value);
            Ok(())
        }))
    }

    /// The light frame of `cf` linked to the activation `data` captured.
    // Cost: O(p) binds plus the body, p = parameters.
    fn run_activation_light_call(
        &mut self,
        (site, cf): (&crate::runtime::call_site::CallSite, &CompiledFunction),
        start: usize,
        compiled_fns: &CompiledFns,
        data: &crate::value::SubData,
    ) -> Result<Value, RuntimeError> {
        // ADR-0100, as every light call.
        crate::guard_native_stack!(
            self,
            self.run_activation_light_call((site, cf), start, compiled_fns, data)
        );
        self.call_compiled_function_positional_light_frame::<{ LightBindTrust::None as u8 }>(
            (site, cf),
            start,
            compiled_fns,
            (data.name.as_str(), data.name),
            None,
            super::vm_call_light::LightEntry {
                activation: Some(&data.env),
                ..Default::default()
            },
        )
    }
}
