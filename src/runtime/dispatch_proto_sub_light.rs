//! Light paths for a proto *sub* call that the general proto entry
//! (`call_proto_function` -> `dispatch_proto_frame`) reaches, typically
//! through a code value (`&f(...)`, `my &g = &f; g(...)`) whose proto is
//! `{*}`-only.
//!
//! Two pieces, each a shortcut the general path already takes elsewhere:
//! - an only-star proto skips its own frame, environment save and signature
//!   bind, as `run_proto_method` does for a `proto method`;
//! - the winning candidate is entered through `compile_and_call_function_def`,
//!   the entry the VM's trivial-proto path uses, which pushes the memoized
//!   multi-dispatch frame and takes the light binders, instead of the
//!   per-call candidate walk and the general named binder.
use super::*;

impl Interpreter {
    /// Dispatch an only-star proto's call straight to its candidates, with no
    /// proto frame of its own. `None` when the proto needs its frame: a
    /// scalar `is rw` / `is raw` parameter rebuilds the redispatch arguments
    /// from the proto body's slot (`proto_rw_redispatch_args`).
    /// So does a proto of another package (a role's, called from a class that
    /// composes it): its frame is what finds the candidates there.
    // Cost: O(p) over the proto's parameters, plus the candidate dispatch.
    pub(crate) fn try_call_only_star_proto_frameless(
        &mut self,
        proto_name: &str,
        def: &FunctionDef,
        args: &[Value],
        site: &CallSite,
    ) -> Option<Result<Value, RuntimeError>> {
        if def.package != self.current_package_sym()
            || def
                .param_defs
                .iter()
                .any(|pd| pd.traits.iter().any(|t| t == "rw" || t == "raw"))
        {
            return None;
        }
        self.dispatch.push_proto_dispatch_frame(
            proto_name.to_string(),
            args.to_vec(),
            None,
            site.literal_native_args,
        );
        let frame = match self.dispatch.proto_dispatch_stack.last_mut() {
            Some(frame) => {
                frame.bodyless = true;
                frame.clone()
            }
            None => {
                return Some(Err(RuntimeError::new(
                    "proto dispatch frame was not pushed",
                )));
            }
        };
        let result = self.in_method_call(|interp| interp.dispatch_proto_frame(frame));
        self.dispatch.pop_proto_dispatch_frame();
        Some(match result {
            Err(e) if e.is_value_exit() => Ok(e.return_value.unwrap_or(Value::NIL)),
            other => other,
        })
    }

    /// Run a proto sub's resolved winner through the compiled multi-candidate
    /// entry. `None` (args handed back) when the winner needs the general
    /// path: call-site argument sources for an `is rw` redispatch, a body the
    /// compiler refuses, an empty signature given arguments (its error comes
    /// from the general binder), or a winner whose name differs from the
    /// proto's (the multi frame is keyed by the winner's name).
    // Cost: O(1) checks, plus `compile_and_call_function_def`.
    pub(crate) fn try_call_proto_winner_compiled(
        &mut self,
        proto_name: &str,
        def: &FunctionDef,
        args: Vec<Value>,
        had_rw_sources: bool,
    ) -> Result<Result<Value, RuntimeError>, Vec<Value>> {
        if had_rw_sources
            || (def.empty_sig && !args.is_empty())
            || def.name.resolve() != proto_name
            || !crate::vm::def_is_otf_compilable_multi_candidate(def)
        {
            return Err(args);
        }
        Ok(self.compile_and_call_function_def(def, args, &crate::opcode::CompiledFns::default()))
    }
}
