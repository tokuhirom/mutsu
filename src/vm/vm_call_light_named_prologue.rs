//! The light named-call path's default prologue.
//!
//! The light named bind (`call_compiled_function_light_spec`) binds a named
//! parameter's constant default itself, and used to send any call to a
//! routine with another kind of default -- `:$tol = 2 * $eps`, or a rename
//! `:tol(:$tolerance) = …` -- to the general binder, at about three times
//! the cost. As the method fast binder does (`vm_method_default_prologue`,
//! ADR-15737 D1), the bind now seeds such an omitted parameter like any
//! other unsupplied one, and this prologue evaluates its default inside the
//! finished callee frame, right before the body, with the general binder's
//! own per-default steps. Which defaults may wait until every parameter is
//! bound is decided once per routine
//! (`default_prologue_scan::light_named_default_deferrable`).

use super::*;
use crate::param_code::ParamCode;

impl Interpreter {
    /// Evaluate the deferred defaults of the unsupplied named parameters
    /// `deferred` (indices into `cf.param_defs`, in order) and bind each
    /// where the light bind left its seed: the parameter's slot and env
    /// entry, or a rename's leaf variables.
    // Cost: O(d * b), d = deferred defaults, b = a rename's leaves, plus
    // running each default (a precompiled chunk).
    pub(super) fn run_light_named_default_prologue(
        &mut self,
        cf: &CompiledFunction,
        plan: &crate::opcode::NamedCallPlan,
        deferred: &[usize],
    ) -> Result<(), RuntimeError> {
        for &i in deferred {
            let pd = &cf.param_defs[i];
            let (Some(default_expr), Some(crate::opcode::LightParamBind::Named(npb))) =
                (pd.default.as_ref(), plan.params.get(i))
            else {
                continue;
            };
            // Eligibility admitted the call only with the default compiled.
            debug_assert!(
                pd.code
                    .chunks()
                    .is_some_and(|chunks| chunks.default_chunk.is_some())
            );
            crate::vm::vm_stats::record_param_default_prologue();
            let value = match self.take_matched_default(pd, true) {
                Some(value) => value,
                None => self.eval_param_default_scoped(pd, default_expr)?,
            };
            let value = self.checked_default_param_value(pd, value)?;
            let value = self.bind_itemize_param(cf, i, value);
            if npb.rename {
                for (_, alias_slot, alias_sym, _) in &npb.alias_binds {
                    if let Some(slot) = alias_slot {
                        self.locals[*slot] = value.clone();
                    }
                    // The seed went to the env too: replace it.
                    self.env_mut().insert_sym(*alias_sym, value.clone());
                }
                continue;
            }
            if let Some(slot) = npb.slot {
                self.locals[slot] = value.clone();
            }
            // The bind wrote the seed to the env as well (an unsupplied
            // parameter shadows a caller lexical of its name): replace it.
            match cf.param_name_syms.get(i) {
                Some(sym) => {
                    self.env_mut().insert_sym(*sym, value);
                }
                None => {
                    self.env_mut().insert(pd.name.clone(), value);
                }
            }
        }
        Ok(())
    }
}
