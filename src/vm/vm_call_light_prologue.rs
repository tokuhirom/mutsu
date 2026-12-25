//! The positional light call's prologue (ADR-23784 D2, D3): the default
//! expressions of omitted parameters and the `where` clauses, run in the
//! finished callee frame right before the body.
//!
//! `CompiledFunction::positional_prologue` decides once per routine which
//! parameters have a step here. Each step uses the general binder's own
//! functions, so the value, the check and the error are the general ones.

use super::*;
use crate::opcode::positional_prologue::PositionalPrologue;
use crate::param_code::ParamCode;

impl Interpreter {
    /// Run `prologue` for a call of `cf` that was given `given` arguments.
    /// `wheres`: no dispatch has run the `where` clauses yet.
    // Cost: O(s) steps, plus the user code each runs (a precompiled chunk).
    pub(super) fn run_positional_prologue(
        &mut self,
        cf: &CompiledFunction,
        prologue: &PositionalPrologue,
        param_slots: &[usize],
        (given, wheres): (usize, bool),
    ) -> Result<(), RuntimeError> {
        for step in &prologue.steps {
            let i = step.param as usize;
            let pd = &cf.param_defs[i];
            let sym = cf
                .param_name_syms
                .get(i)
                .copied()
                .unwrap_or_else(|| Symbol::intern(&pd.name));
            let omitted = i >= given;
            if omitted
                && step.runs_default
                && let Some(default_expr) = pd.default.as_ref()
            {
                crate::vm::vm_stats::record_param_default_prologue();
                let value = if let Some(value) = self.take_matched_default(pd, !wheres) {
                    value
                } else if step.simple_default {
                    self.eval_param_simple_default(pd)?
                } else {
                    self.eval_param_default_scoped(pd, default_expr)?
                };
                let value = self.checked_default_param_value(pd, value)?;
                let value = self.bind_itemize_param(cf, i, value);
                self.locals[param_slots[i]] = value.clone();
                // The bind left its seed in the env too.
                self.env_mut().insert_sym(sym, value);
            }
            if step.runs_where && wheres {
                let value = self.locals[param_slots[i]].clone().into_deref();
                if let Some(cmp) = pd.code.chunks().and_then(|chunks| chunks.where_int_compare)
                    && self.topic_int_compare_holds(cmp, &value) == Some(true)
                {
                    continue;
                }
                let no_value = omitted && pd.default.is_none();
                self.check_positional_param_where_constraint(
                    pd, &pd.name, sym, &value, false, false, no_value,
                )?;
            }
        }
        Ok(())
    }

    /// The arguments of a call whose prologue failed, for its error: the first
    /// `given` parameters as they were bound. The body has not run.
    // Cost: O(a), a = `given`.
    pub(super) fn bound_positional_args(&self, param_slots: &[usize], given: usize) -> Vec<Value> {
        param_slots
            .iter()
            .take(given)
            .map(|&slot| self.locals[slot].clone())
            .collect()
    }
}
