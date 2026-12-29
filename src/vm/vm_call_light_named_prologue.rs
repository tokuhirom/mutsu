//! The light named-call path's prologue: deferred defaults and `where` clauses.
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
//!
//! The `where` clauses run here as well (ADR-23784 D2, D3), each after its own
//! parameter's default and before the next one's.

use super::*;
use crate::param_code::ParamCode;

impl Interpreter {
    /// Run what a light named call left for the finished frame, in binding
    /// order: the deferred defaults (`deferred`) and, when `runs_wheres`, the
    /// `where` clause of every parameter that has one, passed or omitted.
    // Cost: O(d * b + w), d = deferred defaults, b = a rename's leaves,
    // w = `where` clauses, plus the user code each runs.
    pub(super) fn run_light_named_prologue(
        &mut self,
        cf: &CompiledFunction,
        plan: &crate::opcode::NamedCallPlan,
        (args, named_spec): (&[Value], Option<&crate::opcode::NamedArgsSpec>),
        (deferred, runs_wheres): (&[usize], bool),
    ) -> Result<(), RuntimeError> {
        if !runs_wheres {
            return self.run_light_named_default_prologue(cf, plan, deferred);
        }
        let mut rest = deferred;
        for &i in cf.positional_prologue().named_call_wheres.iter() {
            let i = i as usize;
            let before = rest.partition_point(|&d| d <= i);
            self.run_light_named_default_prologue(cf, plan, &rest[..before])?;
            rest = &rest[before..];
            self.check_light_named_where(cf, plan, i, (args, named_spec))?;
        }
        self.run_light_named_default_prologue(cf, plan, rest)
    }

    /// Check the `where` clause of parameter `i` against the value its slot
    /// holds.
    // Cost: O(1) for an integer comparison, else the clause; O(a) more for a
    // named parameter without a default, a = arguments.
    fn check_light_named_where(
        &mut self,
        cf: &CompiledFunction,
        plan: &crate::opcode::NamedCallPlan,
        i: usize,
        (args, named_spec): (&[Value], Option<&crate::opcode::NamedArgsSpec>),
    ) -> Result<(), RuntimeError> {
        use crate::opcode::LightParamBind;
        let pd = &cf.param_defs[i];
        let sym = cf
            .param_name_syms
            .get(i)
            .copied()
            .unwrap_or_else(|| Symbol::intern(&pd.name));
        let slot = match plan.params.get(i) {
            Some(LightParamBind::Named(npb)) => npb.slot,
            Some(LightParamBind::Positional(ppb)) => ppb.slot,
            _ => None,
        };
        let value = match slot {
            Some(slot) => self.locals[slot].clone(),
            None => self.env().get_sym(sym).cloned().unwrap_or(Value::NIL),
        }
        .into_deref();
        if let Some(cmp) = pd.code.chunks().and_then(|chunks| chunks.where_int_compare)
            && self.topic_int_compare_holds(cmp, &value) == Some(true)
        {
            return Ok(());
        }
        let no_value = pd.named
            && pd.default.is_none()
            && {
                let passed = named_spec
                .into_iter()
                .flat_map(|s| &s.entries)
                .any(|e| e.key == pd.name)
                || args.iter().any(|a| {
                    matches!(a.unwrap_varref().view(), ValueView::Pair(k, _) if k.as_str() == pd.name)
                });
                !passed
            };
        self.check_positional_param_where_constraint(
            pd, &pd.name, sym, &value, false, false, no_value,
        )
    }

    /// The call's arguments with each out-of-band named one as the Pair the
    /// general binder takes.
    // Cost: O(a), a = arguments.
    pub(super) fn args_with_named_pairs(
        args: &[Value],
        named_spec: Option<&crate::opcode::NamedArgsSpec>,
    ) -> Vec<Value> {
        let mut out = args.to_vec();
        for e in named_spec.into_iter().flat_map(|s| &s.entries) {
            if let Some(slot) = out.get_mut(e.pos as usize) {
                let value = std::mem::replace(slot, Value::NIL);
                *slot = Value::pair(e.key.to_string(), value.unwrap_varref().clone());
            }
        }
        out
    }

    /// Evaluate the deferred defaults of the unsupplied named parameters
    /// `deferred` (indices into `cf.param_defs`, in order) and bind each
    /// where the light bind left its seed: the parameter's slot and env
    /// entry, or a rename's leaf variables.
    // Cost: O(d * b), d = deferred defaults, b = a rename's leaves, plus
    // running each default (a precompiled chunk).
    fn run_light_named_default_prologue(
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
                None => self.eval_deferred_default(pd, default_expr, &cf.code)?,
            };
            let value = self.checked_light_default(cf, i, value)?;
            let value = if pd.name.starts_with(['@', '%']) {
                let sym = match cf.param_name_syms.get(i) {
                    Some(&sym) => sym,
                    None => Symbol::intern(&pd.name),
                };
                self.default_aggregate_value(&pd.name, sym, value)
            } else {
                self.bind_itemize_param(cf, i, value)
            };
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
