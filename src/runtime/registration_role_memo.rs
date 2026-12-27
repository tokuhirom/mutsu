//! Parametric-role candidate resolution that a mixin does once: the
//! scoped memo `resolve_role_candidate_named` consults
//! (`TypeState::role_mixin_resolutions`), and reading the values a candidate's
//! trial binding gave its parameters, so the selected candidate is not bound
//! a second time (#18003).

use super::registration_class::ResolvedRoleCandidate;
use super::*;
use crate::runtime::decl_types::RoleCandidateDef;

impl Interpreter {
    // Cost: O(c * b) on a miss, c = candidates, b = the cost of trial-binding
    // one candidate's signature; O(m * a) inside a mixin that already
    // resolved these arguments, m = its resolutions so far, a = arguments.
    pub(crate) fn resolve_role_candidate_named(
        &mut self,
        parent: &str,
        pre_args: Option<&[Value]>,
    ) -> Result<Option<ResolvedRoleCandidate>, RuntimeError> {
        // Inside one parametric mixin, the same role with the same argument
        // values resolves to the same candidate (`TypeState::role_mixin_resolutions`).
        let Some(args) = pre_args.filter(|_| self.types.role_mixin_resolutions.is_some()) else {
            return self.resolve_role_candidate_uncached(parent, pre_args);
        };
        let base = parent.split_once('[').map_or(parent, |(base, _)| base);
        let same_args = |seen: &[Value]| {
            seen.len() == args.len() && seen.iter().zip(args).all(|(a, b)| a.same_binding(b))
        };
        if let Some((_, _, resolved)) = self
            .types
            .role_mixin_resolutions
            .iter()
            .flatten()
            .find(|(name, seen, _)| name == base && same_args(seen))
        {
            return Ok(Some(resolved.clone()));
        }
        let resolved = self.resolve_role_candidate_uncached(parent, pre_args)?;
        if let (Some(resolved), Some(memo)) =
            (&resolved, self.types.role_mixin_resolutions.as_mut())
        {
            memo.push((base.to_string(), args.to_vec(), resolved.clone()));
        }
        Ok(resolved)
    }

    /// The values the binding just made gave `candidate`'s type parameters,
    /// read from the binder's scope before it is restored.
    // Cost: O(p), p = the candidate's type parameters.
    pub(super) fn bound_role_param_values(&self, candidate: &RoleCandidateDef) -> Vec<Value> {
        let defs = &candidate.type_param_defs;
        if defs.is_empty() {
            return Vec::new();
        }
        let mut resolved = Vec::with_capacity(candidate.type_params.len());
        for (i, param_name) in candidate.type_params.iter().enumerate() {
            // `type_params` are sigil-less (`f`), but the surrounding lexical
            // scope may already contain a same-named scalar (`$f`). Read the
            // binder's exact parameter spelling first: a callable parameter
            // is stored under `&f`, while a scalar parameter is stored under
            // `f`. Only then fall back to the normalized role type-param name.
            // Otherwise `role R[&f]` can accidentally capture an outer `$f`
            // while resolving its own callable argument.
            let value = self
                .env
                .get(
                    defs.get(i)
                        .map(|pd| pd.storage_name())
                        .as_deref()
                        .unwrap_or(param_name),
                )
                .or_else(|| self.env.get(param_name))
                .cloned()
                .filter(|v| !(v.is_nil() && defs.get(i).is_some_and(|pd| pd.name.starts_with('&'))))
                .unwrap_or_else(|| match defs.get(i) {
                    // An unsupplied `&cb?` is the `Callable` type object
                    // (as for a sub), so the role can pass it on to a
                    // parameterisation of itself.
                    Some(pd) if pd.name.starts_with('&') => crate::runtime::types::missing_optional_param_value(pd),
                    _ => Value::NIL,
                });
            resolved.push(value);
        }
        resolved
    }

    /// The variables a role's parameter list binds beside the names the
    /// candidate lists: those of
    /// [`crate::runtime::type_state::TypeState::role_capture_variable_bindings`], and what the
    /// sub-signature of a parameter unpacks (`role R[@a ($x, $y)]`).
    // Cost: O(c + p + u), c = the base role's candidates, p = the parameters of
    // the matched one, u = the cost of unpacking (none without a sub-signature).
    pub(super) fn role_parameter_variables(
        &mut self,
        base_role_name: &str,
        role_id: u64,
        param_names: &[String],
        values: &[Value],
    ) -> Result<Vec<(String, Value)>, RuntimeError> {
        let mut out =
            self.types
                .role_capture_variable_bindings(base_role_name, role_id, param_names, values);
        let unpacking: Vec<(Vec<crate::ast::ParamDef>, Value)> = self
            .types
            .registry()
            .role_candidates
            .get(base_role_name)
            .into_iter()
            .flatten()
            .find(|c| c.role_def.role_id == role_id && c.type_params.len() == param_names.len())
            .into_iter()
            .flat_map(|candidate| candidate.type_param_defs.iter().zip(values))
            .filter(|(pd, _)| !crate::runtime::types::is_named_rename_sub_signature(pd))
            .filter_map(|(pd, value)| Some((pd.sub_signature.clone()?, value.clone())))
            .collect();
        if unpacking.is_empty() {
            return Ok(out);
        }
        let saved_env = self.env.clone();
        let readonly_mark = self.lexicals.enter_readonly_frame();
        let bound = unpacking.iter().try_for_each(|(parts, value)| {
            crate::runtime::types::bind_sub_signature_from_value(self, parts, value)
        });
        for (parts, _) in unpacking {
            let mut names = std::collections::HashSet::new();
            crate::compile_shared::collect_sub_signature_names(&Some(parts), &mut names);
            for name in names {
                if let Some(value) = self.env.get(&name).cloned() {
                    out.push((name, value));
                }
            }
        }
        self.lexicals.exit_readonly_frame(readonly_mark);
        self.env = saved_env;
        bound.map(|()| out)
    }
}
