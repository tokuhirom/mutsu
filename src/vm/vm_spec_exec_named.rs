//! Named parameters read in a specialized body (ADR-22739 S3): a plain
//! readonly scalar `:$f` / `Bool :$f = True` takes what the fast binders
//! give it (`bind_named_param_fast`): the last argument Pair with its key,
//! checked by the parameter's precomputed plan (`MethodDef::named_fast`),
//! else the plan's constant default. Anything else keeps the frame.

use super::vm_spec_exec::SpecRun;
use super::*;

/// Whether parameter `idx` of `def` is a named parameter a spec body may
/// read: a plain readonly scalar with a precomputed plan, no traits, no
/// sub-signature and no `where`.
// Cost: O(1).
pub(super) fn spec_named_param_ok(def: &crate::runtime::MethodDef, idx: usize) -> bool {
    let Some(pd) = def.param_defs.get(idx) else {
        return false;
    };
    pd.named
        && !pd.slurpy
        && !pd.double_slurpy
        && !pd.sigilless
        && !pd.named_alias
        && pd.traits.is_empty()
        && pd.sub_signature.is_none()
        && pd.where_constraint.is_none()
        && pd.captured_type_name().is_none()
        && !pd.name.starts_with(['@', '%', '&', '|'])
        && crate::value::attr_twigil_base(&pd.name).is_none()
        && def.named_fast(idx).is_some()
}

impl Interpreter {
    /// The value named parameter `idx` binds for this run's arguments
    /// (admitted by [`spec_named_param_ok`]). `None` (bail) for a value
    /// the plan refuses, one that is not a plain scalar or instance, or an
    /// omitted parameter whose default has to be computed.
    // Cost: O(a), a = arguments (the last-wins key scan).
    pub(super) fn spec_named_param(&mut self, run: &SpecRun<'_>, idx: usize) -> Option<Value> {
        let def = run.plan.def.as_ref();
        let pd = def.param_defs.get(idx)?;
        let plan = def.named_fast(idx)?;
        match crate::vm::vm_named_param_keys::named_arg_value(pd, run.args) {
            Some(v) => {
                let v = plan.supplied_value(pd, v);
                if !plan.accepts(&v) {
                    return None;
                }
                let v = v.deref_container();
                (v.is_inert_scalar_store_payload() || v.plain_instance_class().is_some())
                    .then_some(v)
            }
            None => plan
                .fill
                .clone()
                .or_else(|| self.omitted_type_default(def, idx))
                .or_else(|| {
                    plan.binds_type_object_when_omitted(pd)
                        .then(|| crate::runtime::types::missing_optional_param_value(pd))
                }),
        }
    }
}
