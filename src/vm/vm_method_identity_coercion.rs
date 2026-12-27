//! Positional parameters of a method typed `T()` with `T` a core scalar type
//! (`Str() $x`, `Int:D() $n`), given a value that already is a `T`: the
//! coercion hands the value back unchanged, so the fast method binder and the
//! lean frame bind it as they bind any other checked argument. Every other
//! argument is converted, by the general binder. The sub side is
//! `vm_call_light_nominal`.

use super::*;
use crate::opcode::inline_param_admission::{InlineParamAdmission, identity_coercion_base};

/// Whether `pd` is a plain positional `$` parameter typed `T()`, `T` a core
/// scalar type.
// Cost: O(k), k = length of the constraint.
pub(super) fn is_identity_coercion_param(pd: &crate::ast::ParamDef) -> bool {
    !pd.named
        && !pd.is_invocant
        && !pd.slurpy
        && !pd.double_slurpy
        && !pd.sigilless
        && pd.traits.is_empty()
        && !pd.name.starts_with(['@', '%', '&', '!', '.'])
        && pd
            .type_constraint
            .as_deref()
            .is_some_and(|tc| identity_coercion_base(tc).is_some())
}

impl Interpreter {
    /// Whether the argument `arg` of the parameter `pd`, an
    /// [`is_identity_coercion_param`], already is what the coercion makes.
    // Cost: O(k), k = length of the constraint, plus one admission lookup and
    // two scope lookups of the type's name.
    pub(super) fn identity_coercion_admits(
        &mut self,
        pd: &crate::ast::ParamDef,
        arg: &Value,
    ) -> bool {
        let Some(tc) = pd.type_constraint.as_deref() else {
            return false;
        };
        // The shape first: it is the cheaper half, and a value to convert
        // fails it.
        InlineParamAdmission::of(tc).is_some_and(|inline| inline.admits(arg))
            && matches!(
                self.resolved_param_constraint_cow(pd, tc),
                std::borrow::Cow::Borrowed(_)
            )
            && self.inline_param_admission(tc).is_some()
    }

    /// Whether every coercing positional parameter of `def` is an
    /// [`is_identity_coercion_param`] whose argument in `args` it leaves as
    /// it is. One left without an argument is not (its default is coerced).
    // Cost: O(p + a), p = parameters, a = arguments, plus
    // `identity_coercion_admits` per coercing parameter.
    pub(super) fn method_coercions_keep_args(
        &mut self,
        def: &crate::runtime::MethodDef,
        args: &[Value],
    ) -> bool {
        let mut positionals = args
            .iter()
            .filter(|a| !a.unwrap_varref().is_string_pair_value());
        def.param_defs
            .iter()
            .filter(|pd| !pd.is_invocant && !pd.named && !pd.slurpy && !pd.double_slurpy)
            .all(|pd| {
                let arg = positionals.next();
                if !pd
                    .type_constraint
                    .as_deref()
                    .is_some_and(|tc| tc.contains('('))
                {
                    return true;
                }
                is_identity_coercion_param(pd)
                    && arg.is_some_and(|arg| {
                        let val = arg.unwrap_varref();
                        if val.is_container_ref() {
                            self.identity_coercion_admits(pd, &val.deref_container())
                        } else {
                            self.identity_coercion_admits(pd, val)
                        }
                    })
            })
    }
}
