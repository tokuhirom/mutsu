//! Positional parameters of a method typed `T()` with `T` a core scalar type
//! (`Str() $x`, `Int:D() $n`), given a value that already is a `T`: the
//! coercion hands the value back unchanged, so the fast method binder and the
//! lean frame bind it as they bind any other checked argument. A plain value
//! of another core type is converted first (`vm_core_coercion`). Every other
//! argument is the general binder's. The sub side is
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

/// The value the parameter `pd` binds for `val`, which
/// [`Interpreter::core_coercion_takes`] when `pd` is an
/// [`is_identity_coercion_param`]; for any other parameter, `val`.
// Cost: O(k), k = length of the constraint, plus the conversion.
pub(super) fn converted_param_value(pd: &crate::ast::ParamDef, val: Value) -> Value {
    pd.type_constraint
        .as_deref()
        .and_then(InlineParamAdmission::of)
        .and_then(|inline| {
            super::vm_core_coercion::converted(
                inline,
                &super::vm_call_light::arg_binding_value(&val),
            )
        })
        .unwrap_or(val)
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
        self.core_coercion_admits(pd, |inline| inline.admits(arg))
    }

    /// [`Self::identity_coercion_admits`], or [`converted_param_value`]
    /// converts `arg`.
    // Cost: as `identity_coercion_admits`.
    pub(super) fn core_coercion_takes(&mut self, pd: &crate::ast::ParamDef, arg: &Value) -> bool {
        self.core_coercion_admits(pd, |inline| {
            inline.admits(arg) || super::vm_core_coercion::converts(inline, arg)
        })
    }

    /// Whether `pd` coerces to the core type its constraint names, and
    /// `shape` accepts the argument.
    // Cost: as `identity_coercion_admits`.
    fn core_coercion_admits(
        &mut self,
        pd: &crate::ast::ParamDef,
        shape: impl Fn(InlineParamAdmission) -> bool,
    ) -> bool {
        let Some(tc) = pd.type_constraint.as_deref() else {
            return false;
        };
        // The shape first: it is the cheaper half.
        InlineParamAdmission::of(tc).is_some_and(shape)
            && matches!(
                self.resolved_param_constraint_cow(pd, tc),
                std::borrow::Cow::Borrowed(_)
            )
            && self.inline_param_admission(tc).is_some()
    }

    /// Convert the arguments of a planned call of `def` that its coercing
    /// parameters take but do not bind as they are, so that the lean frame can
    /// bind them. Whether any was converted.
    // Cost: O(p + a) for a method without such a parameter, p = parameters,
    // a = arguments; else `core_coercion_takes` per one, plus the conversions.
    pub(super) fn convert_planned_args(
        &mut self,
        def: &crate::runtime::MethodDef,
        args: &mut [Value],
    ) -> bool {
        if !def.param_defs.iter().any(is_identity_coercion_param) {
            return false;
        }
        let mut converted = false;
        let mut at = 0;
        for pd in def
            .param_defs
            .iter()
            .filter(|pd| !pd.is_invocant && !pd.named)
        {
            while args
                .get(at)
                .is_some_and(|a| a.unwrap_varref().is_string_pair_value())
            {
                at += 1;
            }
            let Some(arg) = args.get_mut(at) else {
                break;
            };
            at += 1;
            if pd.slurpy || pd.double_slurpy {
                break;
            }
            if !is_identity_coercion_param(pd) {
                continue;
            }
            let val = super::vm_call_light::arg_binding_value(arg).into_owned();
            if !self.identity_coercion_admits(pd, &val) && self.core_coercion_takes(pd, &val) {
                *arg = converted_param_value(pd, val);
                converted = true;
            }
        }
        converted
    }

    /// Whether every coercing positional parameter of `def` is an
    /// [`is_identity_coercion_param`] whose argument in `args`
    /// [`Self::core_coercion_takes`]. One left without an argument is not (its
    /// default is coerced).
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
                            self.core_coercion_takes(pd, &val.deref_container())
                        } else {
                            self.core_coercion_takes(pd, val)
                        }
                    })
            })
    }
}
