//! What a declared signature refuses at compile time.

use crate::ast::{ParamDef, SignatureGroup, SignatureVar};
use crate::parser::parse_result::PError;
use crate::parser::stmt::sub::param_validate::{
    ParamKind, ParamOrder, is_builtin_param_trait, param_def_spelling,
};

/// The order of the parameters of `my (…)`, and the traits of the nested ones.
/// An assignment gives every positional element a value or none, so its own
/// `$a?` and `$a = 5` are no optional parameters; those of a nested signature
/// and of a bind are.
// Cost: O(n), n = size of the signature.
pub(super) fn check_order(
    vars: &[SignatureVar],
    params: Option<&[ParamDef]>,
    shape: Option<&[SignatureGroup]>,
    is_binding: bool,
) -> Result<(), PError> {
    if is_binding && vars.iter().any(|var| var.container_default.is_some()) {
        return Err(unknown_trait("default"));
    }
    let mut order = ParamOrder::default();
    let declared = |kind: ParamKind| match kind {
        ParamKind::Positional { .. } if !is_binding => ParamKind::Positional { optional: false },
        kind => kind,
    };
    if let Some(params) = params {
        for param in params {
            order.place(declared(ParamKind::of(param)), || param_def_spelling(param))?;
            check_nested(param.sub_signature.as_deref().unwrap_or_default())?;
        }
        return Ok(());
    }
    let flat: Vec<SignatureGroup>;
    let shape = match shape {
        Some(shape) => shape,
        None => {
            flat = (0..vars.len()).map(SignatureGroup::Var).collect();
            &flat
        }
    };
    for item in shape {
        let (SignatureGroup::Var(index) | SignatureGroup::Destructured(index, _)) = item else {
            order.place(ParamKind::Positional { optional: false }, String::new)?;
            continue;
        };
        let var = &vars[*index];
        let kind = if var.is_named {
            ParamKind::Named
        } else if var.is_slurpy {
            ParamKind::Variadic
        } else {
            ParamKind::Positional {
                optional: var.is_optional || var.default.is_some(),
            }
        };
        order.place(declared(kind), || {
            if var.literal_value.is_some() || crate::ast::is_anonymous_param_name(&var.name) {
                "$".to_string()
            } else if var.sigilless {
                var.name.clone()
            } else {
                var.spelling()
            }
        })?;
    }
    Ok(())
}

/// The order and the traits of a nested signature.
// Cost: O(n), n = size of the signature.
fn check_nested(params: &[ParamDef]) -> Result<(), PError> {
    let mut order = ParamOrder::default();
    for param in params {
        order.place(ParamKind::of(param), || param_def_spelling(param))?;
        if let Some(name) = param.traits.iter().find(|name| {
            !is_builtin_param_trait(name)
                && !crate::parser::stmt::simple::is_user_declared_sub("trait_mod:<is>")
        }) {
            return Err(unknown_trait(name));
        }
        check_nested(param.sub_signature.as_deref().unwrap_or_default())?;
    }
    Ok(())
}

// Cost: O(n), n = length of the name.
fn unknown_trait(name: &str) -> PError {
    PError::from_typed(crate::ast::compile_error::CompileError::unknown_parameter_trait(name))
}
