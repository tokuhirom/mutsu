//! Block signatures the light closure call can bind once the arguments are
//! laid out in declaration order (#17497): `-> $a, $b = 2`, `-> $a, :$b`.
//!
//! Such a signature has optional or named parameters whose values, when the
//! call passes none, are known from the declaration. The call first fills one
//! value per parameter (`SpreadArgs::fill`); what is left is the exact-arity
//! positional bind of [`crate::param_bind_shape::light_call_params`].

use crate::ast::{Expr, ParamDef};
use crate::param_bind_shape::{LightDefParam, ScalarParamBind, light_call_param};
use crate::value::{Value, ValueView};

/// A signature the light closure call fills before it binds.
#[derive(Debug)]
pub struct LightFillParams {
    /// Each parameter as a required positional one.
    pub params: Box<[LightDefParam]>,
    /// Where each parameter's value comes from.
    pub fills: Box<[LightFill]>,
}

/// Where one parameter's value comes from.
#[derive(Debug)]
pub struct LightFill {
    /// The key a named argument passes it under; `None` for a positional
    /// parameter.
    pub key: Option<Box<str>>,
    /// The value of a call that passes none; `None` when the general binder
    /// has to answer such a call (a required parameter is its error).
    pub missing: Option<Value>,
}

/// The [`LightFillParams`] of `param_defs`; `None` when no parameter is named
/// or optional, or when one needs the general binder.
// Cost: O(p + t), p = parameter count, t = the parameters' total trait count
// and default sizes.
pub fn light_fill_params(param_defs: &[ParamDef]) -> Option<LightFillParams> {
    if !param_defs
        .iter()
        .any(|pd| pd.named || pd.optional_marker || pd.default.is_some())
    {
        return None;
    }
    let mut as_required = Vec::with_capacity(param_defs.len());
    let mut fills = Vec::with_capacity(param_defs.len());
    for pd in param_defs {
        let mut required = pd.clone();
        required.named = false;
        required.optional_marker = false;
        required.default = None;
        let missing = match &pd.default {
            Some(default) => Some(literal_default(default)?),
            None if (pd.named && !pd.required) || pd.optional_marker => Some(
                crate::value::missing_param::missing_optional_param_value(pd),
            ),
            None => None,
        };
        fills.push(LightFill {
            key: pd.named.then(|| pd.name.as_str().into()),
            missing,
        });
        as_required.push(required);
    }
    let params: Box<[_]> = as_required
        .iter()
        .map(light_call_param)
        .collect::<Option<_>>()?;
    // An `is raw`, `@` or `%` parameter that may be missing has a container of
    // its own.
    let raw_fill = params.iter().zip(&fills).any(|(param, fill)| {
        param.bind() == ScalarParamBind::Keep && (fill.key.is_some() || fill.missing.is_some())
    });
    (!raw_fill).then(|| LightFillParams {
        params,
        fills: fills.into_boxed_slice(),
    })
}

/// The value of a default that is a literal of a plain scalar type.
// Cost: O(1), plus the copy of a string.
fn literal_default(default: &Expr) -> Option<Value> {
    let (Expr::Literal(literal) | Expr::LiteralSrc(literal, _)) = default else {
        return None;
    };
    let value = Value::from(literal.clone());
    matches!(
        value.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Rat(..)
    )
    .then_some(value)
}
