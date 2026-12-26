//! Signatures with one destructured parameter the light closure call can bind
//! once the argument is taken apart (#17497): `-> ($a, $b)`, `-> $x, [$a, $b]`.
//!
//! The compiler gives the parts slots of their own, after the parameters'. The
//! call lays out one value per slot (`SpreadArgs::parts`); what is left is the
//! exact-arity positional bind of [`crate::param_bind_shape::light_def_params`].

use crate::ast::ParamDef;
use crate::param_bind_shape::{LightDefParam, light_def_params};

/// A signature the light closure call takes one argument apart for.
#[derive(Debug)]
pub struct LightPartsParams {
    /// The parameters, the destructured one as a plain scalar, then its parts.
    pub params: Box<[LightDefParam]>,
    /// The index of the destructured parameter.
    pub whole: usize,
    /// How many parts it has.
    pub parts: usize,
}

/// The [`LightPartsParams`] of `param_defs`; `None` unless exactly one
/// parameter is a nameless destructuring one and each of its parts, as each
/// other parameter, is a plain `$` one. A type on the whole, a nested
/// destructuring, a slurpy or an optional part, or a trait needs the general
/// binder.
// Cost: O(p + t), p = parameters and parts, t = their total trait count and
// name lengths.
pub fn light_parts_params(param_defs: &[ParamDef]) -> Option<LightPartsParams> {
    let whole = param_defs
        .iter()
        .position(|pd| pd.sub_signature.is_some())?;
    // `[$a, $b]` is a nameless `@`, `($a, $b)` the parser's placeholder.
    let nameless =
        |pd: &ParamDef| pd.name == "@" || crate::ast::is_param_placeholder_name(&pd.name);
    if !nameless(&param_defs[whole]) {
        return None;
    }
    let sub_params = param_defs[whole].sub_signature.as_deref()?;
    if sub_params.is_empty() || sub_params.iter().any(ParamDef::has_traits) {
        return None;
    }
    let mut plain = param_defs[whole].clone();
    plain.sub_signature = None;
    if !crate::param_bind_shape::def_is_plain_positional(&plain) || plain.has_traits() {
        return None;
    }
    let mut params = Vec::with_capacity(param_defs.len() + sub_params.len());
    for (i, pd) in param_defs.iter().enumerate() {
        if i == whole {
            params.push(LightDefParam::nameless(&pd.name));
        } else {
            params.extend(light_def_params(std::slice::from_ref(pd))?);
        }
    }
    params.extend(light_def_params(sub_params)?);
    Some(LightPartsParams {
        params: params.into_boxed_slice(),
        whole,
        parts: sub_params.len(),
    })
}
