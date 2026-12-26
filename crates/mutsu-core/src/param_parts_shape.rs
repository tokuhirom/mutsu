//! Signatures with destructured parameters the light closure call can bind
//! once the arguments are taken apart (#17497): `-> ($a, $b)`, `-> $x, [$a, $b]`.
//!
//! The compiler gives the parts slots of their own, after the parameters'. The
//! call lays out one value per slot (`SpreadArgs::parts`); what is left is the
//! exact-arity positional bind of [`crate::param_bind_shape::light_def_params`].

use crate::ast::ParamDef;
use crate::param_bind_shape::{LightDefParam, light_def_params};

/// A signature the light closure call takes arguments apart for.
#[derive(Debug)]
pub struct LightPartsParams {
    /// The parameters, a destructured one as a plain scalar, then the parts of
    /// each. Destructured ones of one spelling (`-> ($a, $b), ($c, $d)`) share
    /// the first one's slot, which nothing reads.
    pub params: Box<[LightDefParam]>,
    /// The index of each destructured parameter and how many parts it has.
    pub wholes: Box<[(usize, usize)]>,
    /// The index of the argument in each slot before the parts.
    pub leading: Box<[usize]>,
    /// How many parameters the signature has.
    pub arity: usize,
}

/// The [`LightPartsParams`] of `param_defs`; `None` unless a parameter is a
/// destructuring one, and each such is nameless and each of its parts, as each
/// other parameter, is a plain `$` one. A type on the whole, a nested
/// destructuring, a slurpy or an optional part, or a trait needs the general
/// binder.
// Cost: O(p + t), p = parameters and parts, t = their total trait count and
// name lengths.
pub fn light_parts_params(param_defs: &[ParamDef]) -> Option<LightPartsParams> {
    // `[$a, $b]` is a nameless `@`, `($a, $b)` the parser's placeholder.
    let nameless =
        |pd: &ParamDef| pd.name == "@" || crate::ast::is_param_placeholder_name(&pd.name);
    let mut params = Vec::with_capacity(param_defs.len());
    let (mut wholes, mut leading, mut parts) = (Vec::new(), Vec::new(), Vec::new());
    for (i, pd) in param_defs.iter().enumerate() {
        let Some(sub_params) = pd.sub_signature.as_deref() else {
            params.extend(light_def_params(std::slice::from_ref(pd))?);
            leading.push(i);
            continue;
        };
        if !nameless(pd) || sub_params.is_empty() || sub_params.iter().any(ParamDef::has_traits) {
            return None;
        }
        let mut plain = pd.clone();
        plain.sub_signature = None;
        if !crate::param_bind_shape::def_is_plain_positional(&plain) || plain.has_traits() {
            return None;
        }
        let whole = LightDefParam::nameless(&pd.name);
        if !params
            .iter()
            .any(|p: &LightDefParam| p.sym() == whole.sym())
        {
            params.push(whole);
            leading.push(i);
        }
        parts.extend(light_def_params(sub_params)?);
        wholes.push((i, sub_params.len()));
    }
    params.extend(parts);
    (!wholes.is_empty()).then(|| LightPartsParams {
        params: params.into_boxed_slice(),
        wholes: wholes.into_boxed_slice(),
        leading: leading.into_boxed_slice(),
        arity: param_defs.len(),
    })
}
