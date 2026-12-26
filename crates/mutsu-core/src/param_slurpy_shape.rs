//! Signatures ending in plain slurpies the light closure call can bind once
//! the surplus arguments are packed (#17497): `-> *@x`, `-> +@x`, `-> $a, *@r, *%o`,
//! `-> |c`.
//!
//! The call packs what the fixed parameters leave into one Array
//! (`SpreadArgs::slurp`); what is left is the exact-arity positional bind of
//! [`crate::param_bind_shape::light_call_params`].

use crate::ast::ParamDef;
use crate::opcode::FastParamCheck;
use crate::param_bind_shape::{LightDefParam, light_call_param};

/// A signature the light closure call packs surplus arguments for.
#[derive(Debug)]
pub struct LightSlurpyParams {
    /// The parameters, each slurpy as a plain `@x` or `%x` one, or a `|c`.
    pub params: Box<[LightDefParam]>,
    /// How many parameters come before the slurpies.
    pub fixed: usize,
    /// Whether a `*@x` or `+@x` takes the surplus.
    pub list: bool,
    /// Whether that list is a `+@x`, which a lone array argument fills with its
    /// elements.
    pub onearg: bool,
    /// Whether the body may write an element of the `*@x` or hand out its
    /// container ([`ParamDef::elems_exposed`]).
    pub exposed: bool,
    /// Whether a `*%x` ends the signature. The light call passes no named
    /// argument, so it binds an empty Hash.
    pub hash: bool,
    /// Whether a `|c` ends the signature and takes the surplus.
    pub capture: bool,
}

/// The [`LightSlurpyParams`] of `param_defs`; `None` when the signature ends in
/// no plain `*@x`, `+@x`, `*%x` or `|c`, or when another parameter needs the general
/// binder.
// Cost: O(p + t), p = parameter count, t = the parameters' total trait count
// and name lengths.
pub fn light_slurpy_params(param_defs: &[ParamDef]) -> Option<LightSlurpyParams> {
    let slurpies = FastParamCheck::light_trailing_slurpies(param_defs)?;
    let fixed = param_defs.len() - slurpies;
    let tail = &param_defs[fixed..];
    let params = param_defs[..fixed]
        .iter()
        .map(light_call_param)
        .chain(tail.iter().map(|pd| {
            if pd.sigilless {
                return Some(LightDefParam::capture_of(&pd.storage_name()));
            }
            let sigil = if pd.name.starts_with('@') { '@' } else { '%' };
            Some(LightDefParam::aggregate_of(&pd.name, sigil))
        }))
        .collect::<Option<Box<[_]>>>()?;
    Some(LightSlurpyParams {
        params,
        fixed,
        list: tail[0].name.starts_with('@'),
        onearg: tail[0].onearg,
        exposed: tail[0].elems_exposed,
        hash: tail[slurpies - 1].name.starts_with('%'),
        capture: tail[0].sigilless,
    })
}
