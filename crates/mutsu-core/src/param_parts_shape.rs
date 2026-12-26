//! Signatures with destructured parameters the light closure call can bind
//! once the arguments are taken apart (#17497): `-> ($a, $b)`, `-> $x, [$a, @b]`,
//! `-> ($a, ($b, $c))`.
//!
//! The compiler gives the parts slots of their own, after the parameters'. The
//! call lays out one value per slot (`SpreadArgs::parts`); what is left is the
//! exact-arity positional bind of [`crate::param_bind_shape::light_call_params`].

use crate::ast::ParamDef;
use crate::param_bind_shape::{LightDefParam, light_call_param};

/// A signature the light closure call takes arguments apart for.
#[derive(Debug)]
pub struct LightPartsParams {
    /// What each slot binds: the parameters, a destructured one as a plain
    /// scalar, then the parts of each, a nested one before its own parts.
    pub params: Box<[LightDefParam]>,
    /// The parameters, in order.
    pub args: Box<[LightPart]>,
}

/// A parameter, or a part of one.
#[derive(Debug)]
pub struct LightPart {
    /// Its slot. Destructured ones of one spelling (`-> ($a, $b), ($c, $d)`)
    /// share the first one's, which nothing reads; the others have none.
    pub slot: Option<usize>,
    /// The parts it is taken apart into.
    pub parts: Option<Box<[LightPart]>>,
    /// The name of a named part (`:$key`). The parts of one parameter are all
    /// named or all positional.
    pub key: Option<Box<str>>,
}

/// The [`LightPartsParams`] of `param_defs`; `None` unless a parameter is a
/// destructuring one, and each such is nameless and each of its parts is a
/// plain `$`, `@` or `%` one or taken apart the same way, or each of them is a
/// plain named one. A type on a whole, a slurpy or optional part, a renamed
/// named one, or a trait on a part needs the general binder.
// Cost: O(p² + t), p = parameters and parts (a destructured one looks for its
// spelling among them), t = their total trait count and name lengths.
pub fn light_parts_params(param_defs: &[ParamDef]) -> Option<LightPartsParams> {
    if param_defs.iter().all(|pd| pd.sub_signature.is_none()) {
        return None;
    }
    let mut params = Vec::with_capacity(param_defs.len());
    let slots = param_defs
        .iter()
        .map(|pd| slot_of(pd, &mut params))
        .collect::<Option<Vec<_>>>()?;
    let args = param_defs
        .iter()
        .zip(slots)
        .map(|(pd, slot)| {
            let parts = match pd.sub_signature.as_deref() {
                Some(sub_params) => Some(parts_of(sub_params, &mut params)?),
                None => None,
            };
            Some(LightPart {
                slot,
                parts,
                key: None,
            })
        })
        .collect::<Option<Box<[_]>>>()?;
    Some(LightPartsParams {
        params: params.into_boxed_slice(),
        args,
    })
}

/// The parts `sub_params` declares, their slots added to `params` in the order
/// the compiler declares them.
// Cost: as `light_parts_params`, over the nested parts.
fn parts_of(sub_params: &[ParamDef], params: &mut Vec<LightDefParam>) -> Option<Box<[LightPart]>> {
    let named = sub_params.first()?.named;
    if sub_params.iter().any(|pd| pd.named != named) {
        return None;
    }
    sub_params
        .iter()
        .map(|pd| {
            if pd.has_traits() {
                return None;
            }
            if named {
                return named_part(pd, params);
            }
            let slot = slot_of(pd, params)?;
            let parts = match pd.sub_signature.as_deref() {
                Some(nested) => Some(parts_of(nested, params)?),
                None => None,
            };
            Some(LightPart {
                slot,
                parts,
                key: None,
            })
        })
        .collect()
}

/// The part a plain `:$key` or `:@key` binds.
// Cost: as `slot_of`, plus a clone of the declaration.
fn named_part(pd: &ParamDef, params: &mut Vec<LightDefParam>) -> Option<LightPart> {
    if pd.sub_signature.is_some() || pd.outer_sub_signature.is_some() || pd.slurpy {
        return None;
    }
    let mut plain = pd.clone();
    plain.named = false;
    // The light call binds it only when the argument is there.
    plain.required = false;
    let slot = slot_of(&plain, params)?;
    Some(LightPart {
        slot,
        parts: None,
        key: Some(pd.name.trim_start_matches(['@', '%']).into()),
    })
}

/// The slot `pd` itself takes, added to `params`: `Some(None)` for a
/// destructured one whose spelling has one already, `None` for a parameter the
/// light call does not bind.
// Cost: O(p + t), p = `params` so far, t = `pd`'s trait count and name length.
fn slot_of(pd: &ParamDef, params: &mut Vec<LightDefParam>) -> Option<Option<usize>> {
    let param = if pd.sub_signature.is_some() {
        // `[$a, $b]` is a nameless `@`, `($a, $b)` the parser's placeholder.
        if pd.name != "@" && !crate::ast::is_param_placeholder_name(&pd.name) {
            return None;
        }
        let mut plain = pd.clone();
        plain.sub_signature = None;
        if !crate::param_bind_shape::def_is_plain_positional(&plain) || plain.has_traits() {
            return None;
        }
        let whole = LightDefParam::nameless(&pd.name);
        if params.iter().any(|p| p.sym() == whole.sym()) {
            return Some(None);
        }
        whole
    } else {
        // A user type is checked by the parameter's place in the signature.
        light_call_param(pd).filter(|param| {
            // A typed copy's record is read off the signature's own parameters.
            param.user_type().is_none() && !(param.copy() && param.nominal().is_some())
        })?
    };
    params.push(param);
    Some(Some(params.len() - 1))
}
