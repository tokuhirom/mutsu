//! The check that a value fits a pointy block's sub-signature (`for … ->
//! ($a, $b)`, `given` / `with` / `if` / `while`).
//!
//! `param_destructure` lowers the pattern to one read per sub-parameter, which
//! alone would take a value of any shape. The statement built here comes
//! first and raises what binding the signature raises: a wrong number of
//! elements, an unexpected name, a failed type or `where` (#23618).

use crate::ast::{Expr, Literal, ParamDef, Stmt};
use crate::symbol::Symbol;

/// The name of the check's call, `(value, signature, min, max, rw)`, which the
/// compiler turns into `OpCode::UnpackCheck`.
pub const UNPACK_CHECK: &str = "__mutsu_unpack_check";

/// `max` of a pattern that takes any number of positionals (`*@rest`).
pub const UNBOUNDED: i32 = -1;
/// `max` of a pattern whose `|rest` takes every positional and name left over.
pub const TAKES_ALL: i32 = -2;
/// `max` of a pattern that names both parts of a `Pair` and nothing else that
/// a `Pair` lacks (`(:$key, :$value)`).
pub const PAIR_PARTS: i32 = -3;
/// `max` of any other pattern: only the binder can tell.
pub const BINDER_ONLY: i32 = -4;

/// The statement that checks the value of `target_name` against `sub_params`.
// Cost: O(p), p = sub-parameters, nested ones included.
pub fn check_stmt(target_name: &str, sub_params: &[ParamDef]) -> Stmt {
    let (min, max) = shape(sub_params);
    let int = |n: i32| Expr::Literal(Literal::int(n.into()));
    let checked = sub_params.iter().map(checked_param).collect();
    Stmt::Expr(Expr::Call {
        name: Symbol::intern(UNPACK_CHECK),
        args: vec![
            Expr::Var(target_name.to_string()),
            crate::parser::signature_literal_expr(checked, None),
            int(min),
            int(max),
            int(sub_params.iter().any(takes_container).into()),
        ],
        listop: false,
    })
}

/// Whether the part `param` takes a list item by its container: a value
/// without one is refused.
// Cost: O(t), t = the parameter's traits.
fn takes_container(param: &ParamDef) -> bool {
    !param.named
        && !param.is_variadic()
        && param.sub_signature.is_none()
        && !param.name.starts_with(['@', '%', '&'])
        && param.traits.iter().any(|t| t == "rw")
}

/// Whether `param` puts no condition on the value it binds.
// Cost: O(1).
fn is_unconstrained(param: &ParamDef) -> bool {
    param.type_constraint.is_none()
        && param.type_capture.is_none()
        && param.literal_value.is_none()
        && param.sub_signature.is_none()
        && param.outer_sub_signature.is_none()
        && param.code_signature.is_none()
        && param.where_constraint.is_none()
        && (param.is_variadic() || !param.name.starts_with(['@', '%', '&']))
}

/// The least and most positionals a pattern of unconstrained parameters takes
/// (see the constants above for the `max` of the other kinds).
// Cost: O(p), p = the parameters.
fn shape(sub_params: &[ParamDef]) -> (i32, i32) {
    if names_pair_parts(sub_params) {
        return (0, PAIR_PARTS);
    }
    let (mut min, mut max) = (0, 0);
    for param in sub_params {
        if param.named || !is_unconstrained(param) {
            return (0, BINDER_ONLY);
        }
        if param.is_variadic() {
            if (param.sigilless || param.name.is_empty()) && !param.onearg {
                return (min, TAKES_ALL);
            }
            if !param.name.starts_with('@') || param.onearg {
                return (0, BINDER_ONLY);
            }
            max = UNBOUNDED;
        } else {
            max += 1;
            if param.default.is_none() && !param.optional_marker {
                min += 1;
            }
        }
    }
    (min, max)
}

/// Whether `sub_params` are named parameters that take a `Pair` apart whole.
// Cost: O(p), p = the parameters.
fn names_pair_parts(sub_params: &[ParamDef]) -> bool {
    let names = |part: &str| sub_params.iter().any(|p| p.name == part);
    names("key")
        && names("value")
        && sub_params.iter().all(|p| {
            let renamed = |inner: &[ParamDef]| inner.iter().all(is_unconstrained);
            p.named
                && matches!(p.name.as_str(), "key" | "value")
                && p.outer_sub_signature.is_none()
                && p.type_constraint.is_none()
                && p.where_constraint.is_none()
                && p.sub_signature
                    .as_deref()
                    .is_none_or(|inner| p.named_alias && renamed(inner))
        })
}

/// `param` as the check binds it: without what only the real bind may do, run
/// a default, coerce, or alias a container.
// Cost: O(p), p = nested sub-parameters.
fn checked_param(param: &ParamDef) -> ParamDef {
    let mut checked = param.clone();
    let keeps_rw = takes_container(param);
    if checked.default.take().is_some() {
        checked.optional_marker = true;
    }
    checked
        .traits
        .retain(|t| keeps_rw && t == "rw" || !matches!(t.as_str(), "rw" | "raw" | "copy"));
    if checked
        .type_constraint
        .as_deref()
        .is_some_and(|tc| tc.ends_with(')') && !tc.starts_with("::"))
    {
        checked.type_constraint = None;
    }
    for nested in [&mut checked.sub_signature, &mut checked.outer_sub_signature]
        .into_iter()
        .flatten()
    {
        *nested = nested.iter().map(checked_param).collect();
    }
    checked
}

/// What a [`check_stmt`] call checks.
pub struct CheckParts<'a> {
    pub value: &'a Expr,
    pub signature: &'a Expr,
    pub min: i32,
    pub max: i32,
    /// A part is `is rw`.
    pub rw: bool,
}

/// The arguments of a [`check_stmt`] call.
// Cost: O(1).
pub fn check_parts<'a>(name: &Symbol, args: &'a [Expr]) -> Option<CheckParts<'a>> {
    if *name != crate::sym!(UNPACK_CHECK) {
        return None;
    }
    let [value, signature, min, max, rw] = args else {
        return None;
    };
    let count = |e: &Expr| match e {
        Expr::Literal(n) => n.as_int().and_then(|n| i32::try_from(n).ok()),
        _ => None,
    };
    Some(CheckParts {
        value,
        signature,
        min: count(min)?,
        max: count(max)?,
        rw: count(rw)? != 0,
    })
}

/// The calls `(value, "name")` that read one named argument of a value's
/// Capture and ask whether it is there; `OpCode::UnpackNamed`.
const UNPACK_NAMED: &str = "__mutsu_unpack_named";
const UNPACK_HAS_NAMED: &str = "__mutsu_unpack_has_named";

/// The named argument `key` of the Capture of `target_name`'s value, or
/// whether it has one.
// Cost: O(|key|).
pub fn named_part_expr(target_name: &str, key: &str, exists: bool) -> Expr {
    Expr::Call {
        name: Symbol::intern(if exists {
            UNPACK_HAS_NAMED
        } else {
            UNPACK_NAMED
        }),
        args: vec![
            Expr::Var(target_name.to_string()),
            Expr::Literal(Literal::str(key.to_string())),
        ],
        listop: false,
    }
}

/// The value, the key and the `exists` of a [`named_part_expr`] call.
// Cost: O(1).
pub fn named_part_call<'a>(name: &Symbol, args: &'a [Expr]) -> Option<(&'a Expr, &'a str, bool)> {
    let exists = *name == crate::sym!(UNPACK_HAS_NAMED);
    if !exists && *name != crate::sym!(UNPACK_NAMED) {
        return None;
    }
    let [value, Expr::Literal(key)] = args else {
        return None;
    };
    Some((value, key.as_str()?, exists))
}
