//! Which named arguments a named parameter takes on the fast binders
//! (`named_param_fast_eligible`, `bind_named_param_fast`, the lean frame):
//! a plain `:@x`/`:%x`, an `is copy` one, and a named alias's two names.

use super::*;

/// The inner parameter of a named alias `:fb(:$functional-bounds)`: one
/// plain, untyped, default-less named scalar whose local the alias binds too
/// (`MethodFramePlan::build`). The outer parameter keeps the type, default
/// and traits; an argument under either name binds both.
// Cost: O(1).
pub(crate) fn named_alias_inner(pd: &crate::ast::ParamDef) -> Option<&crate::ast::ParamDef> {
    let [inner] = pd.sub_signature.as_deref()? else {
        return None;
    };
    let plain = |name: &str| {
        name != "_"
            && name != "self"
            && name
                .as_bytes()
                .first()
                .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
    };
    (pd.named
        && pd.named_alias
        && plain(&pd.name)
        && inner.named
        && !inner.named_alias
        && plain(&inner.name)
        && inner.name != pd.name
        && inner.sub_signature.is_none()
        && inner.type_constraint.is_none()
        && inner.type_capture.is_none()
        && inner.default.is_none()
        && !inner.required
        && inner.where_constraint.is_none()
        && inner.traits.is_empty()
        && inner.trait_args.is_empty()
        && !inner.slurpy
        && !inner.sigilless
        && inner.literal_value.is_none()
        && inner.code_signature.is_none()
        && inner.shape_constraints.is_none())
    .then_some(inner)
}

/// The value of the last named argument the named parameter `pd` binds: its
/// fast match key (`named_param_fast_match_key`, `plain_aggregate_named_key`)
/// or, for an alias, its inner parameter's name.
// Cost: O(a), a = arguments.
pub(crate) fn named_arg_value(pd: &crate::ast::ParamDef, args: &[Value]) -> Option<Value> {
    let key = crate::runtime::Interpreter::named_param_fast_match_key(pd)
        .or_else(|| plain_aggregate_named_key(pd).map(|(_, key)| key))?;
    let alias = named_alias_inner(pd).map(|inner| inner.name.as_str());
    args.iter().rev().find_map(|a| {
        let a = a.unwrap_varref();
        // The tag test spares the positional arguments a full `view()`.
        if !a.is_string_pair_value() {
            return None;
        }
        match a.view() {
            ValueView::Pair(k, v) if k.as_str() == key || alias == Some(k.as_str()) => {
                // A variable bound to a missing element gives a parameter
                // that binds values what it reads as (#24468).
                Some(
                    if v.is_hash_entry_ref_value() && !pd.binds_caller_container() {
                        v.hash_entry_read()
                    } else {
                        v.clone()
                    },
                )
            }
            _ => None,
        }
    })
}

/// Whether the named argument key `k` is one the named parameter `pd` binds
/// (see [`named_arg_value`]).
// Cost: O(1).
pub(crate) fn named_param_takes_key(pd: &crate::ast::ParamDef, k: &str) -> bool {
    pd.named
        && (crate::runtime::Interpreter::named_param_fast_match_key(pd)
            .or_else(|| plain_aggregate_named_key(pd).map(|(_, key)| key))
            == Some(k)
            || named_alias_inner(pd).is_some_and(|inner| inner.name == k))
}

/// No trait but `is copy`, which the fast binders' named arm gives its own
/// container (`bind_named_param_fast`), as the fast binder does a positional
/// one (`checked_method_param_copy`).
// Cost: O(t), t = traits.
pub(crate) fn named_traits_fast_ok(pd: &crate::ast::ParamDef) -> bool {
    !pd.does_target
        && pd.trait_args.is_empty()
        && (pd.traits.is_empty()
            || (crate::value::attr_twigil_base(&pd.name).is_none()
                && pd.traits.iter().all(|t| t == "copy")))
}

/// The sigil and argument key of a plain (non-attributive) named `@x`/`%x`
/// parameter, which the fast binders bind to a supplied `Array`/`Hash` as it
/// is ([`named_param_fast_eligible`](crate::vm::vm_call_eligibility::named_param_fast_eligible)).
// Cost: O(1).
pub(crate) fn plain_aggregate_named_key(pd: &crate::ast::ParamDef) -> Option<(char, &str)> {
    if !pd.named || pd.slurpy || pd.double_slurpy || pd.sigilless {
        return None;
    }
    let sigil = pd.name.chars().next().filter(|c| matches!(c, '@' | '%'))?;
    let bare = &pd.name[1..];
    (bare != "_"
        && bare
            .as_bytes()
            .first()
            .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_'))
    .then_some((sigil, bare))
}
