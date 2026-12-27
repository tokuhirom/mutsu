//! Which named arguments a named parameter takes on the fast binders
//! (`named_param_fast_eligible`, `bind_named_param_fast`, the lean frame):
//! a plain `:@x`/`:%x`, an `is copy` one, and a named alias's names.

use super::*;

/// The inner parameter of the named alias `pd`, when both are what the fast
/// binders take: a plain, untyped, default-less named scalar. `inner` may be
/// an alias itself (`:deep(:deep-copy(:$clone))`).
// Cost: O(1).
fn alias_link(pd: &crate::ast::ParamDef) -> Option<&crate::ast::ParamDef> {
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
        && inner.named_alias == inner.sub_signature.is_some()
        && plain(&inner.name)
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

/// The innermost parameter of a named alias `:fb(:$functional-bounds)` or a
/// nested one `:deep(:deep-copy(:$clone))`: one plain, untyped, default-less
/// named scalar whose local the alias binds too (`MethodFramePlan::build`).
/// The outer parameter keeps the type, default and traits; an argument under
/// any of the names binds them all. `None` for another shape, and when a
/// name repeats.
// Cost: O(n^2), n = names of the alias (two for most).
pub(crate) fn named_alias_inner(pd: &crate::ast::ParamDef) -> Option<&crate::ast::ParamDef> {
    let mut inner = alias_link(pd)?;
    while inner.named_alias {
        inner = alias_link(inner)?;
    }
    let repeats = |name: &str| {
        1 < std::iter::once(pd)
            .chain(alias_links(pd))
            .filter(|p| p.name == name)
            .count()
    };
    (!repeats(&pd.name) && !alias_links(pd).any(|p| repeats(&p.name))).then_some(inner)
}

/// The parameters nested in the alias `pd`, outermost first.
// Cost: O(1) a step.
fn alias_links(pd: &crate::ast::ParamDef) -> impl Iterator<Item = &crate::ast::ParamDef> {
    std::iter::successors(alias_link(pd), |inner| alias_link(inner))
}

/// The names nested in the named alias `pd` ([`named_alias_inner`]),
/// outermost first; nothing for any other parameter.
// Cost: as `named_alias_inner`, then O(1) a step.
pub(crate) fn named_alias_names(pd: &crate::ast::ParamDef) -> impl Iterator<Item = &str> {
    named_alias_inner(pd)
        .map(|_| alias_links(pd).map(|p| p.name.as_str()))
        .into_iter()
        .flatten()
}

/// The argument key of a named parameter the fast binders know: its fast match
/// key (`named_param_fast_match_key`, `plain_aggregate_named_key`), or the name
/// of a plain `:&x`.
// Cost: O(1).
pub(crate) fn named_param_key(pd: &crate::ast::ParamDef) -> Option<&str> {
    crate::runtime::Interpreter::named_param_fast_match_key(pd)
        .or_else(|| plain_aggregate_named_key(pd).map(|(_, key)| key))
        .or_else(|| {
            crate::opcode::FastParamCheck::plain_named_sigil(pd)
                .filter(|sigil| *sigil == '&')
                .map(|_| &pd.name[1..])
        })
}

/// The value of the last named argument the named parameter `pd` binds: its
/// argument key (`named_param_key`)
/// or, for an alias, one of its nested names.
// Cost: O(a * n), a = arguments, n = names of the parameter.
pub(crate) fn named_arg_value(pd: &crate::ast::ParamDef, args: &[Value]) -> Option<Value> {
    let key = named_param_key(pd)?;
    let alias = named_alias_inner(pd).is_some();
    args.iter().rev().find_map(|a| {
        let a = a.unwrap_varref();
        // The tag test spares the positional arguments a full `view()`.
        if !a.is_string_pair_value() {
            return None;
        }
        match a.view() {
            ValueView::Pair(k, v)
                if k.as_str() == key || (alias && alias_links(pd).any(|p| p.name == *k)) =>
            {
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

/// Whether the call's arguments suit the plain named parameter `pd`, whose
/// plan is `plan` (`MethodDef::plain_named_fast`): what
/// `named_param_fast_eligible` answers for it, read off the argument in place.
/// `None` when the supplied value is a reference that must be read first,
/// which that function does.
// Cost: O(a), a = arguments.
pub(crate) fn plain_named_admits(
    pd: &crate::ast::ParamDef,
    plan: &crate::runtime::NamedFast,
    args: &[Value],
) -> Option<bool> {
    for arg in args.iter().rev() {
        let arg = arg.unwrap_varref();
        if !arg.is_string_pair_value() {
            continue;
        }
        if let ValueView::Pair(key, value) = arg.view()
            && key.as_str() == pd.name.as_str()
        {
            // Only a type check looks at the value itself.
            let by_reference = matches!(plan.check, crate::opcode::FastParamCheck::Fast { .. })
                && (value.is_varref()
                    || value.is_container_ref()
                    || value.is_hash_entry_ref_value());
            return (!by_reference).then(|| plan.accepts(value));
        }
    }
    Some(plan.fill.is_some() || plan.binds_type_object_when_omitted(pd))
}

/// Whether the named argument key `k` is one the named parameter `pd` binds
/// (see [`named_arg_value`]).
// Cost: O(1).
pub(crate) fn named_param_takes_key(pd: &crate::ast::ParamDef, k: &str) -> bool {
    pd.named && (named_param_key(pd) == Some(k) || named_alias_names(pd).any(|name| name == k))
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
