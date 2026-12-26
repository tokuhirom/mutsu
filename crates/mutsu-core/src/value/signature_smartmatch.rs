//! `Signature ~~ Signature`: whether one signature accepts every call another does.

use super::signature::{SigInfo, SigParam};

/// Answers "is the type named `t2` the type named `t1` or a subtype of it?" for
/// the names the builtin type catalog behind [`is_supertype_of`] does not know — user
/// classes and roles, which need the runtime's registry.
pub type UserTypeCheck<'a> = dyn FnMut(&str, &str) -> bool + 'a;

/// Signature-Signature smartmatch: $s2 ~~ $s1
/// Returns true if $s1 ACCEPTS $s2, meaning $s1 is at least as general as $s2.
pub fn signature_smartmatch(s1: &SigInfo, s2: &SigInfo) -> bool {
    signature_smartmatch_with(s1, s2, &mut |_, _| false)
}

/// [`signature_smartmatch`] with a registry-aware fallback for user types, so
/// `:(Derived $) ~~ :(Base $)` holds when `Derived` is a user class inheriting
/// (or doing) `Base` — Rakudo's `Parameter.ACCEPTS` is `$!type.ACCEPTS(other.type)`.
///
/// The steps are those of rakudo's `Signature.ACCEPTS`: the leading positional
/// parameters of both are compared in pairs, then every other parameter of `s2`
/// needs a counterpart in `s1`, a slurpy or a capture, and what `s1` has left
/// over must be optional.
// Cost: O(p * (n + c)), p = parameter count, n = named parameters of `s1`,
// c = cost of one `user_type` query.
pub fn signature_smartmatch_with(
    s1: &SigInfo,
    s2: &SigInfo,
    user_type: &mut UserTypeCheck<'_>,
) -> bool {
    if s1.return_type != s2.return_type {
        return false;
    }
    let takes = &s2.params;
    let mut paired = 0;
    let mut positionals = Vec::new();
    let mut nameds: Vec<(&str, usize)> = Vec::new();
    let (mut any_positional, mut any_named) = (false, false);
    for (index, p1) in s1.params.iter().enumerate() {
        match ParamKind::of(p1) {
            ParamKind::Capture => (any_positional, any_named) = (true, true),
            ParamKind::SlurpyPositional => any_positional = true,
            ParamKind::SlurpyNamed => any_named = true,
            ParamKind::Named => {
                nameds.extend(names_of(p1).into_iter().map(|name| (name, index)));
            }
            ParamKind::Positional => match takes.get(paired) {
                Some(p2) if ParamKind::of(p2) == ParamKind::Positional => {
                    if !param_accepts(p1, p2, user_type) {
                        return false;
                    }
                    paired += 1;
                }
                _ => positionals.push(p1),
            },
        }
    }
    let mut positionals = positionals.into_iter();
    // Which parameter of `s2` each named one of `s1` was matched by.
    let mut matched: Vec<(usize, usize)> = Vec::new();
    for (at, p2) in takes.iter().enumerate().skip(paired) {
        let accepted = match ParamKind::of(p2) {
            ParamKind::Capture => any_positional && any_named,
            ParamKind::SlurpyPositional => any_positional,
            ParamKind::SlurpyNamed => any_named,
            ParamKind::Positional => match positionals.next() {
                Some(p1) => param_accepts(p1, p2, user_type),
                None => any_positional,
            },
            ParamKind::Named if nameds.is_empty() => any_named,
            ParamKind::Named => {
                let mut found = false;
                for name in names_of(p2) {
                    let Some(slot) = nameds.iter().position(|(known, _)| *known == name) else {
                        continue;
                    };
                    let (_, index) = nameds.remove(slot);
                    if !param_accepts(&s1.params[index], p2, user_type)
                        || matched.iter().any(|&(i, by)| i == index && by != at)
                    {
                        return false;
                    }
                    matched.push((index, at));
                    found = true;
                }
                found || (is_omittable(p2) && is_untyped(p2))
            }
        };
        if !accepted {
            return false;
        }
    }
    positionals.all(is_omittable)
        && nameds.iter().all(|&(_, index)| {
            let p1 = &s1.params[index];
            is_omittable(p1) && is_untyped(p1)
        })
}

/// What part of a call a parameter takes.
#[derive(Clone, Copy, PartialEq, Eq)]
enum ParamKind {
    Positional,
    Named,
    SlurpyPositional,
    SlurpyNamed,
    Capture,
}

impl ParamKind {
    // Cost: O(1).
    fn of(p: &SigParam) -> Self {
        // A slurpy hash (`*%_`) takes nameds even without the `:` prefix.
        match () {
            _ if p.is_capture => Self::Capture,
            _ if p.slurpy && (p.named || p.sigil == '%') => Self::SlurpyNamed,
            _ if p.slurpy => Self::SlurpyPositional,
            _ if p.named => Self::Named,
            _ => Self::Positional,
        }
    }
}

/// The names a named parameter answers to.
// Cost: O(n), n = its names.
fn names_of(p: &SigParam) -> Vec<&str> {
    if p.named_names.is_empty() {
        vec![p.name.as_str()]
    } else {
        p.named_names.iter().map(String::as_str).collect()
    }
}

/// Whether a call may leave the parameter out.
// Cost: O(1).
fn is_omittable(p: &SigParam) -> bool {
    if p.named {
        !p.required
    } else {
        p.is_optional()
    }
}

/// Whether the parameter takes any `Mu`.
// Cost: O(1).
fn is_untyped(p: &SigParam) -> bool {
    p.type_constraint.is_none()
        && p.untyped_is_mu
        && !matches!(p.sigil, '@' | '%' | '&')
        && inner_signature(p).is_none()
        && p.code_signature.is_none()
        && p.where_constraint.is_none()
}

/// Whether `p1` takes everything `p2` does, as rakudo's `Parameter.ACCEPTS`.
// Cost: O(n + s + c), n = names, s = the sub-signatures, c = cost of one
// `user_type` query.
fn param_accepts(p1: &SigParam, p2: &SigParam, user_type: &mut UserTypeCheck<'_>) -> bool {
    if !param_type_accepts(p1, p2, user_type) {
        return false;
    }
    let has = |p: &SigParam, name: &str| p.traits.iter().any(|t| t == name);
    let demands = |name: &str| has(p1, name) && !has(p2, name);
    if demands("rw") || demands("item") || (is_omittable(p2) && !is_omittable(p1)) {
        return false;
    }
    if p1.named {
        let known = names_of(p1);
        if names_of(p2).iter().any(|name| !known.contains(name)) {
            return false;
        }
    }
    if let Some(inner1) = inner_signature(p1) {
        let Some(inner2) = inner_signature(p2) else {
            return false;
        };
        let info = |params: &[SigParam]| SigInfo {
            params: params.to_vec(),
            ..SigInfo::default()
        };
        if !signature_smartmatch_with(&info(inner1), &info(inner2), user_type) {
            return false;
        }
    }
    if let Some(code1) = &p1.code_signature {
        let accepted = p2
            .code_signature
            .as_ref()
            .is_some_and(|code2| signature_smartmatch_with(code1, code2, user_type));
        if !accepted {
            return false;
        }
    }
    // A `where` is decided at run time, so nothing is known to pass it; a
    // literal is passed by the same literal.
    if p1.where_constraint.is_some() {
        return false;
    }
    match (&p1.literal_value, &p2.literal_value) {
        (Some(lit1), Some(lit2)) => lit1.eqv(lit2),
        (Some(_), None) => false,
        (None, _) => true,
    }
}

/// The signature that takes the argument of `p` apart: `($a, $b)` in
/// `$x ($a, $b)`, and in `:x($y) ($a, $b)`, where `($y)` is only a name.
// Cost: O(1).
fn inner_signature(p: &SigParam) -> Option<&[SigParam]> {
    let own = if p.named_alias {
        &None
    } else {
        &p.sub_signature
    };
    own.as_deref().or(p.outer_sub_signature.as_deref())
}

/// The type part of [`param_accepts`]. The sigils `@`, `%` and `&` stand for a
/// role of their own, whose element type the declared one is.
// Cost: O(c), c = cost of one `user_type` query.
fn param_type_accepts(p1: &SigParam, p2: &SigParam, user_type: &mut UserTypeCheck<'_>) -> bool {
    let role = |p: &SigParam| match p.sigil {
        '@' => Some("Positional"),
        '%' => Some("Associative"),
        '&' => Some("Callable"),
        _ => None,
    };
    fn declared(p: &SigParam) -> Option<&str> {
        let untyped = if p.untyped_is_mu { None } else { Some("Any") };
        p.type_constraint.as_deref().or(untyped)
    }
    match (role(p1), role(p2)) {
        (Some(role1), Some(role2)) if role1 == role2 => type_accepts(
            p1.type_constraint.as_deref(),
            p2.type_constraint.as_deref(),
            user_type,
        ),
        (Some(role1), role2) => {
            p1.type_constraint.is_none()
                && type_accepts(Some(role1), role2.or(declared(p2)), user_type)
        }
        (None, role2) => type_accepts(declared(p1), role2.or(declared(p2)), user_type),
    }
}

fn type_accepts(
    type1: Option<&str>,
    type2: Option<&str>,
    user_type: &mut UserTypeCheck<'_>,
) -> bool {
    match (type1, type2) {
        (None, _) => true,                             // s1 untyped (Any) accepts anything
        (Some(t1), None) => is_supertype_of(t1, "Mu"), // s1 typed, s2 untyped (Any) → s1 must accept Any
        (Some(t1), Some(t2)) => {
            // A definiteness smiley narrows a type: `Int:D` is accepted by `Int`
            // and `Int:D`, never by `Int:U`; a bare `Int` is not accepted by `Int:D`.
            let (n1, s1) = split_smiley(t1);
            let (n2, s2) = split_smiley(t2);
            if matches!(s1, Some("D" | "U")) && s1 != s2 {
                return false;
            }
            is_supertype_of(n1, n2) || user_type(n1, n2)
        }
    }
}

fn split_smiley(t: &str) -> (&str, Option<&str>) {
    match t.rsplit_once(':') {
        Some((n, s @ ("D" | "U" | "_"))) if !n.ends_with(':') && !n.is_empty() => (n, Some(s)),
        _ => (t, None),
    }
}

/// Whether the builtin type `t2` is `t1` or narrower, read from the builtin
/// type catalog, the one ancestry oracle (ADR-0051 P2): a class in `t2`'s MRO
/// or a role it composes (`Pair ~~ Associative`, `Array ~~ Positional`).
/// User classes and roles are answered by the caller's `user_type` fallback.
// Cost: O(m + r), m = MRO length of `t2`, r = total roles along it.
fn is_supertype_of(t1: &str, t2: &str) -> bool {
    match t1 {
        _ if t1 == t2 => true,
        "Mu" => true,
        "Any" => t2 != "Mu" && t2 != "Junction",
        _ => crate::builtin_types::ancestry::builtin_type_is_a(t2, t1),
    }
}
