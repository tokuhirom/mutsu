//! How a parameter reads in introspection (`.signature.params`, a `#=` doc's
//! target): its sigil and its name without the sigil.

use super::{ParamDef, is_anonymous_param_name};

/// The quantifier and the sigil of a `+` or `**` parameter that cannot take a
/// list: rakudo applies them to an `@` (`+` also to a sigilless) parameter
/// only, and says so when it compiles the signature (`Q[sub f(+$v) { }].AST`
/// is fine). One with a sub-signature (`+$x [$a, $b]`) is unpacked, and
/// accepted.
// Cost: O(1).
pub fn refused_quantifier(param: &ParamDef) -> Option<(&'static str, char)> {
    use crate::ast::ParamTarget;
    let quantifier = match (param.onearg, param.double_slurpy) {
        (true, _) => "+",
        (_, true) => "**",
        _ => return None,
    };
    if param.sigilless
        || param.sub_signature.is_some()
        || !matches!(
            param.target,
            ParamTarget::Variable | ParamTarget::Anonymous(_)
        )
    {
        return None;
    }
    let (sigil, _) = sigil_and_name(param);
    (sigil != '@').then_some((quantifier, sigil))
}

/// `p`'s introspected sigil and bare name: `'$'` and `""` for an anonymous
/// or parser-synthesized parameter, `"_"` for a block's implicit topic, and a
/// named parameter's name without its `:`.
// Cost: O(n), n = length of the parameter's name.
pub fn sigil_and_name(p: &ParamDef) -> (char, String) {
    let is_implicit_topic = p.block_param && p.name == "$_";
    let sigil = if p.name.starts_with('@') {
        '@'
    } else if p.name.starts_with('%') {
        '%'
    } else if p.name.starts_with('&') {
        '&'
    } else {
        '$'
    };
    let name = if is_implicit_topic {
        "_".to_string()
    } else if is_anonymous_param_name(&p.name) || p.is_implicit_invocant() {
        // A parser-synthesized invocant (`Foo:D:`) is stored as `self` for the
        // binder, but the source never named it: it introspects as `$`.
        String::new()
    } else if p.name.starts_with('@') || p.name.starts_with('%') || p.name.starts_with('&') {
        p.name[1..].to_string()
    } else {
        p.name.clone()
    };
    let name = if p.named {
        name.strip_prefix(':').unwrap_or(&name).to_string()
    } else {
        name
    };
    (sigil, name)
}

/// Whether a parameter in `params` carries code that reads names of the
/// scope the signature is written in: a `where` clause (`:($x where &ok)`)
/// or a computed default (`:($x = $fallback)`), in a sub-signature too. A
/// literal or host-made default is a constant, not code.
// Cost: O(p), p = the parameters, sub-signatures included.
pub fn params_carry_code(params: &[ParamDef]) -> bool {
    params.iter().any(|p| {
        p.where_constraint.is_some()
            || p.default
                .as_ref()
                .is_some_and(|e| !matches!(e, super::Expr::Literal(_) | super::Expr::Host(_)))
            || p.sub_signature.as_deref().is_some_and(params_carry_code)
    })
}
