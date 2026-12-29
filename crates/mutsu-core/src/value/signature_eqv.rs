//! `Signature eqv Signature` and `Parameter eqv Parameter`, as Rakudo's
//! `infix:<eqv>` candidates in `Signature.rakumod` and `Parameter.rakumod`
//! define them: structural equivalence, which ignores a positional
//! parameter's name (`:(Int $x) eqv :(Int $y)`) but not a named one's.

use super::signature::{SigHome, SigInfo, SigParam, param_def_to_sig_param};
use crate::ast::ParamDef;

/// Whether two multi candidates impose the same sub-signatures on their
/// arguments. The caller already compares the outer parameter types and names.
// Cost: O(p + n*p + s^2), p = outer parameters, n = destructured named
// parameters, s = parameters in sub-signatures.
pub fn same_destructuring(a: &[ParamDef], b: &[ParamDef]) -> bool {
    fn parts(p: &ParamDef) -> Option<&[ParamDef]> {
        // In :key($alias) the inner name binds the entire argument.
        if p.named_alias {
            p.outer_sub_signature.as_deref()
        } else {
            p.sub_signature.as_deref()
        }
    }
    fn same_parts(a: &ParamDef, b: &ParamDef) -> bool {
        match (parts(a), parts(b)) {
            (None, None) => true,
            (Some(left), Some(right)) => {
                let params = |defs: &[ParamDef]| -> Vec<_> {
                    defs.iter()
                        .map(|p| param_def_to_sig_param(p, SigHome::Routine))
                        .collect()
                };
                params_eqv(&params(left), &params(right))
            }
            _ => false,
        }
    }
    let positional =
        |p: &&ParamDef| !p.is_invocant && !p.named && !(p.slurpy && p.name.starts_with('%'));
    let named = |p: &&ParamDef| p.named && parts(p).is_some();
    a.iter()
        .filter(positional)
        .zip(b.iter().filter(positional))
        .all(|(left, right)| same_parts(left, right))
        && a.iter().filter(named).count() == b.iter().filter(named).count()
        && a.iter().filter(named).all(|left| {
            b.iter()
                .find(|p| p.named && p.name == left.name)
                .is_some_and(|right| same_parts(left, right))
        })
}

/// Whether two signatures are equivalent: the same return type, the same
/// number of parameters, the positionals pairwise equivalent and the nameds
/// equivalent by name, in any order.
// Cost: O(p^2) in the worst case, p = parameters (the named lookup is a
// scan; signatures are short).
pub fn signatures_eqv(a: &SigInfo, b: &SigInfo) -> bool {
    if normalized_type(a.return_type.as_deref()) != normalized_type(b.return_type.as_deref()) {
        return false;
    }
    params_eqv(&a.params, &b.params)
}

/// The parameter lists of two signatures (or sub-signatures).
// Cost: as `signatures_eqv`.
fn params_eqv(a: &[SigParam], b: &[SigParam]) -> bool {
    if a.len() != b.len() {
        return false;
    }
    // The leading positionals pairwise; from the first mismatch on, every
    // remaining parameter must be named on both sides and match by name.
    let mut i = 0;
    while i < a.len() && param_eqv(&a[i], &b[i]) {
        i += 1;
    }
    if i == a.len() {
        return true;
    }
    if !a[i..].iter().all(|p| p.named) || !b[i..].iter().all(|p| p.named) {
        return false;
    }
    b[i..].iter().all(|pb| {
        a[i..]
            .iter()
            .find(|pa| first_name(pa) == first_name(pb))
            .is_some_and(|pa| param_eqv(pa, pb))
    })
}

/// Whether two parameters are equivalent: the same nominal type, the same
/// flags, equivalent sub-signatures, the same first name for a named one, and
/// the same literal post-constraint. A `where` block is a runtime check, so
/// it never matches.
// Cost: O(s), s = parameters of their sub-signatures.
fn param_eqv(a: &SigParam, b: &SigParam) -> bool {
    if normalized_type(a.type_constraint.as_deref())
        != normalized_type(b.type_constraint.as_deref())
    {
        return false;
    }
    if flags(a) != flags(b) {
        return false;
    }
    let mut a_traits = traits(a);
    let mut b_traits = traits(b);
    a_traits.sort_unstable();
    b_traits.sort_unstable();
    if a_traits != b_traits {
        return false;
    }
    match (&a.sub_signature, &b.sub_signature) {
        (Some(sa), Some(sb)) if !params_eqv(sa, sb) => return false,
        (Some(_), None) | (None, Some(_)) => return false,
        _ => {}
    }
    if a.named && first_name(a) != first_name(b) {
        return false;
    }
    match (&a.literal_value, &b.literal_value) {
        (Some(la), Some(lb)) => la.eqv(lb),
        (None, None) => a.where_constraint.is_none() && b.where_constraint.is_none(),
        _ => false,
    }
}

/// A parameter's traits, without the `is raw` a capture (`|c`) or sigilless
/// (`\x`) parameter has anyway: Rakudo sets the same flag for both forms.
// Cost: O(t), t = traits.
fn traits(p: &SigParam) -> Vec<&str> {
    let implied_raw = p.is_capture || p.sigilless;
    p.traits
        .iter()
        .map(String::as_str)
        .filter(|t| !(implied_raw && *t == "raw" || p.onearg && *t == "onearg"))
        .collect()
}

/// The flags Rakudo's `$!flags` carries for a parameter.
// Cost: O(1).
fn flags(
    p: &SigParam,
) -> (
    char,
    bool,
    bool,
    bool,
    bool,
    bool,
    bool,
    bool,
    bool,
    bool,
    bool,
) {
    (
        p.sigil,
        p.named,
        p.slurpy,
        p.double_slurpy,
        p.onearg,
        p.is_capture,
        p.is_invocant,
        p.multi_invocant,
        p.sigilless,
        // Optional: a default or a `?` marker; a named parameter is optional
        // unless `!`-required. (`required` is only meaningful for a named
        // one: construction paths set it differently for a positional.)
        p.has_default || p.optional_marker || (p.named && !p.required),
        p.code_signature.is_some(),
    )
}

/// The first name of a named parameter (`:$a`, or the first of `:a(:$b)`).
// Cost: O(1).
fn first_name(p: &SigParam) -> &str {
    p.named_names
        .first()
        .map(String::as_str)
        .unwrap_or_else(|| p.name.trim_start_matches(['$', '@', '%', '&']))
}

/// A parameter's or return type's nominal type; an untyped one is `Any`.
// Cost: O(1).
fn normalized_type(ty: Option<&str>) -> &str {
    match ty {
        None | Some("") => "Any",
        Some(ty) => ty,
    }
}
