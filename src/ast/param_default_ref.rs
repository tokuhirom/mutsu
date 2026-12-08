//! A named parameter whose default is an earlier positional parameter
//! (`sub f(Int:D $n, Int :$target = $n)`), which the light call path binds
//! by copying that parameter's slot (#19680).

use super::{Expr, ParamDef};

/// The name of the earlier positional scalar parameter of `params` that
/// `pd`'s default reads, when the default is exactly that variable and
/// always satisfies `pd`'s type (`pd` untyped, or the same base type as the
/// earlier parameter, smiley aside). `None` for any other default: one that
/// names a later or a named parameter, or one whose type may not match
/// (`Str $s, Int :$t = $s` fails as a binding error, which only the general
/// binder raises).
// Cost: O(p), p = parameters in the signature.
pub(crate) fn default_reads_earlier_positional<'a>(
    params: &'a [ParamDef],
    pd: &ParamDef,
) -> Option<&'a str> {
    let Some(Expr::Var(name)) = pd.default.as_ref() else {
        return None;
    };
    params
        .iter()
        .take_while(|earlier| !std::ptr::eq(*earlier, pd))
        .find(|earlier| {
            !earlier.named
                && earlier.name == *name
                && earlier.sub_signature.is_none()
                && !earlier.slurpy
                && !earlier.name.starts_with(['@', '%', '&', '*'])
                && match (&pd.type_constraint, &earlier.type_constraint) {
                    (None, _) => true,
                    (Some(want), Some(have)) => base_type(want) == base_type(have),
                    (Some(_), None) => false,
                }
        })
        .map(|earlier| earlier.name.as_str())
}

/// A type constraint without its `:D`/`:U`/`:_` smiley.
// Cost: O(n), n = length of the constraint.
fn base_type(tc: &str) -> &str {
    tc.strip_suffix(":D")
        .or_else(|| tc.strip_suffix(":U"))
        .or_else(|| tc.strip_suffix(":_"))
        .unwrap_or(tc)
}
