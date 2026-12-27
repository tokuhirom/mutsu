//! The refusal of `is tighter`, `is looser`, `is equiv` and `is assoc` on a
//! routine that is no operator (#23482).

use super::SubTraits;
use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
use crate::ast::routine_trait::RoutineTrait;
use crate::parser::parse_result::PError;

const REASON: &str = "can only be applied to operators";

/// Whether the routine name `name` is an operator's. The symbol may hold a `:`
/// (`infix:<::>`, `postfix:<:x>`), which `routine_category` does not count.
// Cost: O(|name|).
fn names_an_operator(name: &str) -> bool {
    crate::op_prec::split_op_name(name).is_some()
        || !crate::op_prec::routine_category(name).is_empty()
}

/// Raise `X::Comp::Trait::Invalid` when `traits` give a precedence or an
/// associativity to something other than an operator sub. `declaring` is the
/// declarator (`"sub"`, `"method"`, `"regex"`), `name` the routine's name, empty
/// for an anonymous one, `at` the text the traits start. Only a sub can be an operator: `method infix:<zz>` is
/// refused too.
///
/// Rakudo raises the four from one place, which always reports `tighter` as the
/// `.subtype`, whichever trait was written.
// Cost: O(t + |name|), t = traits.
pub(in crate::parser) fn refuse_on_non_operator(
    traits: &SubTraits,
    declaring: &str,
    name: &str,
    at: &str,
) -> Result<(), PError> {
    let written = traits.source_traits.iter().any(|t| {
        matches!(t, RoutineTrait::Is { name, .. }
            if matches!(name.as_str(), "tighter" | "looser" | "equiv" | "assoc"))
    });
    if !written || (declaring == "sub" && names_an_operator(name)) {
        return Ok(());
    }
    let mut on = declaring.to_string();
    if !name.is_empty() {
        on.push_str(&format!(" '{name}'"));
    }
    let message = format!("Cannot use 'is tighter' on {on} because:\n    {REASON}");
    let mut attrs = ErrAttrs::new();
    for (key, value) in [
        ("message", message.as_str()),
        ("type", "is"),
        ("subtype", "tighter"),
        ("declaring", declaring),
        ("name", name),
        ("reason", REASON),
    ] {
        attrs.insert(key, ErrAttr::str(value.to_string()));
    }
    let exception = CompileError::make_instance(
        crate::symbol::Symbol::intern("X::Comp::Trait::Invalid"),
        attrs,
    );
    Err(PError::fatal_with_exception_at(
        format!("X::Comp::Trait::Invalid: {message}"),
        Box::new(exception),
        at,
    ))
}

/// Raise the error of an `is tighter(&f)` or `is looser(&f)` whose `&f` is a
/// routine but no operator, and so has no level to be next to. `at` is the name
/// of the declared operator. `is equiv(&f)` stands until the operator is used.
// Cost: O(|target| + s), s = enclosing parser scopes.
pub(super) fn refuse_target_without_level(traits: &SubTraits, at: &str) -> Result<(), PError> {
    let Some((relation, target)) = &traits.precedence_trait else {
        return Ok(());
    };
    let Some(name) = target.strip_prefix('&') else {
        return Ok(());
    };
    if relation == "equiv" || !is_plain_routine(name) {
        return Ok(());
    }
    Err(PError::comp_adhoc_at(
        format!("No precedence found to be {relation} for"),
        at,
    ))
}

/// Whether `name` is a routine in scope that is no operator.
// Cost: O(n + s), n = length of the name, s = enclosing parser scopes.
fn is_plain_routine(name: &str) -> bool {
    use crate::parser::stmt::simple::{is_known_call, is_user_declared_sub};
    !names_an_operator(name)
        && (is_user_declared_sub(name)
            || is_known_call(name)
            || crate::builtin_functions::is_builtin_function(name))
}

/// Whether the infix `name` is declared `is equiv(&f)` of a routine that is no
/// operator: it has no level then, which is an error where it is used.
// Cost: as `is_plain_routine`.
pub(super) fn has_no_level(name: &str, traits: &SubTraits) -> bool {
    name.starts_with("infix:")
        && traits
            .precedence_trait
            .as_ref()
            .is_some_and(|(relation, target)| {
                relation == "equiv" && target.strip_prefix('&').is_some_and(is_plain_routine)
            })
}
