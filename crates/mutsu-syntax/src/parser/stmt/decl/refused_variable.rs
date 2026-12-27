//! The declarations of a variable rakudo refuses while it reads the name:
//! a digit or match variable, and the reserved `()` shape.

use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
use crate::parser::parse_result::PError;
use crate::symbol::Symbol;

/// The fatal error `class` with `message`, where `at` starts. `extra_attrs`
/// are more attributes of the exception (`twigil`, `scope`).
// Cost: O(n), n = length of the message and the attributes.
pub(in crate::parser) fn refusal(
    class: &str,
    message: &str,
    extra_attrs: &[(&str, &str)],
    at: &str,
) -> PError {
    let mut attrs = ErrAttrs::new();
    attrs.insert("message", ErrAttr::str(message.to_string()));
    for (key, value) in extra_attrs {
        attrs.insert(*key, ErrAttr::str_from(value));
    }
    let exception = CompileError::make_instance(Symbol::intern(class), attrs);
    PError::fatal_with_exception_at(message.to_string(), Box::new(exception), at)
}

/// The refusal of `my $!x`: `name` is the variable with its sigil and twigil,
/// declared where `at` starts.
// Cost: O(n), n = length of the name.
pub(super) fn attribute_twigil(name: &str, scope: &str, at: &str) -> PError {
    refusal(
        "X::Syntax::Variable::Twigil",
        &format!("Cannot use a '!' twigil on a '{scope} {name}' variable."),
        &[("name", name), ("twigil", "!"), ("scope", scope)],
        at,
    )
}

/// Refuses a variable of a declared list (`my ($a, $!x)`) with a twigil that
/// no `scope` variable has, given the variable from its sigil on.
// Cost: O(n), n = length of the name.
pub(super) fn refuse_listed_twigil(variable: &str, scope: &str) -> Result<(), PError> {
    if let Some(after) = variable.get(1..).and_then(|rest| rest.strip_prefix('!'))
        && after.starts_with(crate::parser::helpers::is_raku_identifier_start)
    {
        let (after, _) = crate::parser::stmt::lexical_var_name(variable)?;
        let name = &variable[..variable.len() - after.len()];
        return Err(attribute_twigil(name, scope, variable));
    }
    crate::parser::stmt::sub_param::reject_placeholder_or_twigil_param(variable)
}

/// Refuses the attribute `variable` (from its sigil on) that has no name, or a
/// number for one: `has $`, `has @!`, `has $.0`, `has $!0`. In a list (`has ($.a, $.0)`)
/// it is read as a parameter.
// Cost: O(1).
pub(super) fn refuse_nameless_attribute(variable: &str, listed: bool) -> Result<(), PError> {
    let after = &variable[1..];
    let twigil = after.starts_with(['.', '!']);
    let numbered = twigil && after[1..].starts_with(char::is_numeric);
    let bare = {
        // `has @!`, `has &.`
        let next = match variable.as_bytes()[0] {
            b'%' => after.trim_start_matches('.'),
            b'@' | b'&' => after.trim_start_matches(['.', '!']),
            _ => after,
        }
        .trim_start();
        next.is_empty() || next.starts_with([';', '}', ')', ',', '='])
    };
    // `has $.` and `has %!` read Perl's special variables.
    let perl5 = !listed
        && (variable.starts_with("$.") || variable.starts_with("%!"))
        && !after[1..].starts_with(|c: char| {
            crate::parser::helpers::is_raku_identifier_start(c) || c.is_numeric() || c == ':'
        });
    if !numbered && !bare && !perl5 {
        return Ok(());
    }
    let private = numbered && after.starts_with('!');
    if listed && numbered {
        let at = if private { &after[1..] } else { after };
        return Err(PError::malformed("parameter", at));
    }
    if private {
        return Err(PError::fatal_at(
            "X::Syntax::Confused: Two terms in a row".to_string(),
            &after[1..],
        ));
    }
    if listed {
        return Err(refusal(
            "X::Declaration::Scope",
            "Cannot use 'has' with variable declaration",
            &[("scope", "has"), ("declaration", "variable")],
            variable,
        ));
    }
    if perl5 {
        let hint = match variable.as_bytes()[0] {
            b'$' => "; in Raku please use the .kv method on e.g. .lines",
            _ => "",
        };
        return Err(PError::fatal_at(
            format!(
                "X::Syntax::Perl5Var: Unsupported use of {} variable{hint}",
                &variable[..2]
            ),
            &after[1..],
        ));
    }
    Err(PError::comp_adhoc_at(
        "Cannot declare an anonymous 'has' scoped variable".to_string(),
        after,
    ))
}

/// Refuses `my @!`, `my &!` and `my %!`, given the declared variable from its
/// sigil on: an anonymous variable with a `!` behind it, or Perl's `%!`.
// Cost: O(1).
pub(super) fn refuse_error_variable(variable: &str, scope: &str) -> Result<(), PError> {
    if crate::parser::stmt::error_variable(variable).is_none_or(|name| !name.ends_with('!')) {
        return Ok(());
    }
    let (after_sigil, after) = (&variable[1..], &variable[2..]);
    if after.starts_with('=') {
        return Ok(());
    }
    if variable.starts_with('%') {
        return Err(PError::fatal_at(
            "X::Syntax::Perl5Var: Unsupported use of %! variable".to_string(),
            after,
        ));
    }
    let (message, at) = if scope == "our" {
        let message = "Cannot declare an anonymous 'our' scoped variable";
        (message, after_sigil)
    } else if after.is_empty() {
        ("Name must begin with alphabetic character", after_sigil)
    } else {
        ("Negation metaoperator not followed by valid infix", after)
    };
    Err(PError::comp_adhoc_at(message.to_string(), at))
}

/// Refuses `my $0`, `my @1a` and `my $<a>`, given the declared variable from
/// its sigil on. They can be read, not declared.
// Cost: O(n), n = length of the digits or of the quoted words.
pub(super) fn refuse_match_variable(variable: &str) -> Result<(), PError> {
    let Some(after) = variable.strip_prefix(['$', '@', '%', '&']) else {
        return Ok(());
    };
    // The rule is about the digit *property*, not about ASCII: `my $১০kinds`
    // opens with Bengali digits and Raku rejects it the same way.
    if after.starts_with(char::is_numeric) {
        // rakudo distinguishes this from the signature twin (`sub f($0) { }`,
        // see `reject_numeric_param`) through `.what`, which
        // `roast/S32-exceptions/misc2.t` matches on.
        return Err(refusal(
            "X::Syntax::Variable::Numeric",
            "Cannot declare a numeric variable",
            &[("what", "variable")],
            after.trim_start_matches(char::is_numeric),
        ));
    }
    if let Some(words) = after.strip_prefix('<')
        && let Some(end) = words.find('>')
    {
        return Err(refusal(
            "X::Syntax::Variable::Match",
            "Cannot declare a match variable",
            &[],
            &words[end + 1..],
        ));
    }
    Ok(())
}

/// Refuses the hash that starts at `variable` when its values have the native
/// type `value_type` (`my int %h`, `has %.h of str`), which rakudo has not
/// implemented. Any other variable passes.
// Cost: O(s), s = open scopes, for a hash of a native type; O(1) otherwise.
pub(in crate::parser) fn refuse_native_hash(
    variable: &str,
    value_type: Option<&str>,
) -> Result<(), PError> {
    if !variable.starts_with('%') || !value_type.is_some_and(names_native_type) {
        return Ok(());
    }
    Err(not_implemented("native value types for hashes", variable))
}

/// Whether `name` means a native type here: no declared type has the name.
// Cost: O(s), s = open scopes, for the name of a native type; O(1) otherwise.
pub(super) fn names_native_type(name: &str) -> bool {
    crate::native_types::is_native_array_element_type(name)
        && !crate::parser::stmt::simple::is_user_declared_type(name)
}

/// The `X::Comp::NYI` for `feature`, met where `at` starts.
// Cost: O(n), n = length of the message.
pub(super) fn not_implemented(feature: &str, at: &str) -> PError {
    refusal(
        "X::Comp::NYI",
        &format!("{feature} not yet implemented. Sorry."),
        &[("feature", feature)],
        at,
    )
}

/// Refuses the brackets that `rest` starts with, tight behind the name of the
/// declared `variable`, where they are reserved for a shape: `()` behind any
/// variable, `[]` behind all but an array, `{}` behind all but a hash. `<a>` is
/// a shape too, which is not implemented.
// Cost: O(n), n = length of what is in the parentheses.
pub(super) fn refuse_reserved_shape(variable: &str, rest: &str) -> Result<(), PError> {
    let sigil = variable.as_bytes().first().copied().unwrap_or(b'$');
    let brackets = match rest.as_bytes().first() {
        Some(b'[') if sigil != b'@' => Some("[]"),
        Some(b'{') if sigil != b'%' => Some("{}"),
        _ => None,
    };
    if let Some(brackets) = brackets {
        let reserved = format!("{brackets} shape syntax with the {} sigil", sigil as char);
        return Err(refusal(
            "X::Syntax::Reserved",
            &format!("The {reserved} is reserved"),
            &[("reserved", &reserved), ("instead", "")],
            variable,
        ));
    }
    // `my $a<b>`
    if let Some(words) = rest.strip_prefix('<')
        && let Some(end) = words.find('>')
    {
        let after = &words[end + 1..];
        return Err(refusal(
            "X::Comp::NYI",
            "Shaped variable declarations not yet implemented. Sorry.",
            &[("feature", "Shaped variable declarations")],
            after.strip_prefix('>').unwrap_or(after),
        ));
    }
    let Some(inside) = rest.strip_prefix('(') else {
        return Ok(());
    };
    let (kind, instead) = match sigil {
        b'&' => ("routine", " (maybe use :() to declare a longname?)"),
        b'@' => ("array", ""),
        b'%' => ("hash", ""),
        _ => ("variable", ""),
    };
    let at = crate::parser::stmt::control::bracketed_content(inside)
        .map_or(rest, |content| &inside[content.len() + 1..]);
    Err(refusal(
        "X::Syntax::Reserved",
        &format!("The () shape syntax in {kind} declarations is reserved{instead}"),
        &[
            (
                "reserved",
                &format!("() shape syntax in {kind} declarations"),
            ),
            ("instead", ":()"),
        ],
        at,
    ))
}

/// The refusal of a variable with the type `inner` in a list that has the
/// type `outer` (`my Int ($a, Str $b)`); `variable` starts at its sigil.
// Cost: O(n), n = length of the names.
pub(super) fn conflicting_type(outer: &str, inner: &str, variable: &str) -> PError {
    let ty = |name: &str| ErrAttr::package(Symbol::intern(name));
    let message =
        format!("{inner} not allowed here; variable list already declared with type {outer}");
    let mut attrs = ErrAttrs::new();
    attrs.insert("outer", ty(outer));
    attrs.insert("inner", ty(inner));
    attrs.insert("message", ErrAttr::str(message.clone()));
    let exception = CompileError::make_instance(
        Symbol::intern("X::Syntax::Variable::ConflictingTypes"),
        attrs,
    );
    PError::fatal_with_exception_at(message, Box::new(exception), variable)
}
