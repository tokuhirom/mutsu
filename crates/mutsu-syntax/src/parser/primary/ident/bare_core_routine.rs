//! A core routine's name with nothing after it (`my $x = reverse;`).
//!
//! rakudo reads such a word in one of three ways, by its name alone: a routine
//! that Perl 5 programs call without an argument is `X::Obsolete`, a list
//! constructor asks for `()`, and any other name is a call without arguments,
//! which the compile-time argument check then refuses where the routine needs
//! one (`Calling chars() will never work ...`).

use crate::ast::compile_error::CompileError;
use crate::parser::parse_result::PError;
use crate::parser::stmt::simple as names;

/// What rakudo 2026.11 answers with "Unsupported use of bare".
// Cost: O(1).
fn is_perl5_unary(name: &str) -> bool {
    matches!(
        name,
        "abs"
            | "chomp"
            | "chop"
            | "chr"
            | "cos"
            | "defined"
            | "exp"
            | "fc"
            | "lc"
            | "log"
            | "mkdir"
            | "ord"
            | "print"
            | "reverse"
            | "rmdir"
            | "say"
            | "sin"
            | "split"
            | "sqrt"
            | "uc"
            | "unlink"
    )
}

/// What rakudo 2026.11 answers with "may not be called without arguments".
// Cost: O(1).
fn needs_argument_list(name: &str) -> bool {
    matches!(
        name,
        "all" | "any" | "bag" | "none" | "one" | "put" | "set" | "tclc" | "wordcase"
    )
}

/// Whether the bare word `name` means the core routine: no declared term has
/// the name. A `sub` of the name does not count, since rakudo decides by the
/// word before it looks the routine up.
// Cost: O(log r + s) in the core routine names and the open scopes.
pub fn names_core_routine(name: &str) -> bool {
    // A bare `done` ends the supply around it, which the compiler decides by
    // the word.
    name != "done"
        && crate::core_routine_names::is_core_routine(name)
        && !names::is_user_declared_enum_value(name)
        && !names::is_user_declared_type(name)
        && !names::is_user_declared_value_term(name)
        && !names::is_imported_value_term(name)
        // An `EXPORT` hook can bring in a term of any name.
        && !crate::parser::term_keywords_shadowable()
}

/// The error of the bare word `name` in front of an operator: a word that
/// wants arguments with an `=` glued to it (`say=3`), and any routine with a
/// comma behind white space (`abs , 3`), where its first argument should be.
// Cost: O(log r + s) in the core routine names and the open scopes, for a word
// that such an operator follows; O(1) otherwise.
pub(super) fn error_before_operator(name: &str, rest: &str) -> Option<PError> {
    if rest.starts_with('=') {
        let glued = !rest.starts_with("=>") && !rest.starts_with("==>");
        return (glued && names_core_routine(name))
            .then(|| bare_routine_error(name, rest))
            .flatten();
    }
    let after = rest.trim_start().strip_prefix(',')?;
    (names_core_routine(name) && !is_term(name))
        .then(|| PError::fatal_infix_in_term_position(",", after))
}

/// Whether a routine's name is a term of the core too (`rand`).
// Cost: O(1).
fn is_term(name: &str) -> bool {
    matches!(
        name,
        "rand" | "now" | "time" | "pi" | "tau" | "e" | "i" | "self"
    )
}

/// The compile-time error of the bare word `name`, or `None` where rakudo calls
/// the routine without arguments, as it does with `say;` under `use isms`.
// Cost: O(message).
pub fn bare_routine_error(name: &str, rest: &str) -> Option<PError> {
    let complaint = if is_perl5_unary(name) {
        if names::perl5_isms() {
            return None;
        }
        CompileError::obsolete(
            &format!("bare \"{name}\""),
            &format!(
                ".{name} if you meant to call it as a method on $_, or use an explicit \
                 invocant or argument, or use &{name} to refer to the function as a noun"
            ),
        )
    } else if needs_argument_list(name) {
        let text = format!(
            "Function \"{name}\" may not be called without arguments (please use () or \
             whitespace to denote arguments, or &{name} to refer to the function as a \
             noun, or use .{name} if you meant to call it as a method on $_)"
        );
        PError::adhoc_exception(&text)
    } else {
        return None;
    };
    // At the end of the source rakudo also misses the argument list: a worry
    // and a panic, which is an `X::Comp::Group` (roast/S16-io/bare-say.t).
    if rest.trim_start().is_empty() {
        let message = complaint.message();
        return Some(PError::comp_group(
            complaint,
            true,
            &format!("Argument to \"{name}\" seems to be malformed"),
            message,
        ));
    }
    Some(PError {
        remaining_len: Some(rest.len()),
        ..PError::from_typed(complaint)
    })
}
