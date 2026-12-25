//! What `use` and `no` refuse of a pragma's arguments and of a language
//! version.

use crate::ast::compile_error::{CompileError, ErrAttr};
use crate::parser::parse_result::PError;

/// The refusal of an argument (or a tag) given to a pragma that takes none.
// Cost: O(n), n = length of `pragma`.
pub(super) fn no_args_error(pragma: &str) -> Option<PError> {
    let takes_none = matches!(pragma, "strict" | "nqp" | "trace") || pragma.starts_with("MONKEY-");
    takes_none.then(|| {
        let message = format!("The '{pragma}' pragma does not take any arguments.");
        typed(
            "X::Pragma::NoArgs",
            message,
            &[("name", ErrAttr::str(pragma.to_string()))],
        )
    })
}

/// `use lib;`: no path to add.
// Cost: O(1).
pub(super) fn lib_none_error() -> PError {
    typed(
        "X::LibNone",
        "Must specify at least one repository.  Did you mean 'use lib \"lib\"' ?".to_string(),
        &[],
    )
}

/// The refusal of `use v7;` and other versions this compiler does not have;
/// `after` is the text after the version.
// Cost: O(n), n = length of `version`.
pub(super) fn unsupported_version_error(version: &str, after: &str) -> Option<PError> {
    // The dot after `v6` is optional: `use v6c`.
    let known = version
        .trim_end_matches('+')
        .strip_prefix("v6")
        .map(|release| release.strip_prefix('.').unwrap_or(release))
        .is_some_and(|release| {
            matches!(
                release,
                "" | "*" | "c" | "d" | "e" | "d.PREVIEW" | "e.PREVIEW"
            )
        });
    (!known).then(|| {
        typed(
            "X::Language::Unsupported",
            format!("No compiler available for Raku {version}"),
            &[("version", ErrAttr::str(version.to_string()))],
        )
        .or_at(after)
    })
}

// Cost: O(n), n = length of `message` and of the attributes.
fn typed(class: &str, message: String, attrs: &[(&'static str, ErrAttr)]) -> PError {
    let mut all = attrs.to_vec();
    all.push(("message", ErrAttr::str(message.clone())));
    PError::fatal_with_exception(message, Box::new(CompileError::make_exception(class, &all)))
}
