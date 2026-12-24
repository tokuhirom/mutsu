//! The error for a trait a declaration does not know.

use crate::ast::compile_error::{CompileError, ErrAttr};
use crate::parser::parse_result::PError;

/// `my $x is NAME` with a trait variables do not have; `at` is the text the
/// error points at.
// Cost: O(n), n = length of `name`.
pub(super) fn on_variable(name: &str, at: &str) -> PError {
    // The two spaces are Rakudo's: it declares a " variable".
    let message = format!("Can't use unknown trait 'is' -> '{name}' in  variable declaration.");
    let exception = CompileError::make_exception(
        "X::Comp::Trait::Unknown",
        &[
            ("message", ErrAttr::str(message.clone())),
            ("type", ErrAttr::str("is".to_string())),
            ("subtype", ErrAttr::str(name.to_string())),
            ("declaring", ErrAttr::str(" variable".to_string())),
        ],
    );
    PError::fatal_with_exception_at(message, Box::new(exception), at)
}
