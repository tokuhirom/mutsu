//! `my :($a, $b) := ...`: a declaration by a signature literal, which only
//! binds.

use crate::ast::compile_error::{CompileError, ErrAttr};
use crate::parser::helpers::{skip_balanced_parens, ws};
use crate::parser::parse_result::PError;

const ASSIGNED: &str = "\
Cannot use assignment when declaring a variable via signature binding.
    Did you mean to use binding?  If so, use `:=` instead of `=`.
    Or did you mean to use list assignment?  If so, don't use `:(...)`
      (the signature literal syntax) on the left-hand side.";

const NOT_INITIALIZED: &str = "\
Variable declaration using a signature literal requires an initializer.
    Did you mean to declare a list of variables with `(...)` instead of
    a signature literal with `:(...)`?";

/// Refuses the declaration by the signature literal at `literal`, whose
/// parenthesis opens at `paren`, unless a `:=` follows it.
// Cost: O(n), n = length of the literal.
pub(super) fn require_binding(literal: &str, paren: &str) -> Result<(), PError> {
    let (next, _) = ws(skip_balanced_parens(paren))?;
    if next.starts_with(":=") || next.starts_with("::=") {
        return Ok(());
    }
    let (class, message) = if next.starts_with('=') {
        ("X::Syntax::Variable::SignatureAssignment", ASSIGNED)
    } else {
        (
            "X::Syntax::Variable::SignatureWithoutInitializer",
            NOT_INITIALIZED,
        )
    };
    let exception = CompileError::make_exception(class, &[("message", ErrAttr::str_from(message))]);
    Err(PError::fatal_with_exception_at(
        message.to_string(),
        Box::new(exception),
        literal,
    ))
}
