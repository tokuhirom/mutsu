//! `sub f($x)`, `method m;`: a routine whose block is missing (#24620).

use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
use crate::parser::parse_result::{MISSING_BLOCK, PError};

/// Refuses a routine whose `{` is not where `rest`, the text after its header
/// and the white space, starts.
// Cost: O(1).
pub(in crate::parser) fn require_routine_block(rest: &str) -> Result<(), PError> {
    if rest.starts_with('{') {
        return Ok(());
    }
    Err(PError::fatal_at(MISSING_BLOCK.to_string(), rest))
}

/// Whether `name`, read after a `multi`, `proto` or `only` without a signature,
/// is the declarator of another routine that `rest` names: `multi token t`, or a
/// slang's `proto shout loud`.
// Cost: O(1).
pub(in crate::parser) fn is_declarator_of(name: &str, rest: &str) -> bool {
    matches!(name, "method" | "submethod" | "token" | "rule" | "regex")
        || rest.starts_with(|c: char| c.is_alphabetic() || c == '_')
}

/// rakudo's error for a `sub` that a `;` ends; `rest` follows the `;`.
// Cost: O(1).
pub(in crate::parser) fn unit_scoped_sub(rest: &str) -> PError {
    const MESSAGE: &str = "A unit-scoped sub definition is not allowed except on a MAIN sub;\n\
         Please use the block form. If you did not mean to declare a unit-scoped sub,\n\
         perhaps you accidentally placed a semicolon after routine's definition?";
    let mut attrs = ErrAttrs::new();
    attrs.insert("message", ErrAttr::str_from(MESSAGE));
    attrs.insert("what", ErrAttr::str_from("sub"));
    let class = crate::symbol::Symbol::intern("X::UnitScope::Invalid");
    let exception = CompileError::make_instance(class, attrs);
    PError::fatal_with_exception_at(
        format!("X::UnitScope::Invalid: {MESSAGE}"),
        Box::new(exception),
        rest,
    )
}
