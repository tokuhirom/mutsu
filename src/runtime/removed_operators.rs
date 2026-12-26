//! The operators of 6.c that later language versions refuse.

use crate::value::RuntimeError;

/// The error a call of the infix `name` (its bare spelling) throws when 6.d
/// removed the operator, `None` for any other name. A 6.c unit does not get
/// here: its parser reads the operators as the subset relations they are.
// Cost: O(1).
pub(crate) fn removed_infix_error(name: &str) -> Option<RuntimeError> {
    let instead = match name {
        "(<+)" => "(<=)",
        "≼" => "⊆",
        "(>+)" => "(>=)",
        "≽" => "⊇",
        _ => return None,
    };
    Some(RuntimeError::new(format!(
        "{name} was removed in v6.d, please use {instead} operator instead\n  \
         or compile your code with 'use v6.c'"
    )))
}
