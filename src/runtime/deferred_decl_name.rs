//! A declaration name whose colon-pair value the parser could not know
//! (`token d:sym(NAWS)` where `NAWS` is an enum value computed in a module,
//! #20670) is named when the declaration registers: the parser leaves the
//! term in the name behind [`crate::parser::DEFERRED_NAME_MARK`], and the
//! term's value in the declaring scope gives the text, as rakudo's
//! compile-time evaluation of the colon pair does.

use super::*;
use crate::value::ValueView;

impl Interpreter {
    /// `name` with its deferred colon-pair values named, or `None` when it
    /// defers none. A term the declaring scope does not know is
    /// X::Undeclared, as rakudo reports it at compile time.
    // Cost: O(len) plus one enum, term and lexical lookup per deferred value.
    pub(crate) fn resolve_deferred_decl_name(
        &self,
        name: &str,
    ) -> Result<Option<String>, RuntimeError> {
        crate::parser::resolve_deferred_name(name, |term| {
            self.enum_bare_value(term)
                .or_else(|| self.term_binding(term))
                .or_else(|| self.env.get(term).cloned())
                .filter(|value| !value.is_nil())
                .map(|value| colonpair_value_text(&value))
        })
        .map_err(|term| {
            RuntimeError::new(format!(
                "X::Undeclared: Undeclared name:\n    {term} used in the name of {}",
                name.replace(crate::parser::DEFERRED_NAME_MARK, "")
            ))
        })
    }
}

/// The text a colon-pair value names: its `Str` (a `Str` enum value's
/// string, any other enum value's key).
// Cost: O(len) of the text.
fn colonpair_value_text(value: &Value) -> String {
    match value.view() {
        ValueView::Enum { key, value, .. } => match value {
            crate::value::EnumValue::Str(s) => s.clone(),
            _ => key.to_string(),
        },
        _ => value.to_string_value(),
    }
}
