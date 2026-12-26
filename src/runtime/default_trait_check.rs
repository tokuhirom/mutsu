//! The type check of a variable's `is default(...)` value (#24095).

use super::*;
use crate::value::RuntimeErrorCode;

impl Interpreter {
    /// `__mutsu_check_default_type(value, constraint, sigil, type)`: `value`,
    /// or `X::Parameter::Default::TypeCheck` when a variable declared with
    /// `constraint` cannot hold it. The call is written by
    /// `ast::default_trait::checked_argument`.
    // Cost: O(1) type matches; a subset runs its `where` clauses.
    pub(super) fn builtin_check_default_type(
        &mut self,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let Ok([value, constraint, sigil, declared]) = <[Value; 4]>::try_from(args) else {
            return Ok(Value::NIL);
        };
        // A name that is no type here (a constant, an undeclared one) is
        // reported by the declaration itself.
        let ValueView::Package(own) = declared.view() else {
            return Ok(value);
        };
        let own = own.resolve();
        let constraint = constraint.to_string_value();
        let smiley = [":D", ":U", ":_"]
            .into_iter()
            .find(|smiley| constraint.split('{').next().is_some_and(|c| c.ends_with(smiley)))
            .unwrap_or("");
        let checked = value.clone().deref_container();
        let fits = if checked.is_nil() {
            // Only a type `Nil` is a kind of takes it, and a subset of one
            // that says so (`subset IntOrNil of Any where Int | Nil`).
            let holds_nil =
                |name: &str| crate::builtin_types::ancestry::builtin_type_is_a("Nil", name);
            holds_nil(&own)
                || (self.types.is_subset_type_name(&own)
                    && holds_nil(&self.types.resolve_subset_base_type(&own))
                    && self.smart_match_values(&checked, &declared))
        } else {
            self.type_matches_value(&format!("{own}{smiley}"), &checked)
        };
        if fits {
            return Ok(value);
        }
        // A lexical type's name in the message is the one the program wrote.
        let own = own.split_once('\0').map_or(own.as_str(), |(name, _)| name);
        let expected = match sigil.to_string_value().as_str() {
            "@" => format!("Array[{own}{smiley}]"),
            "%" => match constraint.split_once('{') {
                Some((_, key)) => {
                    format!("Hash[{own}{smiley},{}]", key.trim_end_matches('}'))
                }
                None => format!("Hash[{own}{smiley}]"),
            },
            _ => own.to_string(),
        };
        Err(self.default_type_refusal(checked, &expected, "variable")?)
    }

    /// Whether `error` is the refusal of
    /// [`Self::builtin_check_default_type`], a compile error already.
    // Cost: O(1).
    pub(crate) fn is_default_type_refusal(error: &RuntimeError) -> bool {
        error.code() == Some(RuntimeErrorCode::ParseGeneric)
            && error.exception.as_deref().is_some_and(|exception| {
                matches!(exception.view(), ValueView::Instance { class_name, .. }
                    if class_name == crate::sym!("X::Parameter::Default::TypeCheck"))
            })
    }
}
