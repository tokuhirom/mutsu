//! What a "No such method" error says of a subset and of an enum: a subset
//! answers with its base's methods under its own name, an enum has the methods
//! of its values' type.

use super::*;
use crate::value::EnumValue;

impl Interpreter {
    /// The type of the values of the enum `type_name`; `None` for any other
    /// type.
    // Cost: O(1) hash probes.
    pub(super) fn enum_value_type(&self, type_name: &str) -> Option<String> {
        let registry = self.types.registry();
        let (_, value) = registry.enum_types.get(type_name)?.first()?;
        Some(match value {
            EnumValue::Int(_) => "Int".to_string(),
            EnumValue::Str(_) => "Str".to_string(),
            EnumValue::Generic(value) => {
                crate::runtime::utils::value_type_name(value).to_string()
            }
        })
    }

    /// The text of `target` when it is a value (or the type object) of the
    /// enum `type_name` over strings, which Rakudo words as a string.
    // Cost: O(1) hash probes, plus the text's length.
    pub(super) fn string_enum_text(&self, target: &Value, type_name: &str) -> Option<String> {
        if self.enum_value_type(type_name)? != "Str" {
            return None;
        }
        match target.view() {
            ValueView::Enum {
                value: EnumValue::Str(text),
                ..
            } => Some(text.clone()),
            ValueView::Package(_) => Some(String::new()),
            _ => None,
        }
    }

    /// Calls `method` on `base` for `subset`, the type object of a subset of
    /// it. An error about the invocant names the subset, not the base.
    // Cost: that of the call; a failed one adds a rebuilt message.
    pub(super) fn subset_base_method(
        &mut self,
        subset: &Value,
        base: &str,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let base_object = Value::package(Symbol::intern(base));
        let err = match self.call_method_with_values(base_object.clone(), method, args.clone()) {
            Ok(value) => return Ok(value),
            Err(err) => err,
        };
        let ValueView::Package(name) = subset.view() else {
            return Err(err);
        };
        let shown = crate::value::user_facing_type_name(name.as_str());
        let not_found = methods_signature_errors::make_method_not_found_error_quiet;
        let for_string = not_found(method, base, Some(""));
        let absent = not_found(method, base, None);
        // The tip, if any, follows the first sentence.
        if err.message.starts_with(for_string.message.as_ref()) {
            return Err(not_found(method, &shown, Some("")));
        }
        if err.message.starts_with(absent.message.as_ref()) {
            return Err(not_found(method, &shown, None));
        }
        let base_call = format!("Cannot resolve caller {method}({base}:U: ");
        if let Some(rest) = err.message.strip_prefix(base_call.as_str()) {
            let message = format!("Cannot resolve caller {method}({shown}:U: {rest}");
            return Err(methods_signature_errors::make_no_match_error_with_message(message));
        }
        if let Some(refusal) = self.type_object_refusal(&base_object, method, &args)
            && refusal.message == err.message
            && let Some(renamed) = self.type_object_refusal_as(&base_object, &shown, method, &args)
        {
            return Err(renamed);
        }
        Err(err)
    }
}
