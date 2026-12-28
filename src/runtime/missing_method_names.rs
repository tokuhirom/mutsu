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

    /// Whether an error about a missing method of `type_name` comes without a
    /// tip: Rakudo has none for a `module`, a `package` or a type that is `my`
    /// or has no name.
    // Cost: O(1) hash probes; a qualified name may scan its lexical keys.
    pub(super) fn has_no_method_tip(&self, type_name: &str) -> bool {
        self.is_plain_package(type_name)
            || self.types.is_my_scoped_type_name(type_name)
            || self.types.is_my_scoped_package_item(type_name)
            || crate::value::is_internal_anon_type_name(type_name)
    }

    /// `err`, of a call of `method` that an instance of `class` handed to the
    /// list behind it: a missing method is one of `class`.
    // Cost: O(1) unless the method is missing; then as
    // `user_method_names_for_suggestions`, plus the message.
    pub(crate) fn name_list_subclass(
        &mut self,
        err: RuntimeError,
        class: &str,
        method: &str,
    ) -> RuntimeError {
        if !methods_call_dispatch::is_method_not_found_for(&err, method) {
            return err;
        }
        if self.has_no_method_tip(class) {
            return methods_signature_errors::make_method_not_found_error_quiet(method, class, None);
        }
        let mut names = self.user_method_names_for_suggestions(class);
        for name in did_you_mean::candidate_names("Array").iter() {
            if !names.iter().any(|known| known == name) {
                names.push(name.to_string());
            }
        }
        methods_signature_errors::make_method_not_found_error_with(method, class, false, None, &names)
    }

    /// `T.^type_check(U)`: whether a `T` is a `U`, as the `1` or `0` of the
    /// metaobject; a subset answers with a `Bool`. No type is a value, nor a
    /// subset of another type.
    // Cost: that of `U.ACCEPTS(T)`.
    pub(crate) fn mop_type_check(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let [target, other] = args else {
            return Ok(Value::NIL);
        };
        let type_of = |interp: &mut Self, value: &Value| match value.view() {
            ValueView::Package(_) => Ok(value.clone()),
            _ => interp.call_method_with_values(value.clone(), "WHAT", Vec::new()),
        };
        let target = type_of(self, target)?;
        let subset_name = |interp: &Self, value: &Value| match value.view() {
            ValueView::Package(name) => interp
                .types
                .registry()
                .subsets
                .contains_key(name.as_str())
                .then_some(name),
            _ => None,
        };
        let own = subset_name(self, &target);
        let foreign = subset_name(self, other);
        let is_type = matches!(
            other.view(),
            ValueView::Package(_) | ValueView::ParametricRole { .. }
        );
        let checks = is_type
            && (foreign.is_none() || foreign == own)
            && self
                .call_method_with_values(other.clone(), "ACCEPTS", vec![target])?
                .truthy();
        Ok(if own.is_some() {
            Value::truth(checks)
        } else {
            Value::int(i64::from(checks))
        })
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
        if let ValueView::Package(name) = subset.view()
            && let Some(answer) = self.stringified_subset(name.as_str(), method, &args)
        {
            return answer;
        }
        let base_object = Value::package(Symbol::intern(base));
        let err = match self.call_method_with_values(base_object.clone(), method, args.clone()) {
            Ok(value) => return Ok(value),
            Err(err) => err,
        };
        let ValueView::Package(name) = subset.view() else {
            return Err(err);
        };
        let shown = crate::value::user_facing_type_name(name.as_str());
        // Of a subset of a subset, the inner one was named first.
        let uninitialized = RuntimeError::numeric_uninitialized;
        if err.message == uninitialized(base).message {
            return Err(uninitialized(&shown));
        }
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
