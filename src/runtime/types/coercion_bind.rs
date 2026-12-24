//! Binding a value to a parameter whose type is a coercion type (`Int()`,
//! `Int(Str)`), shared by signature binding and `for` loop parameters.

use super::*;
use crate::value::ValueView;

/// Why a coercion-typed parameter refused its value. Each caller decorates the
/// error its own way (a signature attaches the `Parameter` object).
pub(crate) enum CoercionBindError {
    /// The value matches neither the source type nor the target type.
    TypeCheck(RuntimeError),
    /// The coercion itself threw.
    Coerce(RuntimeError),
    /// The coercion ran, but its result is not the target type.
    Impossible(RuntimeError),
}

impl Interpreter {
    /// Coerce `value` for a parameter declared with the coercion type
    /// `constraint` (`target(source)`). A `T(S)` parameter accepts a value that
    /// is already a `T` as well as an `S`. A Failure produced by the coercion is
    /// passed through as is; it throws when sunk or used.
    // Cost: O(1) plus the coercion method the target type runs.
    pub(crate) fn bind_coercion_param_value(
        &mut self,
        display_name: &str,
        constraint: &str,
        target: &str,
        source: Option<&str>,
        value: Value,
    ) -> Result<Value, CoercionBindError> {
        if let Some(src) = source
            && !self.type_matches_value(src, &value)
            && !self.type_matches_value(target, &value)
        {
            return Err(CoercionBindError::TypeCheck(
                self.typecheck_binding_parameter_failure(display_name, constraint, &value),
            ));
        }
        let original = value.clone();
        let value = match self.try_coerce_value_for_constraint(constraint, value) {
            Ok(value) => value,
            // An exception the target's own `COERCE` threw is that exception,
            // not a failure to bind the parameter (#13077).
            Err(err) if self.is_user_coerce_exception(target, &err) => {
                return Err(CoercionBindError::Impossible(err));
            }
            Err(err) => return Err(CoercionBindError::Coerce(err)),
        };
        if !crate::value::failure_class::is_failure_value(&value)
            && !self.type_matches_value(target, &value)
        {
            return Err(CoercionBindError::Impossible(coerce_impossible_error(
                constraint, &original,
            )));
        }
        Ok(value)
    }

    /// Whether `err` is an exception thrown by a user `COERCE` method of
    /// `target`, as opposed to the coercion protocol's own failure.
    fn is_user_coerce_exception(&mut self, target: &str, err: &RuntimeError) -> bool {
        if err.control.is_some() {
            return false;
        }
        let Some(ex) = err.exception.as_deref() else {
            return false;
        };
        let ValueView::Instance { class_name, .. } = ex.view() else {
            return false;
        };
        let class_name = class_name.resolve();
        if class_name.starts_with("X::Coerce::") || class_name.starts_with("X::TypeCheck::Binding") {
            return false;
        }
        let target = self.coercion_target_storage(target);
        self.has_user_method_including_role(&target, "COERCE")
    }

    /// The registered name of the coercion target spelled `target`: that of a
    /// lexical class in scope, except for a core type's spelling. The compiler
    /// has replaced that one where a lexical class shadows it, and the env this
    /// runs against may be a caller's, whose `my class Bool` is not the `Bool`
    /// of `sub proclaim(Bool(Mu) $cond)` (#23595).
    // Cost: O(1) for a core type; otherwise one env lookup.
    pub(super) fn coercion_target_storage(&self, target: &str) -> String {
        if crate::builtin_types::catalog::builtin_type_info(target).is_some() {
            return target.to_string();
        }
        self.lexical_env_remap_name(target)
    }
}
