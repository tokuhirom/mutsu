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
            && !self.matches_coercion_target(target, &value)
        {
            return Err(CoercionBindError::TypeCheck(
                self.typecheck_binding_parameter_failure(display_name, constraint, &value),
            ));
        }
        // `Int()` is `Int(Any)`: what is no `Any` (`Mu`) is not taken.
        if source.is_none()
            && matches!(
                value.descalarize().view(),
                ValueView::Package(_) | ValueView::Instance { .. }
            )
            && !self.type_matches_value("Any", &value)
            && !self.matches_coercion_target(target, &value)
        {
            return Err(CoercionBindError::TypeCheck(
                self.typecheck_binding_parameter_failure(
                    display_name,
                    &format!("{target}(Any)"),
                    &value,
                ),
            ));
        }
        // `Failure.Int` throws, whatever the target is, but `Failure.Bool`.
        if crate::type_smiley::strip_type_smiley(target) != "Bool"
            && let Some(error) = self.failure_to_runtime_error_if_unhandled(value.descalarize())
            && !self.matches_coercion_target(target, &value)
        {
            return Err(CoercionBindError::Impossible(error));
        }
        // A variable that a closure captured arrives in its container: what is
        // converted is the value it holds. One of the target type keeps its
        // container, which an `is rw` parameter binds.
        let value = match value.is_container_ref() && !self.matches_coercion_target(target, &value)
        {
            true => value.deref_container(),
            false => value,
        };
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
            && !self.matches_coercion_target(target, &value)
        {
            return Err(CoercionBindError::Impossible(coerce_impossible_error(
                constraint, &original,
            )));
        }
        Ok(value)
    }

    /// Whether the coercion target `target` names a registered or core type as
    /// it is written. The parser spells a target that names a `my` class by its
    /// storage name, so a lexical type of the same name in the running env is
    /// the caller's, and not what the routine wrote (#23595).
    // Cost: O(1) hashed probes.
    pub(in crate::runtime) fn coercion_target_is_settled(&self, target: &str) -> bool {
        crate::runtime::utils::is_known_type_constraint(target)
            || (self.has_type_direct(target) && self.site_type_storage(target).is_none())
    }

    /// The storage name the running scope binds `target` to when that is the
    /// name of one declaration site of a `my enum` or `my subset` whose spelling
    /// another declaration holds. The parser keeps the spelling of such a type,
    /// where it writes the storage name of a `my class`.
    // Cost: O(|target|) plus hashed probes.
    fn site_type_storage(&self, target: &str) -> Option<String> {
        let bound = self.type_name_binding(target)?;
        let ValueView::Package(ty) = bound.view() else {
            return None;
        };
        let storage = ty.as_str();
        let is_site = storage
            .strip_prefix(target)
            .is_some_and(|rest| rest.starts_with('\u{0}'));
        (is_site
            && (self.types.is_subset_type_name(storage)
                || self.types.registry().enum_types.contains_key(storage)))
        .then(|| storage.to_string())
    }

    /// The name the coercion target `target` is registered under: itself when
    /// it is settled, else what the running env binds it to.
    // Cost: O(|target|) plus hashed probes.
    pub(in crate::runtime) fn coercion_target_storage(&self, target: &str) -> String {
        if self.coercion_target_is_settled(target) {
            target.to_string()
        } else {
            self.lexical_env_remap_name(target)
        }
    }

    /// [`Self::type_matches_value`] for the coercion target `target`, which no
    /// type of the caller hides.
    // Cost: hashed probes, plus the type match.
    pub(in crate::runtime) fn matches_coercion_target(
        &mut self,
        target: &str,
        value: &Value,
    ) -> bool {
        let hidden = !crate::runtime::utils::is_known_type_constraint(target)
            && self.has_type_direct(target)
            && self.site_type_storage(target).is_none()
            && self.type_name_binding(target).is_some_and(
                |bound| matches!(bound.view(), ValueView::Package(ty) if ty.as_str() != target),
            );
        if hidden {
            self.type_matches_value(&format!("CORE::{target}"), value)
        } else {
            self.type_matches_value(target, value)
        }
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
}
