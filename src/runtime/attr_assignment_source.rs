//! What an `@` or `%` attribute's container is assigned.
//!
//! An attribute's initializer, a constructor argument and an assignment through
//! an accessor all store into element containers of a declared type, so a `Nil`
//! among the assigned values becomes what such an element resets to: the
//! attribute's `is default` value, else the type object of its element type
//! (#23304). The sigil coercion (`coerce_attr_value_by_sigil`) sees neither, so
//! the `Nil`s are replaced before it runs.
use super::*;

impl Interpreter {
    /// `value` as the source of an assignment to the attribute `attr` of
    /// `class`: without a `Nil` element, and refused where no hash can be made
    /// of it (`has %.h = 5`). A `$` or `&` attribute's value is returned as is.
    // Cost: O(e), e = items of `value`; O(d) more to look the attribute's type
    // up when there is a `Nil`, d = classes in the MRO.
    pub(crate) fn attr_assignment_source(
        &mut self,
        class: &str,
        attr: &str,
        sigil: char,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        if !matches!(sigil, '@' | '%') {
            return Ok(value);
        }
        // An `is Type` container stores what it is given its own way.
        if sigil == '%'
            && is_one_odd_item(&value)
            && self.types.attribute_is_type_in_mro(class, attr).is_none()
        {
            return crate::runtime::utils::build_hash_from_items(vec![value]);
        }
        if !holds_nil(&value, sigil) {
            return Ok(value);
        }
        let reset = self.attr_element_reset_value(class, attr);
        nil_replaced(value, sigil, &reset)
    }

    /// What the attribute `attr` of `class` holds once its initializer gave
    /// `value`: [`Self::attr_assignment_source`], coerced to the sigil.
    // Cost: as `attr_assignment_source` plus the coercion, O(e).
    pub(crate) fn attr_initial_value(
        &mut self,
        class: &str,
        attr: &str,
        sigil: char,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let value = self.attr_assignment_source(class, attr, sigil, value)?;
        Ok(crate::runtime::methods_signature::coerce_attr_value_by_sigil(value, sigil))
    }

    /// Refuse `value`, which an initializer gave the `$` or `&` attribute
    /// `attr` declared with `constraint`, when its type does not match
    /// (#23325). A `Nil` resets the attribute; a native or coercing type
    /// converts the value where it is stored; smileys and `where` clauses are
    /// checked on the finished object.
    // Cost: O(1) expected for a nominal type; else that type's match.
    pub(crate) fn check_attr_initial_type(
        &mut self,
        attr: &str,
        sigil: char,
        constraint: Option<&str>,
        value: &Value,
    ) -> Result<(), RuntimeError> {
        let Some(constraint) = constraint.filter(|_| matches!(sigil, '$' | '&')) else {
            return Ok(());
        };
        let value = value.deref_container();
        if value.is_nil()
            || crate::runtime::methods_object::native_scalar_default(constraint).is_some()
            || crate::runtime::types::is_coercion_constraint(constraint)
            || self.declared_type_accepts(constraint, &value)?
            || self.is_container_subclass(constraint)
        {
            return Ok(());
        }
        Err(self.typecheck_assignment_failure(
            constraint,
            &value,
            Some(&super::methods_object_attr_constraints::scalar_attr_display(sigil, attr)),
        ))
    }

    /// What an element of the `@`/`%` attribute `attr` of `class` resets to.
    // Cost: O(d), d = classes in the MRO.
    fn attr_element_reset_value(&mut self, class: &str, attr: &str) -> Value {
        if let Some(default) = self.class_attribute_default_with_role_fallback(class, attr) {
            return default;
        }
        match self.get_attr_type_constraint(class, attr) {
            Some(constraint) => self.attr_element_type_object(&constraint),
            None => Value::package(crate::symbol::wk::any()),
        }
    }

    /// The type object an element declared `constraint` (`Int`, `Str{Int}`)
    /// starts as.
    // Cost: O(n), n = length of the constraint.
    fn attr_element_type_object(&self, constraint: &str) -> Value {
        let (value_type, _) = crate::runtime::types::split_object_hash_constraint(constraint);
        self.nominal_element_type_object(value_type)
    }

    /// [`Self::attr_assignment_source`] for an attribute of the class itself
    /// (`our @.list`, `my %.h`) declared with elements of type `constraint`.
    // Cost: O(e), e = items of `value`.
    pub(crate) fn class_attr_assignment_source(
        &self,
        constraint: Option<&str>,
        sigil: char,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        if sigil == '%' && is_one_odd_item(&value) {
            return crate::runtime::utils::build_hash_from_items(vec![value]);
        }
        if !matches!(sigil, '@' | '%') || !holds_nil(&value, sigil) {
            return Ok(value);
        }
        let reset = match constraint {
            Some(constraint) => self.attr_element_type_object(constraint),
            None => Value::package(crate::symbol::wk::any()),
        };
        nil_replaced(value, sigil, &reset)
    }
}

/// Whether [`Interpreter::attr_assignment_source`] changes or refuses `value`.
// Cost: O(e), e = items of `value`.
pub(super) fn needs_attr_type(value: &Value, sigil: char) -> bool {
    (sigil == '%' && is_one_odd_item(value)) || holds_nil(value, sigil)
}

/// Whether `value` is a single item that makes no hash.
// Cost: O(1).
fn is_one_odd_item(value: &Value) -> bool {
    let bare = value.deref_container();
    matches!(
        bare.view(),
        ValueView::Nil
            | ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..)
    )
}

/// Whether assigning `value` to a container of `sigil` stores a `Nil`.
// Cost: O(e), e = items of `value`.
fn holds_nil(value: &Value, sigil: char) -> bool {
    if sigil == '%' {
        return crate::vm::hash_initializer_has_nil(value);
    }
    let nil = |item: &Value| item.deref_container().is_nil();
    match value.view() {
        ValueView::Array(items, kind) => !kind.is_itemized() && items.iter().any(nil),
        ValueView::Seq(items) => !items.has_deferred_source() && items.iter().any(nil),
        ValueView::Slip(items) => items.iter().any(nil),
        _ => value.is_nil(),
    }
}

/// `value`, which [`holds_nil`], with `reset` in place of each `Nil` it
/// assigns: the hash itself for `%`, a list for `@`.
// Cost: O(e), e = items of `value`.
fn nil_replaced(value: Value, sigil: char, reset: &Value) -> Result<Value, RuntimeError> {
    let items: Vec<Value> = match value.view() {
        ValueView::Array(items, _) => items.iter().cloned().collect(),
        ValueView::Seq(items) => items.iter().cloned().collect(),
        ValueView::Slip(items) => items.iter().cloned().collect(),
        _ => vec![value.clone()],
    };
    if sigil == '%' {
        return crate::runtime::utils::build_hash_from_items_or(items, Some(reset));
    }
    Ok(Value::array(
        items
            .into_iter()
            .map(|item| {
                if item.deref_container().is_nil() {
                    reset.clone()
                } else {
                    item
                }
            })
            .collect(),
    ))
}
