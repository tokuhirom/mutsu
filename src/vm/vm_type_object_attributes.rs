//! A type object has no attribute storage: neither `$!x` nor a generated
//! accessor answers for it, whether the attribute is a class's or that of a
//! role mixed into it (`Int but R`, #25505).

use super::*;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};

/// Marks the composition of roles mixed into an attribute's *container*
/// (`$attribute.container.VAR does R`), which is kept around the value the
/// container holds: a type object there is only the content, and the roles
/// answer as on any object.
pub(super) const CONTAINER_ROLES: &str = "__mutsu_container_roles";

/// Whether `value` is a type object with roles mixed in.
// Cost: O(m), m = mixin layers.
pub(crate) fn is_mixed_in_type_object(value: &Value) -> bool {
    match value.view() {
        ValueView::Mixin(inner, mixins) => {
            (matches!(inner.view(), ValueView::Package(_)) || is_mixed_in_type_object(inner))
                && !mixins.contains_key(CONTAINER_ROLES)
        }
        _ => false,
    }
}

/// How rakudo names the type object `value` where it refuses its attributes;
/// `None` for a value that is none.
// Cost: O(n), n = length of the name.
fn type_object_name(value: &Value) -> Option<String> {
    value.with_deref(|value| match value.view() {
        ValueView::Package(class) => {
            Some(crate::value::user_facing_type_name(class.as_str()).to_string())
        }
        _ if is_mixed_in_type_object(value) => Some(format!(
            "{} mixin",
            crate::value::types::what_type_name(value)
        )),
        _ => None,
    })
}

/// The refusal of a private attribute of the type object `value`; `None` for
/// a value that is none.
// Cost: as `type_object_name`.
pub(crate) fn attribute_refusal(value: &Value, is_bind: bool) -> Option<RuntimeError> {
    let name = type_object_name(value)?;
    Some(if is_bind {
        RuntimeError::new(format!(
            "Cannot bind attributes in a {name} type object. Did you forget a '.new'?",
        ))
    } else {
        RuntimeError::attributes_of_type_object(&name)
    })
}

/// The refusal of the generated accessor `method` on a type object a role
/// with that public attribute was mixed into.
// Cost: O(n), n = length of the type's name.
pub(crate) fn mixed_in_accessor_refusal(target: &Value, method: &str) -> RuntimeError {
    RuntimeError::parameter_invalid_concreteness(
        "Mu",
        &crate::value::types::what_type_name(target),
        method,
        "self",
        true,
        true,
    )
}

impl Interpreter {
    /// Refuse the attribute `sym` (`$!a`, `@!a`, `%!a`, `&!a`) of a `self` that
    /// is a type object: it has no attribute storage to read or change
    /// (#23519). A name without the `!` twigil is never refused.
    // Cost: O(1) for a name that is no attribute; one env probe otherwise.
    #[inline]
    pub(crate) fn refuse_type_object_attribute(&self, sym: Symbol) -> Result<(), RuntimeError> {
        if !crate::value::is_attr_twigil_sym(sym) {
            return Ok(());
        }
        self.refuse_private_attr_of_type_object(sym.as_str(), false)
    }

    /// [`Self::refuse_type_object_attribute`] by name; `is_bind` for the
    /// target of a `:=`.
    // Cost: one env probe.
    #[cold]
    #[inline(never)]
    pub(crate) fn refuse_private_attr_of_type_object(
        &self,
        name: &str,
        is_bind: bool,
    ) -> Result<(), RuntimeError> {
        if !name.trim_start_matches(['@', '%', '&']).starts_with('!') {
            return Ok(());
        }
        match self
            .get_env_self()
            .and_then(|self_val| attribute_refusal(&self_val, is_bind))
        {
            Some(refusal) => Err(refusal),
            None => Ok(()),
        }
    }
}
