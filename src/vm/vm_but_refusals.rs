//! What `but` and `does` refuse about `R(value)`, a role with the value of its
//! one public attribute.

use super::vm_mixin_does_ops::{does_type_object_error, mixin_not_composable_error};
use super::*;

/// The candidates of rakudo's `infix:<but>`.
const BUT_CANDIDATES: [&str; 6] = [
    "(Mu:D \\obj, Mu:U \\rolish)",
    "(Mu:D \\obj, Mu:U \\rolish, :$value! is raw)",
    "(Mu:U \\obj, Mu:U \\rolish)",
    "(Mu \\obj, Mu:D $val)",
    "(Mu:D \\obj, **@roles)",
    "(Mu:U \\obj, **@roles)",
];

/// Whether the left operand of a mixin operator is a type object.
// Cost: O(m), m = mixin layers.
pub(super) fn is_type_object_operand(left: &Value) -> bool {
    matches!(left.view(), ValueView::Package(_) | ValueView::Nil)
        || crate::vm::vm_type_object_attributes::is_mixed_in_type_object(left)
}

/// The value `R(v)` gives the role's attribute.
// Cost: O(1).
fn initializer_value(role: &Value) -> Option<Value> {
    let ValueView::Pair(_, boxed) = role.view() else {
        return None;
    };
    let ValueView::Array(args, ..) = boxed.view() else {
        return None;
    };
    let [value] = &args[..] else {
        return None;
    };
    Some(match value.view() {
        ValueView::Pair(_, value) => value.clone(),
        _ => value.clone(),
    })
}

/// `$type-object does role`, as [`does_type_object_error`] with the value of
/// `R(v)` named.
// Cost: O(n), n = the length of the message.
pub(super) fn does_type_object_role_error(type_name: &str, role: &Value) -> RuntimeError {
    let mut error = does_type_object_error("does", type_name);
    let Some(value) = initializer_value(role) else {
        return error;
    };
    let message = format!(
        "{}\nAdditional named parameters: {{:value({})}}.",
        error.message,
        crate::value::raku_repr::raku_value(&value)
    );
    error.message = message.clone().into();
    if let Some(exception) = &error.exception
        && let ValueView::Instance { attributes, .. } = exception.view()
    {
        attributes.insert("message", Value::str(message));
    }
    error
}

impl Interpreter {
    /// `value but R(v)`: `R()` is the coercion type `R(Any)`, which composes
    /// into nothing, and only an object takes the value of an attribute.
    /// `right` is the operand as written, an enum still an enum.
    // Cost: O(1) for an operand that is no `R(v)` or an object on the left.
    pub(super) fn refuse_but_initializer(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<(), RuntimeError> {
        let ValueView::Pair(name, boxed) = right.view() else {
            return Ok(());
        };
        let ValueView::Array(args, ..) = boxed.view() else {
            return Ok(());
        };
        if self.mixin_role_or_enum(Symbol::intern(name))?.is_none() {
            return Ok(());
        }
        let role = crate::value::user_facing_type_name(name);
        if args.is_empty() {
            let coercion = Value::package(Symbol::intern(&format!("{role}(Any)")));
            return Err(mixin_not_composable_error(left, &coercion));
        }
        let Some(value) = initializer_value(right) else {
            return Ok(());
        };
        if !is_type_object_operand(left) {
            return Ok(());
        }
        let name = "infix:<but>";
        Err(Self::multi_no_match_exception(
            name,
            format!(
                "Cannot resolve caller {name}({}:U, {role}:U, :value({})); none of these signatures matches:\n    {}",
                crate::value::types::what_type_name(left),
                crate::value::types::what_type_name(&value),
                BUT_CANDIDATES.join("\n    ")
            ),
        ))
    }
}
