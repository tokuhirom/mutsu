//! The arguments of `Buf`'s `write-*` methods, bound as Rakudo's signatures
//! bind them: `int $offset`, a native `$value` up to 32 bits and for the
//! `num`s, an `Int:D` or a `UInt:D` for the wider integers (#24485).

use crate::builtins::method_table::scalars::blob_read::native_int;
use crate::value::numeric_payload::numeric_subclass_payload;
use crate::value::{RuntimeError, Value, ValueView};

/// The `Int` that `value` is, without the text of an allomorph, the name of an
/// enum value or the class of a subclass's object; `None` for any other value.
// Cost: O(1).
fn int_of(value: &Value) -> Option<Value> {
    match value.view() {
        ValueView::Int(_) | ValueView::BigInt(_) => Some(value.clone()),
        ValueView::Bool(truth) => Some(Value::int(i64::from(truth))),
        ValueView::Enum { value, .. } => {
            let value = value.to_value();
            matches!(value.view(), ValueView::Int(_) | ValueView::BigInt(_)).then_some(value)
        }
        ValueView::Mixin(inner, _) => int_of(inner.as_ref()),
        ValueView::Instance { .. } => int_of(&numeric_subclass_payload(value)?),
        _ => None,
    }
}

/// Whether `value` is a type object, `Nil` included.
// Cost: O(1).
fn is_type_object(value: &Value) -> bool {
    matches!(value.view(), ValueView::Package(_) | ValueView::Nil)
}

/// `value` bound to the native integer parameter of `write-int8` to
/// `write-uint32`, which keeps the low bits.
// Cost: O(1).
fn native_integer(value: &Value, signed: bool) -> Result<Value, RuntimeError> {
    let number = int_of(value);
    if let Some(number) = &number {
        if let ValueView::BigInt(big) = number.view() {
            let fits = if signed { 63 } else { 64 };
            if big.bits() > fits {
                return Err(RuntimeError::cannot_unbox_bigint(big.bits()));
            }
        }
        return Ok(number.clone());
    }
    if signed {
        return native_int(value).map(Value::int);
    }
    let name = crate::value::types::what_type_name(value);
    Err(RuntimeError::new(if is_type_object(value) {
        format!("Cannot unbox a type object ({name}) to an unsigned int.")
    } else {
        format!("This type cannot unbox to a native unsigned integer: P6opaque, {name}")
    }))
}

/// `value` bound to the parameter `name` of `method`, an `Int:D` or, when not
/// `signed`, a `UInt:D`.
// Cost: O(1); for an error the length of the value's `.raku`.
pub(super) fn whole_number(
    method: &str,
    name: &str,
    value: &Value,
    signed: bool,
) -> Result<Value, RuntimeError> {
    let expected = if signed { "Int" } else { "UInt" };
    let got = crate::value::types::what_type_name(value);
    let number = int_of(value);
    let negative = number.as_ref().is_some_and(|number| match number.view() {
        ValueView::Int(n) => n < 0,
        ValueView::BigInt(n) => n.sign() == num_bigint::Sign::Minus,
        _ => false,
    });
    match number {
        Some(number) if signed || !negative => return Ok(number),
        None if matches!(value.view(), ValueView::Package(_)) => {
            return Err(RuntimeError::parameter_invalid_concreteness(
                expected, &got, method, name, true, false,
            ));
        }
        _ => {}
    }
    let check = if negative { "Constraint type" } else { "Type" };
    let message = format!(
        "{check} check failed in binding to parameter '{name}'; expected {expected} but got {got} ({})",
        crate::value::raku_repr::raku_value(value),
    );
    Err(RuntimeError::typecheck_binding_parameter(
        name,
        expected,
        &got,
        Some(message),
    ))
}

/// `value` bound to `$value` of the integer write `method` of `size` bytes.
// Cost: as [`whole_number`].
pub(super) fn integer_value(
    method: &str,
    value: &Value,
    size: usize,
    signed: bool,
) -> Result<Value, RuntimeError> {
    if size <= 4 {
        return native_integer(value, signed);
    }
    let number = whole_number(method, "$value", value, signed)?;
    if size == 8 {
        return native_integer(&number, signed);
    }
    Ok(number)
}

/// `value` bound to the `num` parameter of `write-num32` and `write-num64`.
// Cost: O(1).
pub(super) fn native_num(value: &Value) -> Result<Value, RuntimeError> {
    match value.view() {
        ValueView::Num(_) => return Ok(value.clone()),
        ValueView::Mixin(inner, _) if matches!(inner.as_ref().view(), ValueView::Num(_)) => {
            return Ok(inner.as_ref().clone());
        }
        ValueView::Instance { .. } => {
            if let Some(number) = numeric_subclass_payload(value)
                && matches!(number.view(), ValueView::Num(_))
            {
                return Ok(number);
            }
        }
        _ => {}
    }
    let name = crate::value::types::what_type_name(value);
    Err(RuntimeError::new(if is_type_object(value) {
        format!("Cannot unbox a type object ({name}) to a num.")
    } else {
        format!("This type cannot unbox to a native number: P6opaque, {name}")
    }))
}
