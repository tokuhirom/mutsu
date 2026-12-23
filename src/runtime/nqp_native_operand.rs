//! The native `int` / `num` operand of `nqp::push_i` / `push_n`,
//! `unshift_i` / `unshift_n` and `bindpos_i` / `bindpos_n` (#21124).
//!
//! MoarVM unboxes the operand strictly: an `int` slot takes an `Int` (a
//! `Bool`, an enum value or an `is Int` subclass instance included), a `num`
//! slot a `Num`; anything else is refused. NQP coerces a native register of
//! another kind, and a literal, at the call site; the compilers emit that
//! coercion (`nqp_value_operand_native`), so a value reaching here is boxed.

use super::*;
use crate::value::ValueView;

/// The machine `int` an `int` slot stores for `val`.
// Cost: O(1); O(d) for a BigInt, d = its digits.
pub(crate) fn nqp_native_int_operand(val: &Value) -> Result<Value, RuntimeError> {
    native_int_operand(val, "int", "integer")
}

/// The machine integer an unsigned slot takes from `val`, not wrapped yet.
// Cost: as `nqp_native_int_operand`.
pub(crate) fn nqp_native_uint_operand(val: &Value) -> Result<Value, RuntimeError> {
    native_int_operand(val, "an unsigned int", "unsigned integer")
}

/// [`nqp_native_int_operand`], refusing a type object with `slot` and any other
/// value with `kind`.
// Cost: O(1); O(d) for a BigInt, d = its digits.
fn native_int_operand(val: &Value, slot: &str, kind: &str) -> Result<Value, RuntimeError> {
    if let Some(i) = val.as_int() {
        return Ok(Value::int(i));
    }
    if let Some(e) = crate::runtime::box_native::unbox_type_object_error(val, slot) {
        return Err(e);
    }
    match val.view() {
        ValueView::Bool(b) => Ok(Value::int(i64::from(b))),
        ValueView::BigInt(n) => match i64::try_from(&**n) {
            Ok(i) => Ok(Value::int(i)),
            Err(_) => Err(RuntimeError::new(format!(
                "Cannot unbox {} bit wide bigint into native integer. Did you mix int and Int or literals?",
                n.bits()
            ))),
        },
        ValueView::Enum {
            value: crate::value::EnumValue::Int(n),
            ..
        } => Ok(Value::int(*n)),
        _ => match crate::value::numeric_payload::numeric_subclass_payload(val) {
            Some(payload) if payload.as_int().is_some() => Ok(payload),
            _ => Err(RuntimeError::new(format!(
                "This type cannot unbox to a native {kind}: P6opaque, {}",
                crate::value::type_name::unbox_debug_name(val)
            ))),
        },
    }
}

/// The `num` a `num` slot stores for `val`.
// Cost: O(1).
pub(crate) fn nqp_native_num_operand(val: &Value) -> Result<Value, RuntimeError> {
    if let Some(n) = val.as_num() {
        return Ok(Value::num(n));
    }
    if let Some(e) = crate::runtime::box_native::unbox_type_object_error(val, "a num") {
        return Err(e);
    }
    match crate::value::numeric_payload::numeric_subclass_payload(val) {
        Some(payload) if payload.as_num().is_some() => Ok(payload),
        _ => Err(RuntimeError::new(format!(
            "This type cannot unbox to a native number: P6opaque, {}",
            crate::value::type_name::unbox_debug_name(val)
        ))),
    }
}
