//! The runtime values of native types: [`crate::native_types`] names the
//! types and their bounds, this module builds their values.

use num_bigint::BigInt as NumBigInt;

use crate::native_types::{is_native_int_type, native_family, wrap_native_int_i128};
use crate::value::{EnumValue, Value, ValueView};

/// An Int-valued enum value (Bool included: Bool `does Int`) unboxes to its
/// integer value when stored in or bound to a native integer slot -- matching
/// raku (`my int $x = 3 >= 2` -> 1, `sub f(int $x); f(True)` -> 1,
/// `enum E <A B C>; my int $y = C` -> 2). Any other value passes through
/// unchanged, so this is a safe prelude for every native-int store/bind path
/// (scalar assign, array element, parameter binding).
// Cost: O(1).
pub(crate) fn unbox_enum_to_native_int(val: Value) -> Value {
    match val.view() {
        ValueView::Bool(b) => Value::int(i64::from(b)),
        ValueView::Enum {
            value: EnumValue::Int(n),
            ..
        } => Value::int(*n),
        _ => val,
    }
}

/// The value an unwritten slot of a native container holds: `0` for the
/// integer families, `0e0` for `num`, `""` for `str` (`my int16 @a; @a[3] = 5`
/// leaves `0 0 0 5`). `None` for a boxed type, whose hole is its type object.
pub(crate) fn native_zero_value(name: &str) -> Option<Value> {
    Some(match native_family(name)? {
        "num" => Value::num(0.0),
        "str" => Value::str(String::new()),
        _ => Value::int(0),
    })
}

/// [`wrap_native_int_i128`] for an `Int` value, producing the wrapped `Value`
/// (an `Int` when the result fits an `i64`, which it always does for a signed
/// type; a `uint64` result above `i64::MAX` boxes). `None` for a name that is
/// not a native integer type.
pub(crate) fn wrap_native_int_value(type_name: &str, value: i64) -> Option<Value> {
    let wrapped = wrap_native_int_i128(type_name, value as i128)?;
    Some(match i64::try_from(wrapped) {
        Ok(n) => Value::int(n),
        Err(_) => Value::bigint(NumBigInt::from(wrapped)),
    })
}

/// The default ("zero") value for a native array element type.
/// Native integer types default to 0, native floats (num/num32/num64) to 0e0,
/// and native `str` to the empty string. Returns `None` for non-native types
/// (e.g. `Int`, `Str`), which keep their type-object default.
// Cost: O(1).
pub(crate) fn native_element_default(value_type: &str) -> Option<Value> {
    if is_native_int_type(value_type) {
        Some(Value::int(0))
    } else if matches!(value_type, "num" | "num32" | "num64") {
        Some(Value::num(0.0))
    } else if value_type == "str" {
        Some(Value::str_from(""))
    } else {
        None
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_native_int_value_wraps_to_its_type() {
        assert_eq!(
            wrap_native_int_value("uint8", 300).unwrap(),
            Value::int(44)
        );
        assert_eq!(
            wrap_native_int_value("int8", -129).unwrap(),
            Value::int(127)
        );
        assert_eq!(
            wrap_native_int_value("uint64", -1).unwrap(),
            Value::bigint(NumBigInt::from(u64::MAX))
        );
    }
}
