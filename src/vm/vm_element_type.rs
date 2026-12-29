//! Which values the fast element stores write into a typed array (#23230).
//!
//! The general store checks a value against the element type, coerces or wraps
//! it, and raises the error. A value the element type takes unchanged -- an
//! `Int` in a `my Int @a`, an `Int` in range in a `my int8 @a`, a `Num` in a
//! `my num @a` -- needs none of that: storing it is a slot write, as in an
//! untyped array. Every other value is left to the general store.

use super::*;

/// What a plain slot write may put into an array.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum ElementType {
    /// An untyped array.
    Any,
    /// `Int`: any integer.
    Int,
    /// A native integer type: an integer within these bounds is stored as it
    /// is, any other wraps.
    NativeInt(i64, i64),
    /// `Num`, `num` or `num64` (`num32` rounds).
    Num,
    /// `Str` or `str`.
    Str,
}

impl ElementType {
    /// The builtin or native element type `name`; `None` for any other type,
    /// whose check can run user code or needs the class table.
    // Cost: O(t), t = the name's length.
    pub(super) fn named(name: &str) -> Option<Self> {
        Some(match name {
            "Int" => Self::Int,
            "Num" | "num" | "num64" => Self::Num,
            "Str" | "str" => Self::Str,
            _ => {
                let (low, high) = crate::native_types::native_int_bounds_i128(name)?;
                Self::NativeInt(
                    i64::try_from(low).ok()?,
                    i64::try_from(high).unwrap_or(i64::MAX),
                )
            }
        })
    }

    /// The element type an array node declares; `None` when the node carries
    /// type metadata a plain slot write does not honour.
    // Cost: O(t), t = the length of the type's name.
    pub(super) fn of(items: &crate::value::ArrayData) -> Option<Self> {
        if !items.has_type_meta() {
            return Some(Self::Any);
        }
        let name = items.value_type.as_deref()?;
        if items.key_type.is_some() || !declares_array_of(items.declared_type.as_deref(), name) {
            return None;
        }
        Self::named(name)
    }

    /// Whether storing `value` is a plain slot write.
    // Cost: O(1).
    #[inline]
    pub(super) fn takes(self, value: &Value) -> bool {
        match self {
            Self::Any => true,
            Self::Int => matches!(value.view(), ValueView::Int(_) | ValueView::BigInt(_)),
            Self::NativeInt(low, high) => {
                matches!(value.view(), ValueView::Int(n) if (low..=high).contains(&n))
            }
            Self::Num => matches!(value.view(), ValueView::Num(_)),
            Self::Str => matches!(value.view(), ValueView::Str(_)),
        }
    }
}

/// Whether a container's declared type says no more than its element type
/// `name` does: none, `Array[name]` or `array[name]`.
// Cost: O(t), t = the type's length.
pub(super) fn declares_array_of(declared: Option<&str>, name: &str) -> bool {
    declared.is_none_or(|declared| {
        declared
            .strip_prefix("Array[")
            .or_else(|| declared.strip_prefix("array["))
            .and_then(|rest| rest.strip_suffix(']'))
            == Some(name)
    })
}
