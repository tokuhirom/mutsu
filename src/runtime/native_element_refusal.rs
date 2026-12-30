//! What a native array (`my int @a`, `array[str]`) says about a value that is
//! none of its elements. A store of one element names its position; every other
//! one fails where the value is unboxed.

use super::nqp_ops_coerce::cannot_unbox_to;
use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};

/// Whether the declared type `ty` is that of a native element.
// Cost: O(|ty|).
fn is_native(ty: &str) -> bool {
    let (base, _) = crate::runtime::types::strip_type_smiley(ty);
    crate::runtime::native_types::is_native_array_element_type(base)
}

impl Interpreter {
    /// The error for `val`, which an array of the native type `ty` does not
    /// take. `index` is the position a store of one element writes. `None` when
    /// `ty` is no native type.
    // Cost: O(|ty|), plus that of `type_check_got_repr` with an `index`.
    pub(crate) fn native_element_refusal(
        &mut self,
        ty: &str,
        val: &Value,
        index: Option<usize>,
    ) -> Option<RuntimeError> {
        if !is_native(ty) {
            return None;
        }
        let Some(index) = index else {
            return Some(cannot_unbox_to(ty, val));
        };
        let family = crate::runtime::native_types::native_family_name(ty);
        let operation = format!("assignment to {family} array element #{index}");
        let message = format!(
            "Type check failed in {operation}; expected {ty} but got {} {}",
            crate::runtime::utils::got_type_name(val),
            self.type_check_got_repr(val)
        );
        let mut attrs = crate::value::ValueMap::default();
        attrs.insert("operation".to_string(), Value::str(operation));
        attrs.insert("got".to_string(), val.clone());
        attrs.insert("expected".to_string(), Value::package(Symbol::intern(ty)));
        attrs.insert("message".to_string(), Value::str(message));
        Some(RuntimeError::typed("X::TypeCheck", attrs))
    }

    /// The values that a slice assignment stores in an array of the type `ty`: a
    /// native one takes the `Int`, `Num` or `Str` of each, where a store of
    /// one element wants that very type. Any other array takes them as they are.
    // Cost: O(n) conversions, n = `values`; O(|ty|) for no native type.
    pub(crate) fn slice_values_as_native(
        &mut self,
        ty: &str,
        values: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        if !is_native(ty) {
            return Ok(values);
        }
        let method = match crate::runtime::native_types::native_family_name(ty) {
            "str" => "Str",
            "num" => "Num",
            _ => "Int",
        };
        values
            .into_iter()
            .map(|value| {
                if let Some(held) = self.types.native_value_in_object(ty, &value) {
                    return Ok(held);
                }
                if value.is_nil() || self.declared_type_accepts(ty, &value)? {
                    return Ok(value);
                }
                self.call_method_with_values(value, method, Vec::new())
            })
            .collect()
    }

    /// The arguments of `array[ty].new` as elements of the native type `ty`: an
    /// allomorph (`<3>`) gives its number or its string. Refuses a value that is no element.
    // Cost: O(n) type checks, n = `items`; O(1) when `ty` is no native type.
    pub(crate) fn native_array_items(
        &mut self,
        ty: &str,
        mut items: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        if !is_native(ty) {
            return Ok(items);
        }
        for given in &mut items {
            let item = &*given;
            // `Nil` is stored as the default of the container it comes in.
            let any = Value::package(crate::symbol::wk::any());
            let item = if item.is_nil() { &any } else { item };
            let what = match crate::runtime::native_types::native_family_name(ty) {
                "str" => "a str",
                "num" => "a num",
                _ => "an int",
            };
            if let Some(refusal) = super::box_native::unbox_type_object_error(item, what) {
                return Err(refusal);
            }
            if let Some(held) = self.types.native_value_in_object(ty, item) {
                *given = held;
                continue;
            }
            if !self.declared_type_accepts(ty, item)? {
                return Err(cannot_unbox_to(ty, item));
            }
            let unboxed = match item.view() {
                ValueView::Mixin(..) if what == "a str" => {
                    crate::runtime::nqp_ops_text::nqp_native_str_operand(item)?
                }
                ValueView::Mixin(inner, _) => Value::clone(inner),
                _ => continue,
            };
            *given = unboxed;
        }
        Ok(items)
    }

    /// Refuses the range `range` as the elements of an array of the native type
    /// `ty`: an integer one takes a finite range of `Int`s.
    // Cost: O(|ty|).
    pub(crate) fn check_native_array_range(ty: &str, range: &Value) -> Result<(), RuntimeError> {
        let family = crate::runtime::native_types::native_family_name(ty);
        if !is_native(ty) || matches!(family, "str" | "num") {
            return Ok(());
        }
        let of_ints = match range.view() {
            ValueView::Range(_, end)
            | ValueView::RangeExcl(_, end)
            | ValueView::RangeExclStart(_, end)
            | ValueView::RangeExclBoth(_, end) => end != i64::MAX,
            ValueView::GenericRange { start, end, .. } => {
                let is_int = |v: &Value| matches!(v.view(), ValueView::Int(_) | ValueView::BigInt(_));
                is_int(start) && is_int(end)
            }
            _ => true,
        };
        match of_ints {
            true => Ok(()),
            false => Err(RuntimeError::new(
                "Can only initialize an int array with an int Range",
            )),
        }
    }
}
