//! What a native array (`my int @a`, `array[str]`) says about a value that is
//! none of its elements. A store of one element names its position; every other
//! one fails where the value is unboxed.

use super::nqp_ops_coerce::cannot_unbox_to;
use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value};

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
        let operation = format!("assignment to {ty} array element #{index}");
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
                if value.is_nil() || self.declared_type_accepts(ty, &value)? {
                    return Ok(value);
                }
                self.call_method_with_values(value, method, Vec::new())
            })
            .collect()
    }

    /// Refuses the arguments of `array[ty].new` that are no elements of the
    /// native type `ty`.
    // Cost: O(n) type checks, n = `items`; O(1) when `ty` is no native type.
    pub(crate) fn check_native_array_items(
        &mut self,
        ty: &str,
        items: &[Value],
    ) -> Result<(), RuntimeError> {
        if !is_native(ty) {
            return Ok(());
        }
        for item in items {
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
            if !self.declared_type_accepts(ty, item)? {
                return Err(cannot_unbox_to(ty, item));
            }
        }
        Ok(())
    }
}
