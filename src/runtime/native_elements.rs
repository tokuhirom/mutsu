//! What the methods that add elements store into a native array (`my int @a`):
//! Rakudo unboxes each value into the element's native, where an object array
//! assigns it.

use super::*;
use crate::runtime::native_pos_ref::NativeRefKind;
use crate::runtime::nqp_ops_coerce::cannot_unbox;
use crate::value::{NativeNilStore, NativeNilStoreOp};

/// The array's element type, when that is a native one.
// Cost: O(1).
pub(crate) fn native_element_type(
    interp: &mut Interpreter,
    name: Option<&str>,
    target: &Value,
) -> Option<String> {
    let constraint = match name {
        Some(n) if n.starts_with('@') => interp.element_constraint_for(n, target),
        _ => interp
            .types
            .container_type_metadata(target)
            .map(|info| info.value_type),
    }?;
    NativeNilStore::for_type(&constraint).map(|native| native.native_type)
}

/// The native values a splice stores into an array of element type `native`.
/// Rakudo pushes every argument into a native array of its own first, so each
/// list argument contributes its elements, and a value that boxes no such
/// native fails to unbox.
// Cost: O(r), r = replacement elements.
pub(crate) fn native_splice_values(
    interp: &mut Interpreter,
    native: &str,
    args: &[Value],
) -> Result<Vec<Value>, RuntimeError> {
    let mut values = Vec::new();
    for arg in args {
        match arg.view() {
            ValueView::Array(_, kind) if kind.is_itemized() => values.push(arg.clone()),
            ValueView::Nil | ValueView::Instance { .. } => values.push(arg.clone()),
            _ => values.extend(crate::runtime::flatten_splice_replacement_args(
                std::slice::from_ref(arg),
            )),
        }
    }
    values
        .into_iter()
        .map(|v| native_element(interp, native, v))
        .collect()
}

/// The native values `push`, `append`, `unshift` or `prepend` adds.
pub(crate) struct NativeGrowth {
    /// What the array takes. A `push` or `append` keeps the values before a
    /// refused one, as in Rakudo; the other two add none then.
    pub(crate) values: Vec<Value>,
    pub(crate) refused: Option<RuntimeError>,
}

impl Interpreter {
    /// `values`, given to the growing method `method` of an array of element
    /// type `native`, as its elements.
    // Cost: O(k), k = values; plus the `.raku` of a refused one.
    pub(crate) fn native_growth(
        &mut self,
        native: &str,
        method: &str,
        values: Vec<Value>,
    ) -> NativeGrowth {
        // One value goes to the candidate that checks its type; several are
        // unboxed one after the other.
        let single = match method {
            "push" => Some(NativeNilStoreOp::Push),
            "unshift" => Some(NativeNilStoreOp::Unshift),
            _ => None,
        }
        .filter(|_| values.len() == 1);
        // `@a.unshift: $list` adds the elements of the one list or buffer it is given;
        // `push` refuses it.
        let values = match values.as_slice() {
            [buffer] if method == "unshift" => {
                match crate::runtime::buf_elements::native_elements_array(buffer) {
                    Some(elements) => crate::runtime::value_to_list(&elements),
                    None if matches!(
                        buffer.deref_container().deitemize_element().view(),
                        ValueView::Array(..)
                    ) =>
                    {
                        crate::runtime::value_to_list(&buffer.deref_container().deitemize_element())
                    }
                    None => values,
                }
            }
            _ => values,
        };
        let mut taken = Vec::with_capacity(values.len());
        for value in values {
            // Only a refused value is looked at again: the common store pays
            // one check and one copy of a small value.
            let element = match single {
                // The one value is matched by its type, which no object has.
                Some(_) => plain_native_element(native, value.clone()),
                None => native_element(self, native, value.clone()),
            };
            match element {
                Ok(element) => taken.push(element),
                Err(refused) => {
                    if matches!(method, "unshift" | "prepend") {
                        taken.clear();
                    }
                    return NativeGrowth {
                        values: taken,
                        refused: Some(match single {
                            Some(op) => self.refused_single_element(native, op, value, refused),
                            None => refused,
                        }),
                    };
                }
            }
        }
        NativeGrowth {
            values: taken,
            refused: None,
        }
    }

    /// The error for the one value of a `push` or `unshift`: `unboxing` when
    /// the value has the right type and does not fit.
    // Cost: O(t), t = length of the value's `.raku`.
    fn refused_single_element(
        &mut self,
        native: &str,
        op: NativeNilStoreOp,
        value: Value,
        unboxing: RuntimeError,
    ) -> RuntimeError {
        let too_big = match value.view() {
            ValueView::Mixin(inner, _) => matches!(inner.view(), ValueView::BigInt(_)),
            _ => matches!(value.view(), ValueView::BigInt(_)),
        };
        if too_big && !native.starts_with("num") && native != "str" {
            return unboxing;
        }
        let store = NativeNilStore {
            native_type: native.to_string(),
            got: value,
        };
        if crate::value::native_store_refuses(&store.got) {
            return store.into_error(op);
        }
        let shown = format!(
            "{} {}",
            crate::runtime::utils::got_type_name(&store.got),
            self.type_check_got_repr(&store.got)
        );
        store.into_type_check(op, &shown)
    }
}

/// `items` as the elements of an array of the native type `native`; `None` when
/// it takes one of them only as an object.
// Cost: O(n), n = items.
pub(crate) fn as_native_elements(native: &str, items: &[Value]) -> Option<Vec<Value>> {
    items
        .iter()
        .map(|item| plain_native_element(native, item.clone()).ok())
        .collect()
}

/// `v` as an element of native type `native`: the plain number or string in it,
/// wrapped to the element's width, or Rakudo's refusal to unbox it.
// Cost: O(1); O(d) for a BigInt, d = its digits; for an object that of
// `TypeState::native_value_in_object`.
fn native_element(
    interp: &mut Interpreter,
    native: &str,
    v: Value,
) -> Result<Value, RuntimeError> {
    // An element something holds a reference to is a container.
    let v = v.deref_container();
    match interp.types.native_value_in_object(native, &v) {
        Some(held) => Interpreter::wrap_native_int_by_constraint(native, held),
        None => plain_native_element(native, v),
    }
}

/// [`native_element`] of a value that is no object with a native in it.
// Cost: O(1); O(d) for a BigInt, d = its digits.
pub(super) fn plain_native_element(native: &str, v: Value) -> Result<Value, RuntimeError> {
    let v = v.deref_container();
    let null_string = native == "str" && super::box_native::is_null_string("a str", &v);
    if !null_string && crate::value::native_store_refuses(&v) {
        return Err(NativeNilStore {
            native_type: native.to_string(),
            got: v,
        }
        .into_error(NativeNilStoreOp::Grow));
    }
    if native == "str" {
        return crate::runtime::nqp_ops_text::nqp_native_str_operand(&v);
    }
    // An allomorph (`<5>`) holds the native in its number.
    let v = match v.view() {
        ValueView::Mixin(inner, _) => Value::clone(inner),
        _ => v,
    };
    if native.starts_with("num") {
        if !matches!(v.view(), ValueView::Num(_)) {
            return Err(cannot_unbox("number", &v));
        }
    } else if let Some(refused) = NativeRefKind::Int.unbox_error(&v) {
        return Err(refused);
    }
    Interpreter::wrap_native_int_by_constraint(native, v)
}
