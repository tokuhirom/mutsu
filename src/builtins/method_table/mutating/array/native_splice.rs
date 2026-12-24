//! What `splice` stores into a native array (`my int @a`): Rakudo unboxes each
//! value into the element's native, where an object array assigns it.

use super::*;
use crate::runtime::native_pos_ref::NativeRefKind;
use crate::runtime::nqp_ops_coerce::cannot_unbox;
use crate::value::{NativeNilStore, NativeNilStoreOp};

/// The array's element type, when that is a native one.
// Cost: O(1).
pub(super) fn native_element_type(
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
pub(super) fn native_splice_values(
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
        .map(|v| native_element(native, v))
        .collect()
}

/// `v` as an element of native type `native`: the plain number or string in it,
/// wrapped to the element's width, or Rakudo's refusal to unbox it.
// Cost: O(1); O(d) for a BigInt, d = its digits.
fn native_element(native: &str, v: Value) -> Result<Value, RuntimeError> {
    // An element something holds a reference to is a container.
    let v = v.deref_container();
    if crate::value::native_store_refuses(&v) {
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
