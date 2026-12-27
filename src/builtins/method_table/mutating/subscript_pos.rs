//! `ASSIGN-POS` and `DELETE-POS` on an `Array` (ADR-11276 slice 4, §9.37).
//!
//! The positional half of the subscript protocol's mutators, with the keyed
//! half in [`super::subscript`]. One handler answers a named `@a`, a scalar
//! holding an array, a by-value receiver, the backing storage of an `is Array`
//! instance and an array inside a `Mixin` (the last two reach the row through a
//! detached place). The write goes **in place** through the array's shared
//! `Gc` node, so every holder sees it.
//!
//! A one-index call is the row; the multi-dimension forms (`@a.ASSIGN-POS(1, 2,
//! $v)`, `@a.DELETE-POS(1, 2)`) walk nested arrays and stay with the cascade,
//! which also keeps `BIND-POS`: binding a scalar *variable* needs the caller's
//! argument sources, which a row does not receive.
//!
//! `List` declares `ASSIGN-POS` too (not `DELETE-POS`); an `Array` receiver reaches
//! its own row first, so one handler serves both owners.

use crate::builtins::method_table::{Handler, MethodRow, Named, ReceiverPlace, RowFlags};
use crate::runtime::Interpreter;
use crate::runtime::methods::make_not_enough_dimensions_error;
use crate::value::{RuntimeError, Value, ValueView};

macro_rules! row {
    ($owner:literal, $name:literal, $arity:literal, $handler:ident) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: $arity,
            handler: Handler::Mut($handler),
            flags: RowFlags::NONE,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    row!("Array", "ASSIGN-POS", 2, assign_pos),
    row!("Array", "DELETE-POS", 1, delete_pos),
    row!("List", "ASSIGN-POS", 2, assign_pos),
];

/// `Array.ASSIGN-POS($index, $value)`: store `$value` at `$index`, growing the
/// array (the gap stays a hole). Answers what it stored.
// Cost: O(1) amortized, in place (the element type check reads the container's
// `value_type`; only a failing check scans the env, for the variable name its
// message reports).
pub(super) fn assign_pos(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let target = place.value().deref_container().descalarize().clone();
    let ValueView::Array(items, kind) = target.view() else {
        return None;
    };
    let idx = match interp.object_subscript(args[0].clone()) {
        Ok(idx) => idx,
        Err(e) => return Some(Err(e)),
    };
    let (idx, mut value) = (&idx, std::borrow::Cow::Borrowed(&args[1]));
    let shape = crate::runtime::utils::shaped_array_shape(&target);
    // A shaped array needs one index per dimension.
    if let Some(shape) = &shape
        && shape.len() > 1
    {
        return Some(Err(make_not_enough_dimensions_error(
            "assign to",
            1,
            shape.len(),
        )));
    }
    let Some(index) = crate::builtins::method_table::positional::assigned_position(idx) else {
        if let ValueView::Int(negative) = idx.view() {
            return Some(Ok(RuntimeError::out_of_range_failure(
                "Index",
                Value::int(negative),
                "0..^Inf",
            )));
        }
        // Only a subscript calls `*-1` with the number of elements.
        if matches!(idx.view(), ValueView::Sub(_)) {
            return Some(Err(
                crate::runtime::methods_signature_errors::builtin_method_no_match(idx, "Int", &[]),
            ));
        }
        return Some(Err(RuntimeError::new(format!(
            "Index out of range. Is: {}, should be in 0..^Inf",
            idx.to_string_value()
        ))));
    };
    // An element that a variable is bound to (`my $r := @a[0]`) IS that
    // variable's container: the store goes into it, and its own `is default`
    // and `of` decide the value.
    let bound = match items.get(index).map(Value::view) {
        Some(ValueView::ContainerRef(cell))
            if !cell.is_readonly()
                && !matches!(
                    items
                        .get(index)
                        .map(Value::deref_container)
                        .as_ref()
                        .map(Value::view),
                    Some(ValueView::Proxy { .. })
                ) =>
        {
            Some(cell.clone())
        }
        _ => None,
    };
    if let Some(cell) = &bound
        && (crate::value::lookup_cell_constraint(cell).is_some() || cell.default_value().is_some())
    {
        let stored = match interp.element_store_through_cell(cell, value.into_owned()) {
            Ok(value) => Interpreter::itemize_value_for_element_store(value),
            Err(error) => return Some(Err(error)),
        };
        cell.store(stored.clone());
        place.reseat(interp);
        return Some(Ok(stored));
    }
    if !value.is_nil()
        && let Some(constraint) = items.value_type.as_deref()
    {
        match interp.declared_type_accepts(constraint, &value) {
            Ok(true) if interp.types.coercion_of(constraint).is_none() => {}
            Ok(true) => match interp.coerced_element(constraint, value.into_owned()) {
                Ok(coerced) => value = std::borrow::Cow::Owned(coerced),
                Err(e) => return Some(Err(e)),
            },
            Ok(false) => {
                let at = shape.is_none().then_some(index);
                if let Some(refusal) = interp.native_element_refusal(constraint, &value, at) {
                    return Some(Err(refusal));
                }
                let var_name = interp.array_binding_name(&items);
                return Some(Err(
                    interp.type_check_element_failure(&var_name, constraint, &value)
                ));
            }
            Err(e) => return Some(Err(e)),
        }
        match Interpreter::wrap_native_int_by_constraint(constraint, value.into_owned()) {
            Ok(stored) => value = std::borrow::Cow::Owned(stored),
            Err(e) => return Some(Err(e)),
        }
    }
    if let Some(shape) = &shape
        && !shape.is_empty()
        && index >= shape[0]
    {
        return Some(Err(RuntimeError::new(format!(
            "Index {} for dimension 1 out of range (must be 0..{})",
            index,
            shape[0] - 1
        ))));
    }
    // An element that IS a `Proxy` (`BIND-POS`-bound) mediates its own store,
    // as `@a[0] = $v` does: fire its `STORE` instead of replacing the slot.
    // (A `:=` of a variable holding the Proxy wraps it in alias cells.)
    if let Some(existing) = items.get(index).map(|v| v.deref_container())
        && matches!(existing.view(), ValueView::Proxy { storer, .. } if !storer.is_nil())
    {
        return Some(interp.assign_proxy_lvalue(existing, value.as_ref().clone()));
    }
    match items.get(index).map(Value::view) {
        Some(ValueView::Scalar(_)) => return Some(Err(RuntimeError::assignment_ro(None))),
        // An element `BIND-POS`-bound to a bare value (#10924).
        Some(ValueView::ContainerRef(cell)) if cell.is_readonly() => {
            return Some(Err(RuntimeError::immutable_value()));
        }
        _ => {}
    }
    if let Some(cell) = &bound
        && !value.is_nil()
    {
        let stored = Interpreter::itemize_value_for_element_store(value.into_owned());
        cell.store(stored.clone());
        place.reseat(interp);
        return Some(Ok(stored));
    }
    // A `List` holds its elements bare: only one that is a variable's own
    // container, stored above, takes a value.
    if crate::value::type_name::value_type_name(&target) == "List" {
        return Some(Err(RuntimeError::assignment_ro_value(
            target.descalarize().clone(),
        )));
    }
    // In place through the shared node, with the same store the `[]=` opcode
    // uses: every holder of the array sees the write (container identity), and
    // a grown gap stays a hole.
    // SAFETY: audited aliased in-place container write (see value::aliased_mut);
    // no borrow into the node is live.
    let data = unsafe { crate::value::gc_contents_mut(&items) };
    // A native array has no holes: the gap reads as zeros or empty strings.
    if index > data.len()
        && let Some(ty) = data.value_type.as_deref()
        && crate::runtime::native_types::is_native_array_element_type(ty)
    {
        let fill = Interpreter::native_fill_for_constraint(Some(ty));
        if let Err(error) = Interpreter::autoviv_grow(data, index, fill) {
            return Some(Err(error));
        }
    }
    // A `Nil` decays to the array's default (ADR-0049, ADR-19506); a native
    // element refuses it (#21189).
    if let Err(native) = data.store_elem(
        index,
        Interpreter::itemize_value_for_element_store(value.as_ref().clone()),
        kind,
        |t| interp.nominal_element_type_object(t),
    ) {
        return Some(Err(
            native.into_error(crate::value::NativeNilStoreOp::Element(index as i64))
        ));
    }
    let stored = if value.is_nil() {
        data.get(index).map_or(Value::NIL, Value::deref_container)
    } else {
        value.as_ref().clone()
    };
    place.reseat(interp);
    Some(Ok(stored))
}

/// `Array.DELETE-POS($index)`: leave a hole at `$index`, trim trailing holes
/// and answer what the slot held.
// Cost: O(t), t = trailing holes trimmed (in place through the shared node).
fn delete_pos(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let target = place.value().deref_container().descalarize().clone();
    if !matches!(target.view(), ValueView::Array(..)) {
        return None;
    }
    // `Any.DELETE-POS`: only an `Array` lets an element go.
    if crate::value::type_name::value_type_name(&target) == "List" {
        return Some(Ok(
            crate::runtime::methods_subscript_protocol::removal_refused_failure(
                "elements", &target,
            ),
        ));
    }
    if let Some(refusal) = crate::vm::vm_shaped_bounds::slot_refusal(&target, false, 1) {
        return Some(Err(refusal));
    }
    // Rakudo's candidate takes an `Int:D`; every other index reaches `Any`'s.
    let index = match args[0].view() {
        ValueView::Bool(flag) => usize::from(flag),
        ValueView::Int(index) => match usize::try_from(index) {
            Ok(index) => index,
            Err(_) => {
                return Some(Err(RuntimeError::out_of_range(
                    "Index",
                    Value::int(index),
                    "0..^Inf",
                )));
            }
        },
        _ => {
            return Some(Ok(
                crate::runtime::methods_subscript_protocol::removal_refused_failure(
                    "elements", &target,
                ),
            ));
        }
    };
    // Through the shared backing node rather than a rebuild plus env rewrite: an
    // array held inside a `Mixin`'s `Arc<Value>` is not an env binding.
    let old = interp.array_delete_pos_value(&target, index);
    place.reseat(interp);
    Some(Ok(old))
}
