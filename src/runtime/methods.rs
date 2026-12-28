use super::*;
use crate::value::ValueView;

/// Parse a non-negative integer index, returning None for negative or non-numeric.
// Cost: O(1).
pub(crate) fn pos_index(v: &Value) -> Option<usize> {
    match v.view() {
        ValueView::Int(i) if i >= 0 => Some(i as usize),
        ValueView::Num(f) if f >= 0.0 => Some(f as usize),
        ValueView::Mixin(inner, _) => pos_index(inner),
        // `True`, an enum value, an object of a subclass of `Int`.
        _ => crate::builtins::method_table::index_arg::int_of(v)
            .and_then(|int| pos_index(&int)),
    }
}

fn make_nonneg_failure() -> Value {
    let mut ex_attrs = std::collections::HashMap::new();
    ex_attrs.insert(
        "message".to_string(),
        Value::str("Index out of range. Is: negative, should be in 0..^Inf".to_string()),
    );
    let exception = Value::make_instance(crate::sym!("X::OutOfRange"), ex_attrs);
    let mut failure_attrs = std::collections::HashMap::new();
    failure_attrs.insert("exception".to_string(), exception);
    failure_attrs.insert("handled".to_string(), Value::FALSE);
    crate::value::failure_class::new_failure(failure_attrs)
}

/// Element `i` of a Range that is a row of a multi-dimensional walk; `None`
/// for any other row.
// Cost: O(1) for an unbounded range; else O(e), e = elements.
fn range_element(row: &Value, i: usize) -> Option<Result<Value, RuntimeError>> {
    crate::builtins::arith::range::range_bounds(row)?;
    crate::builtins::method_table::collections::positional::at_pos_of(row, i)
}

/// Recursively fetch @target[indices...]; returns Failure for any negative index.
/// A missing slot of a real Array reads as its element default (`Any`), like a
/// single-dim out-of-range read; a List miss (or a non-list link) reads as Nil.
pub(crate) fn multidim_at_pos(target: &Value, indices: &[Value]) -> Value {
    let mut cur = target.clone();
    for idx in indices {
        // Transparently unwrap Scalar containers (used as "bound" markers for
        // BIND-POS) and the cell of a row that something is bound to.
        cur = cur.into_deref().into_descalarized();
        let Some(i) = pos_index(idx) else {
            return make_nonneg_failure();
        };
        if let Some(Ok(element)) = range_element(&cur, i) {
            cur = element;
            continue;
        }
        let is_real_array =
            matches!(cur.view(), crate::value::ValueView::Array(_, kind) if kind.is_real_array());
        let Some(items) = cur.as_list_items() else {
            // Any other value is its own element 0.
            if i == 0 {
                continue;
            }
            return RuntimeError::out_of_range_failure("Index", idx.clone(), "0..0");
        };
        cur = items.get(i).cloned().unwrap_or_else(|| {
            if is_real_array {
                Value::package(crate::symbol::wk::any())
            } else {
                Value::NIL
            }
        });
    }
    cur.into_deref().into_descalarized()
}

pub(crate) fn multidim_exists_pos(target: &Value, indices: &[Value]) -> bool {
    let mut cur = target.clone();
    for idx in indices {
        cur = cur.into_deref().into_descalarized();
        let Some(i) = pos_index(idx) else {
            return false;
        };
        if let Some(Ok(element)) = range_element(&cur, i) {
            if element.is_nil() {
                return false;
            }
            cur = element;
            continue;
        }
        let Some(items) = cur.as_list_items() else {
            // Any other value is its own element 0.
            if i == 0 {
                continue;
            }
            return false;
        };
        if i >= items.len() {
            return false;
        }
        cur = items[i].clone();
    }
    true
}

/// EXISTS-POS for shaped arrays: checks that the leaf element has actually
/// been assigned (is not Nil or the type object Any).
pub(crate) fn shaped_multidim_exists_pos(
    target: &Value,
    indices: &[Value],
    shape: &[usize],
) -> bool {
    let mut cur = target.clone();
    for (dim_idx, idx) in indices.iter().enumerate() {
        cur = cur.into_descalarized();
        let Some(i) = pos_index(idx) else {
            return false;
        };
        if dim_idx < shape.len() && i >= shape[dim_idx] {
            return false;
        }
        let Some(items) = cur.as_list_items() else {
            return false;
        };
        if i >= items.len() {
            return false;
        }
        cur = items[i].clone();
    }
    if indices.len() < shape.len() {
        return true;
    }
    is_assigned_value(&cur)
}

/// Check whether a value represents an assigned (non-default) cell.
fn is_assigned_value(v: &Value) -> bool {
    match v.view() {
        ValueView::Nil => false,
        ValueView::Package(s) if s == crate::sym!("Any") => false,
        _ => true,
    }
}

/// Create a X::NotEnoughDimensions error.
pub(crate) fn make_not_enough_dimensions_error(
    operation: &str,
    got: usize,
    needed: usize,
) -> RuntimeError {
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("operation".to_string(), Value::str(operation.to_string()));
    attrs.insert("got-dimensions".to_string(), Value::int(got as i64));
    attrs.insert("needed-dimensions".to_string(), Value::int(needed as i64));
    attrs.insert(
        "message".to_string(),
        Value::str(format!("Cannot {operation} a {needed} dimension array with only {got} dimensions")),
    );
    let mut err = RuntimeError::new("X::NotEnoughDimensions");
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::NotEnoughDimensions"),
        attrs,
    )));
    err
}

/// rakudo's `X::NotEnoughDimensions` for an array made with a shape of no
/// dimension (`my @a[]`). It names no number that is needed.
// Cost: O(1).
pub(crate) fn no_dimensions_error() -> RuntimeError {
    let message = "Cannot create a  dimension array with only 0 dimensions";
    let attrs = [
        ("operation", Value::str_from("create")),
        ("aggregate", Value::str_from("array")),
        ("got-dimensions", Value::int(0)),
        ("needed-dimensions", Value::str(String::new())),
        ("message", Value::str_from(message)),
    ];
    let mut err = RuntimeError::new(message);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::NotEnoughDimensions"),
        std::collections::HashMap::from(attrs.map(|(name, value)| (name.to_string(), value))),
    )));
    err
}

/// The array one level of a multi-dimensional `*-POS` walk writes into: the
/// level itself, or the array a `ContainerRef` element cell holds (the cell
/// shares the array's node, so writing into it writes the element).
fn multidim_level(target: &Value) -> Value {
    if target.is_container_ref() {
        let inner = target.deref_container();
        if matches!(inner.view(), ValueView::Array(..)) {
            return inner;
        }
    }
    target.clone()
}

/// The next level down for a multi-dimensional store at slot `i` of `data`:
/// the existing child, or -- past the end -- a fresh Array autovivified into
/// slot `i` (the skipped slots stay holes).
// Cost: O(1) amortized; O(i - e) when growing, i = index, e = elements.
fn multidim_child_for_store(data: &mut crate::value::ArrayData, i: usize) -> Value {
    if i >= data.len() {
        data.store_element(i, Value::real_array(vec![]));
    }
    multidim_level(&data[i])
}

/// `ASSIGN-POS` with several indices: store `value` at the innermost slot,
/// writing through each level's shared node in place (container identity), so
/// every holder of the array -- and of each inner array -- observes it.
/// A bound (`BIND-POS`) innermost slot refuses the assignment.
// Cost: O(d), d = indices (amortized; growing a level is O(i - e) there).
pub(crate) fn multidim_assign_pos(
    target: &Value,
    indices: &[Value],
    value: Value,
) -> Result<(), RuntimeError> {
    assert!(!indices.is_empty());
    if let ValueView::Scalar(_) = target.view() {
        return Err(RuntimeError::assignment_ro(None));
    }
    let ValueView::Array(items, _) = target.view() else {
        return Err(RuntimeError::new(
            "Cannot use multi-dimensional ASSIGN-POS on non-Array",
        ));
    };
    let Some(i) = pos_index(&indices[0]) else {
        return Err(RuntimeError::new("Cannot ASSIGN-POS with a negative index"));
    };
    // SAFETY: audited aliased in-place container write (see
    // value::aliased_mut); no borrow into the node is live across it.
    let data = unsafe { crate::value::gc_contents_mut(&items) };
    if indices.len() == 1 {
        match data.get(i).map(Value::view) {
            Some(ValueView::Scalar(_)) => return Err(RuntimeError::assignment_ro(None)),
            // A slot `BIND-POS`-bound to a bare value (#10924).
            Some(ValueView::ContainerRef(cell)) if cell.is_readonly() => {
                return Err(RuntimeError::immutable_value());
            }
            _ => {}
        }
        data.store_element(i, value);
        return Ok(());
    }
    let child = multidim_child_for_store(data, i);
    multidim_assign_pos(&child, &indices[1..], value)
}

/// `BIND-POS` with several indices: bind the innermost slot (stored as
/// `Value::bound_element(value)`, a read-only cell for a bare value), in place through
/// each level's shared node like [`multidim_assign_pos`].
// Cost: O(d), d = indices (amortized; growing a level is O(i - e) there).
pub(crate) fn multidim_bind_pos(
    target: &Value,
    indices: &[Value],
    value: Value,
) -> Result<(), RuntimeError> {
    assert!(!indices.is_empty());
    let ValueView::Array(items, _) = target.view() else {
        return Err(RuntimeError::new(
            "Cannot use multi-dimensional BIND-POS on non-Array",
        ));
    };
    let Some(i) = pos_index(&indices[0]) else {
        return Err(RuntimeError::new("Cannot BIND-POS with a negative index"));
    };
    // SAFETY: audited aliased in-place container write (see
    // value::aliased_mut); no borrow into the node is live across it.
    let data = unsafe { crate::value::gc_contents_mut(&items) };
    if indices.len() == 1 {
        data.store_element(i, Value::bound_element(value));
        return Ok(());
    }
    let child = multidim_child_for_store(data, i);
    multidim_bind_pos(&child, &indices[1..], value)
}

/// `DELETE-POS` with several indices: vacate the innermost slot in place
/// (it becomes a hole) and return what it held; `Nil` when the path does not
/// reach an existing slot.
// Cost: O(d), d = indices.
pub(crate) fn multidim_delete_pos(
    target: &Value,
    indices: &[Value],
) -> Result<Value, RuntimeError> {
    assert!(!indices.is_empty());
    let ValueView::Array(items, kind) = target.view() else {
        return Ok(super::methods_subscript_protocol::removal_refused_failure(
            "elements", target,
        ));
    };
    let Some(i) = pos_index(&indices[0]) else {
        return Err(RuntimeError::new("Cannot DELETE-POS with a negative index"));
    };
    if i >= items.len() {
        return Ok(Value::NIL);
    }
    // SAFETY: audited aliased in-place container write (see
    // value::aliased_mut); no borrow into the node is live across it.
    let data = unsafe { crate::value::gc_contents_mut(&items) };
    if indices.len() == 1 {
        // The innermost level deletes like the single-dimension form, trailing
        // holes trimmed included (#10926).
        let shaped = kind.is_shaped();
        return Ok(crate::runtime::methods_subscript_protocol::delete_pos_in_array_data(data, i, shaped));
    }
    let child = multidim_level(&data[i]);
    multidim_delete_pos(&child, &indices[1..])
}

