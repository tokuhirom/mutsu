//! Multi-dimensional array indexing, assignment, and deletion helpers
//! split from `vm_var_ops` (§7-8 file split).
use super::*;
use crate::runtime::element_nil_reset::StoredLeaf;
use crate::symbol::Symbol;
use num_traits::Zero;

/// A one-dimensional shaped element bind replaces the slot's container.
// Cost: O(d), d = shaped dimensions.
pub(super) fn store_shaped_index(
    target: &mut Value,
    index: &Value,
    value: &Value,
    binding: bool,
    source: Option<&crate::gc::Gc<crate::value::ContainerCell>>,
) -> Result<(), RuntimeError> {
    if binding {
        let bound = source
            .map(|cell| Value::container_ref_bound_itemized(cell.clone()))
            .unwrap_or_else(|| Value::bound_element(value.clone()));
        bind_array_multidim(target, std::slice::from_ref(index), bound)
    } else if slot_holds_same_row(target, index, value) {
        // Writing a row back to where it already is (the writeback after
        // `for @a[0] { ... }` iterated the row in place, #19282) changes
        // nothing; as a store of one index into a multi-dimensional array
        // it would be refused.
        Ok(())
    } else {
        assign_array_multidim(target, std::slice::from_ref(index), value.clone())
    }
}

/// Whether slot `index` of the shaped array `target` holds the very row
/// node `value` is.
// Cost: O(1).
fn slot_holds_same_row(target: &Value, index: &Value, value: &Value) -> bool {
    let value = value.deref_container();
    let ValueView::Array(row, _) = value.view() else {
        return false;
    };
    let Some(i) = index_to_usize(index) else {
        return false;
    };
    target.with_deref(|t| match t.view() {
        ValueView::Array(items, _) => items.get(i).is_some_and(|slot| {
            matches!(slot.deref_container().view(),
                ValueView::Array(existing, _) if crate::gc::Gc::ptr_eq(&existing, &row))
        }),
        _ => false,
    })
}

/// Array/List subscripts coerce each leaf index to Int. Pair has no valid
/// Int candidate, including when it appears inside a nested slice; a `**` has
/// none there either (`@a[(**, 1)]`), while alone it is a subscript of its own.
// Cost: O(i), i = indices written, nested ones included.
pub(super) fn reject_pair_positional_index(index: &Value) -> Result<(), RuntimeError> {
    match index.view() {
        ValueView::Pair(..) | ValueView::ValuePair(..) => Err(RuntimeError::typed_msg(
            "X::Multi::NoMatch",
            format!(
                "Cannot resolve caller Int(Pair:D: ); none of these signatures matches:{}",
                crate::runtime::builtin_method_sigs::candidate_lines("Pair", "Int"),
            ),
        )),
        ValueView::Array(items, ..) => {
            for item in items.iter() {
                if matches!(item.view(), ValueView::HyperWhatever) {
                    return Err(RuntimeError::typed_msg(
                        "X::Multi::NoMatch",
                        "Cannot resolve caller Int(HyperWhatever:D: ); none of these signatures \
                         matches:\n    (Mu:U \\v:: *%_)"
                            .to_string(),
                    ));
                }
                reject_pair_positional_index(item)?;
            }
            Ok(())
        }
        _ => Ok(()),
    }
}

// Cost: O(d), d = dimensions of a shaped array (via `shaped_array_shape`) or the
// nesting depth of a plain nested array.
pub(super) fn array_depth(value: &Value) -> usize {
    if let Some(shape) = crate::runtime::utils::shaped_array_shape(value)
        && !shape.is_empty()
    {
        return shape.len();
    }
    match value.view() {
        ValueView::Array(items, ..) => {
            let child = items
                .first()
                .map(array_depth)
                .filter(|d| *d > 0)
                .unwrap_or(0);
            1 + child
        }
        _ => 0,
    }
}

pub(crate) fn index_to_usize(idx: &Value) -> Option<usize> {
    // A non-finite index (Inf/NaN) has no valid `usize` representation.
    // Rust's `f as usize` saturates Inf to `usize::MAX` rather than failing,
    // which would later index far out of bounds and panic; reject it here so
    // every caller sees `None` (see `@a[Inf] = ...` in S02-types/array.t).
    match idx.view() {
        ValueView::Int(i) if i >= 0 => Some(i as usize),
        // An enum value is a `Cool`, so as an ARRAY index it numifies to its
        // value (`@a[Green] = ...` is `@a[1] = ...`). Without this the
        // `to_string_value()` fallback below parsed the enum's KEY
        // ("Green"), failed, and the write reported "Index out of bounds".
        // The read path numifies in `exec_index_op_with_positional`; every
        // caller here is already an array-positional site.
        //
        // `as_index_i64` (not `as_i64`) so a STRING-valued enum stays on the
        // fallback path rather than silently indexing element 0 — raku dies
        // with X::Str::Numeric there. A negative value falls through too,
        // and is rejected as out of range exactly as a literal `@a[-1]` is.
        ValueView::Enum { value, .. } if value.as_index_i64().is_some_and(|i| i >= 0) => {
            value.as_index_i64().map(|i| i as usize)
        }
        // `Bool` is `enum Bool <False True>`, so it numifies as a subscript
        // the same way: `@a[True]` is `@a[1]`. It reaches here as a plain
        // `ValueView::Bool`, never as `ValueView::Enum`, so it needs its own
        // arm — without it `to_string_value()` produced "True" and the parse
        // failed.
        ValueView::Bool(b) => Some(usize::from(b)),
        ValueView::Num(f) if f >= 0.0 && f.is_finite() => Some(f as usize),
        ValueView::Rat(n, d) if d != 0 => {
            let f = crate::value::rat_to_f64(n, d);
            (f >= 0.0 && f.is_finite()).then_some(f as usize)
        }
        ValueView::FatRat(n, d) if d != 0 => {
            let f = crate::value::rat_to_f64(n, d);
            (f >= 0.0 && f.is_finite()).then_some(f as usize)
        }
        ValueView::BigRat(_, d) if !d.is_zero() => {
            let f = runtime::to_float_value(idx)?;
            (f >= 0.0 && f.is_finite()).then_some(f as usize)
        }
        // A list or range is a slice selector, never a position: `(1,)` and
        // `1..1` stringify to "1" and would otherwise collapse `@a[1,]` into `@a[1]`.
        ValueView::Array(..)
        | ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. } => None,
        _ => idx.to_string_value().parse::<usize>().ok(),
    }
}

fn not_enough_dimensions_error(operation: &str, got: usize, needed: usize) -> RuntimeError {
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("operation".to_string(), Value::str(operation.to_string()));
    attrs.insert("got-dimensions".to_string(), Value::int(got as i64));
    attrs.insert("needed-dimensions".to_string(), Value::int(needed as i64));
    attrs.insert(
        "message".to_string(),
        Value::str(format!(
            "Cannot {operation} a {needed} dimension array with only {got} dimensions"
        )),
    );
    let mut err = RuntimeError::new("X::NotEnoughDimensions");
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::NotEnoughDimensions"),
        attrs,
    )));
    err
}

// Cost: O(d), d = indices; a `*`/`Inf` index level is O(k), k = elements it spans.
pub(super) fn index_array_multidim(
    target: &Value,
    indices: &[Value],
    strict_oob: bool,
) -> Result<Value, RuntimeError> {
    if indices.is_empty() {
        return Ok(target.clone());
    }
    // An intermediate level may be a `ContainerRef` element cell (Track B:
    // the celled atomic store boxes top-level elements, and `:=` bindings
    // can nest cells anywhere). Read through it ONLY when the cell holds a
    // container, so the remaining indices land on the inner array; a
    // *terminal* cell is still returned as-is (the empty-indices base case
    // above), and a scalar cell keeps the pre-cell behavior (`Nil` below) —
    // see `multi_dim_index_read` for the aliasing this preserves.
    if target.is_container_ref() {
        let inner = target.deref_container();
        if matches!(inner.view(), ValueView::Array(..) | ValueView::Hash(..)) {
            return index_array_multidim(&inner, indices, strict_oob);
        }
    }
    let head = &indices[0];
    if matches!(head.view(), ValueView::Whatever)
        || matches!(head.view(), ValueView::Num(f) if f.is_infinite() && f > 0.0)
    {
        if indices.len() > 1 && crate::runtime::utils::is_shaped_array(target) {
            return Err(RuntimeError::typed_msg("X::NYI", "Not yet implemented"));
        }
        let ValueView::Array(items, ..) = target.view() else {
            return Ok(Value::NIL);
        };
        let mut out = Vec::with_capacity(items.len());
        for item in items.iter() {
            out.push(index_array_multidim(item, &indices[1..], strict_oob)?);
        }
        return Ok(Value::array(out));
    }
    let Some(i) = index_to_usize(head) else {
        return Ok(Value::NIL);
    };
    let ValueView::Array(items, kind) = target.view() else {
        return Ok(Value::NIL);
    };
    if i >= items.len() {
        if strict_oob {
            return Err(RuntimeError::new("Index out of bounds"));
        }
        // A missing slot of a real Array reads as its element default
        // (`Any`), like a single-dim out-of-range read; a List miss
        // stays Nil (S32-array/multislice-6e.t).
        if kind.is_real_array() {
            return Ok(Value::package(crate::symbol::wk::any()));
        }
        return Ok(Value::NIL);
    }
    index_array_multidim(&items[i], &indices[1..], strict_oob)
}

// Cost: O(d), d = indices (plus the O(d) shape lookup of a shaped target).
pub(super) fn assign_array_multidim(
    target: &mut Value,
    indices: &[Value],
    val: Value,
) -> Result<(), RuntimeError> {
    // A native element is stored in its width (`my int8 @a[2;2]`).
    let native = target.with_deref(|t| match t.view() {
        ValueView::Array(items, kind) if indices.len() == 1 || kind.is_shaped() => items
            .value_type
            .clone()
            .filter(|ty| ty.starts_with(|c: char| c.is_ascii_lowercase())),
        _ => None,
    });
    let val = match native {
        Some(ty) => Interpreter::wrap_native_int_by_constraint(&ty, val)?,
        None => val,
    };
    array_multidim_store(target, indices, val, false, 1)
}

/// Spread `values` over the elements a slice of a shaped array selects, the
/// last dimension fastest. `indices` holds one index or one list of indices
/// per dimension; an element past the last value gets the array's default.
// Cost: O(e * d), e = selected elements, d = dimensions.
pub(super) fn assign_shaped_slice(
    interp: &mut Interpreter,
    target: &mut Value,
    indices: &[Value],
    values: &[Value],
    assigned: &mut Vec<Value>,
) -> Result<(), RuntimeError> {
    let lists: Vec<Vec<Value>> = indices
        .iter()
        .map(|dim| {
            let dim = crate::vm::vm_var_multidim_ops::normalize_multidim_dim(dim);
            match dim.view() {
                ValueView::Array(items, ..) => items.items().to_vec(),
                _ => vec![dim.clone()],
            }
        })
        .collect();
    let total: usize = lists.iter().map(Vec::len).product();
    for n in 0..total {
        let mut rest = n;
        let mut path = vec![Value::NIL; lists.len()];
        for (slot, list) in path.iter_mut().zip(&lists).rev() {
            *slot = list[rest % list.len()].clone();
            rest /= list.len();
        }
        let value = values.get(n).cloned().unwrap_or(Value::NIL);
        let value = interp.leaf_store_value(target, StoredLeaf::ShapedSlice, value)?;
        assign_array_multidim(target, &path, value.clone())?;
        assigned.push(value);
    }
    Ok(())
}

/// Bind to a shaped array leaf, replacing its slot cell instead of storing
/// through the cell that currently occupies it.
// Cost: O(d), d = dimensions.
pub(super) fn bind_array_multidim(
    target: &mut Value,
    indices: &[Value],
    val: Value,
) -> Result<(), RuntimeError> {
    array_multidim_store(target, indices, val, true, 1)
}

// Cost: O(d), d = dimensions.
fn array_multidim_store(
    target: &mut Value,
    indices: &[Value],
    val: Value,
    bind_leaf: bool,
    // 1-based dimension `indices[0]` addresses, for the out-of-range message.
    dim: usize,
) -> Result<(), RuntimeError> {
    // Write *through* a `ContainerRef` level (Track B element cell or a
    // `:=`-bound element): mutate the cell's inner value under its lock so
    // every snapshot holder observes the write, instead of failing the
    // `with_array_mut` below. Covers both a celled top-level slot and
    // celled intermediate levels (the recursion below re-enters here).
    if let ValueView::ContainerRef(c) = target.view() {
        let cell = c.clone();
        let mut guard = cell.lock().unwrap_or_else(|e| e.into_inner());
        let mut inner = guard.clone();
        array_multidim_store(&mut inner, indices, val, bind_leaf, dim)?;
        *guard = inner;
        return Ok(());
    }
    let shape = crate::runtime::utils::shaped_array_shape(target);
    let depth = array_depth(target);
    // Only a *shaped* array has a fixed dimensionality to be short of; a
    // plain Array of Arrays (`@a[0,2] = @a[2,0]` slice-swapping rows) is
    // indexed one level at a time.
    if shape.is_some() && indices.len() < depth && depth > 1 {
        return Err(not_enough_dimensions_error(
            "assign to",
            indices.len(),
            depth,
        ));
    }
    if indices.is_empty() {
        return Err(RuntimeError::new("Index out of bounds"));
    }
    let Some(i) = index_to_usize(&indices[0]) else {
        return Err(RuntimeError::new("Index out of bounds"));
    };
    let Some(res) = target.with_array_mut(|items, _| {
        if i >= items.len() {
            // A fixed-dimension array names the dimension and its range.
            return Err(if shape.is_some() {
                RuntimeError::new(format!(
                    "Index {i} for dimension {dim} out of range (must be 0..{})",
                    items.len().saturating_sub(1)
                ))
            } else {
                RuntimeError::new("Index out of bounds")
            });
        }
        // Container identity (§3): write through a shared backing node.
        let arr = crate::value::gc_data_mut(items);
        if indices.len() == 1 {
            if bind_leaf {
                arr.replace_elem_raw(i, val);
            } else {
                if shape.is_some()
                    && let ValueView::ContainerRef(cell) = arr[i].view()
                    && cell.is_readonly()
                {
                    return Err(RuntimeError::assignment_ro_value(cell.load()));
                }
                arr.assign_elem_through_raw(i, val);
            }
            // Record the write in the embedded `initialized` set so
            // `ArrayData::hole_at` (ADR-0049 §1.6/§4 slice 5) can tell an
            // explicitly-assigned `Any`/type-object value apart from a
            // genuine gap -- mirrors `mark_initialized_index`'s
            // single-dimension bookkeeping, which this multidim leaf
            // write path bypasses entirely.
            arr.mark_initialized(i);
        } else if shape.is_some()
            && !bind_leaf
            && !arr[i].with_deref(|held| {
                matches!(held.view(), ValueView::Array(..) | ValueView::Hash(..))
            })
        {
            // Past the last dimension the element is its own element 0.
            if let Some(past) = indices[1..]
                .iter()
                .find(|index| index_to_usize(index) != Some(0))
            {
                return Err(RuntimeError::out_of_range("Index", past.clone(), "0..0"));
            }
            arr.assign_elem_through_raw(i, val);
            arr.mark_initialized(i);
        } else {
            array_multidim_store(
                arr.elem_slot_raw(i).expect("element index in range"),
                &indices[1..],
                val,
                bind_leaf,
                dim + 1,
            )?;
        }
        if let Some(shape) = shape.as_deref() {
            crate::runtime::utils::mark_shaped_array_items(items, Some(shape));
        }
        Ok(())
    }) else {
        return Err(RuntimeError::new("Index out of bounds"));
    };
    res
}

// Cost: O(d), d = indices (plus the O(d) shape lookup of a shaped target).
pub(super) fn delete_array_multidim(
    target: &mut Value,
    indices: &[Value],
    hole_type: &str,
) -> Result<Value, RuntimeError> {
    let shape = crate::runtime::utils::shaped_array_shape(target);
    let depth = array_depth(target);
    // Only a *shaped* array has a fixed dimensionality to be short of; a
    // plain Array of Arrays (`@a[0,2] = @a[2,0]` slice-swapping rows) is
    // indexed one level at a time.
    if shape.is_some() && indices.len() < depth && depth > 1 {
        return Err(not_enough_dimensions_error(
            "delete from",
            indices.len(),
            depth,
        ));
    }
    let hole_value = || Value::package(Symbol::intern(hole_type));
    if indices.is_empty() {
        return Ok(hole_value());
    }
    let Some(i) = index_to_usize(&indices[0]) else {
        return Ok(hole_value());
    };
    let Some(res) = target.with_array_mut(|items, kind| {
        if i >= items.len() {
            return Ok(hole_value());
        }
        // A shaped array's slot is always in range, so "nothing was there"
        // cannot show up as a short array: raku reports it by answering
        // `Nil` rather than the `Any` hole an unshaped out-of-range delete
        // gives. An explicitly assigned `Any` is not a hole and still
        // deletes to `Any`.
        let was_hole = kind.is_shaped() && items.hole_at(i);
        // Container identity (§3): write through a shared backing node.
        let arr = crate::value::gc_data_mut(items);
        if indices.len() == 1 {
            let prev = if was_hole { Value::NIL } else { arr[i].clone() };
            // An `is default(...)` array stores its default in the hole
            // (#10360); the caller records the hole in `initialized`.
            arr.replace_elem_raw(i, arr.gap_fill(hole_value()));
            if let Some(shape) = shape.as_deref() {
                crate::runtime::utils::mark_shaped_array_items(items, Some(shape));
            }
            return Ok(prev);
        }
        let deleted = delete_array_multidim(
            arr.elem_slot_raw(i).expect("element index in range"),
            &indices[1..],
            hole_type,
        )?;
        if let Some(shape) = shape.as_deref() {
            crate::runtime::utils::mark_shaped_array_items(items, Some(shape));
        }
        Ok(deleted)
    }) else {
        return Ok(hole_value());
    };
    res
}
