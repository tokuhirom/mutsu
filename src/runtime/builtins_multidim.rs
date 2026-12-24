use super::*;
use crate::value::ArrayKind;

/// Navigate a multi-dimensional array to get a value.
pub(super) fn multidim_index(target: &Value, indices: &[Value]) -> Value {
    // A file-scoped `@a`/`%h` shared across frames (or a nested cell-promoted
    // element) is a `ContainerRef` cell; an itemized container is a `Scalar`.
    // Read through both so the Array/Hash navigation below sees the container.
    if matches!(
        target.view(),
        ValueView::ContainerRef(_) | ValueView::Scalar(_)
    ) {
        return target.with_deref(|inner| {
            let inner = inner.descalarize();
            multidim_index(inner, indices)
        });
    }
    if indices.is_empty() {
        return target.clone();
    }
    let head = &indices[0];
    // Whatever (*) means "all elements of this dimension"
    if matches!(head.view(), ValueView::Whatever) {
        match target.view() {
            ValueView::Array(items, ..) => {
                let mut out = Vec::with_capacity(items.len());
                for item in items.iter() {
                    out.push(multidim_index(item, &indices[1..]));
                }
                return Value::array(out);
            }
            // Hash level: `*` selects every value at this level.
            ValueView::Hash(map) => {
                let mut out = Vec::with_capacity(map.len());
                for v in map.values() {
                    out.push(multidim_index(v, &indices[1..]));
                }
                return Value::array(out);
            }
            _ => return Value::NIL,
        }
    }
    // List/Array as index means "multiple indices in this dimension"
    if let ValueView::Array(idx_items, ..) = head.view() {
        let mut out = Vec::with_capacity(idx_items.len());
        for idx in idx_items.iter() {
            let mut sub_indices = vec![idx.clone()];
            sub_indices.extend_from_slice(&indices[1..]);
            out.push(multidim_index(target, &sub_indices));
        }
        return Value::array(out);
    }
    // Hash multi-dim indexing: %h{key1;key2;...}
    if let ValueView::Hash(map) = target.view() {
        let key = head.to_string_value();
        return match map.get(&key) {
            Some(val) => multidim_index(val, &indices[1..]),
            None => Value::NIL,
        };
    }
    let ValueView::Array(items, ..) = target.view() else {
        return Value::NIL;
    };
    let i = match head.view() {
        ValueView::Int(n) => {
            if n < 0 {
                let len = items.len() as i64;
                if -n > len {
                    return Value::NIL;
                }
                (len + n) as usize
            } else {
                n as usize
            }
        }
        ValueView::Str(s) => s.parse::<usize>().unwrap_or(0),
        ValueView::Num(f) => f as usize,
        ValueView::Rat(n, d) => (crate::value::rat_to_f64(n, d)) as usize,
        ValueView::FatRat(n, d) => (crate::value::rat_to_f64(n, d)) as usize,
        ValueView::BigRat(_, _) => to_float_value(head).unwrap_or(0.0) as usize,
        _ => return Value::NIL,
    };
    if i >= items.len() {
        return Value::NIL;
    }
    multidim_index(&items[i], &indices[1..])
}

/// Delete element from a multi-dimensional array, returning the deleted value.
pub(super) fn multidim_delete(target: &mut Value, indices: &[Value]) -> Value {
    let default = || Value::package(crate::symbol::wk::any());
    // A file-scoped `@a`/`%h` shared across frames (or a nested cell-promoted
    // element) is a `ContainerRef` cell: mutate the inner container in place
    // through the lock so every alias (env entry + caller local slot, which
    // share the same `Arc`) observes the delete.
    if let ValueView::ContainerRef(cell) = target.view() {
        let mut inner = cell.lock().unwrap();
        return multidim_delete(&mut inner, indices);
    }
    if indices.is_empty() {
        let old = target.clone();
        *target = default();
        return old;
    }
    let head = &indices[0];
    // Whatever (*) means "all elements of this dimension"
    if matches!(head.view(), ValueView::Whatever) {
        // Hash level: `*` deletes through every value at this level (a
        // terminal `*` removes all entries).
        if matches!(target.view(), ValueView::Hash(..)) {
            return target
                .with_hash_mut(|map| {
                    let map_mut = crate::value::gc_data_mut(map);
                    if indices.len() == 1 {
                        let out: Vec<Value> = map_mut.drain().map(|(_, v)| v).collect();
                        Value::array(out)
                    } else {
                        let mut out = Vec::with_capacity(map_mut.len());
                        for v in map_mut.values_mut() {
                            out.push(multidim_delete(v, &indices[1..]));
                        }
                        Value::array(out)
                    }
                })
                .unwrap_or_else(default);
        }
        return target
            .with_array_mut(|items, kind| {
                let is_shaped = *kind == ArrayKind::Shaped;
                let items = crate::value::gc_data_mut(items);
                let is_leaf_dim = indices.len() == 1;
                let len = items.len();
                let mut out = Vec::with_capacity(len);
                items.rewrite_items_raw(|_, item| out.push(multidim_delete(item, &indices[1..])));
                if is_leaf_dim {
                    // `*` was the final dimension: every element at this
                    // level was just wiped to the hole marker. Materialize
                    // `initialized` (if this array never tracked gaps) and
                    // clear it, mirroring `unmark_initialized_indices`'s
                    // Whatever handling (ADR-0049 §1.6/§4 slice 5).
                    items
                        .initialized
                        .get_or_insert_with(|| (0..len).collect())
                        .clear();
                }
                // Truncate trailing Any values -- never on a shaped array,
                // which is fixed-size (see the indexed arm below).
                if !is_shaped {
                    while items
                        .last()
                        .is_some_and(|v| matches!(v.view(), ValueView::Package(s) if s == crate::sym!("Any")))
                    {
                        items.pop();
                    }
                }
                Value::array(out)
            })
            .unwrap_or_else(default);
    }
    // List/Array as index means "multiple indices in this dimension"
    if let ValueView::Array(idx_items, ..) = head.view() {
        let idx_list: Vec<Value> = idx_items.as_ref().clone().into_items();
        let mut out = Vec::with_capacity(idx_list.len());
        for idx in &idx_list {
            let mut sub_indices = vec![idx.clone()];
            sub_indices.extend_from_slice(&indices[1..]);
            out.push(multidim_delete(target, &sub_indices));
        }
        return Value::array(out);
    }
    // Hash multi-dim indexing: %h{key1;key2;...}
    if matches!(target.view(), ValueView::Hash(..)) {
        let key = head.to_string_value();
        return target
            .with_hash_mut(|map| {
                if indices.len() == 1 {
                    let map_mut = crate::value::gc_data_mut(map);
                    return map_mut.remove(&key).unwrap_or_else(default);
                }
                let map_mut = crate::value::gc_data_mut(map);
                match map_mut.get_mut(&key) {
                    Some(inner) => multidim_delete(inner, &indices[1..]),
                    None => default(),
                }
            })
            .unwrap();
    }
    target
        .with_array_mut(|items_gc, kind| {
            let is_shaped = *kind == crate::value::ArrayKind::Shaped;
            let i = match head.view() {
                ValueView::Int(n) => {
                    if n < 0 {
                        let len = items_gc.len() as i64;
                        if -n > len {
                            return default();
                        }
                        (len + n) as usize
                    } else {
                        n as usize
                    }
                }
                ValueView::Str(s) => s.parse::<usize>().unwrap_or(0),
                ValueView::Num(f) => f as usize,
                _ => return default(),
            };
            // A shaped array's slot that held nothing deletes to `Nil`, not to
            // the `Any` hole (raku: `my @a[2;2]; @a[0;1]:delete` → Nil).
            let was_hole = is_shaped && items_gc.hole_at(i);
            let items = crate::value::gc_data_mut(items_gc);
            if i >= items.len() {
                return default();
            }
            if indices.len() == 1 {
                let old = if was_hole {
                    Value::NIL
                } else {
                    items[i].clone()
                };
                items.replace_elem_raw(i, default());
                // Record the deletion in the embedded `initialized` set
                // (materializing it first if this array never tracked gaps)
                // so `ArrayData::hole_at` recognizes the freshly-emptied slot
                // as a hole -- mirrors `unmark_initialized_indices`'s
                // single-dim delete bookkeeping, which this multidim path
                // otherwise never performs (ADR-0049 §1.6/§4 slice 5).
                let len = items.len();
                items
                    .initialized
                    .get_or_insert_with(|| (0..len).collect())
                    .remove(&i);
                // Truncate trailing Any values -- but a shaped array is
                // fixed-size, so its emptied slots stay. Trimming one turned
                // `my @a[2;2]; @a[0;1]:delete` into a ragged `[[], [Any, Any]]`
                // whose later reads then indexed out of bounds.
                if !is_shaped {
                    while items
                        .last()
                        .is_some_and(|v| matches!(v.view(), ValueView::Package(s) if s == crate::sym!("Any")))
                    {
                        items.pop();
                    }
                }
                old
            } else {
                let row = items.elem_slot_raw(i).expect("index checked above");
                multidim_delete(row, &indices[1..])
            }
        })
        .unwrap_or_else(default)
}

/// Convert an Array value to a List (changes ArrayKind).
pub(super) fn array_to_list(value: Value) -> Value {
    if matches!(value.view(), ValueView::Array(..)) {
        let (items, _) = value.into_array().unwrap();
        Value::array_with_kind(items, ArrayKind::List)
    } else {
        value
    }
}

/// Build a key tuple from multi-dimensional indices.
pub(super) fn make_key_tuple(indices: &[Value]) -> Value {
    if indices.len() == 1 {
        return indices[0].clone();
    }
    Value::array_with_kind(
        crate::gc::Gc::new(crate::value::ArrayData::new(indices.to_vec())),
        ArrayKind::List,
    )
}

/// Collect (path, value, is_hole) leaves from a multi-dimensional array or
/// hash, expanding Whatever and Array indices along the way. Path elements
/// are the concrete index/key values (`Int` for array levels, `Str` for hash
/// keys), so the `:k`/`:kv`/`:p` adverbs can rebuild the key tuple
/// losslessly. `is_hole` is the canonical `ArrayData::hole_at` verdict for
/// this leaf in its *immediate* parent array (always `false` when the
/// immediate parent is a Hash, since hash absence is already precisely
/// captured by the leaf value being `Value::NIL`) -- see ADR-0049 §1.6/§4
/// slice 5: this is the third of the "three divergent hole predicates"
/// folded onto `hole_at`.
pub(super) fn multidim_collect_leaves(
    target: &Value,
    indices: &[Value],
    prefix: &[Value],
    out: &mut Vec<(Vec<Value>, Value, bool)>,
) {
    let is_positional =
        target.with_deref(|v| matches!(v.descalarize().view(), ValueView::Array(..)));
    LeafWalk { is_positional }.collect(target, indices, prefix, false, out)
}

/// The walk of [`multidim_collect_leaves`]. `is_positional` is whether the
/// container is an array: `*` below a level that does not exist selects one
/// missing element there, and nothing in a hash.
struct LeafWalk {
    is_positional: bool,
}


impl LeafWalk {
// Cost: O(E * d), E = selected leaves, d = dimensions.
fn collect(
    &self,
    target: &Value,
    indices: &[Value],
    prefix: &[Value],
    is_hole: bool,
    out: &mut Vec<(Vec<Value>, Value, bool)>,
) {
    if let ValueView::ContainerRef(_) | ValueView::Scalar(_) = target.view() {
        return target.with_deref(|inner| {
            let inner = inner.descalarize();
            self.collect(inner, indices, prefix, is_hole, out)
        });
    }
    if indices.is_empty() {
        out.push((prefix.to_vec(), target.clone(), is_hole));
        return;
    }
    let head = &indices[0];
    let rest = &indices[1..];

    if matches!(head.view(), ValueView::Whatever) {
        match target.view() {
            ValueView::Array(items, ..) if self.is_positional => {
                for (i, item) in items.iter().enumerate() {
                    let mut p = prefix.to_vec();
                    p.push(Value::int(i as i64));
                    self.collect(item, rest, &p, items.hole_at(i), out);
                }
            }
            // Hash level: `*` walks every entry, recording the (typed) key.
            ValueView::Hash(map) if !self.is_positional => {
                for (k, v) in map.iter() {
                    let mut p = prefix.to_vec();
                    p.push(map.typed_key(k));
                    self.collect(v, rest, &p, false, out);
                }
            }
            _ if self.is_positional
                && (is_hole
                    || target.is_nil()
                    || matches!(target.view(), ValueView::Hash(..))
                    || crate::vm::vm_multidim_level_read::is_core_scalar(target)) =>
            {
                let mut p = prefix.to_vec();
                p.push(Value::int(0));
                let item = if is_hole { &Value::NIL } else { target };
                self.collect(item, rest, &p, false, out);
            }
            _ => {}
        }
        return;
    }
    if let ValueView::Array(idx_items, ..) = head.view() {
        for idx in idx_items.iter() {
            let mut p = prefix.to_vec();
            p.push(idx.clone());
            let (child, child_is_hole) = multidim_index_step(target, idx, self.is_positional);
            self.collect(&child, rest, &p, child_is_hole, out);
        }
        return;
    }
    let mut p = prefix.to_vec();
    p.push(head.clone());
    let (child, child_is_hole) = multidim_index_step(target, head, self.is_positional);
    self.collect(&child, rest, &p, child_is_hole, out);
}
}

/// One level of `multidim_index`'s single-index navigation (the tail of that
/// function), also reporting whether the resolved Array slot is a hole
/// (`ArrayData::hole_at`). `target` is assumed already dereferenced
/// (`ContainerRef`/`Scalar`), matching every call site in
/// `multidim_collect_leaves_inner`. Mirrors `multidim_index`'s behaviour
/// exactly: a Hash lookup or an out-of-range/non-numeric Array index is never
/// itself a "hole" in the `ArrayData::initialized` sense -- a missing Hash
/// key is already precisely represented by the resulting `Value::NIL` leaf.
///
/// `is_positional` is whether the walk began at an array. A value that is no
/// array is a list of one below such a walk, a hash included; an associative
/// walk finds nothing in an array.
// Cost: O(1).
fn multidim_index_step(target: &Value, head: &Value, is_positional: bool) -> (Value, bool) {
    if is_positional
        && (matches!(target.view(), ValueView::Hash(..))
            || crate::vm::vm_multidim_level_read::is_core_scalar(target))
    {
        let first = crate::vm::vm_var_multidim_helpers::index_to_usize(head) == Some(0);
        return (if first { target.clone() } else { Value::NIL }, false);
    }
    if !is_positional && matches!(target.view(), ValueView::Array(..)) {
        return (Value::NIL, false);
    }
    if let ValueView::Hash(map) = target.view() {
        let key = head.to_string_value();
        // An object hash keys its entries by `.WHICH`.
        let found = map
            .get(&key)
            .or_else(|| map.get(crate::runtime::utils::value_which_key(head).as_str()));
        return match found {
            Some(val) => (val.clone(), false),
            None => (Value::NIL, false),
        };
    }
    let ValueView::Array(items, ..) = target.view() else {
        return (Value::NIL, false);
    };
    let i = match head.view() {
        ValueView::Int(n) => {
            if n < 0 {
                let len = items.len() as i64;
                if -n > len {
                    return (Value::NIL, false);
                }
                (len + n) as usize
            } else {
                n as usize
            }
        }
        ValueView::Str(s) => s.parse::<usize>().unwrap_or(0),
        ValueView::Num(f) => f as usize,
        ValueView::Rat(n, d) => (crate::value::rat_to_f64(n, d)) as usize,
        ValueView::FatRat(n, d) => (crate::value::rat_to_f64(n, d)) as usize,
        ValueView::BigRat(_, _) => to_float_value(head).unwrap_or(0.0) as usize,
        _ => return (Value::NIL, false),
    };
    if i >= items.len() {
        return (Value::NIL, false);
    }
    (items[i].clone(), items.hole_at(i))
}

/// `multidim_index`, additionally reporting whether the resolved slot is a
/// hole (`ArrayData::hole_at`) in its immediate parent array. Every index
/// must be a concrete scalar (not `Whatever` or an Array-of-indices) --
/// callers gate on `!has_multi_indices(indices)`, same as `multidim_index`'s
/// own single-coordinate callers. This is the single-value counterpart of
/// `multidim_collect_leaves`'s per-leaf `is_hole` (ADR-0049 §1.6/§4 slice 5).
// Cost: O(d), d = dimensions.
pub(super) fn multidim_index_with_hole(target: &Value, indices: &[Value]) -> (Value, bool) {
    let is_positional =
        target.with_deref(|v| matches!(v.descalarize().view(), ValueView::Array(..)));
    let mut current = (target.clone(), false);
    for index in indices {
        current = current
            .0
            .with_deref(|v| multidim_index_step(v.descalarize(), index, is_positional));
    }
    if matches!(
        current.0.view(),
        ValueView::ContainerRef(_) | ValueView::Scalar(_)
    ) {
        current.0 = current.0.with_deref(|v| v.descalarize().clone());
    }
    current
}

/// Build the key tuple for one collected leaf path: a single-dimension path is
/// the bare key; a multi-dimension path is a List of the keys.
pub(super) fn leaf_key_tuple(path: Vec<Value>) -> Value {
    if path.len() == 1 {
        path.into_iter().next().unwrap()
    } else {
        Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(path)),
            ArrayKind::List,
        )
    }
}

fn is_hash_target(target: &Value) -> bool {
    target.with_deref(|v| matches!(v.descalarize().view(), ValueView::Hash(..)))
}

/// The value `:v` / `:kv` hand out for a leaf: without its container, and an
/// array leaf of an array as a List.
// Cost: O(1).
pub(super) fn plain_leaf_value(target: &Value, value: Value) -> Value {
    match value.view() {
        ValueView::Hash(..) => value.with_hash_itemized(false),
        ValueView::Array(items, kind) if is_hash_target(target) => {
            Value::array_with_kind(items.clone(), kind.decontainerize())
        }
        _ => array_to_list(value),
    }
}

/// The value of the pair `:p` hands out for a leaf.
// Cost: O(1).
pub(super) fn pair_leaf_value(target: &Value, value: Value) -> Value {
    if is_hash_target(target) && matches!(value.view(), ValueView::Array(..)) {
        return value.item();
    }
    array_to_list(value)
}

/// What `:!k` / `:!v` / `:!kv` / `:!p` report for one leaf: the value itself,
/// and for an element that does not exist what a plain read gives.
// Cost: O(1).
pub(super) fn negated_adverb_value(target: &Value, value: Value) -> Value {
    let of_a_list = target.with_deref(|v| {
        matches!(v.descalarize().view(), ValueView::Array(_, ArrayKind::List))
    });
    if value.is_nil() && !of_a_list {
        return Value::package(crate::symbol::wk::any());
    }
    if matches!(value.view(), ValueView::Array(..)) {
        return value.item();
    }
    value
}

/// [`negated_adverb_value`] for one leaf of a slice: an array leaf of a hash
/// loses its container there.
// Cost: O(1).
pub(super) fn negated_adverb_value_in_slice(target: &Value, value: Value) -> Value {
    if is_hash_target(target) && matches!(value.view(), ValueView::Array(..)) {
        return plain_leaf_value(target, value);
    }
    negated_adverb_value(target, value)
}

/// Check if any index in the list is a Whatever or an Array (multi-index).
pub(super) fn has_multi_indices(indices: &[Value]) -> bool {
    indices.iter().any(|v| {
        matches!(v.view(), ValueView::Whatever) || matches!(v.view(), ValueView::Array(..))
    })
}
