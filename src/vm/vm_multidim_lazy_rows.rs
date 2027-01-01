//! Lazy lists under a subscript of several dimensions (`@a[2;0]`).
//!
//! The lanes of such a subscript walk the elements that are there. What is not
//! read yet is read before the walk: a lazy list among the indices as a whole,
//! and an array as far as the index of its dimension reaches.

use super::*;
use crate::vm::vm_lazy_index_prefix::is_unread_index;
use crate::vm::vm_var_multidim_ops::normalize_multidim_dim;

impl Interpreter {
    /// `dims`, each lazy list among them read whole. One that never ends is
    /// left as it is.
    // Cost: O(d) without a lazy list, d = dimensions and their items; else the
    // k indices read, plus what producing them costs.
    pub(crate) fn read_lazy_dimensions(
        &mut self,
        mut dims: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        let is_unread =
            |dim: &&mut Value| is_unread_index(dim) || matches!(dim.view(), ValueView::LazyList(_));
        for dim in dims.iter_mut().filter(is_unread) {
            *dim = self.lazy_index_within(dim.clone(), &Value::NIL, true)?;
        }
        Ok(dims)
    }

    /// `dims` for an adverb (`:exists`, `:kv`, `:delete`): a lazy list among
    /// them is read up to the first index that names no element, in the first
    /// row that the dimensions before it select.
    // Cost: as `read_lazy_dimensions`, plus O(1) per dimension.
    pub(crate) fn read_existing_dimensions(
        &mut self,
        target: &Value,
        mut dims: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        if !dims.iter().any(is_unread_index) {
            return self.read_lazy_dimensions(dims);
        }
        let mut level = target.with_deref(|level| level.descalarize().clone());
        for dim in &mut dims {
            if is_unread_index(dim) {
                *dim = self.lazy_index_within(dim.clone(), &level, false)?;
            }
            let index = normalize_multidim_dim(dim);
            let first = match index.view() {
                ValueView::Array(items, _) => items.first().cloned(),
                _ => Some(index.clone()),
            };
            self.reify_array_for_index(&level, &index)?;
            level = first
                .and_then(|first| element_at(&level, &first))
                .unwrap_or(Value::NIL);
        }
        Ok(dims)
    }

    /// Refuse `target[d1; d2] := …` with a slice among its `depth` dimensions,
    /// which are on top of the stack.
    // Cost: O(d), d = dimensions.
    pub(super) fn refuse_bind_to_slice(
        &self,
        code: &CompiledCode,
        (name_idx, target_slot): (u32, Option<u32>),
        depth: u32,
    ) -> Result<(), RuntimeError> {
        let dims = &self.stack[self.stack.len().saturating_sub(depth as usize)..];
        if !dims.iter().any(names_several) {
            return Ok(());
        }
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let target = self.subscripted_variable(code, name, target_slot);
        let type_name = crate::runtime::utils::value_type_name(&target.deref_container());
        let mut attrs = crate::value::ValueMap::default();
        attrs.insert(
            "message".to_string(),
            Value::str(format!("Cannot bind to {type_name} slice")),
        );
        attrs.insert(
            "type".to_string(),
            Value::package(Symbol::intern(type_name)),
        );
        Err(RuntimeError::typed("X::Bind::Slice", attrs))
    }

    /// Read the arrays that `target[d1; d2; …]` walks as far as it asks for
    /// their elements. A dimension that counts the elements of its level
    /// (`*`, `*-1`) refuses an array that is not read to its end.
    // Cost: O(1) per level under a single index; O(n) for a level of which a
    // slice selects n elements; plus what producing the elements costs.
    pub(crate) fn read_rows_of_dims(
        &mut self,
        target: &Value,
        dims: &[Value],
    ) -> Result<(), RuntimeError> {
        if rows_are_read(target, dims) {
            return Ok(());
        }
        let Some((first, below)) = dims.split_first() else {
            return Ok(());
        };
        let level = target.with_deref(|level| level.descalarize().clone());
        if !matches!(level.view(), ValueView::Array(..)) {
            return Ok(());
        }
        let index = normalize_multidim_dim(first);
        if super::has_lazy_tail(&level) {
            if counts_elements(&index) {
                return Err(RuntimeError::from_exception_value(
                    crate::runtime::utils::cannot_lazy_exception(".elems", ""),
                ));
            }
            self.reify_array_for_index(&level, &index)?;
        }
        if below.is_empty() {
            return Ok(());
        }
        for row in rows_below(&level, &index) {
            self.read_rows_of_dims(&row, below)?;
        }
        Ok(())
    }
}

/// Whether the array `target` and its rows are read to their ends, for a
/// subscript of at most two dimensions. `false` when that is not known.
// Cost: O(1) under a single index; else O(n), n = elements of `target`.
fn rows_are_read(target: &Value, dims: &[Value]) -> bool {
    let is_read = |row: &Value| {
        row.with_deref(|row| match row.descalarize().view() {
            ValueView::Array(items, _) => items.lazy_tail.is_none(),
            _ => true,
        })
    };
    let [first, _] = dims else {
        return dims.len() == 1 && is_read(target);
    };
    is_read(target)
        && target.with_deref(|level| {
            let level = level.descalarize();
            let _read =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, level);
            let ValueView::Array(items, _) = level.view() else {
                return true;
            };
            match first.as_int() {
                Some(index) => usize::try_from(index)
                    .ok()
                    .and_then(|index| items.get(index))
                    .is_none_or(is_read),
                None => items.iter().all(is_read),
            }
        })
}

/// Whether a subscript level `index` of a bind selects any number of elements.
// Cost: O(1).
pub(super) fn names_several(index: &Value) -> bool {
    match index.view() {
        ValueView::Array(_, kind) => !kind.is_itemized(),
        ValueView::LazyList(_) | ValueView::Sub(_) => true,
        _ => super::vm_var_multidim_ops::dim_is_read_slice(index),
    }
}

/// The element `index` of the array `level`.
// Cost: O(1).
fn element_at(level: &Value, index: &Value) -> Option<Value> {
    let _read = crate::value::container_lock::ContainerStructGuard::acquire_for(None, level);
    let ValueView::Array(items, _) = level.view() else {
        return None;
    };
    let item = items.get(usize::try_from(index.as_int()?).ok()?)?;
    Some(item.with_deref(|item| item.descalarize().clone()))
}

/// Whether the dimension `index` asks for the number of elements.
// Cost: O(k), k = items of a list of indices.
fn counts_elements(index: &Value) -> bool {
    match index.view() {
        ValueView::Whatever | ValueView::Sub(_) => true,
        ValueView::Array(items, _) => items
            .iter()
            .any(|item| matches!(item.view(), ValueView::Sub(_))),
        _ => false,
    }
}

/// The elements of `level` that are arrays and that the dimension `index` may
/// select.
// Cost: O(1) for a single index; O(k) for a list of k of them; else O(n), n =
// elements of `level`.
fn rows_below(level: &Value, index: &Value) -> Vec<Value> {
    let _read = crate::value::container_lock::ContainerStructGuard::acquire_for(None, level);
    let ValueView::Array(items, _) = level.view() else {
        return Vec::new();
    };
    let is_array = |row: &&Value| {
        row.with_deref(|row| matches!(row.descalarize().view(), ValueView::Array(..)))
    };
    let at = |index: &Value| items.get(usize::try_from(index.as_int()?).ok()?);
    if index.as_int().is_some() {
        return at(index).filter(is_array).cloned().into_iter().collect();
    }
    if let ValueView::Array(list, _) = index.view()
        && list.iter().all(|index| index.as_int().is_some())
    {
        return list
            .iter()
            .filter_map(at)
            .filter(is_array)
            .cloned()
            .collect();
    }
    items.iter().filter(is_array).cloned().collect()
}
