//! Assignment of a shaped array to an array variable (#23510).
//!
//! `@a = @b` with a shaped `@b` copies the elements. A shaped `@a` takes only a
//! source of its own shape (`X::Assignment::ArrayShapeMismatch` otherwise) and
//! keeps its element type; a plain `@a` takes what iterating `@b` yields.

use super::*;
use crate::value::shaped_array::{
    jagged_array_shape, mark_row_view, mark_shaped_array, shaped_array_iteration_leaves,
    shaped_array_shape,
};
use crate::value::{ArrayData, ArrayKind};

impl Interpreter {
    /// The array `current` becomes when the shaped array `assigned` is
    /// assigned to it. `None` when `assigned` has no shape, or the assignment
    /// is not decided by it (a jagged target). A target without a shape
    /// takes the elements alone.
    // Cost: O(d) unless `assigned` is shaped, d = dimensions; else O(E) type
    // checks, E = elements.
    pub(crate) fn assign_from_shaped(
        &mut self,
        current: Option<&Value>,
        assigned: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let Some(source_shape) = assigned.with_deref(shaped_array_shape) else {
            return Ok(None);
        };
        let current = current.map(Value::deref_container);
        if current
            .as_ref()
            .is_some_and(|current| jagged_array_shape(current).is_some())
        {
            return Ok(None);
        }
        let source = assigned.deref_container();
        let Some((current, target_shape)) = current.and_then(|current| {
            let shape = shaped_array_shape(&current)?;
            Some((current, shape))
        }) else {
            let items = shaped_array_iteration_leaves(&source).or_else(|| match source.view() {
                ValueView::Array(items, kind) => Some(items.items_with_default(kind).to_vec()),
                _ => None,
            });
            return Ok(items.map(|items| {
                Value::real_array(items.iter().map(Value::deref_container).collect())
            }));
        };
        if target_shape != source_shape {
            return Err(RuntimeError::array_shape_mismatch(
                &source_shape,
                &target_shape,
            ));
        }
        let info = self.types.container_type_metadata(&current);
        let ty = info
            .as_ref()
            .map(|info| info.value_type.clone())
            .filter(|ty| !matches!(ty.as_str(), "" | "Any" | "Mu"));
        let copy = self.shaped_level_copy(&source, &source_shape, ty.as_deref())?;
        Ok(Some(match info {
            Some(info) => self.tag_container_metadata(copy, info),
            None => copy,
        }))
    }

    /// A new array of shape `shape` with the elements of `level`, checked
    /// against the element type `ty` and stored as it stores them.
    // Cost: O(E) type checks, E = elements.
    fn shaped_level_copy(
        &mut self,
        level: &Value,
        shape: &[usize],
        ty: Option<&str>,
    ) -> Result<Value, RuntimeError> {
        let level = level.deref_container();
        let ValueView::Array(items, kind) = level.view() else {
            return Ok(level);
        };
        let mut copied = Vec::with_capacity(items.len());
        for (i, item) in items.iter().enumerate() {
            if shape.len() > 1 {
                let mut row = self.shaped_level_copy(item, &shape[1..], ty)?;
                mark_row_view(&mut row);
                copied.push(row);
                continue;
            }
            let value = item.deref_container();
            let Some(ty) = ty else {
                copied.push(value);
                continue;
            };
            // Nobody assigned this element of an array of the same type.
            if items.value_type.as_deref() == Some(ty) && items.hole_at(i) {
                copied.push(self.typed_container_default(&level));
                continue;
            }
            // An element nobody assigned is an `Any`, which a typed array
            // refuses like any other value of that type.
            let value = if items.hole_at(i) && items.value_type.is_none() {
                Value::package(crate::symbol::wk::any())
            } else {
                value
            };
            if !self.declared_type_accepts(ty, &value)? {
                return Err(self.typecheck_assignment_failure(ty, &value, None));
            }
            let value = self.coerced_element(ty, value)?;
            copied.push(Self::wrap_native_int_by_constraint(ty, value)?);
        }
        let mut data = ArrayData::new(copied);
        data.initialized = items.initialized.clone();
        data.value_type = ty.map(str::to_string);
        let copy = Value::array_with_kind(crate::gc::Gc::new(data), kind);
        mark_shaped_array(&copy, Some(shape));
        Ok(copy)
    }

    /// What the attribute `attr` of `class`, declared with the shape `dims`
    /// (`has Int @.x[2;2]`), holds once `value` is assigned to it; its unset
    /// elements when there is no value yet.
    // Cost: O(E), E = elements of the shape.
    pub(crate) fn shaped_attr_value(
        &mut self,
        class: &str,
        attr: &str,
        dims: &[usize],
        value: Option<&Value>,
    ) -> Result<Value, RuntimeError> {
        let ty = self
            .get_attr_type_constraint(class, attr)
            .filter(|ty| !matches!(ty.as_str(), "" | "Any" | "Mu"));
        let (class_name, base) = match &ty {
            Some(ty) if crate::runtime::native_types::is_native_array_element_type(ty) => {
                (format!("array[{ty}]"), "array")
            }
            Some(ty) => (format!("Array[{ty}]"), "Array"),
            None => ("Array".to_string(), "Array"),
        };
        let shape = Value::array(dims.iter().map(|&d| Value::int(d as i64)).collect());
        let unset = self.try_native_array_construct(
            crate::symbol::Symbol::intern(&class_name),
            base,
            &ty.map(|ty| vec![ty]),
            &[Value::pair("shape".to_string(), shape)],
        )?;
        // The declaration's own `Array.new(:shape(...))` has no elements.
        match value.filter(|value| !is_unassigned_shape(value, dims)) {
            Some(value) => Ok(self.refill_shaped_array(&unset, value)?.unwrap_or(unset)),
            None => Ok(unset),
        }
    }
}

/// Whether `value` is an array of the shape `dims` with no element assigned.
// Cost: O(E), E = elements.
fn is_unassigned_shape(value: &Value, dims: &[usize]) -> bool {
    fn unassigned(level: &Value) -> bool {
        level.with_deref(|level| match level.view() {
            ValueView::Array(items, ArrayKind::Shaped | ArrayKind::ItemShaped) => {
                (0..items.len()).all(|i| items.hole_at(i) || unassigned(&items[i]))
            }
            _ => false,
        })
    }
    value.with_deref(shaped_array_shape).as_deref() == Some(dims) && unassigned(value)
}
