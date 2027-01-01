//! The element type checks of a multi-dimensional store (`@a[i;j] = v`).
//!
//! rakudo stores `@a[1;0] = v` as `@a.AT-POS(1).ASSIGN-POS(0, v)`: a missing
//! `@a[1]` autovivifies an Array that is itself stored into `@a`, so it is
//! checked against `@a`'s element type first (`my Int @a; @a[1;0] = 1` dies
//! with `Type check failed for an element of @a[1]; expected Int but got
//! Array ([])`), and the leaf value is checked against the element type of
//! the container that receives it. Both checks run before anything is
//! written, so a failed store leaves the variable untouched (#21033).
use super::*;

impl Interpreter {
    /// Check what a store into the shaped array `root` assigns against the
    /// element type the array declares.
    // Cost: O(n) type checks, n = assigned values.
    pub(super) fn shaped_store_type_check(
        &mut self,
        root: &Value,
        value: &Value,
        dims: &[Value],
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        let root = root.deref_container().descalarize().clone();
        let ValueView::Array(array, _) = root.view() else {
            return Ok(());
        };
        let Some(ty) = array.value_type.clone() else {
            return Ok(());
        };
        let native = crate::runtime::native_types::is_native_array_element_type(&ty);
        if matches!(ty.as_str(), "Any" | "Mu")
            || (!native && crate::runtime::native_types::is_native_type_name(&ty))
        {
            return Ok(());
        }
        let slice = super::vm_var_multidim_ops::is_multi_dim_slice(dims, is_positional);
        let values = match value.as_list_items() {
            Some(items) if slice => items.to_vec(),
            _ => vec![value.clone()],
        };
        for value in &values {
            if !value.is_nil() && !self.declared_type_accepts(&ty, value)? {
                if let Some(refusal) = self.native_element_refusal(&ty, value, None) {
                    return Err(refusal);
                }
                return Err(self.typecheck_assignment_failure(&ty, value, None));
            }
        }
        Ok(())
    }

    /// Check `value`, which a slice store puts at `key` of `row`, against the
    /// element type of `row`. The elements are stored one after the other, so
    /// those before a refused one keep their values.
    // Cost: O(1), plus one type check when `row` declares a type.
    pub(super) fn leaf_type_check(
        &mut self,
        row: &Value,
        key: &Value,
        value: &Value,
    ) -> Result<(), RuntimeError> {
        let (ty, positional) = match row.view() {
            ValueView::Array(array, _) => (array.value_type.clone(), true),
            ValueView::Hash(map) => (map.value_type.clone(), false),
            _ => return Ok(()),
        };
        match ty.filter(|ty| !matches!(ty.as_str(), "Any" | "Mu")) {
            Some(ty) => self.leaf_value_check(&ty, key, positional, value),
            None => Ok(()),
        }
    }

    /// Refuse `value` as the element at `key` of a container with elements of
    /// type `ty`. A `Nil` resets the element; only a `:D` one, or a native one
    /// (which the store itself refuses), has no reset value.
    // Cost: one type check.
    fn leaf_value_check(
        &mut self,
        ty: &str,
        key: &Value,
        positional: bool,
        value: &Value,
    ) -> Result<(), RuntimeError> {
        let resets = value.is_nil()
            && !ty.ends_with(":D")
            && !crate::runtime::native_types::is_native_array_element_type(ty);
        if resets || self.declared_type_accepts(ty, value)? {
            return Ok(());
        }
        let index = crate::vm::vm_var_multidim_helpers::index_to_usize(key).filter(|_| positional);
        if let Some(refusal) = self.native_element_refusal(ty, value, index) {
            return Err(refusal);
        }
        Err(self.typecheck_assignment_failure(ty, value, None))
    }

    /// `rest`, the dimensions below an element that got the container `made`,
    /// with a block in the first one (`*-1`) already asked: it gets the number
    /// of elements of the missing element, a list of one, and not that of the
    /// empty container. `None` when nothing changes.
    // Cost: O(d), d = dimensions, and only with a block there.
    pub(super) fn dims_below_made_level(
        &mut self,
        made: Option<&Value>,
        rest: &[Value],
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        let Some(first) = made.and(rest.first()) else {
            return Ok(None);
        };
        let asks = crate::runtime::utils::holds_code(first)
            || first
                .as_list_items()
                .is_some_and(|items| items.iter().any(crate::runtime::utils::holds_code));
        if !asks {
            return Ok(None);
        }
        let mut keys = self.resolve_assign_dim(&Value::NIL, first)?;
        let mut dims = rest.to_vec();
        dims[0] = match first.as_list_items() {
            None if keys.len() == 1 => keys.remove(0),
            _ => Value::array(keys),
        };
        Ok(Some(dims))
    }

    /// Check a multi-dim store of `value` at `dims` under `root` (the
    /// variable's current value, named `var_name` in messages). `value` is
    /// `None` for a slice store, whose leaves each take a different value:
    /// only the autovivified levels are checked then.
    // Cost: O(d + E), d = dimensions, E = selected slice leaves.
    pub(super) fn multi_dim_store_type_check(
        &mut self,
        root: &Value,
        var_name: &str,
        dims: &[Value],
        value: Option<&Value>,
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        if dims.is_empty() {
            return Ok(());
        }
        let level = root.deref_container().descalarize().clone();
        let (ty, positional) = match level.view() {
            ValueView::Array(arr, _) => (arr.value_type.clone(), true),
            ValueView::Hash(map) => (map.value_type.clone(), false),
            _ => return Ok(()),
        };
        let ty = ty.filter(|t| !matches!(t.as_str(), "Any" | "Mu"));
        // `@a[1;0]` of an element that is no list is `@a[1]`.
        let rest = &dims[1..];
        let past_one_item = is_positional && rest.iter().all(|dim| dim.as_int() == Some(0));
        for key in self.resolve_assign_dim(&level, &dims[0])? {
            let (existing, path) = if positional {
                let Some(i) = crate::vm::vm_var_multidim_helpers::index_to_usize(&key) else {
                    continue;
                };
                let existing = match level.view() {
                    ValueView::Array(arr, _) => arr.items().get(i).cloned(),
                    _ => None,
                };
                (existing, format!("{var_name}[{i}]"))
            } else {
                self.validate_object_hash_index(&level, &key)?;
                let k = Value::hash_key_encode(&key);
                let existing = match level.view() {
                    ValueView::Hash(map) => map.get(k.as_str()).cloned(),
                    _ => None,
                };
                (existing, format!("{var_name}{{'{k}'}}"))
            };
            let one_item = past_one_item
                && existing.as_ref().is_some_and(|held| {
                    held.with_deref(|held| {
                        matches!(
                            held.view(),
                            ValueView::Int(_)
                                | ValueView::Str(_)
                                | ValueView::Num(_)
                                | ValueView::Rat(..)
                                | ValueView::Bool(_)
                        )
                    })
                });
            if rest.is_empty() || one_item {
                if let (Some(ty), Some(value)) = (&ty, value) {
                    self.leaf_value_check(ty, &key, positional, value)?;
                }
                continue;
            }
            let existing = existing.map(|e| e.deref_container());
            match existing {
                Some(e) if !matches!(e.view(), ValueView::Nil | ValueView::Package(..)) => {
                    self.multi_dim_store_type_check(&e, &path, rest, value, is_positional)?;
                }
                // The store makes the row itself (`prepare_jagged_write`), and
                // checks the value it puts in.
                _ if crate::value::shaped_array::jagged_array_shape(&level).is_some() => {}
                _ => {
                    // The level autovivifies here. Below a container of the
                    // declared type the check goes on; a plain one takes
                    // anything.
                    if let Some(ty) = &ty
                        && let Some(made) = self.fresh_level_of_type(ty, is_positional, &path)?
                    {
                        self.multi_dim_store_type_check(&made, &path, rest, value, is_positional)?;
                    }
                }
            }
        }
        Ok(())
    }
}

/// Whether the element a multi-dimensional store descends into was there
/// before. A store that is refused before it put anything in leaves no level
/// behind: rakudo makes the levels with the first store.
pub(super) enum MissingLevel {
    /// It was there, or the store goes into the element itself.
    Held,
    /// It was missing; an array had this many elements.
    Missing(usize),
}

impl MissingLevel {
    // Cost: O(1) expected.
    pub(super) fn of(target: &Value, key: &Value, rest: &[Value]) -> Self {
        if rest.is_empty() {
            return Self::Held;
        }
        let (held, len) = match target.view() {
            ValueView::Array(array, _) => {
                let index = crate::vm::vm_var_multidim_helpers::index_to_usize(key);
                let held = index.filter(|&i| !array.hole_at(i));
                (
                    held.and_then(|i| array.items().get(i).cloned()),
                    array.len(),
                )
            }
            ValueView::Hash(map) if map.key_type.is_none() => {
                (map.get(Value::hash_key_encode(key).as_str()).cloned(), 0)
            }
            ValueView::Hash(_) => return Self::Held,
            _ => (None, 0),
        };
        match held {
            None => Self::Missing(len),
            Some(_) => Self::Held,
        }
    }

    /// Hand on what the store below the element answered, after taking back a
    /// level that it left empty.
    // Cost: O(1); O(n) for a refused store, n = elements the array had grown by.
    pub(super) fn settle(
        self,
        target: &mut Value,
        key: &Value,
        stored: Result<Option<()>, RuntimeError>,
    ) -> Result<(), RuntimeError> {
        let (Self::Missing(len), true) = (self, stored.is_err()) else {
            return stored.map(|_| ());
        };
        let empty = |level: &Value| {
            level.with_deref(|level| match level.descalarize().view() {
                ValueView::Array(array, _) => array.is_empty(),
                ValueView::Hash(map) => map.is_empty(),
                other => matches!(other, ValueView::Nil | ValueView::Package(..)),
            })
        };
        if target.as_list_items().is_some() {
            let index = crate::vm::vm_var_multidim_helpers::index_to_usize(key);
            target.with_array_mut(|items, _| {
                if !index.and_then(|i| items.get(i)).is_none_or(empty) {
                    return;
                }
                let items = crate::value::gc_data_mut(items);
                let hole = items.array_hole_value();
                match index
                    .filter(|&i| i < len)
                    .and_then(|i| items.elem_slot_raw(i))
                {
                    Some(slot) => *slot = hole,
                    None => items.truncate(len),
                }
            });
        } else {
            let key = Value::hash_key_encode(key);
            target.with_hash_mut(|map| {
                if map.get(key.as_str()).is_some_and(empty) {
                    crate::value::gc_data_mut(map).remove(key.as_str());
                }
            });
        }
        stored.map(|_| ())
    }
}

/// How many elements a block in a subscript (`*-1`) is told `level` has: a
/// value that is no list is a list of one, also a missing one.
// Cost: O(1).
pub(super) fn level_elems(level: &Value) -> i64 {
    match level.view() {
        ValueView::Array(items, ..) => items.len() as i64,
        ValueView::Hash(_) => 0,
        _ => 1,
    }
}

/// The refusal of a store at a negative index.
// Cost: O(1).
pub(super) fn refuse_negative_index(key: &Value) -> Result<(), RuntimeError> {
    match key.with_deref(Value::as_int) {
        Some(at) if at < 0 => Err(RuntimeError::out_of_range("Index", key.clone(), "0..^Inf")),
        _ => Ok(()),
    }
}
