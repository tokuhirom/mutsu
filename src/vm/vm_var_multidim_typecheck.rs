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
                // A `Nil` resets the element; only a `:D` one, or a native
                // one (which the store itself refuses), has no reset value.
                if let (Some(ty), Some(value)) = (&ty, value)
                    && (!value.is_nil()
                        || ty.ends_with(":D")
                        || crate::runtime::native_types::is_native_array_element_type(ty))
                    && !self.declared_type_accepts(ty, value)?
                {
                    let index = crate::vm::vm_var_multidim_helpers::index_to_usize(&key)
                        .filter(|_| positional);
                    if let Some(refusal) = self.native_element_refusal(ty, value, index) {
                        return Err(refusal);
                    }
                    return Err(self.typecheck_assignment_failure(ty, value, None));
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
                    // The level autovivifies here; the fresh container is
                    // untyped, so nothing below it is checked.
                    if let Some(ty) = &ty {
                        let probe = if is_positional {
                            Value::real_array(Vec::new())
                        } else {
                            Value::hash(crate::value::ValueMap::default())
                        };
                        if !self.declared_type_accepts(ty, &probe)? {
                            return Err(self.type_check_element_failure(&path, ty, &probe));
                        }
                    }
                }
            }
        }
        Ok(())
    }
}
