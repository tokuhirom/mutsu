//! `@a[$i;$j]` and `cas @a[$i;$j], $seen, $new` for indices that are machine
//! integers in range (#12120). Everything else is declined with nothing
//! changed, and the general walkers answer (`exec_multi_dim_index_op`,
//! `builtin_cas_array_multidim`).

use super::vm_multidim_level_read::multidim_level_elem;
use super::*;

/// The array that the variable's value or a row of it is, out of its container.
// Cost: O(1).
fn as_level(held: &Value) -> Value {
    held.deref_container().into_descalarized()
}

/// The index `dim` counts from the front, when it is a machine integer.
// Cost: O(1).
fn front_index(dim: &Value) -> Option<usize> {
    usize::try_from(dim.as_int()?).ok()
}

impl Interpreter {
    /// The plain value (a number, a string or a `Bool`) at the element that the
    /// `ndims` indices on top of the stack name in the array below them. Such a
    /// value stands below the last dimension only, so an array of more or fewer
    /// dimensions than that is declined.
    // Cost: O(d), d = `ndims`.
    pub(super) fn multi_dim_plain_read(&self, ndims: usize) -> Option<Value> {
        // One dimension is the `||` form, whose index is a list of indices.
        if ndims < 2 || self.dispatch.skip_postcircumfix_overload {
            return None;
        }
        let args = self.stack.get(self.stack.len().checked_sub(ndims + 1)?..)?;
        let (target, dims) = args.split_first()?;
        let mut level = as_level(target);
        for dim in dims {
            level = as_level(&multidim_level_elem(&level, front_index(dim)?)?.elem?);
        }
        matches!(
            level.view(),
            ValueView::Int(_) | ValueView::Num(_) | ValueView::Str(_) | ValueView::Bool(_)
        )
        .then_some(level)
    }

    /// `cas` of machine integers on an element of a two-dimensional array whose
    /// row has its cell already. As `builtin_cas_array_multidim`, it compares
    /// and stores under the lock of the row's cell, and a row that anyone else
    /// holds is copied first.
    // Cost: O(1); O(c) for a shared row of c elements.
    pub(super) fn atomic_multidim_cas(&self, start: usize) -> Option<Value> {
        let [name, array, dims, seen, new] = self.stack.get(start..)? else {
            return None;
        };
        let (seen, new) = (seen.as_int()?, new.as_int()?);
        let (row, column) = match &dims.as_array()?.0[..] {
            [row, column] => (front_index(row)?, front_index(column)?),
            _ => return None,
        };
        let name = name.as_str()?;
        if self.container_lane_applies(name) {
            return None;
        }
        let cell = crate::runtime::builtins_atomic_elem_cell::int_elem_cell(array, row, || {
            self.var_type_constraint(name).is_none()
        })?;
        let mut held = cell.lock().unwrap_or_else(|e| e.into_inner());
        let current = held.as_array()?.0.get(column)?.as_int()?;
        if current == seen {
            held.with_array_mut(|items, _| {
                items
                    .make_mut()
                    .assign_elem_through_raw(column, Value::int(new));
            })?;
        }
        Some(Value::int(current))
    }
}
