//! The routine behind `Any`'s late positional rows (ADR-11276 §9.138):
//! `AT-POS`, `EXISTS-POS`, `ASSIGN-POS`, `BIND-POS` and `DELETE-POS` of a list
//! or array with several indices, a shaped array's bounds and a native array's
//! refusals. They were an `Array` block of `call_method_with_values`.

use super::methods::{
    multidim_assign_pos,
    multidim_at_pos, multidim_bind_pos, multidim_delete_pos, multidim_exists_pos,
    shaped_multidim_exists_pos,
};
use crate::vm::vm_shaped_bounds::{check_shaped_bounds, dimension_refusal, slot_refusal};
use super::*;
use crate::value::ValueView;

/// The positional protocol operation selected by its method row.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum ArrayPosMethod {
    At,
    Exists,
    Assign,
    Bind,
    Delete,
}


/// One of the five positional methods on a list or array; `None` when the
/// call is not one this routine answers (one index on a plain array is
/// the subscript rows').
// Cost: O(d), d = dimensions of a shaped invocant (`shaped_array_shape`)
// or indices of the call; O(1) otherwise. The element type is read off the
// container (`ArrayData::value_type`), not looked up through the env.
pub(crate) fn array_pos_late(
    target: &Value,
    method: ArrayPosMethod,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Array(items, kind) = target.view() else {
        return None;
    };
    if method == ArrayPosMethod::Bind && !kind.is_real_array() {
        return Some(Err(RuntimeError::bind_lhs()));
    }
    // Detect shaped array and native typed array properties
    let shape = crate::runtime::utils::shaped_array_shape(target);
    let is_native = items
        .value_type
        .as_deref()
        .is_some_and(crate::runtime::native_types::is_native_array_element_type);

    let refusal = match (method, &shape) {
        (ArrayPosMethod::Bind, _) => slot_refusal(target, true, args.len().saturating_sub(1)),
        (ArrayPosMethod::Delete, _) => slot_refusal(target, false, args.len()),
        (ArrayPosMethod::Assign, Some(shape)) if args.len() >= 2 => {
            let got = args.len() - 1;
            dimension_refusal("assign to", shape, is_native, got)
                .filter(|_| is_native || got < shape.len())
        }
        (ArrayPosMethod::At, Some(shape)) if is_native && args.len() > shape.len() => {
            dimension_refusal("access", shape, true, args.len())
        }
        (ArrayPosMethod::At, Some(shape)) if shape.len() == 1 && args.len() == 1 => {
            check_shaped_bounds(shape, args).err()
        }
        _ => None,
    };
    if let Some(refusal) = refusal {
        return Some(Err(refusal));
    }

    // Multi-arg *-POS methods on arrays: dig into nested arrays.
    // `BIND-POS($idx, $value)` and `ASSIGN-POS($idx, $value)` are the
    // one-index forms below.
    if args.len() >= 2
        && !(matches!(method, ArrayPosMethod::Assign | ArrayPosMethod::Bind)
            && args.len() < 3)
    {
        let answer = match method {
            ArrayPosMethod::At => shape
                .as_ref()
                .map_or(Ok(()), |shape| check_shaped_bounds(shape, args))
                .map(|()| multidim_at_pos(target, args)),
            ArrayPosMethod::Exists => Ok(Value::truth(match shape {
                Some(ref shape) if !is_native => {
                    shaped_multidim_exists_pos(target, args, shape)
                }
                _ => multidim_exists_pos(target, args),
            })),
            // Cost: O(d), d = dimensions (in place through each level's node).
            ArrayPosMethod::Assign => {
                let (indices, value) = args.split_at(args.len() - 1);
                let stored = match items.value_type.as_deref() {
                    Some(ty) if is_native => {
                        Interpreter::wrap_native_int_by_constraint(ty, value[0].clone())
                    }
                    _ => Ok(value[0].clone()),
                };
                shape
                    .as_ref()
                    .map_or(Ok(()), |shape| check_shaped_bounds(shape, indices))
                    .and_then(|()| multidim_assign_pos(target, indices, stored?))
                    .map(|_| value[0].clone())
            }
            ArrayPosMethod::Bind => {
                let (indices, value) = args.split_at(args.len() - 1);
                shape
                    .as_ref()
                    .map_or(Ok(()), |shape| check_shaped_bounds(shape, indices))
                    .and_then(|()| multidim_bind_pos(target, indices, value[0].clone()))
                    .map(|_| value[0].clone())
            }
            ArrayPosMethod::Delete => {
                shape
                    .as_ref()
                    .map_or(Ok(()), |shape| check_shaped_bounds(shape, args))
                    .and_then(|()| multidim_delete_pos(target, args))
            }
        };
        return Some(answer);
    }
    match (method, args) {
        // Cost: O(1) expected (bounds check plus an `initialized` HashSet
        // probe; a sparse array is stored densely, as in Rakudo).
        (ArrayPosMethod::Exists, [idx]) => {
            let index = super::methods::pos_index(idx);
            // An in-range slot may still be a hole — a deleted element or
            // an unassigned gap — and reporting those as existing made
            // `:exists` disagree with itself once it started dispatching
            // through EXISTS-POS (a mixin). A shaped array is no exception:
            // it is fixed-size, but `my @a[3]` starts with every slot
            // unassigned.
            Some(Ok(Value::truth(
                index.is_some_and(|i| i < items.len() && !items.hole_at(i)),
            )))
        }
        // Cost: O(1) amortized, in place through the shared node (as ASSIGN-POS).
        (ArrayPosMethod::Bind, [idx, value]) => {
            let index = super::methods::pos_index(idx);
            let Some(index) = index else {
                return Some(Err(RuntimeError::new("Cannot BIND-POS with a negative index")));
            };
            if let Some(shape) = &shape
                && let Err(e) = check_shaped_bounds(shape, std::slice::from_ref(idx))
            {
                return Some(Err(e));
            }
            // SAFETY: audited aliased in-place container write (see
            // value::aliased_mut); no borrow into the node is live.
            let data = unsafe { crate::value::gc_contents_mut(&items) };
            data.store_element(index, Value::bound_element(value.clone()));
            Some(Ok(value.clone()))
        }
        _ => None,
    }
}
