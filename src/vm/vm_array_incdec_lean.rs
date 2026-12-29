//! The lean `@a[$i]++` / `@a[$i]--` / `++@a[$i]` / `--@a[$i]` for a declared
//! or captured `@` variable: the counting idiom's array form.
//!
//! The variable and the container are asked what the lean element store asks
//! (`vm_var_assign_element_lean`). The step itself is the plain one: the
//! element is an `Int`, the result does not overflow, and the array's element
//! type takes it unchanged (`vm_element_type`). An absent element, a hole, a
//! `Num`, a `Str` that steps by `.succ`, an element in a container of its own:
//! the generic op's.

use super::vm_container_lane::LeanLane;
use super::vm_element_type::ElementType;
use super::vm_var_assign_element_lean::{LeanStoreNode, LeanStorePlace};
use super::*;

/// `old` stepped by one, up or down; `None` on overflow.
// Cost: O(1).
#[inline(always)]
pub(super) fn stepped(old: i64, increment: bool) -> Option<i64> {
    if increment {
        old.checked_add(1)
    } else {
        old.checked_sub(1)
    }
}

/// Step the `Int` element `i` of `items` in place; its old and new value.
/// `None`, with nothing changed, when it is no plain `Int`, would overflow or
/// the element type does not take the result. The caller holds the guard of the
/// node and has checked its other metadata.
// Cost: O(1).
#[inline(always)]
pub(super) fn step_array_int(
    items: &crate::gc::Gc<crate::value::ArrayData>,
    i: usize,
    increment: bool,
) -> Option<(i64, i64)> {
    let old = items.items().get(i).and_then(Value::as_int)?;
    let new = stepped(old, increment)?;
    if !ElementType::of(items)?.takes(&Value::int(new)) {
        return None;
    }
    // SAFETY: audited aliased in-place container write (see
    // `value::aliased_mut`), the one the lean element store makes. No borrow
    // into this node is live across the write: `items` is a `Gc` handle, `old`
    // is a copied number, and the caller's guard excludes every other thread
    // from the node.
    let data: &mut crate::value::ArrayData = unsafe { crate::value::gc_contents_mut(items) };
    data.store_element(i, Value::int(new));
    Some((old, new))
}

impl Interpreter {
    /// Step the element that the index on top of the stack names, in the `@`
    /// local in `slot` or, with no slot, the one a closure captured. The old
    /// (`return_new == false`) or new value replaces the index. `true` =
    /// stepped; `false` = declined, stack untouched.
    // Cost: O(1).
    pub(super) fn try_lean_array_incdec(
        &mut self,
        code: &CompiledCode,
        slot: Option<u32>,
        name_idx: u32,
        increment: bool,
        return_new: bool,
    ) -> bool {
        let place = match slot {
            Some(slot) => {
                let slot = slot as usize;
                if slot >= self.locals.len() {
                    return false;
                }
                if code.lean_holder_slot(slot) {
                    LeanStorePlace::Holder(slot)
                } else if code.lean_element_store_slot(slot) {
                    LeanStorePlace::Slot(slot)
                } else {
                    return false;
                }
            }
            None => match self.captured_store_place(code, name_idx) {
                Some(place) => place,
                None => return false,
            },
        };
        if self.user_subscript_routine_may_answer(true)
            && !matches!(&place, LeanStorePlace::Slot(slot) | LeanStorePlace::Holder(slot)
                if self.user_subscripts_reject_slot(*slot))
        {
            return false;
        }
        let Some(i) = self
            .stack
            .last()
            .and_then(Value::as_int)
            .and_then(|i| usize::try_from(i).ok())
        else {
            return false;
        };
        let Some(constraint) = self.lean_store_place_constraint(code, &place, name_idx) else {
            return false;
        };
        // The checks below and the step run under the container's guard.
        let Some(LeanLane {
            guard,
            node: LeanStoreNode::Array(items),
            cell: slot_cell,
        }) = self.lean_store_place_lane(&place)
        else {
            return false;
        };
        let types_agree = match constraint {
            // `ElementType::of` below reads a held container's own type.
            None => matches!(place, LeanStorePlace::Holder(_)) || !items.has_type_meta(),
            Some(name) => items.value_type.as_deref() == Some(name.as_str()),
        };
        if !types_agree
            || items.has_native_backing()
            || items.default.is_some()
            || items.shape.is_some()
        {
            return false;
        }
        let node = crate::gc::Gc::as_ptr(&items) as usize;
        if !self.lean_store_alias_agrees(code.const_sym(name_idx), node, slot_cell.as_ref()) {
            return false;
        }
        let Some((old, new)) = step_array_int(&items, i, increment) else {
            return false;
        };
        drop(guard);
        self.stack.pop();
        self.stack
            .push(Value::int(if return_new { new } else { old }));
        true
    }
}
