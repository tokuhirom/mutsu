//! Writes to an Array that a compiled body made itself (`my @x`):
//! `@x.push(v)` and `@x[$i] = v` (ADR-22989). They are no effects: a body
//! that starts over makes its own Array again.

use super::vm_spec_body_make::MakeScope;
use super::vm_spec_body_shape::local_index;
use super::vm_spec_exec::SpecStack;
use super::vm_spec_ops::SOp;
use super::*;
use crate::value::container_lane::LaneGuard;
use crate::value::container_lock::container_node_addr;

/// The write that body op `at` makes to an Array of the body, and the body ops
/// it covers.
// Cost: O(a), a = the body's own arrays.
pub(super) fn own_array_op(
    body: &CompiledCode,
    at: usize,
    sc: &MakeScope<'_>,
) -> Option<(SOp, usize)> {
    let own = |slot: &u32| {
        sc.arrays
            .contains(slot)
            .then(|| local_index(sc.declared, *slot))?
    };
    match body.ops.get(at)? {
        OpCode::ArrayPush {
            target_slot: Some(slot),
            value_source_idx: None,
            ..
        } => {
            let k = own(slot)?;
            let sunk = matches!(
                body.ops.get(at + 1),
                Some(OpCode::SinkPop(..) | OpCode::SinkPopKeepProxy(..))
            );
            Some((SOp::OwnPush { k, keep: !sunk }, 1 + usize::from(sunk)))
        }
        OpCode::IndexAssignLocal {
            slot,
            is_positional: true,
            index_first: true,
            concat_append: false,
            element_share: false,
            ..
        } => Some((SOp::OwnElemStore(own(slot)?), 1)),
        _ => None,
    }
}

impl Interpreter {
    /// `@x.push(v)` of the value on top of `stack` into the body's own
    /// `array`, under the conditions of the frame's lean push
    /// (`try_lean_local_array_push`); `keep` leaves the Array on `stack`.
    /// `None`, with `stack` as it was, when the general push has to decide.
    // Cost: O(1) amortized.
    pub(super) fn spec_own_push(
        &self,
        array: &Value,
        keep: bool,
        stack: &mut SpecStack,
    ) -> Option<()> {
        let v = stack.peek(0)?;
        if self.types.has_any_wrap_chains()
            || !(super::vm_var_assign_element_lean::lean_store_value_is_plain(v)
                || super::vm_data_push_lean::lean_push_value_is_plain_instance(v))
        {
            return None;
        }
        // Declared after `items`, so it is released first.
        let items = plain_array_node(array)?;
        let guard = LaneGuard::node(container_node_addr(array)?)?;
        if !is_plain_node(&items) {
            return None;
        }
        let v = stack.pop()?;
        // SAFETY: audited aliased in-place container write (see
        // `value::aliased_mut`), the append the frame's lean push makes. No
        // borrow into this node is live across the write: `items` is a `Gc`
        // handle, the view it came from is dropped, and `guard` excludes
        // every other thread from the node.
        let data: &mut crate::value::ArrayData = unsafe { crate::value::gc_contents_mut(&items) };
        data.push(Self::itemize_value(v));
        drop(guard);
        if keep {
            stack.push(array.clone())?;
        }
        Some(())
    }

    /// `@x[$i] = v` (index, value on `stack`) into the body's own `array`, as
    /// the frame's lean store makes it (`vm_var_assign_element_lean`), leaving
    /// the stored value: an element, the next one, or one a little past the
    /// end, which opens a gap of holes.
    // Cost: O(1) amortized, plus O(g), g = the holes opened, at most
    // `MAX_LEAN_GAP`.
    pub(super) fn spec_own_elem_store(&self, array: &Value, stack: &mut SpecStack) -> Option<()> {
        use super::vm_var_assign_element_fast_shared::element_slot_takes_plain_store;
        use super::vm_var_assign_element_lean::{MAX_LEAN_GAP, stores_itself};
        let (i, val) = self.spec_elem_store_operands(stack)?;
        let node = container_node_addr(array)?;
        if stores_itself(&val, node)
            || (self.user_subscript_routine_may_answer(true)
                && self.plain_list_skips_user_subscript(array) != Some(true))
        {
            return None;
        }
        // Declared after `items`, so it is released first.
        let items = plain_array_node(array)?;
        let guard = LaneGuard::node(node)?;
        let opens_gap = i > items.len() && i - items.len() <= MAX_LEAN_GAP;
        if !is_plain_node(&items) || !(opens_gap || element_slot_takes_plain_store(&items, i)) {
            return None;
        }
        let stored = Self::itemize_value_for_element_store(val.clone());
        // SAFETY: audited aliased in-place container write (see
        // `value::aliased_mut`), the one the frame's lean store makes. No
        // borrow into this node is live across the write: `items` is a `Gc`
        // handle, the views it came from are dropped, and `guard` excludes
        // every other thread from the node.
        let data: &mut crate::value::ArrayData = unsafe { crate::value::gc_contents_mut(&items) };
        // The value the store replaces is released after the guard.
        let displaced = data.replace_element(i, stored);
        drop(guard);
        drop(displaced);
        stack.pop()?;
        stack.set_top(val)
    }
}

/// The node of an ordinary (not itemized) Array.
// Cost: O(1).
pub(super) fn plain_array_node(array: &Value) -> Option<crate::gc::Gc<crate::value::ArrayData>> {
    match array.view() {
        ValueView::Array(items, ArrayKind::Array) => Some(items.clone()),
        _ => None,
    }
}

/// Whether a store into the node is a plain one: no element type, default,
/// shape or role, and all its elements there.
// Cost: O(1).
pub(super) fn is_plain_node(items: &crate::value::ArrayData) -> bool {
    !(items.composition.is_composed()
        || items.has_type_meta()
        || items.has_native_backing()
        || items.default.is_some()
        || items.shape.is_some()
        || items.is_lazy()
        || items.row_view
        || items.bound_slice)
}
