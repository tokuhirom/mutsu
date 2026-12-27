//! Writes to an Array that a compiled body made itself (`my @x`):
//! `@x.push(v)` and `@x[$i] = v` (ADR-22989). They are no effects: a body
//! that starts over makes its own Array again.

use super::vm_spec_body_make::MakeScope;
use super::vm_spec_body_shape::local_index;
use super::vm_spec_exec::{SpecRun, SpecStack};
use super::vm_spec_ops::SOp;
use super::vm_spec_run::SpecStores;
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
        let items = match array.view() {
            ValueView::Array(items, ArrayKind::Array) => items.clone(),
            _ => return None,
        };
        let guard = LaneGuard::node(container_node_addr(array)?)?;
        if items.composition.is_composed()
            || items.has_type_meta()
            || items.has_native_backing()
            || items.default.is_some()
            || items.shape.is_some()
            || items.is_lazy()
            || items.row_view
            || items.bound_slice
        {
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

    /// `@x[$i] = v` (index, value on `stack`) into an existing element of the
    /// body's own `array`, leaving the stored value.
    // Cost: O(1).
    pub(super) fn spec_own_elem_store(
        &mut self,
        run: &SpecRun<'_>,
        array: &Value,
        stack: &mut SpecStack,
        stores: &mut SpecStores,
    ) -> Option<()> {
        let (i, val) = self.spec_elem_store_operands(stack)?;
        // Nothing to commit for a write to the body's own Array.
        self.spec_store_elem(run, array, (i, val.clone()), (stores, &mut true))?;
        stack.pop()?;
        stack.set_top(val)
    }
}
