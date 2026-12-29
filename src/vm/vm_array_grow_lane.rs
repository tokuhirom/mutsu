//! `@a.push($x, $y)`, `@a.append(@b)`, `@a.unshift($x)`, `@a.prepend(@b)` and
//! their `|@b` forms on an `@` variable: the append family beyond the one
//! argument push of `vm_call_method_mut_push_lane.rs`.
//!
//! The receiver has to be what that lane takes, an ordinary `Array` node with
//! no composed role, element type, native backing, default or shape, and every added element
//! a plain scalar or an ordinary object. Adding those to the node is then all
//! the general mutator does. It takes the arguments one of two ways:
//!
//! - `push` and `unshift` add each argument, `append` and `prepend` do so too
//!   when they are given several;
//! - `append` and `prepend` of one list that is not an item, or of a `Seq`
//!   nobody else holds (`@a.append: $s.split(',')`), add its elements.
//!
//! Anything else declines with the stack untouched.

use super::*;
use crate::opcode::arg_descriptor::arg_source_entry_is_slip;
use crate::value::container_lane::LaneGuard;
use crate::value::{ArrayData, ArrayKind};

impl Interpreter {
    /// Add the `arity` arguments on top of the stack to the `Array` below
    /// them, which stays there as the answer. `true` = done; `false` =
    /// declined, stack untouched.
    // Cost: O(k) amortized, k = elements added, plus the probes.
    pub(super) fn try_stack_receiver_array_grow(
        &mut self,
        code: &CompiledCode,
        method: Symbol,
        arity: u32,
        target: Symbol,
        arg_sources_idx: Option<u32>,
    ) -> bool {
        let Some(base) = self.stack.len().checked_sub(arity as usize + 1) else {
            return false;
        };
        let items = match self.stack[base].view() {
            ValueView::Array(items, ArrayKind::Array) => items.clone(),
            _ => return false,
        };
        if !self.array_push_lane_admits_name(target)
            || !self.coherence.pending_rw_writeback_sources.is_empty()
            || self.native_lever_a_user_override_sym(&self.stack[base].clone(), method)
        {
            return false;
        }
        let one_list = crate::sym_in!(method, "append" | "prepend");
        let Some(values) = self.grown_values(code, base + 1, one_list, arg_sources_idx) else {
            return false;
        };
        // Declared after `items`, so it is released first.
        let Some(guard) = LaneGuard::node(crate::gc::Gc::as_ptr(&items) as usize) else {
            return false;
        };
        if !is_ordinary_node(&items) {
            return false;
        }
        // ---- commit ----
        self.stack.truncate(base + 1);
        // SAFETY: audited aliased in-place container write (see
        // `value::aliased_mut`), as in `try_stack_receiver_array_push`: no
        // borrow into this node is live across the write (`items` is a `Gc`
        // handle, `values` are owned), and `guard` excludes every other thread
        // from the node.
        let data: &mut ArrayData = unsafe { crate::value::gc_contents_mut(&items) };
        if crate::sym_in!(method, "unshift" | "prepend") {
            data.prepend_values(values);
        } else {
            data.extend(values);
        }
        drop(guard);
        true
    }

    /// The elements that the arguments `stack[first..]` add, or `None` when
    /// one of them is not for the lane. `one_list`: a lone list argument
    /// stands for its elements.
    // Cost: O(k), k = the elements.
    fn grown_values(
        &self,
        code: &CompiledCode,
        first: usize,
        one_list: bool,
        arg_sources_idx: Option<u32>,
    ) -> Option<Vec<Value>> {
        let args = &self.stack[first..];
        let descriptor =
            arg_sources_idx.and_then(|idx| code.constants[idx as usize].as_array_data());
        let mut values = Vec::with_capacity(args.len());
        for (i, arg) in args.iter().enumerate() {
            let slips = descriptor
                .and_then(|entries| entries.get(i))
                .is_some_and(arg_source_entry_is_slip);
            match arg.view() {
                ValueView::Slip(items) if slips => {
                    for item in items.iter() {
                        values.push(plain_element(item)?);
                    }
                }
                _ if slips => return None,
                ValueView::Array(items, ArrayKind::Array | ArrayKind::List)
                    if one_list && args.len() == 1 =>
                {
                    // Released with this arm, before the receiver's is taken.
                    let _guard = LaneGuard::node(crate::gc::Gc::as_ptr(&items) as usize)?;
                    if items.has_native_backing() || items.shape.is_some() || items.row_view {
                        return None;
                    }
                    values.reserve(items.len());
                    for item in items.iter() {
                        values.push(plain_element(item)?);
                    }
                }
                // A Seq only this call holds: nobody finds it consumed.
                ValueView::Seq(body) if one_list && args.len() == 1 && body.has_bare_values() => {
                    let body = std::sync::Arc::clone(&body);
                    if !body.is_sole_unread(2) {
                        return None;
                    }
                    let items = body.live_generation();
                    values.reserve(items.len());
                    for item in items {
                        values.push(plain_element(item)?);
                    }
                }
                // An object may be of a List subclass, whose elements count.
                _ if one_list && args.len() == 1 && arg.is_instance_value() => return None,
                _ => values.push(plain_element(arg)?),
            }
        }
        Some(values)
    }
}

/// Whether a push onto the node stores its value and does nothing else.
// Cost: O(1).
pub(super) fn is_ordinary_node(items: &ArrayData) -> bool {
    !(items.composition.is_composed()
        || items.has_type_meta()
        || items.has_native_backing()
        || items.default.is_some()
        || items.shape.is_some()
        || items.row_view
        || items.bound_slice)
}

/// What an array element made from `item` holds, when that is a plain scalar
/// or an ordinary object.
// Cost: O(1).
fn plain_element(item: &Value) -> Option<Value> {
    let value = if item.is_container_ref() {
        item.deref_container()
    } else {
        item.clone()
    };
    (super::vm_var_assign_element_lean::lean_store_value_is_plain(&value)
        || super::vm_data_push_lean::lean_push_value_is_plain_instance(&value))
    .then(|| Interpreter::itemize_value(value))
}
