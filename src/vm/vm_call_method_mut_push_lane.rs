//! `@a.push($v)` on an `@` variable that is not a local of the running chunk
//! (#18274): a sub's free variable, a unit lexical read from a sub.
//!
//! A local `@a` compiles to `ArrayPush` and takes the lean local push
//! (`vm_data_push_lean.rs`, ~3.6k instructions). Any other `@a` compiles to
//! `CallMethodMut` with no target slot, whose receiver the preceding read
//! (`GetLexFree`, `GetArrayVar`) already left on the stack, and that call went
//! through the whole generic mutator dispatch -- the instance front, the pun
//! memo, the lazy-front lanes, the env-pure gate, `invoke_mut` and the by-name
//! writeback -- ~12k instructions more.
//!
//! The push itself is an append to the receiver's node, which every holder of
//! the array shares; the element semantics live on the node (its declared
//! element type, native backing, `is default`, shape), which is why a push
//! through any alias -- an `@x` parameter -- checks them there. The one
//! exception is a typed declaration that has not run yet (an `EVAL` hoisted
//! above `my Int @a`), whose type lives only in the by-name constraint record;
//! the name's constraint latch covers it. So when the
//! receiver on the stack is an ordinary `Array` node with none of those, the
//! pushed value is a plain immutable scalar, and no thread can be mutating
//! the node, the append is all there is to do: it is the lean local push's
//! commit, with the receiver taken from the stack instead of a slot. The
//! by-name writeback the generic path ends with stores back the node it
//! already holds.
//!
//! Anything else declines with the stack untouched, and the generic dispatch
//! runs unchanged as the authority on semantics.

use super::*;
use crate::value::container_lane::LaneGuard;

impl Interpreter {
    /// Append the value on top of the stack to the `Array` just below it,
    /// leaving the array on the stack as the generic `push` does, when every
    /// condition in the module docs holds. `true` = pushed; `false` =
    /// declined, stack untouched.
    // Cost: O(1) amortized (an in-place append) plus five process latches.
    pub(super) fn try_stack_receiver_array_push(&mut self, target: Symbol) -> bool {
        if !self.array_push_lane_admits_name(target) {
            return false;
        }
        let len = self.stack.len();
        if len < 2
            || !(crate::vm::vm_var_assign_element_lean::lean_store_value_is_plain(
                &self.stack[len - 1],
            ) || crate::vm::vm_data_push_lean::lean_push_value_is_plain_instance(
                &self.stack[len - 1],
            ))
        {
            return false;
        }
        let items = match self.stack[len - 2].view() {
            ValueView::Array(items, crate::value::ArrayKind::Array) => items.clone(),
            _ => return false,
        };
        // Declared after `items`, so it is released first.
        let Some(guard) = LaneGuard::node(crate::gc::Gc::as_ptr(&items) as usize) else {
            return false;
        };
        if !super::vm_array_grow_lane::is_ordinary_node(&items) {
            return false;
        }
        // ---- commit ----
        let Some(val) = self.stack.pop() else {
            return false;
        };
        // SAFETY: audited aliased in-place container write (see
        // `value::aliased_mut`), the append `exec_array_push_op` and the lean
        // local push make. No borrow into this node is live across the write:
        // `items` is a `Gc` handle and the view it came from is dropped, and
        // `guard` excludes every other thread from the node.
        let data: &mut crate::value::ArrayData = unsafe { crate::value::gc_contents_mut(&items) };
        data.push(Self::itemize_value(val));
        drop(guard);
        true
    }

    /// Whether nothing recorded under the name `target` changes what a push
    /// onto its array does.
    // Cost: O(1), five process latches.
    pub(super) fn array_push_lane_admits_name(&self, target: Symbol) -> bool {
        // A declared element type is not always on the node: a typed `@a`
        // whose `my Int @a` has not run yet (an `EVAL` hoisted above it)
        // keeps it only in the by-name constraint record. Its latch is a bit
        // test; a set bit sends the push the general way.
        !(crate::runtime::runtime_var_meta::env_type_constraint_seen_for(target)
            || crate::local_read_names::any() && target.with_str(crate::local_read_names::possible)
            || target.as_str().as_bytes().get(1) == Some(&b'*') && self.threads.shared_vars_active
            || self.types.has_any_wrap_chains())
    }
}
