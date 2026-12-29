//! `@a[$i][$j]++`, `%h<a>{$k}--`, `++$x[0]<k>[1]` on plain containers.
//!
//! The general form reads the element, steps a named temporary and stores that
//! through the same subscripts, by name each time. This lane is asked first,
//! with the root's value and the subscripts on the stack. It walks the rows,
//! which must exist and be ordinary arrays and hashes, and steps the `Int` at
//! the end in place, as the lanes for one subscript do
//! (`vm_array_incdec_lean`, `vm_var_incdec_lean`). It runs no user code, so
//! when it declines, the general form starts from a clean slate.

use super::vm_container_lane::LeanLane;
use super::vm_var_assign_element_lean::LeanStoreNode;
use super::*;

impl Interpreter {
    /// See [`crate::opcode::OpCode::StepNestedElement`].
    /// Stack: `[root, key 0, .., key n-1] → [answer, True]`, or `[Nil, False]`
    /// when declined.
    // Cost: O(n) expected, n = subscripts, plus O(k) for the keys' bytes.
    pub(super) fn exec_step_nested_element_op(
        &mut self,
        depth: u8,
        positional: u8,
        increment: bool,
        return_new: bool,
    ) {
        let depth = depth as usize;
        let base = self.stack.len().saturating_sub(depth + 1);
        let answer = self
            .nested_int_step(base, positional, increment)
            .map(|(old, new)| Value::int(if return_new { new } else { old }));
        self.stack.truncate(base);
        let stepped = answer.is_some();
        self.stack.push(answer.unwrap_or(Value::NIL));
        self.stack.push(Value::truth(stepped));
    }

    /// Step the element the keys above `self.stack[base]` name in it; its old
    /// and new value.
    // Cost: as `exec_step_nested_element_op`.
    fn nested_int_step(&self, base: usize, positional: u8, increment: bool) -> Option<(i64, i64)> {
        let (root, keys) = self.stack.get(base..)?.split_first()?;
        let (last, rows) = keys.split_last()?;
        let all = (1u8 << keys.len()) - 1;
        if (positional & all != 0 && self.user_subscript_routine_may_answer(true))
            || (positional & all != all && self.user_subscript_routine_may_answer(false))
        {
            return None;
        }
        let mut held = root.clone();
        for (at, key) in rows.iter().enumerate() {
            let lane = Self::lean_store_word_lane(&held)?;
            let row = match (&lane.node, positional >> at & 1 == 1) {
                (LeanStoreNode::Array(items), true) => {
                    if !super::vm_element_cell::array_node_served(items) {
                        return None;
                    }
                    items
                        .items()
                        .get(usize::try_from(key.as_int()?).ok()?)?
                        .clone()
                }
                (LeanStoreNode::Hash(hash), false) => {
                    if hash.has_typed_keys() || hash.pseudo_stash_6e {
                        return None;
                    }
                    super::vm_decimal_key::with_plain_key_text(key, |key| {
                        hash.map.get(key).cloned()
                    })?
                }
                _ => return None,
            };
            drop(lane);
            held = row;
        }
        let LeanLane { guard, node, .. } = Self::lean_store_word_lane(&held)?;
        let stepped = match (&node, positional >> rows.len() & 1 == 1) {
            (LeanStoreNode::Array(items), true)
                if super::vm_element_cell::array_node_served(items) =>
            {
                super::vm_array_incdec_lean::step_array_int(
                    items,
                    usize::try_from(last.as_int()?).ok()?,
                    increment,
                )
            }
            (LeanStoreNode::Hash(hash), false) => {
                super::vm_decimal_key::with_plain_key_text(last, |key| {
                    super::vm_var_incdec_lean::step_hash_int(hash, key, increment)
                })
            }
            _ => None,
        };
        drop(guard);
        stepped
    }
}
