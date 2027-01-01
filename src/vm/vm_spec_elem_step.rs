//! `%h{$k}++`, `--@a[$i]` and the like in a compiled body (ADR-22989): on a
//! container the body made itself, and on the receiver's own `%` or `@`
//! attribute. The step is the frame's lean one (`step_hash_int`,
//! `step_array_int`); an element that is no plain `Int` is left to the frame.
//! `%h{$k}:delete` on the same containers is the lean lane's removal
//! (`vm_var_delete_lean`).

use super::vm_array_incdec_lean::step_array_int;
use super::vm_element_cell::lean_element_cell;
use super::vm_spec_body_make::MakeScope;
use super::vm_spec_body_shape::local_index;
use super::vm_spec_exec::{SpecRun, SpecStack};
use super::vm_spec_exec_hash::plain_hash_node;
use super::vm_spec_ops::{ElemStep, SOp};
use super::vm_spec_own_array::{is_plain_node, plain_array_node};
use super::vm_spec_run::SpecStores;
use super::vm_var_delete_lean::{remove_plain_entry, removes_plainly};
use super::vm_var_incdec_lean::step_hash_int;
use super::*;
use crate::value::container_lane::LaneGuard;
use crate::value::container_lock::container_node_addr;

/// The step that body op `at` makes to an element of a container the body
/// made or of an aggregate attribute, and the body ops it covers.
// Cost: O(d), d = the body's own containers.
pub(super) fn elem_step_op(
    body: &CompiledCode,
    at: usize,
    sc: &MakeScope<'_>,
) -> Option<(SOp, usize)> {
    let own_of = |own: &[u32], slot: u32| {
        own.contains(&slot)
            .then(|| local_index(sc.declared, slot))
            .flatten()
    };
    let attr_of = |slot: u32, sigil: char| matches!(body.local_attr_key(slot as usize), Some((_, true, s)) if s == sigil);
    let (slot, positional, up, post) = match body.ops.get(at)? {
        OpCode::DeleteIndexNamed(_, Some(slot), SubscriptKind::Associative) => {
            let op = if attr_of(*slot, '%') {
                SOp::AttrDelete(*slot)
            } else {
                SOp::OwnDelete(own_of(sc.hashes, *slot)?)
            };
            return Some((op, 1));
        }
        OpCode::PostIncrementIndex(_, Some(slot), positional) => (*slot, *positional, true, true),
        OpCode::PreIncrementIndex(_, Some(slot), positional) => (*slot, *positional, true, false),
        OpCode::PostDecrementIndex(_, Some(slot), positional) => (*slot, *positional, false, true),
        OpCode::PreDecrementIndex(_, Some(slot), positional) => (*slot, *positional, false, false),
        _ => return None,
    };
    let how = ElemStep {
        hash: !positional,
        up,
        post,
    };
    let sigil = if positional { '@' } else { '%' };
    if attr_of(slot, sigil) {
        return Some((SOp::AttrElemStep { slot, how }, 1));
    }
    let own = if positional { sc.arrays } else { sc.hashes };
    let k = own_of(own, slot)?;
    Some((SOp::OwnElemStep { k, how }, 1))
}

/// Whether the element `key` names in `held` is one the lean step takes: a
/// plain `Int`, or an absent entry of a Hash. The caller holds the guard.
// Cost: O(1) expected.
fn steps_plainly(held: &Value, key: &Value, how: ElemStep) -> bool {
    if how.hash {
        return plain_hash_node(held).is_some_and(|map| {
            super::vm_decimal_key::with_plain_key_text(key, |key| {
                Some(match map.map.get(key) {
                    Some(entry) => match lean_element_cell(entry) {
                        Some(cell) => cell.load().as_int().is_some(),
                        None => entry.as_int().is_some(),
                    },
                    None => true,
                })
            }) == Some(true)
        });
    }
    let index = key.as_int().and_then(|i| usize::try_from(i).ok());
    index
        .zip(plain_array_node(held))
        .is_some_and(|(i, items)| items.items().get(i).is_some_and(|v| v.as_int().is_some()))
}

impl Interpreter {
    /// Whether the program lets an element of `held` be stepped in place: the
    /// lean lanes' program-wide conditions.
    // Cost: O(1).
    fn spec_elem_step_ok(&self, held: &Value, how: ElemStep) -> bool {
        self.spec_element_store_ok()
            && (how.hash
                || !self.user_subscript_routine_may_answer(true)
                || self.plain_list_skips_user_subscript(held) == Some(true))
    }

    /// Step the element of the body's own `held` that the key on top of
    /// `stack` names; the old or new value replaces the key.
    // Cost: O(1) expected, plus O(k) to copy a new key, k = key bytes.
    pub(super) fn spec_own_elem_step(
        &self,
        held: &Value,
        how: ElemStep,
        stack: &mut SpecStack,
    ) -> Option<()> {
        if !self.spec_elem_step_ok(held, how) {
            return None;
        }
        let key = stack.peek(0)?;
        // Declared after the node's handle, so it is released first.
        let (old, new) = if how.hash {
            let map = plain_hash_node(held)?;
            let _guard = LaneGuard::node(container_node_addr(held)?)?;
            super::vm_decimal_key::with_plain_key_text(key, |key| step_hash_int(&map, key, how.up))?
        } else {
            let i = usize::try_from(key.as_int()?).ok()?;
            let items = plain_array_node(held)?;
            let _guard = LaneGuard::node(container_node_addr(held)?)?;
            if !is_plain_node(&items) {
                return None;
            }
            step_array_int(&items, i, how.up)?
        };
        stack.set_top(Value::int(if how.post { old } else { new }))
    }

    /// The same step on the receiver's own aggregate attribute behind local
    /// slot `slot`: an effect, made after the buffered stores. A step the
    /// frame has to make is left to it before anything is committed.
    // Cost: as `spec_own_elem_step`, beyond the commit.
    pub(super) fn spec_attr_elem_step(
        &mut self,
        run: &SpecRun<'_>,
        (slot, how): (u32, ElemStep),
        stack: &mut SpecStack,
        (stores, effected): (&mut SpecStores, &mut bool),
    ) -> Option<()> {
        let held = self.spec_attr_read(run, slot as usize)?;
        if !self.spec_elem_step_ok(&held, how) {
            return None;
        }
        {
            let _look = LaneGuard::node(container_node_addr(&held)?)?;
            if !steps_plainly(&held, stack.peek(0)?, how) {
                return None;
            }
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        self.spec_own_elem_step(&held, how, stack)
    }

    /// `%h{key}:delete` on the body's own `held`: the removed value, or `Any`,
    /// replaces the key.
    // Cost: O(1) expected.
    pub(super) fn spec_own_delete(&self, held: &Value, stack: &mut SpecStack) -> Option<()> {
        if !self.spec_element_store_ok() {
            return None;
        }
        let map = plain_hash_node(held)?;
        let removed = {
            let _guard = LaneGuard::node(container_node_addr(held)?)?;
            super::vm_decimal_key::with_plain_key_text(stack.peek(0)?, |key| {
                removes_plainly(&map, key).then(|| remove_plain_entry(&map, key))
            })?
        };
        stack.set_top(removed.into_deref())
    }

    /// The same on the receiver's own `%` attribute behind local slot `slot`:
    /// an effect, made after the buffered stores.
    // Cost: O(1) expected, beyond the commit.
    pub(super) fn spec_attr_delete(
        &mut self,
        run: &SpecRun<'_>,
        slot: u32,
        stack: &mut SpecStack,
        (stores, effected): (&mut SpecStores, &mut bool),
    ) -> Option<()> {
        let held = self.spec_attr_read(run, slot as usize)?;
        if !self.spec_element_store_ok() {
            return None;
        }
        {
            let map = plain_hash_node(&held)?;
            let _look = LaneGuard::node(container_node_addr(&held)?)?;
            super::vm_decimal_key::with_plain_key_text(stack.peek(0)?, |key| {
                removes_plainly(&map, key).then_some(())
            })?;
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        self.spec_own_delete(&held, stack)
    }
}
