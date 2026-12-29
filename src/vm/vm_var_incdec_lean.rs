//! The lean `%h{$k}++` / `%h{$k}--` / `++%h{$k}` / `--%h{$k}` for a declared
//! `%` local (campaign B, #19294): the word-frequency idiom.
//!
//! The four `*IncrementIndex` / `*DecrementIndex` opcodes carry the base
//! container's compile-time slot. Their dispatch wraps the step in the
//! package-body lexical seed and then tries `try_fast_hash_element_incdec`,
//! whose guards (`fast_hash_lane_root_is_env`, `plain_hash_lane_target`)
//! resolve the variable by name in env: a unit-lexical cell probe, a
//! lexsub-alias probe, an `our` mirror probe, three env reads, the readonly
//! flag and the declared constraint, ~3,000 instructions per step.
//!
//! When the running chunk declares the slot as a plain user `%` lexical, the
//! slot is the authoritative place of the hash (ADR-14632 §2.1, §2.4), and
//! this lane takes the lean element store's checks
//! (`vm_var_assign_element_lean`) instead:
//!
//! - the chunk: the slot is a plain user `%` lexical this chunk declares, not
//!   `our` or `state`, with no attribute key;
//! - no user `postcircumfix` that could answer;
//! - the variable: no `:=` pair, not readonly, no `is default`, no
//!   constraint, no sigilless alias that moves the store;
//! - the container: an ordinary `Hash` node with no type meta, typed keys,
//!   default, bare values, storage cells or pseudo-stash flag;
//! - the key and the element: a `Str` or `Int` key, and an element that is
//!   absent (it counts from `Int` 0, as the generic op does: no default and
//!   no element type, both checked above) or a plain small `Int` whose step
//!   does not overflow.
//!
//! Anything else returns `false` with the stack untouched, and the dispatch
//! runs exactly as before.

use super::vm_array_incdec_lean::stepped;
use super::vm_container_lane::LeanLane;
use super::vm_var_assign_element_lean::{LeanStoreNode, LeanStorePlace};
use super::*;

/// Step the entry `key` of `hash` in place, or insert it when it is absent; its
/// old and new value. `None`, with nothing changed, when the hash is not an
/// ordinary one or the entry is no plain `Int` or would overflow. The caller
/// holds the guard of the node.
// Cost: O(1) expected (one hash probe, then an in-place write or one insert),
// plus O(k) to copy a new key, k = key bytes.
#[inline(always)]
pub(super) fn step_hash_int(
    hash: &crate::gc::Gc<crate::value::HashData>,
    key: &str,
    increment: bool,
) -> Option<(i64, i64)> {
    if hash.has_type_meta()
        || hash.has_typed_keys()
        || hash.default.is_some()
        || hash.bare_values
        || hash.storage_cells
        || hash.pseudo_stash_6e
    {
        return None;
    }
    // SAFETY: audited aliased in-place container write (see
    // `value::aliased_mut`), the one the lean element store makes. No borrow
    // into this node is live across the write: `hash` is a `Gc` handle, and the
    // caller's guard excludes every other thread from the node. The key borrows
    // the VM stack, not the node.
    let data: &mut crate::value::HashData = unsafe { crate::value::gc_contents_mut(hash) };
    // One probe: a present entry is stepped in place, an absent one inserted.
    // Every decline below happens before anything is written.
    match data.map.get_mut(key) {
        Some(entry) => {
            // An entry some Seq or loop shares is stepped in its cell.
            let cell = super::vm_element_cell::lean_element_cell(entry);
            // A typed cell, a bind token, a Proxy, a big Int, a Bool, a Num or
            // a Str that steps by `.succ`: the generic op's.
            let old = match &cell {
                Some(cell) => cell.load().as_int(),
                None => entry.as_int(),
            }?;
            let new = stepped(old, increment)?;
            // A plain `Int` is stored as is (`itemize_for_hash_element`).
            match cell {
                Some(cell) => Value::store_through_cell(&cell, &Value::int(new)),
                None => *entry = Value::int(new),
            }
            Some((old, new))
        }
        None => {
            // No `is default` and no element type (both checked above), so an
            // absent element counts from `Int` 0, as the generic op does.
            let new = stepped(0, increment)?;
            data.map.insert(key.to_owned(), Value::int(new));
            Some((0, new))
        }
    }
}

impl Interpreter {
    /// Step the element of the `%` local in `slot` that the key on top of the
    /// stack names, leaving the old (`return_new == false`) or new value on
    /// the stack in place of the key. `true` = stepped; `false` = declined,
    /// stack untouched.
    // Cost: O(1) expected (one hash probe, then an in-place write or one
    // insert), plus O(k) to copy a new key, k = key bytes.
    fn try_lean_local_hash_incdec(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        name_idx: u32,
        increment: bool,
        return_new: bool,
    ) -> bool {
        let slot = slot as usize;
        if slot >= self.locals.len() {
            return false;
        }
        let place = if code.lean_holder_slot(slot) {
            LeanStorePlace::Holder(slot)
        } else if code.lean_hash_store_slot(slot) {
            LeanStorePlace::Slot(slot)
        } else {
            return false;
        };
        self.lean_hash_incdec_admitted(code, &place, name_idx, increment, return_new)
    }

    /// The step on the variable an increment op names: the local in `slot`,
    /// or, with no slot, the one a closure captured (#17497).
    // Cost: as `try_lean_local_hash_incdec`, plus `captured_store_place` for
    // a captured variable.
    pub(super) fn try_lean_hash_incdec(
        &mut self,
        code: &CompiledCode,
        slot: Option<u32>,
        name_idx: u32,
        increment: bool,
        return_new: bool,
    ) -> bool {
        if let Some(slot) = slot {
            return self.try_lean_local_hash_incdec(code, slot, name_idx, increment, return_new);
        }
        self.captured_store_place(code, name_idx)
            .is_some_and(|place| {
                self.lean_hash_incdec_admitted(code, &place, name_idx, increment, return_new)
            })
    }

    /// The same step on a private aggregate attribute's slot, which the
    /// op's prologue has just refreshed from the instance's cell (ADR-18356
    /// D2): the slot then holds the attribute's own hash node, and the step
    /// writes into it in place as the general op does.
    // Cost: as `try_lean_local_hash_incdec`.
    pub(super) fn try_lean_attr_hash_incdec(
        &mut self,
        code: &CompiledCode,
        slot: usize,
        name_idx: u32,
        increment: bool,
        return_new: bool,
    ) -> bool {
        if slot >= self.locals.len() || !code.is_private_aggregate_attr_slot(slot) {
            return false;
        }
        if self.attr_container_may_be_shared() {
            return false;
        }
        self.lean_hash_incdec_admitted(
            code,
            &LeanStorePlace::Slot(slot),
            name_idx,
            increment,
            return_new,
        )
    }

    /// The step's checks and commit once the variable is admitted.
    // Cost: as `try_lean_local_hash_incdec`.
    fn lean_hash_incdec_admitted(
        &mut self,
        code: &CompiledCode,
        place: &LeanStorePlace,
        name_idx: u32,
        increment: bool,
        return_new: bool,
    ) -> bool {
        if self.user_subscript_routine_may_answer(false) {
            return false;
        }
        // The key is read where it sits: every probe below takes `&self`, and
        // the hash node is reached through its own `Gc` handle, so the stack
        // is only touched once the step has committed.
        let Some(top) = self.stack.last() else {
            return false;
        };
        let top_view = top.view();
        let int_key;
        let key: &str = match &top_view {
            ValueView::Str(key) => key.as_str(),
            ValueView::Int(n) => {
                int_key = super::vm_decimal_key::DecimalKey::of(*n);
                int_key.as_str()
            }
            _ => return false,
        };
        let admitted = match place {
            LeanStorePlace::Holder(_) => self
                .lean_store_place_constraint(code, place, name_idx)
                .is_some(),
            _ => self.lean_store_variable_ok(code, place.slot(), name_idx),
        };
        if !admitted {
            return false;
        }
        // The checks below and the step run under the container's guard.
        let Some(LeanLane {
            guard,
            node: LeanStoreNode::Hash(hash),
            cell: slot_cell,
        }) = self.lean_store_place_lane(place)
        else {
            return false;
        };
        let node = crate::gc::Gc::as_ptr(&hash) as usize;
        if !self.lean_store_alias_agrees(code.const_sym(name_idx), node, slot_cell.as_ref()) {
            return false;
        }
        let Some((old, new)) = step_hash_int(&hash, key, increment) else {
            return false;
        };
        drop(guard);
        // ---- commit ----
        self.stack.pop();
        self.stack
            .push(Value::int(if return_new { new } else { old }));
        true
    }
}
