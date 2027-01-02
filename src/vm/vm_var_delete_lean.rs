//! The lean `%h{$k}:delete` for a declared `%` local (campaign B, #19294).
//!
//! `DeleteIndexNamed` carries the base container's compile-time slot. Its
//! dispatch takes an attribute-element snapshot, wraps the delete in the
//! package-body lexical seed, publishes a `%*ENV` edit, checks for a user
//! `postcircumfix`, takes the ADR-0068 structure guard, normalizes a key
//! sequence and enters the delete's home (a `:=`-bound variable's cell)
//! before `try_fast_hash_delete` resolves the variable by name in env:
//! ~7,800 instructions per delete.
//!
//! When the running chunk declares the slot as a plain user `%` lexical, none
//! of those steps can do anything, and this lane takes the lean element
//! store's checks (`vm_var_assign_element_lean`) instead:
//!
//! - the chunk: the slot is a plain user `%` lexical this chunk declares, not
//!   `our` or `state`, with no attribute key (so neither the attribute mirror
//!   nor the `%*ENV` publish applies);
//! - the structure guard is the lane's own (`vm_container_lane`);
//! - the variable: no `:=` pair, not readonly, no `is default`, no
//!   constraint, no sigilless alias that moves the delete;
//! - the container: an ordinary `Hash` node (a user `postcircumfix` only
//!   answers for an instance or a mixin) with no type meta, typed keys,
//!   default, bare values, storage cells or pseudo-stash flag;
//! - the key: a `Str` or `Int` (not a list, a `Whatever`, a range, a type
//!   object or an instance), written with `{ }`;
//! - the entry: absent, a plain value or an element container (not a bind
//!   token or a Proxy).
//!
//! It answers what `try_fast_hash_delete` answers for that shape: the removed
//! value (read through an element cell), or the `Any` type object for an
//! absent key. Anything else returns `false` with the stack untouched, and
//! the dispatch runs exactly as before.

use super::vm_container_lane::LeanLane;
use super::vm_var_assign_element_lean::LeanStoreNode;
use super::*;
use crate::value::HashData;

/// Whether deleting `key` from `hash` is a plain removal: an ordinary Hash,
/// and no deferred bind token or Proxy behind the key (the general delete's).
/// An element container (a `:=` binding, or one `.values` promoted) is
/// removed and read through, as `try_fast_hash_delete` does.
// Cost: O(1) expected (one hash probe).
pub(super) fn removes_plainly(hash: &HashData, key: &str) -> bool {
    !(hash.has_type_meta()
        || hash.has_typed_keys()
        || hash.default.is_some()
        || hash.bare_values
        || hash.storage_cells
        || hash.pseudo_stash_6e)
        && !hash
            .map
            .get(key)
            .is_some_and(|entry| entry.is_hash_entry_ref_value() || entry.is_proxy_value())
}

/// Remove `key` from a hash for which [`removes_plainly`] holds; the removed
/// entry as it was stored, or `Any` for an absent one (there is no
/// `is default` and no element type). The caller holds the guard of the node.
// Cost: O(1) expected (one removal).
pub(super) fn remove_plain_entry(hash: &crate::gc::Gc<HashData>, key: &str) -> Value {
    // SAFETY: audited aliased in-place container write (see
    // `value::aliased_mut`), the removal `try_fast_hash_delete` makes through
    // the shared node. No borrow into this node is live across the write:
    // `hash` is a `Gc` handle, and the caller's guard excludes every other
    // thread from the node. The key borrows the VM stack, not the node.
    let data: &mut HashData = unsafe { crate::value::gc_contents_mut(hash) };
    data.map
        .remove(key)
        .unwrap_or_else(|| Value::package(crate::symbol::wk::any()))
}

impl Interpreter {
    /// The slot through which a frame's `DeleteIndexNamed` or
    /// `IndexAssignExprNested` reaches its container: an attribute's is for
    /// the compiled body only (`SOp::AttrDelete`, `SOp::ChainStore`), and a
    /// frame finds the attribute by name.
    // Cost: O(1).
    pub(super) fn frame_delete_slot(code: &CompiledCode, slot: Option<u32>) -> Option<u32> {
        slot.filter(|slot| code.local_attr_key(*slot as usize).is_none())
    }

    /// Delete the entry of the `%` local in `slot` that the key on top of the
    /// stack names, leaving the removed value on the stack in place of the
    /// key. `true` = deleted; `false` = declined, stack untouched.
    // Cost: O(1) expected (one hash probe and one removal).
    pub(super) fn try_lean_local_hash_delete(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        name_idx: u32,
        kind: SubscriptKind,
    ) -> bool {
        if kind != SubscriptKind::Associative {
            return false;
        }
        let slot = slot as usize;
        if slot >= self.locals.len() || !code.lean_hash_store_slot(slot) {
            return false;
        }
        // The key is read where it sits: every probe below takes `&self`, and
        // the hash node is reached through its own `Gc` handle, so the stack
        // is only touched once the delete has committed.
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
        if !self.lean_store_variable_ok(code, slot, name_idx) {
            return false;
        }
        // The checks below and the removal run under the container's guard.
        let Some(LeanLane {
            guard,
            node: LeanStoreNode::Hash(hash),
            cell: slot_cell,
        }) = self.lean_store_slot_lane(slot)
        else {
            return false;
        };
        if !removes_plainly(&hash, key) {
            return false;
        }
        let node = crate::gc::Gc::as_ptr(&hash) as usize;
        if !self.lean_store_alias_agrees(code.const_sym(name_idx), node, slot_cell.as_ref()) {
            return false;
        }
        // ---- commit ----
        let removed = remove_plain_entry(&hash, key);
        drop(guard);
        let removed = removed.into_deref();
        self.stack.pop();
        self.stack.push(removed);
        true
    }
}
