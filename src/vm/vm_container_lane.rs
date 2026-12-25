//! The container a lean lane works on, with the exclusion its access needs
//! (ADR-23783 D3): the node a declared `@`/`%` local's slot holds, in its own
//! word or inside its binding cell, and the guard over it.
//!
//! A plain user lexical has no other home a thread could reach it by
//! (ADR-16595: the name-keyed store never holds one), so the lanes need no
//! by-name question once a thread has run; they only exclude the other
//! threads that may hold the same container.

use super::vm_var_assign_element_lean::LeanStoreNode;
use super::*;
use crate::value::container_lane::LaneGuard;
use crate::value::container_lock::{container_node_addr, multi_mutator_threads_live};

/// A container as one lane access sees it. The guard is released first when
/// this drops, so a last reference to the node is never dropped under it.
pub(super) struct LeanLane {
    pub(super) guard: LaneGuard,
    pub(super) node: LeanStoreNode,
    /// The binding cell the node was reached through.
    pub(super) cell: Option<crate::gc::Gc<crate::value::ContainerCell>>,
}

impl Interpreter {
    /// The container node the slot holds -- in its own word, or inside its
    /// binding cell (a non-itemized `ContainerRef`) -- with that cell, and
    /// every other thread excluded from both. `None` for a slot that holds
    /// neither an ordinary `Array` nor a `Hash`, or when this thread holds a
    /// guard over another container.
    // Cost: O(1) (one refcount bump; one cell lock for a cell; one or two
    // stripes once a second mutator thread exists).
    #[inline(always)]
    pub(super) fn lean_store_slot_lane(&self, slot: usize) -> Option<LeanLane> {
        let word = &self.locals[slot];
        let ValueView::ContainerRef(cell) = word.view() else {
            let guard = LaneGuard::node(container_node_addr(word)?)?;
            return Some(LeanLane {
                guard,
                node: LeanStoreNode::of(word)?,
                cell: None,
            });
        };
        if word.container_ref_is_itemized() {
            return None;
        }
        let (node, guard) = if multi_mutator_threads_live() {
            let (value, guard) = LaneGuard::load_cell(&cell)?;
            (LeanStoreNode::of(&value)?, guard)
        } else {
            (LeanStoreNode::of(&*cell.lock().ok()?)?, LaneGuard::FREE)
        };
        Some(LeanLane {
            guard,
            node,
            cell: Some(crate::gc::Gc::clone(&cell)),
        })
    }

    /// Whether the name-keyed cross-thread store may stand for a container
    /// that is not a plain lexical (an attribute's `@!x`): only the general
    /// paths ask it (ADR-16595 rule 5).
    // Cost: O(1), three flag loads.
    #[inline]
    pub(super) fn named_container_may_be_shared(&self) -> bool {
        self.io.is_thread_clone()
            || self.threads.shared_vars_active
            || crate::runtime::shared_store::atomic_lane_entries_exist()
    }
}
