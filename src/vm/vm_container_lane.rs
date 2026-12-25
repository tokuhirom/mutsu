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
        Self::lean_store_word_lane(&self.locals[slot])
    }

    /// [`Self::lean_store_slot_lane`] for the word a place holds: a local's
    /// slot, or the cell a closure captured.
    // Cost: as `lean_store_slot_lane`.
    #[inline(always)]
    pub(super) fn lean_store_word_lane(word: &Value) -> Option<LeanLane> {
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

    /// Whether the name-keyed cross-thread store may stand for the aggregate
    /// attribute `@!x` / `%!x`. Its home is the shared instance (ADR-16595
    /// rule 5): a spawn publishes no name, and every other write to the store
    /// updates an entry that exists, so only an atomic operation's own entry
    /// can carry an attribute's name.
    // Cost: O(1), one flag load.
    #[inline]
    pub(super) fn attr_container_may_be_shared(&self) -> bool {
        crate::runtime::shared_store::atomic_lane_entries_exist()
    }

    /// Whether a thread that has run may have to be asked by name for the
    /// `@`/`%` variable `name`: never for a plain lexical, whose home is its
    /// slot or its captured cell (ADR-16595), and for an attribute only as
    /// [`Self::attr_container_may_be_shared`] answers.
    // Cost: O(1), one flag load, then a prefix check.
    #[inline]
    pub(super) fn named_store_may_own(&self, name: &str) -> bool {
        self.threads.shared_vars_active
            && self.container_lane_applies(name)
            && (self.attr_container_may_be_shared()
                || !matches!(name.as_bytes().get(1), Some(b'!' | b'.')))
    }
}
