//! The elements a `ValueView::Slip` borrows (ADR-17658).
//!
//! A `Slip` either owns its element vector (`Value::slip`, `|@a`, a flattening
//! `map` result: an `Arc<Vec<Value>>`) or shares an `ArrayData` node
//! (`IterationBuffer.Slip`, which Rakudo builds over the buffer itself, so a
//! later push shows through). Both read as the same element slice; only the
//! storage differs.
//!
//! A shared Slip is a small node of its own ([`SlipNode`]) holding the shared
//! storage, so every `.Slip` call is a distinct object, as in rakudo:
//! `$ib.Slip === $ib.Slip` is False, and each has its own `.WHICH`
//! (maintainer decision, #17658).

use super::*;
use crate::gc::{ErasedGc, Trace};
use crate::value::guards::{ArcRef, GcRef};

/// The node behind a shared Slip: the storage it shares and its identity.
#[derive(Debug)]
pub(crate) struct SlipNode {
    /// A `List` view of the shared `ArrayData` node.
    items: Value,
    /// This Slip's `.WHICH` identity.
    pub(crate) which_id: which_id::WhichId,
}

impl SlipNode {
    /// A Slip node sharing `data`.
    // Cost: O(1).
    pub(crate) fn new(data: crate::gc::Gc<ArrayData>) -> Self {
        SlipNode {
            items: Value::array_with_kind(data, ArrayKind::List),
            which_id: Default::default(),
        }
    }

    /// The shared storage's live elements.
    // Cost: O(1).
    pub(crate) fn items(&self) -> &[Value] {
        self.items.as_list_items().unwrap_or(&[])
    }
}

impl Trace for SlipNode {
    // The shared storage is the node's single edge.
    fn trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        self.items.gc_trace(visit);
    }

    fn drop_gc_edges(&mut self) {
        self.items = Value::NIL;
    }
}

/// Borrowed elements of a `Slip`. Dereferences to the live element slice.
#[derive(Debug)]
pub(crate) enum SlipItems<'a> {
    /// An element vector the Slip owns (shared by `Arc` with its clones).
    Owned(ArcRef<'a, Vec<Value>>),
    /// A Slip node sharing its owner's storage (a buffer's).
    Shared(GcRef<'a, SlipNode>),
}

impl std::ops::Deref for SlipItems<'_> {
    type Target = [Value];
    // Cost: O(1).
    fn deref(&self) -> &[Value] {
        match self {
            SlipItems::Owned(items) => items.as_slice(),
            SlipItems::Shared(node) => node.items(),
        }
    }
}

impl SlipItems<'_> {
    /// Whether two Slips are the same object: the same element `Arc`, or the
    /// same Slip node (`=:=` and `cas` compare Slips by this).
    // Cost: O(1).
    pub(crate) fn same_storage(&self, other: &SlipItems<'_>) -> bool {
        match (self, other) {
            (SlipItems::Owned(a), SlipItems::Owned(b)) => Arc::ptr_eq(a, b),
            (SlipItems::Shared(a), SlipItems::Shared(b)) => crate::gc::Gc::ptr_eq(a, b),
            _ => false,
        }
    }

    /// Whether this is an empty owned Slip, which is the one `Empty`. A shared
    /// Slip is its own object even while its storage is empty, as in rakudo
    /// (`IterationBuffer.new.Slip === Empty` is False).
    // Cost: O(1).
    pub(crate) fn is_empty_owned(&self) -> bool {
        matches!(self, SlipItems::Owned(items) if items.is_empty())
    }

    /// The address of the Slip's storage, for an identity hash consistent
    /// with [`Self::same_storage`].
    // Cost: O(1).
    pub(crate) fn storage_addr(&self) -> usize {
        match self {
            SlipItems::Owned(items) => Arc::as_ptr(items) as usize,
            SlipItems::Shared(node) => crate::gc::Gc::as_ptr(node) as usize,
        }
    }

    /// The `Arc` an owned Slip's elements live in; `None` for a shared one.
    // Cost: O(1).
    pub(crate) fn owned_arc(&self) -> Option<&Arc<Vec<Value>>> {
        match self {
            SlipItems::Owned(items) => Some(items),
            SlipItems::Shared(_) => None,
        }
    }
}
