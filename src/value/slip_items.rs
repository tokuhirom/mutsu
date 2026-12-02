//! The elements a `ValueView::Slip` borrows (ADR-17658).
//!
//! A `Slip` either owns its element vector (`Value::slip`, `|@a`, a flattening
//! `map` result: an `Arc<Vec<Value>>`) or shares an `ArrayData` node
//! (`IterationBuffer.Slip`, which Rakudo builds over the buffer itself, so a
//! later push shows through). Both read as the same element slice; only the
//! storage differs.

use super::*;
use crate::value::guards::{ArcRef, GcRef};

/// Borrowed elements of a `Slip`. Dereferences to the live element slice.
#[derive(Debug)]
pub(crate) enum SlipItems<'a> {
    /// An element vector the Slip owns (shared by `Arc` with its clones).
    Owned(ArcRef<'a, Vec<Value>>),
    /// An `ArrayData` node the Slip shares with its owner (a buffer).
    Shared(GcRef<'a, ArrayData>),
}

impl std::ops::Deref for SlipItems<'_> {
    type Target = [Value];
    // Cost: O(1).
    fn deref(&self) -> &[Value] {
        match self {
            SlipItems::Owned(items) => items.as_slice(),
            SlipItems::Shared(node) => {
                let data: &ArrayData = node;
                data
            }
        }
    }
}

impl SlipItems<'_> {
    /// Whether two Slips are the same storage: the same element `Arc`, or the
    /// same shared node (`=:=` and `cas` compare Slips by this).
    // Cost: O(1).
    pub(crate) fn same_storage(&self, other: &SlipItems<'_>) -> bool {
        match (self, other) {
            (SlipItems::Owned(a), SlipItems::Owned(b)) => Arc::ptr_eq(a, b),
            (SlipItems::Shared(a), SlipItems::Shared(b)) => crate::gc::Gc::ptr_eq(a, b),
            _ => false,
        }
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
