//! The set-once mutation counter a published lock-free snapshot of a hash node
//! is validated against (ADR-18637 S1, extended to `HashData` by #19975).
//!
//! It is unset until a cell first publishes a snapshot of the node. From then
//! on every mutable access to the node bumps it (`Trace::note_mutable_access`),
//! before the mutation. A copy of the node is a new container, so cloning
//! yields an unset counter rather than sharing the original's: otherwise a
//! write to the copy would invalidate the original's snapshot, and the copy's
//! own snapshot would be validated against the wrong node.

use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, OnceLock};

#[derive(Debug, Default)]
pub(crate) struct SnapshotVersion(OnceLock<Arc<AtomicU64>>);

impl Clone for SnapshotVersion {
    // Cost: O(1).
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl SnapshotVersion {
    /// Announce an in-place write. Unset (no snapshot was ever published of
    /// this node) costs one load. An RMW, so no bump is lost to a racing one
    /// (ADR-18637 §6.1, point 4).
    // Cost: O(1).
    #[inline]
    pub(crate) fn bump(&self) {
        if let Some(version) = self.0.get() {
            version.fetch_add(1, Ordering::AcqRel);
        }
    }

    /// The counter, if a snapshot of this node was ever published.
    // Cost: O(1).
    #[inline]
    pub(crate) fn get(&self) -> Option<&Arc<AtomicU64>> {
        self.0.get()
    }

    /// The counter, created on first use. Race-free from `&self`: two callers
    /// that race see the same `Arc`.
    // Cost: O(1).
    pub(crate) fn get_or_init(&self) -> &Arc<AtomicU64> {
        self.0.get_or_init(|| Arc::new(AtomicU64::new(0)))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_clone_starts_unset() {
        let v = SnapshotVersion::default();
        v.get_or_init();
        v.bump();
        assert_eq!(v.get().unwrap().load(Ordering::Relaxed), 1);
        assert!(v.clone().get().is_none());
    }

    #[test]
    fn an_unset_counter_ignores_bumps() {
        let v = SnapshotVersion::default();
        v.bump();
        assert_eq!(v.get_or_init().load(Ordering::Relaxed), 0);
    }
}
