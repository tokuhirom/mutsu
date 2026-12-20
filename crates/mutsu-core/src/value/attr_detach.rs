//! Which `@`/`%` attribute slots a twiddled `clone` left sharing a container.
//!
//! rakudo's `Mu.clone(*%twiddles)` runs `nqp::clone` on every attribute when
//! it gets twiddles, so the original and the clone hold two distinct `Array`
//! (or `Hash`) objects. Both still point at one reified element buffer, so a
//! `push` or an element write through either object shows in both. A whole
//! assignment (`Array.STORE`) gives the assigned object a buffer of its own,
//! and only that object sees the new contents. JSON::RPC's `self.clone(:is_batch)`
//! relies on the sharing half and Data::Dump::Tree's `self.clone(|%opts)` plus
//! `@!renderings = ()` relies on the detaching half (#19617).
//!
//! A mutsu `Array`/`Hash` value is its storage, so both objects hold the same
//! `Gc`, which gives the shared push and element writes. The detaching half
//! is this bit: a twiddled clone sets it on the slot in both objects, and the
//! next whole assignment through that slot stores a fresh container into the
//! slot instead of refilling the shared one in place
//! (`src/vm/vm_attr_detach.rs`).

use std::sync::atomic::{AtomicU64, Ordering};

/// One bit per declared slot, for the first 64 slots. A slot past that never
/// detaches: it keeps sharing on a STORE, as a twiddle-free clone does.
///
/// The bits are atomics because the original object is marked through a
/// shared reference while other holders may be reading it.
#[derive(Debug, Default)]
pub(super) struct DetachBits(AtomicU64);

impl Clone for DetachBits {
    fn clone(&self) -> Self {
        Self(AtomicU64::new(self.0.load(Ordering::Relaxed)))
    }
}

impl DetachBits {
    // Cost: O(1).
    pub(super) fn set(&self, slot: usize) {
        if slot < 64 {
            self.0.fetch_or(1u64 << slot, Ordering::Relaxed);
        }
    }

    /// Whether `slot`'s bit is set, leaving it as it is.
    // Cost: O(1).
    pub(super) fn get(&self, slot: usize) -> bool {
        slot < 64 && self.0.load(Ordering::Relaxed) & (1u64 << slot) != 0
    }

    /// Clear `slot`'s bit and say whether it was set. Only a load when it is
    /// clear, which is nearly every slot of nearly every object.
    // Cost: O(1).
    pub(super) fn take(&self, slot: usize) -> bool {
        if slot >= 64 {
            return false;
        }
        let mask = 1u64 << slot;
        self.0.load(Ordering::Relaxed) & mask != 0
            && self.0.fetch_and(!mask, Ordering::Relaxed) & mask != 0
    }

    /// Whether any slot's bit is set.
    // Cost: O(1).
    pub(super) fn any(&self) -> bool {
        self.0.load(Ordering::Relaxed) != 0
    }

    // Cost: O(1).
    pub(super) fn clear_all(&mut self) {
        *self.0.get_mut() = 0;
    }
}
