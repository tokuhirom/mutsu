//! The `succeed` latch (#25675): whether a unit read so far may hold a
//! `succeed`. A block with a `when` among its statements takes a `succeed` of
//! any code it runs, which costs the block a barrier; no program without a
//! `succeed` pays for one.
//!
//! Set, like [`super::static_outer_latch`], from the source text of every unit
//! before the unit is compiled. It is process-global and monotonic, and a mere
//! mention (a comment, a string) sets it, which only costs the barrier.

use std::sync::atomic::{AtomicBool, Ordering};

static SUCCEED_OBSERVED: AtomicBool = AtomicBool::new(false);

/// Whether some unit read so far mentions `succeed`.
// Cost: O(1).
#[inline]
pub fn succeed_observed() -> bool {
    SUCCEED_OBSERVED.load(Ordering::Relaxed)
}

/// Note a unit's source text: set the latch when it mentions `succeed`.
// Cost: O(n), n = bytes of `source` (only while the latch is still unset).
#[inline]
pub fn note_mention(source: &str) {
    if !succeed_observed() && source.contains("succeed") {
        SUCCEED_OBSERVED.store(true, Ordering::Relaxed);
    }
}
