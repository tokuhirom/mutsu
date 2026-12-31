//! The `succeed` latch (#25675): whether a unit read so far may hold a
//! `succeed`. A block with a `when` among its statements takes a `succeed` of
//! any code it runs. Its barrier asks the latch each time it runs, and costs
//! next to nothing while no program text can raise one.
//!
//! A unit read while such a block already runs comes too late for it. Only an
//! `EVAL`, a `require` or a `CompUnit` repository reads one then, so a unit
//! that mentions one of them sets the latch as well.
//!
//! Set, like [`super::static_outer_latch`], from the source text of every unit
//! before the unit is compiled. It is process-global and monotonic, and a mere
//! mention (a comment, a string) sets it, which only costs the barrier.

use std::sync::atomic::{AtomicBool, Ordering};

/// `succeed`, and what reads a unit after the program has started.
const LATE_MENTIONS: [&str; 6] = ["succeed", "EVAL", "evalfile", "require", ".need", ".load"];

// Process flag: the code that raises a `succeed` may be in any unit read later;
// a clause body names no object that could tell.
static SUCCEED_OBSERVED: AtomicBool = AtomicBool::new(false);

/// Whether some unit read so far mentions `succeed`, or may read one that does.
// Cost: O(1).
#[inline]
pub fn succeed_observed() -> bool {
    SUCCEED_OBSERVED.load(Ordering::Relaxed)
}

/// Note a unit's source text: set the latch when it mentions `succeed`, or
/// something that reads more source text while the program runs.
// Cost: O(n), n = bytes of `source` (only while the latch is still unset).
#[inline]
pub fn note_mention(source: &str) {
    if !succeed_observed() && LATE_MENTIONS.iter().any(|word| source.contains(word)) {
        SUCCEED_OBSERVED.store(true, Ordering::Relaxed);
    }
}
