//! When a TRIR chunk gives its routine back to the bytecode path, whose loop
//! kernels run an integer loop as machine code (ADR-9291).
//!
//! TRIR interprets a loop at some 20 instructions per op. A loop kernel takes
//! about one per op, but the bytecode call around it costs several times a
//! TRIR call. So a chunk whose loops are all plain integer loops counts their
//! iterations ([`TrOp::JumpBackCounted`](super::TrOp)): every entry adds
//! [`PER_ENTRY`] to a budget that every iteration takes one from. A routine
//! whose loops stay short keeps its budget and stays here; one that spends it
//! runs its next call as bytecode. If no kernel took the loop there, the
//! routine comes back for good.

use std::sync::atomic::{AtomicU32, Ordering::Relaxed};

/// The iterations per call from which the kernel wins.
const PER_ENTRY: u32 = 96;
/// The budget a chunk starts with, and the most it can save up.
const CAP: u32 = 4096;

/// No counted loop, or no kernel takes it: the chunk serves every call.
const KEEPS: u32 = u32::MAX;
/// The routine runs as bytecode for good.
const HANDED: u32 = u32::MAX - 1;
/// The first bytecode call has started; the next call looks at what it did.
const TRIED: u32 = u32::MAX - 2;

/// One chunk's budget, or its verdict once that is spent. The counts are
/// approximate when several threads run the chunk, which only moves the
/// moment of the switch.
#[derive(Debug)]
pub struct LoopHeat(AtomicU32);

impl LoopHeat {
    /// For a chunk with (`counted`) or without a counted loop.
    // Cost: O(1).
    pub fn new(counted: bool) -> Self {
        LoopHeat(AtomicU32::new(if counted { CAP } else { KEEPS }))
    }

    /// One iteration of a counted loop.
    // Cost: O(1).
    #[inline(always)]
    pub fn iterate(&self) {
        let left = self.0.load(Relaxed).wrapping_sub(1);
        if left < CAP {
            self.0.store(left, Relaxed);
        }
    }

    /// Whether the chunk serves a call that cannot see the routine's
    /// bytecode. Such a caller falls back to a call by name, which asks
    /// [`Self::admits_or_judges`].
    // Cost: O(1).
    #[inline(always)]
    pub fn admits(&self) -> bool {
        match self.0.load(Relaxed) {
            KEEPS => true,
            left @ 1..=CAP => {
                self.0.store((left + PER_ENTRY).min(CAP), Relaxed);
                true
            }
            _ => false,
        }
    }

    /// Whether the chunk serves this call, which otherwise runs as bytecode.
    /// `kernel_ran` says whether a loop kernel has run in that bytecode.
    // Cost: O(1), plus one `kernel_ran` in the life of the chunk.
    #[inline]
    pub fn admits_or_judges(&self, kernel_ran: impl FnOnce() -> bool) -> bool {
        if self.admits() {
            return true;
        }
        let (verdict, admits) = match self.0.load(Relaxed) {
            HANDED => return false,
            TRIED if kernel_ran() => (HANDED, false),
            TRIED => (KEEPS, true),
            _ if crate::jit_flag::jit_enabled() => (TRIED, false),
            _ => (KEEPS, true),
        };
        self.0.store(verdict, Relaxed);
        admits
    }
}

/// A clone is another chunk: it starts with a budget of its own.
impl Clone for LoopHeat {
    fn clone(&self) -> Self {
        LoopHeat::new(self.0.load(Relaxed) != KEEPS)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `calls` calls of `iterations` each; whether the chunk still serves.
    fn after(heat: &LoopHeat, calls: u32, iterations: u32) -> bool {
        for _ in 0..calls {
            if !heat.admits() {
                return false;
            }
            (0..iterations).for_each(|_| heat.iterate());
        }
        heat.admits()
    }

    #[test]
    fn short_loops_keep_the_chunk_and_long_ones_spend_its_budget() {
        assert!(after(&LoopHeat::new(true), 100_000, PER_ENTRY / 2));
        assert!(!after(&LoopHeat::new(true), 1, CAP));
        assert!(!after(&LoopHeat::new(true), 1000, PER_ENTRY * 2));
        assert!(after(&LoopHeat::new(false), 10, CAP));
    }

    #[test]
    fn the_first_bytecode_call_decides() {
        if !crate::jit_flag::jit_enabled() {
            return;
        }
        for kernel_ran in [true, false] {
            let heat = LoopHeat::new(true);
            assert!(!after(&heat, 1, CAP));
            assert!(!heat.admits_or_judges(|| unreachable!("nothing has run yet")));
            assert_eq!(heat.admits_or_judges(|| kernel_ran), !kernel_ran);
            assert_eq!(heat.admits(), !kernel_ran);
            assert_eq!(heat.admits_or_judges(|| unreachable!()), !kernel_ran);
        }
    }
}
