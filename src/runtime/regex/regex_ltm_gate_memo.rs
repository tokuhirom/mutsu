//! A per-NFA memo of what the root gates say about one character
//! (`LtmNfa::gated_ranking`).
//!
//! A proto is ranked at every position a grammar tries it, and each ranking
//! asks every candidate's gate about the character there: about a hundred
//! set lookups for a proto that a language mixin extended. Which roots a
//! character leaves viable depends on the character alone, as long as it is
//! a cluster of its own (a longer cluster is admitted by every gate) and no
//! gate reads the character before it (`FirstSet::is_mark_skewed`). Those
//! answers are remembered here, in a small direct-mapped table.

use super::regex_prefilter_firstset::FirstSet;
use std::sync::atomic::{AtomicU64, Ordering};

/// Slots of a [`GateMemo`], a power of two.
const SLOTS: usize = 64;

/// A filled slot has this bit set, so an empty slot (0) never matches.
const FILLED: u64 = 1 << 63;

/// The code for "several roots are viable".
const SEVERAL: u32 = u32::MAX;

/// What the gates leave viable at one character: `None` for several roots,
/// `Some(None)` for none, `Some(Some(i))` for root `i` alone.
pub(super) type Viable = Option<Option<usize>>;

/// The memo of one NFA. Its slots are atomics because an NFA is shared
/// between threads; a slot holds a whole answer, so a race only loses one.
pub(super) struct GateMemo {
    slots: Box<[AtomicU64]>,
}

impl GateMemo {
    /// A memo for `gates`, or `None` when some gate is mark-skewed (its
    /// answer is not a function of the character alone).
    // Cost: O(r), r = roots.
    pub(super) fn for_gates(gates: &[Option<FirstSet>]) -> Option<GateMemo> {
        if gates.iter().flatten().any(FirstSet::is_mark_skewed) {
            return None;
        }
        Some(GateMemo {
            slots: (0..SLOTS).map(|_| AtomicU64::new(0)).collect(),
        })
    }

    /// The roots that `gates` leave viable at `c`, when `c` is a cluster of
    /// its own.
    // Cost: O(1) on a hit; O(r log k) on a miss, r = roots, k = the largest
    // gate's non-ASCII list.
    pub(super) fn viable_at(&self, gates: &[Option<FirstSet>], c: char) -> Viable {
        let slot = &self.slots[(c as usize) & (SLOTS - 1)];
        let word = slot.load(Ordering::Relaxed);
        if word & FILLED != 0 && ((word >> 32) as u32 & !(1 << 31)) == c as u32 {
            return decode(word as u32);
        }
        let viable = viable_uncached(gates, c);
        slot.store(FILLED | ((c as u64) << 32) | u64::from(encode(viable)), Ordering::Relaxed);
        viable
    }
}

/// [`GateMemo::viable_at`] without the memo.
// Cost: O(r log k), as `viable_at`'s miss.
fn viable_uncached(gates: &[Option<FirstSet>], c: char) -> Viable {
    let mut viable = None;
    for (idx, gate) in gates.iter().enumerate() {
        if gate.as_ref().is_none_or(|gate| gate.contains(c)) {
            if viable.is_some() {
                return None;
            }
            viable = Some(idx);
        }
    }
    Some(viable)
}

// Cost: O(1).
fn encode(viable: Viable) -> u32 {
    match viable {
        None => SEVERAL,
        Some(None) => 0,
        // An index too large to encode reads back as "several", which only
        // sends the ranking to a run.
        Some(Some(idx)) => u32::try_from(idx + 1).unwrap_or(SEVERAL),
    }
}

// Cost: O(1).
fn decode(code: u32) -> Viable {
    match code {
        SEVERAL => None,
        0 => Some(None),
        code => Some(Some(code as usize - 1)),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn memo_agrees_with_the_gates() {
        let gates = vec![
            Some(FirstSet::single('a')),
            Some(FirstSet::single('\u{561}')),
            Some(FirstSet::single('\u{561}')),
            Some(FirstSet::single('b')),
        ];
        let memo = GateMemo::for_gates(&gates).expect("no gate is mark-skewed");
        // Twice, so the second round reads filled slots; 'a' + 64 shares a
        // slot with 'a'.
        for _ in 0..2 {
            for c in ['a', 'b', 'z', '\u{561}', char::from(b'a' + 64), '\u{562}'] {
                assert_eq!(memo.viable_at(&gates, c), viable_uncached(&gates, c), "{c:?}");
            }
        }
        assert_eq!(memo.viable_at(&gates, 'a'), Some(Some(0)));
        assert_eq!(memo.viable_at(&gates, '\u{561}'), None);
        assert_eq!(memo.viable_at(&gates, 'z'), Some(None));
    }

    #[test]
    fn a_root_without_a_gate_is_always_viable() {
        let gates = vec![None, Some(FirstSet::single('a'))];
        let memo = GateMemo::for_gates(&gates).expect("no gate is mark-skewed");
        assert_eq!(memo.viable_at(&gates, 'z'), Some(Some(0)));
        assert_eq!(memo.viable_at(&gates, 'a'), None);
    }

    #[test]
    fn a_mark_skewed_gate_has_no_memo() {
        let mut skewed = FirstSet::single('a');
        skewed.set_mark_skewed();
        assert!(GateMemo::for_gates(&[Some(skewed)]).is_none());
    }
}
