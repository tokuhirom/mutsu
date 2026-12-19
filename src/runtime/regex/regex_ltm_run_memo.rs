//! Rankings an rx run has already measured (#22768's memo).
//!
//! A grammar's backtracking calls the same proto, or reaches the same `|`,
//! at the same position again and again: on Anton's Armenian benchmark nine
//! of ten NFA runs repeated one the same parse had already done. A run of a
//! [pure](super::regex_ltm_nfa::LtmNfa::pure) NFA reads nothing but the
//! subject, the position and the token definitions, so its ranking is kept
//! for the rest of the rx run: the subject is the run's own for its whole
//! length, and the entry is stamped with the token generation it was
//! measured under. A run while a left-recursion activation is live reads the
//! activation's seed, so it is neither kept nor answered from here.

use super::regex_ltm_nfa::LtmNfa;
use std::sync::Arc;

/// A ranking: each root (candidate or branch) with its rank key, best first.
pub(crate) type Ranking = Box<[(usize, (usize, usize))]>;

/// One rx run's measured rankings, by (NFA, position).
#[derive(Default)]
pub(crate) struct LtmRunMemo {
    generation: u64,
    /// Keyed by the NFA's address, which the entry's own `Arc` keeps from
    /// being reused while the entry exists.
    entries: rustc_hash::FxHashMap<(usize, usize), (Arc<LtmNfa>, Ranking)>,
}

impl LtmRunMemo {
    /// Forget every entry: a new run, over another subject.
    // Cost: O(1) when empty; O(e) otherwise, e = entries.
    pub(crate) fn clear(&mut self) {
        if !self.entries.is_empty() {
            self.entries.clear();
        }
    }

    /// Whether a ranking of `nfa` may be kept or answered from here.
    // Cost: O(1).
    fn applies(nfa: &LtmNfa) -> bool {
        nfa.pure && !super::regex_lr_state::lr_any_live()
    }

    /// The ranking of `nfa` at `pos` this run already measured.
    // Cost: O(1) expected.
    pub(super) fn get(&mut self, nfa: &Arc<LtmNfa>, pos: usize) -> Option<&[(usize, (usize, usize))]> {
        if !Self::applies(nfa) {
            return None;
        }
        let generation = super::regex_ltm_nfa::token_generation();
        if generation != self.generation {
            self.entries.clear();
            self.generation = generation;
            return None;
        }
        self.entries
            .get(&(Arc::as_ptr(nfa) as usize, pos))
            .map(|(_, ranking)| &ranking[..])
    }

    /// Keep the ranking of `nfa` at `pos`, measured under `generation` (read
    /// before the run, so a run that changed the definitions keeps nothing).
    // Cost: O(r) to copy it, r = the roots ranked.
    pub(super) fn put(
        &mut self,
        nfa: &Arc<LtmNfa>,
        pos: usize,
        generation: u64,
        ranking: &[(usize, (usize, usize))],
    ) {
        if !Self::applies(nfa) || generation != super::regex_ltm_nfa::token_generation() {
            return;
        }
        if generation != self.generation {
            self.entries.clear();
            self.generation = generation;
        }
        self.entries.insert(
            (Arc::as_ptr(nfa) as usize, pos),
            (Arc::clone(nfa), ranking.into()),
        );
    }
}
