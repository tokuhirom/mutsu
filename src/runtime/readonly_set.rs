//! The readonly-variable set (`readonly_vars`), split out of `runtime/mod.rs`.

use crate::ast::ReadonlyKind;
use crate::symbol::Symbol;

/// The set of read-only variable names (`readonly_vars`), and the type of a
/// snapshot taken by `save_readonly_vars`.
///
/// `Symbol`-keyed and copy-on-write: every user function call snapshots this set
/// on entry and restores it on return, so a `HashSet<String>` cost one table
/// allocation plus one heap `String` per entry *per call*. Behind an `Arc` the
/// snapshot is a refcount bump, and a mutation (`mark_readonly` /
/// `unmark_readonly`) pays a `memcpy` of `u32`s only when it actually changes
/// the set while a snapshot is alive. `Symbol` keys also replace the default
/// hasher's SipHash-over-the-name with a `u32` hash.
///
/// The value records *why* the name is readonly ([`ReadonlyKind`]), which is
/// what decides the exception an assignment through it throws.
#[derive(Clone)]
pub(crate) struct ReadonlySet {
    map: rustc_hash::FxHashMap<Symbol, ReadonlyKind>,
    /// The topic `_`'s mark, kept here instead of in `map` (#18267).
    ///
    /// Every routine call clears the caller's readonly mark on `$_` before
    /// binding its parameters (see `call_compiled_function_positional_light_at`),
    /// and the guard for that was "is the set non-empty" -- true for any program
    /// with a single readonly parameter anywhere on the stack, so the call paid a
    /// full hash `remove` that missed, on every call. This answers the question
    /// exactly, in one branch. Holding the kind here rather than in `map`
    /// also makes that unmark, and the re-mark `pop_call_frame`'s journal
    /// replay does when the call returns, free of hashing: a method call made
    /// from inside a `for` loop paid both (~266 Ir per call).
    ///
    /// Kept on the set itself rather than on the `Interpreter` so that every
    /// mutation path maintains it by construction -- including
    /// [`replay_readonly_undo`](super::replay_readonly_undo), which reaches the
    /// set through a raw pointer from a `Drop` impl and never sees the `Interpreter` at all. `map` never
    /// holds `_`; every accessor answers it from here.
    topic: Option<ReadonlyKind>,
    /// Direct-mapped *positive* cache over [`Self::map`], indexed by
    /// `sym.raw() & (READONLY_CACHE_SLOTS - 1)`.
    ///
    /// Every routine call marks each of its parameters readonly and unmarks
    /// them on return, and in the recursive/monomorphic steady state the mark
    /// is a pure no-op -- the same name is already in the set with the same
    /// kind, put there by an outer frame. Answering "already marked with this
    /// kind?" through the hash map cost a full SwissTable probe (plus, before
    /// this cache, a hash *insert*: probe, write, length bookkeeping) on the
    /// hottest call path; `bench-fib` spent ~6% of its cycles there.
    ///
    /// Invariant: an occupied slot `(s, k)` implies `map[s] == k`. A slot never
    /// implies *absence*, so a miss (empty slot, or a slot holding a different
    /// symbol that evicted this one) falls through to the map. That is what
    /// makes the cache sound under collision: an insert always overwrites its
    /// slot, and a remove only clears a slot that still names the symbol being
    /// removed -- an evicted entry simply stops being cached, it is never
    /// wrongly reported.
    ///
    /// Kept on the set itself, like [`Self::topic`], so every mutation path
    /// maintains it by construction (including the whole-set `mem::take` /
    /// assignment in `take_readonly_state` / `restore_readonly_state`, which
    /// move the cache with the map it describes). Each read re-derives the slow
    /// answer under `debug_assert`, and CI runs the whole `t/` suite on a debug
    /// binary (ADR-0014), so the invariant is checked by 3600+ files per push.
    cache: [Option<(Symbol, ReadonlyKind)>; READONLY_CACHE_SLOTS],
    /// How many of [`Self::map`]'s keys fall in each [`Self::slot`] bucket,
    /// the *negative* half of the cache: a zero count proves the symbol is not
    /// in the map, so a lookup of an unmarked name -- what every assignment's
    /// readonly check asks of a variable that is not a parameter or loop alias
    /// -- answers without hashing. Exact, not a filter that only ever fills:
    /// [`Self::insert`] counts a key the map did not hold and [`Self::remove`]
    /// uncounts one it did, and those two are the only paths that change the
    /// map. Each zero-count answer is re-derived from the map under
    /// `debug_assert`, as the positive cache's are.
    counts: [u32; READONLY_CACHE_SLOTS],
}

/// Slot count of [`ReadonlySet::cache`]. A power of two so the index is a mask.
/// Sized to hold every readonly name a realistic call stack has live at once
/// (parameters and loop aliases) without the table itself costing a cache line
/// per probe.
const READONLY_CACHE_SLOTS: usize = 64;

impl Default for ReadonlySet {
    fn default() -> Self {
        Self {
            map: rustc_hash::FxHashMap::default(),
            topic: None,
            cache: [None; READONLY_CACHE_SLOTS],
            counts: [0; READONLY_CACHE_SLOTS],
        }
    }
}

impl ReadonlySet {
    #[inline(always)]
    fn slot(sym: Symbol) -> usize {
        (sym.raw() as usize) & (READONLY_CACHE_SLOTS - 1)
    }

    #[inline]
    pub(crate) fn insert(&mut self, sym: Symbol, kind: ReadonlyKind) -> Option<ReadonlyKind> {
        if sym == crate::symbol::wk::topic() {
            return self.topic.replace(kind);
        }
        // Overwrite unconditionally: whatever this evicts stays correct in the
        // map, it merely stops being cached.
        let slot = Self::slot(sym);
        self.cache[slot] = Some((sym, kind));
        let prev = self.map.insert(sym, kind);
        if prev.is_none() {
            self.counts[slot] += 1;
        }
        prev
    }

    /// Whether no key of [`Self::map`] falls in `sym`'s bucket: a proof that
    /// `sym` is not in the map (see [`Self::counts`]).
    #[inline(always)]
    fn bucket_empty(&self, sym: Symbol) -> bool {
        let empty = self.counts[Self::slot(sym)] == 0;
        debug_assert!(
            !empty || !self.map.contains_key(&sym),
            "ReadonlySet::counts drifted from the map"
        );
        empty
    }

    #[inline]
    pub(crate) fn remove(&mut self, sym: &Symbol) -> Option<ReadonlyKind> {
        if *sym == crate::symbol::wk::topic() {
            return self.topic.take();
        }
        let slot = Self::slot(*sym);
        // Only clear a slot that still names this symbol -- a slot holding the
        // symbol that evicted it still describes a live map entry.
        if let Some((cached, _)) = self.cache[slot]
            && cached == *sym
        {
            self.cache[slot] = None;
        }
        if self.counts[slot] == 0 {
            return None;
        }
        let removed = self.map.remove(sym);
        if removed.is_some() {
            self.counts[slot] -= 1;
        }
        removed
    }

    /// Is `sym` marked with exactly `kind`? The question every parameter mark
    /// asks before doing anything, answered from the cache when it can be.
    #[inline]
    pub(crate) fn marked_with(&self, sym: Symbol, kind: ReadonlyKind) -> bool {
        if sym == crate::symbol::wk::topic() {
            return self.topic == Some(kind);
        }
        if let Some((cached, cached_kind)) = self.cache[Self::slot(sym)]
            && cached == sym
        {
            debug_assert_eq!(
                self.map.get(&sym),
                Some(&cached_kind),
                "ReadonlySet::cache drifted from the map"
            );
            return cached_kind == kind;
        }
        !self.bucket_empty(sym) && self.map.get(&sym) == Some(&kind)
    }

    #[inline]
    pub(crate) fn contains_key(&self, sym: &Symbol) -> bool {
        if *sym == crate::symbol::wk::topic() {
            return self.topic.is_some();
        }
        if let Some((cached, cached_kind)) = self.cache[Self::slot(*sym)]
            && cached == *sym
        {
            debug_assert_eq!(
                self.map.get(sym),
                Some(&cached_kind),
                "ReadonlySet::cache drifted from the map"
            );
            return true;
        }
        !self.bucket_empty(*sym) && self.map.contains_key(sym)
    }

    #[inline]
    pub(crate) fn get(&self, sym: &Symbol) -> Option<&ReadonlyKind> {
        if *sym == crate::symbol::wk::topic() {
            return self.topic.as_ref();
        }
        if self.bucket_empty(*sym) {
            return None;
        }
        self.map.get(sym)
    }

    #[inline]
    pub(crate) fn is_empty(&self) -> bool {
        self.map.is_empty() && self.topic.is_none()
    }

    /// Every marked name with its kind, in no particular order.
    // Cost: O(r), r = marked names.
    pub(crate) fn iter(&self) -> impl Iterator<Item = (Symbol, ReadonlyKind)> + '_ {
        self.map
            .iter()
            .map(|(sym, kind)| (*sym, *kind))
            .chain(self.topic.map(|kind| (crate::symbol::wk::topic(), kind)))
    }

    /// The marks that a new thread starts with: those of the constants of
    /// packages, which no scope ends (`LexicalState::mark_package_constant`).
    // Cost: O(r), r = marked names.
    pub(crate) fn package_constants(&self) -> Self {
        let mut constants = Self::default();
        for (&sym, &kind) in &self.map {
            if kind == ReadonlyKind::ImmutableValue && crate::qualified::is_qualified(sym) {
                constants.insert(sym, kind);
            }
        }
        constants
    }

    /// Is the topic `_` marked readonly? O(1), no hashing.
    #[inline]
    pub(crate) fn topic_marked(&self) -> bool {
        debug_assert!(
            !self.map.contains_key(&crate::symbol::wk::topic()),
            "ReadonlySet::map holds the topic"
        );
        self.topic.is_some()
    }
}

#[cfg(test)]
mod readonly_set_cache_tests {
    use super::{READONLY_CACHE_SLOTS, ReadonlySet};
    use crate::ast::ReadonlyKind;
    use crate::symbol::Symbol;

    /// Two distinct symbols that land in the same `ReadonlySet::cache` slot.
    /// Interned ids are assigned sequentially, so probing a few hundred names
    /// always finds a colliding pair.
    fn colliding_pair() -> (Symbol, Symbol) {
        let syms: Vec<Symbol> = (0..READONLY_CACHE_SLOTS * 4)
            .map(|i| Symbol::intern(&format!("__ro_cache_probe_{i}")))
            .collect();
        for (i, &a) in syms.iter().enumerate() {
            for &b in &syms[i + 1..] {
                if ReadonlySet::slot(a) == ReadonlySet::slot(b) {
                    return (a, b);
                }
            }
        }
        unreachable!("no colliding symbol pair among {} names", syms.len());
    }

    /// The cache is a *positive* cache: an occupied slot proves membership, an
    /// empty or evicted one proves nothing. Eviction and removal must never
    /// turn that into a wrong answer.
    #[test]
    fn an_evicted_entry_is_still_reported_from_the_map() {
        let (a, b) = colliding_pair();
        let mut set = ReadonlySet::default();
        set.insert(a, ReadonlyKind::Alias);
        set.insert(b, ReadonlyKind::Alias); // evicts `a` from the shared slot
        assert!(set.contains_key(&a), "an evicted entry is still a member");
        assert!(set.contains_key(&b));
        assert!(set.marked_with(a, ReadonlyKind::Alias));
        assert!(set.marked_with(b, ReadonlyKind::Alias));

        // Removing the evicted symbol must not clear the slot the *other*
        // symbol now owns.
        set.remove(&a);
        assert!(!set.contains_key(&a));
        assert!(set.contains_key(&b), "the evicting entry survives");
        assert!(set.marked_with(b, ReadonlyKind::Alias));

        set.remove(&b);
        assert!(!set.contains_key(&b));
        assert!(set.is_empty());
    }

    /// The topic `_` is held beside the map, not in it, and every accessor
    /// still reports it (#18267).
    #[test]
    fn the_topic_is_answered_without_the_map() {
        let topic = crate::symbol::wk::topic();
        let mut set = ReadonlySet::default();
        assert!(set.is_empty());
        assert_eq!(set.insert(topic, ReadonlyKind::Alias), None);
        assert!(!set.is_empty());
        assert!(set.topic_marked());
        assert!(set.contains_key(&topic));
        assert!(set.marked_with(topic, ReadonlyKind::Alias));
        assert_eq!(set.get(&topic), Some(&ReadonlyKind::Alias));
        assert_eq!(
            set.iter().collect::<Vec<_>>(),
            vec![(topic, ReadonlyKind::Alias)]
        );
        assert_eq!(set.remove(&topic), Some(ReadonlyKind::Alias));
        assert!(!set.topic_marked());
        assert!(set.is_empty());
    }

    /// Re-marking with a different kind must be visible through the cache.
    #[test]
    fn a_rekinded_entry_reports_the_new_kind() {
        let sym = crate::sym!("__ro_cache_rekind");
        let mut set = ReadonlySet::default();
        set.insert(sym, ReadonlyKind::Alias);
        assert!(set.marked_with(sym, ReadonlyKind::Alias));
        set.insert(sym, ReadonlyKind::Immutable);
        assert!(set.marked_with(sym, ReadonlyKind::Immutable));
        assert!(!set.marked_with(sym, ReadonlyKind::Alias));
        assert!(set.contains_key(&sym));
    }

    /// A symbol that was never inserted is not reported by a stale slot.
    #[test]
    fn a_never_inserted_symbol_is_not_a_member() {
        let (a, b) = colliding_pair();
        let mut set = ReadonlySet::default();
        set.insert(a, ReadonlyKind::Alias);
        assert!(!set.contains_key(&b), "a colliding non-member stays absent");
        assert!(!set.marked_with(b, ReadonlyKind::Alias));
    }

    /// The per-bucket key counts stay exact through re-marks, removals of
    /// absent names and removals of one of two colliding names, so an empty
    /// bucket is only ever reported for a bucket the map has no key in.
    #[test]
    fn bucket_counts_track_the_map_exactly() {
        let (a, b) = colliding_pair();
        let mut set = ReadonlySet::default();
        set.insert(a, ReadonlyKind::Alias);
        set.insert(a, ReadonlyKind::Immutable);
        assert_eq!(
            set.counts[ReadonlySet::slot(a)],
            1,
            "a re-mark is not a new key"
        );
        assert_eq!(set.remove(&b), None, "removing an absent name is a no-op");
        assert_eq!(set.counts[ReadonlySet::slot(a)], 1);
        set.insert(b, ReadonlyKind::Alias);
        assert_eq!(set.remove(&a), Some(ReadonlyKind::Immutable));
        assert!(
            set.contains_key(&b),
            "the colliding name survives its neighbour's removal"
        );
        assert_eq!(set.get(&b), Some(&ReadonlyKind::Alias));
        assert_eq!(set.remove(&b), Some(ReadonlyKind::Alias));
        assert_eq!(set.counts[ReadonlySet::slot(a)], 0);
        assert!(!set.contains_key(&a) && !set.contains_key(&b));
        assert_eq!(set.get(&a), None);
    }
}
