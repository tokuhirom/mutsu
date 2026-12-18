//! How the base-name key index (`Interpreter::fn_keys_by_base`, read through
//! [`Interpreter::fn_keys_for_base`]) fills a base name it has no entry for.
//!
//! The index started out filled lazily per base name: each miss scanned the
//! whole functions map for that one name, and a registration evicted its own
//! base name, so the next lookup of that name scanned again. That is O(r) per
//! freshly-registered name looked up, r = registered functions — which made a
//! stash `&` binding re-aliasing a multi O(r), and a `BEGIN for <&a &b ...> {
//! EXPORT::DEFAULT::{$_} = ::($_) }` re-export loop O(n·r)
//! ([#9665](https://github.com/tokuhirom/mutsu/issues/9665)).
//!
//! Now a miss can be answered for many base names by ONE scan:
//!
//! - Once the index is **complete** (an entry for every base name with a
//!   registered key, built in one pass), a miss on a base name nobody evicted
//!   means that name has no keys at all — O(1).
//! - An eviction on a complete index marks its base name **dirty**, and a miss
//!   on a dirty base name refills every dirty base name in the same single
//!   pass. Registering n names and then looking each up costs one scan, not n.
//!
//! The eviction contract callers rely on is unchanged: naming any key evicts
//! that key's whole base name (several sites name one representative key for a
//! family they rewrote). Only the refill got cheaper.
//!
//! A clear (`invalidate_fn_resolution`) drops completeness. The first miss after
//! it is still a single-name scan, exactly as before; only a second miss before
//! the next clear builds the complete index. So a program that clears the index
//! and then looks up one name, over and over, pays what it always paid, and one
//! that looks up two or more names pays for one full pass instead of one scan
//! per name.

use super::dispatch_resolve::{function_key_base_name, function_key_base_sym};
use super::*;

/// Completeness bookkeeping for `Interpreter::fn_keys_by_base`.
#[derive(Default)]
pub(crate) struct FnKeysIndexState {
    /// Every base name with a registered key has an entry, except the `dirty`
    /// ones; a base name with neither has no keys.
    complete: bool,
    /// Misses answered by a single-name scan since the last clear, while
    /// incomplete. The second one builds the complete index instead.
    cold_misses: u32,
    /// Base names evicted since the index became complete: entries unknown.
    /// Spelled as slices of interned keys, so they are `'static`.
    dirty: rustc_hash::FxHashSet<&'static str>,
    /// The registry keys the index has seen since it became complete that are
    /// not package-qualified, per base name. The qualified-name tail index
    /// lists qualified names only, so a dirty base name is refilled from it
    /// plus these (#9170).
    unqualified_by_base: rustc_hash::FxHashMap<&'static str, rustc_hash::FxHashSet<Symbol>>,
    /// Debug-only: what [`Interpreter::audit_fn_keys_base`] has already compared
    /// against a fresh scan, per base name — the functions-map version it was
    /// compared under and the very index entry that was compared. Empty (and
    /// untouched) in a release build.
    #[cfg(debug_assertions)]
    audited: rustc_hash::FxHashMap<Symbol, (u64, Arc<[Symbol]>)>,
    /// Debug-only: how many full comparisons the audit has run, so a test can
    /// pin that a repeated call does not pay for another one.
    #[cfg(debug_assertions)]
    audit_scans: u64,
}

/// A base-name key index set aside by [`crate::runtime::dispatch_state::DispatchState::take_fn_keys_index`].
pub(crate) struct SavedFnKeysIndex {
    by_base: rustc_hash::FxHashMap<Symbol, Arc<[Symbol]>>,
    state: FnKeysIndexState,
}

impl Interpreter {
    /// Debug-only staleness audit of one index entry: compare `keys` (what the
    /// index answered for `base`) with a fresh scan of the functions map, and
    /// panic on a difference — a functions-map mutation that missed its
    /// invalidation then fails CI with a located panic instead of surfacing as
    /// a silent wrong "Unknown function".
    ///
    /// The scan is O(r), r = registered functions, so it runs only when its
    /// answer could differ from the last time it ran for this base name. That
    /// is exactly when the functions map changed (a map version names one
    /// content, never two — `runtime::function_table`) or the index entry was
    /// replaced: an entry is an immutable `Arc<[Symbol]>`, so the same `Arc`
    /// under the same version compares equal to the same scan. The memo holds a
    /// clone of the audited `Arc`, which keeps its address from being reused by
    /// a different entry. Auditing on every call instead made a debug-build
    /// function call cost O(registry), which `use Test` alone puts at hundreds
    /// of routines
    /// ([#12119](https://github.com/tokuhirom/mutsu/issues/12119)).
    // Cost: O(1) expected when neither the functions map nor the entry changed
    // since the last audit of `base`; otherwise O(r), r = registered functions.
    // Debug builds only.
    #[cfg(debug_assertions)]
    pub(crate) fn audit_fn_keys_base(
        &mut self,
        name: &str,
        name_sym: Symbol,
        keys: &Arc<[Symbol]>,
    ) {
        // The caller's symbol is the base's when the name is its own base (the
        // ordinary unqualified case, as in `fn_keys_for_base_sym`): interning
        // here would be one more intern per call, which
        // `tests/named_call_intern_budget.rs` budgets.
        let base_sym = function_key_base_sym(name_sym);
        let base = base_sym.as_str();
        // The version is read BEFORE the scan: a write racing in between
        // leaves a memo under the older version, which just audits again.
        let version = self.types.routines().functions_version();
        if self
            .dispatch
            .fn_keys_index
            .audited
            .get(&base_sym)
            .is_some_and(|(v, entry)| *v == version && Arc::ptr_eq(entry, keys))
        {
            return;
        }
        self.dispatch.fn_keys_index.audit_scans += 1;
        let fresh = self.types.collect_fn_keys_for_base(base);
        let mut a: Vec<&str> = fresh.iter().map(|k| k.as_str()).collect();
        let mut b: Vec<&str> = keys.iter().map(|k| k.as_str()).collect();
        a.sort_unstable();
        b.sort_unstable();
        assert_eq!(
            a, b,
            "stale fn_keys_by_base entry for {name:?} (base {base:?}): \
             a registry functions-map mutation missed its fn_resolve_gen \
             bump — see fn_keys_for_base in dispatch_resolve.rs"
        );
        self.dispatch
            .fn_keys_index
            .audited
            .insert(base_sym, (version, keys.clone()));
    }


    /// The index's answer for `name`'s base name, read without filling it, for
    /// a `&self` caller that cannot run [`Interpreter::fn_keys_for_base`]:
    /// the entry when there is one; on a complete index (every base name with
    /// a registered key has an entry or is dirty), no keys for a clean base
    /// name and the qualified-name tail index's answer for a dirty one;
    /// `None` when only a scan of the functions map can tell. Without the
    /// complete-index answers, every `&name` read of a block-declared
    /// `my sub` -- re-registered, so dirty, on each call of the routine that
    /// declares it -- walked the whole functions map, and `use Test` alone
    /// made each such read cost its ~400 routines (#17429).
    // Cost: O(|name|) (base-name reduction, one symbol lookup, two hash
    // probes) for an indexed or clean base name; O(k + u) for a dirty one, as
    // `fn_keys_from_tail_index`; independent of the registry's size.
    pub(crate) fn peek_fn_keys_for_base(&self, name: &str) -> Option<Arc<[Symbol]>> {
        let base = function_key_base_name(name);
        let base_sym = Symbol::lookup(base)?;
        if let Some(keys) = self.dispatch.fn_keys_by_base.get(&base_sym) {
            return Some(keys.clone());
        }
        let index = &self.dispatch.fn_keys_index;
        if !index.complete {
            return None;
        }
        if index.dirty.contains(base) {
            return self.tail_index_keys(base);
        }
        Some(Arc::from([]))
    }


    /// [`Self::invalidate_fn_resolution`] for a span of registry edits whose
    /// keys the caller did not track: every memo goes, and the base-name key
    /// index evicts exactly the keys whose presence differs from `before`, so
    /// it stays complete across the span (#12026). The index records only
    /// which keys are registered, so a diff of the key sets is all it needs.
    // Cost: O(r + c), r = registered functions now and in `before`, c = memos
    // dropped.
    #[track_caller]
    pub(crate) fn invalidate_fn_resolution_since(
        &mut self,
        before: &std::collections::HashSet<Symbol>,
    ) {
        let changed: Vec<Symbol> = {
            let registry = self.types.routines();
            let functions = &registry.functions;
            functions
                .keys_materialized()
                .filter(|key| !before.contains(*key))
                .chain(before.iter().filter(|key| !functions.materialized_contains(**key)))
                .copied()
                .collect()
        };
        self.invalidate_fn_resolution_changing_keys(changed);
    }




    /// Answer a miss on `base` (not in `fn_keys_by_base`) and index the answer.
    // Cost: O(1) on a complete index for a base name nobody evicted; otherwise
    // one pass over the functions map, O(r), r = registered functions, which
    // also refills every other dirty base name.
    pub(crate) fn fill_fn_keys_base(&mut self, base: &str, base_sym: Symbol) -> Arc<[Symbol]> {
        if !self.dispatch.fn_keys_index.complete {
            self.dispatch.fn_keys_index.cold_misses += 1;
            if self.dispatch.fn_keys_index.cold_misses < 2 {
                let keys = self.types.collect_fn_keys_for_base(base);
                self.dispatch.fn_keys_by_base.insert(base_sym, keys.clone());
                return keys;
            }
            self.build_fn_keys_index(None);
        } else if let Some(&dirty_base) = self.dispatch.fn_keys_index.dirty.get(base) {
            if let Some(keys) = self.fn_keys_from_tail_index(dirty_base) {
                self.dispatch.fn_keys_index.dirty.remove(base);
                self.dispatch.fn_keys_by_base.insert(base_sym, keys.clone());
                return keys;
            }
            let dirty = std::mem::take(&mut self.dispatch.fn_keys_index.dirty);
            if dirty.len() == 1 {
                // The per-call `my sub` re-install cycle (#8314) dirties one
                // name at a time: a plain comparing scan, as cheap as before.
                let keys = self.types.collect_fn_keys_for_base(base);
                self.dispatch.fn_keys_by_base.insert(base_sym, keys.clone());
                return keys;
            }
            self.build_fn_keys_index(Some(&dirty));
        }
        // Complete and `base` is clean now: an entry, or no keys at all.
        self.dispatch
            .fn_keys_by_base
            .entry(base_sym)
            .or_insert_with(|| Arc::from([]))
            .clone()
    }

    /// `base`'s registry keys read from the qualified-name tail index
    /// (`qualified_tail_index::names_ending_in`) and the unqualified keys the
    /// index recorded for `base`, rather than a pass over the functions map,
    /// or `None` when the tail index cannot be trusted to list them all: a
    /// base name spelled with `/` or `::` anywhere (the tail index cuts a
    /// member at its first `/` and records no member holding `::`).
    ///
    /// An unqualified key reaches the record the way every key change reaches
    /// the index: its eviction names it (a family rewrite names one key of the
    /// family, and the family shares the base name). Recorded keys no longer
    /// registered are dropped here.
    // Cost: O(k + u), k = interned qualified names ending in `base`, u =
    // unqualified keys recorded for `base` (each probed once in the functions
    // map), independent of the registry's size.
    fn fn_keys_from_tail_index(&mut self, base: &'static str) -> Option<Arc<[Symbol]>> {
        let keys = self.tail_index_keys(base)?;
        // Drop the recorded unqualified keys that are no longer registered.
        let registry = crate::runtime::routine_tables::RoutinesReadGuard::new(&self.types.routines);
        let index = &mut self.dispatch.fn_keys_index;
        if let Some(unqualified) = index.unqualified_by_base.get_mut(base) {
            unqualified.retain(|key| registry.functions.contains_key(key));
            if unqualified.is_empty() {
                index.unqualified_by_base.remove(base);
            }
        }
        Some(keys)
    }

    /// The read half of [`Self::fn_keys_from_tail_index`]: the same keys, with
    /// no bookkeeping, so a `&self` reader can answer a dirty base name.
    // Cost: O(k + u), as `fn_keys_from_tail_index`.
    fn tail_index_keys(&self, base: &str) -> Option<Arc<[Symbol]>> {
        if !crate::qualified_tail_index::lists_every_name_ending_in(base) {
            return None;
        }
        let registry = self.types.routines();
        // The tail index's first read folds in every symbol interned so far,
        // which costs more than the one registry pass the caller falls back
        // to; a module load is usually that first reader (#12026).
        if crate::qualified_tail_index::tail_index_cold()
            && crate::symbol::interned_count() > registry.functions.len_materialized()
        {
            return None;
        }
        let mut keys: Vec<Symbol> = crate::qualified_tail_index::names_ending_in(base)
            .into_iter()
            .filter(|key| {
                registry.functions.contains_key(key)
                    && function_key_base_sym(*key).as_str() == base
            })
            .collect();
        if let Some(unqualified) = self.dispatch.fn_keys_index.unqualified_by_base.get(base) {
            keys.extend(
                unqualified
                    .iter()
                    .copied()
                    .filter(|key| registry.functions.contains_key(key)),
            );
        }
        Some(Arc::from(keys))
    }

    /// One pass over the functions map, (re)indexing every base name in `only`
    /// — or every base name, when `only` is `None` — and marking the index
    /// complete. A base name in `only` with no keys gets an empty entry.
    // Cost: O(r), r = registered functions.
    fn build_fn_keys_index(&mut self, only: Option<&rustc_hash::FxHashSet<&'static str>>) {
        let mut by_base: rustc_hash::FxHashMap<Symbol, Vec<Symbol>> = Default::default();
        let mut unqualified: rustc_hash::FxHashMap<&'static str, rustc_hash::FxHashSet<Symbol>> =
            Default::default();
        if let Some(only) = only {
            for base in only {
                by_base.insert(Symbol::intern(base), Vec::new());
            }
        }
        {
            let registry = self.types.routines();
            crate::vm::vm_stats::record_fn_keys_base_scan(registry.functions.len_materialized());
            for key in registry.functions.keys_materialized() {
                let base_sym = function_key_base_sym(*key);
                let base = base_sym.as_str();
                if !crate::qualified::is_qualified(*key) {
                    unqualified.entry(base).or_default().insert(*key);
                }
                match only {
                    Some(_) => {
                        if let Some(keys) = by_base.get_mut(&base_sym) {
                            keys.push(*key);
                        }
                    }
                    None => by_base.entry(base_sym).or_default().push(*key),
                }
            }
        }
        for (base, keys) in by_base {
            self.dispatch
                .fn_keys_by_base
                .insert(base, Arc::from(keys));
        }
        // A partial pass (`only`) still visits every key, so it re-derives
        // the unqualified-key record for the whole map too.
        self.dispatch.fn_keys_index.complete = true;
        self.dispatch.fn_keys_index.unqualified_by_base = unqualified;
        self.dispatch.fn_keys_index.dirty.clear();
    }
}


impl crate::runtime::dispatch_state::DispatchState {
    /// Drop `key`'s base-name entry from the index; on a complete index, mark
    /// the base name dirty so its next lookup refills it.
    // Cost: O(1) on a memo hit (base symbol and two hash probes); O(m) on
    // the first ask for this key, m = key bytes.
    pub(crate) fn evict_fn_keys_base(&mut self, key: Symbol) -> bool {
        let base_sym = function_key_base_sym(key);
        let base = base_sym.as_str();
        self.fn_family_gens.bump(base_sym);
        let evicted = self.fn_keys_by_base.remove(&base_sym).is_some();
        if self.fn_keys_index.complete {
            self.fn_keys_index.dirty.insert(base);
            if !crate::qualified::is_qualified(key) {
                self
                    .fn_keys_index
                    .unqualified_by_base
                    .entry(base)
                    .or_default()
                    .insert(key);
            }
        }
        evicted
    }

    /// Drop the whole index, completeness included.
    // Cost: O(b), b = indexed base names.
    pub(crate) fn clear_fn_keys_index(&mut self) {
        self.fn_keys_by_base.clear();
        self.fn_keys_index = FnKeysIndexState::default();
    }

    /// Set the base-name key index aside and leave an empty one, for a swap of
    /// the whole routine tables (`runtime::routine_context`): the index
    /// describes the functions map it was filled from.
    // Cost: O(1).
    pub(crate) fn take_fn_keys_index(&mut self) -> SavedFnKeysIndex {
        SavedFnKeysIndex {
            by_base: std::mem::take(&mut self.fn_keys_by_base),
            state: std::mem::take(&mut self.fn_keys_index),
        }
    }

    /// Put back an index [`Self::take_fn_keys_index`] set aside, once the
    /// tables it describes are installed again.
    // Cost: O(1) (the dropped index is freed in O(b), b = its base names).
    pub(crate) fn restore_fn_keys_index(&mut self, saved: SavedFnKeysIndex) {
        self.fn_keys_by_base = saved.by_base;
        self.fn_keys_index = saved.state;
    }
}

impl crate::runtime::type_state::TypeState {
    /// The functions map's keys now, for [`crate::runtime::Interpreter::invalidate_fn_resolution_since`].
    // Cost: O(r), r = registered functions.
    pub(crate) fn fn_key_snapshot(&self) -> std::collections::HashSet<Symbol> {
        self.routines().functions.keys_materialized().copied().collect()
    }
}

#[cfg(test)]
#[path = "fn_keys_index_tests.rs"]
mod tests;
