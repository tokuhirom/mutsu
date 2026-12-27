//! Trail-based capture store for the backtracking regex engine (ADR-0007).
//!
//! One mutable `RegexCaptures` per pattern-level match, owned by the engine.
//! Every mutation goes through `CapStore` methods, which push undo records
//! onto the trail; `mark()` returns the current trail length and `rewind(mark)`
//! pops records back to it, restoring the store to its state at the mark.
//!
//! Atom candidate producers return *deltas* — `RegexCaptures` values built
//! relative to an empty baseline (typically an inner engine run's output plus
//! small additions). The engine applies a candidate with `merge_delta`,
//! descends, and rewinds on backtrack, so per-step capture cost is O(delta)
//! instead of O(accumulated state).
//!
//! Thread-local side channels (`LR_MEMO`/`LR_ACTIVE`, `EAGER_CODE_BLOCKS`,
//! `PENDING_REGEX_ERROR`, goal failures) are deliberately NOT trailed: errors
//! and goal failures persist across backtracks by design.

use super::super::*;

/// Saved tail for a positional truncation (slots moved out, moved back on
/// rewind). Boxed to keep `Undo` small.
pub(super) struct PosTailRec {
    at: usize,
    slots: Vec<PosSlot>,
}

pub(super) enum Undo {
    /// Truncate the positional slots back to this length (undoes appends).
    PosLen(usize),
    /// Restore a previously truncated positional tail (truncate to `at`,
    /// then re-extend with the saved slots).
    PosTail(Box<PosTailRec>),
    /// Restore a named slot: remove the key if it was newly created, else
    /// truncate its nodes to `len` and restore the quantified flag.
    NamedTrunc {
        key: crate::symbol::Symbol,
        len: usize,
        present: bool,
        quantified: bool,
    },
    /// Truncate `hash_captures[key]` to `len`; remove a newly created key.
    HashCapTrunc {
        key: String,
        len: usize,
        present: bool,
    },
    /// Restore a `capture_alias_map` entry (None = remove).
    AliasRestore {
        key: crate::symbol::Symbol,
        prev: Option<crate::symbol::Symbol>,
    },
    CaptureStart(Option<usize>),
    CaptureEnd(Option<usize>),
    Sym(Option<crate::symbol::Symbol>),
    /// Restore the node's `make` value (None = it had none). An inline
    /// `{ make … }` runs on paths the engine later abandons, so the write is
    /// trailed like any other capture-store mutation.
    Ast(Option<Value>),
}

/// The engine's single mutable capture store + undo trail.
pub(super) struct CapStore {
    caps: RegexCaptures,
    trail: Vec<Undo>,
    /// The store of a regex of its own (a rule call, an interpolated pattern):
    /// its `:my` lexicals are not the enclosing pattern's.
    own_regex: bool,
}

impl CapStore {
    pub(super) fn new(init: RegexCaptures) -> Self {
        CapStore {
            caps: init,
            trail: Vec::new(),
            own_regex: false,
        }
    }

    /// Whose `:my` lexicals this store holds (see [`CapStore`]).
    pub(super) fn set_own_regex(&mut self, own: bool) {
        self.own_regex = own;
    }

    pub(super) fn own_regex(&self) -> bool {
        self.own_regex
    }

    /// Take over the values `newer` holds of the pattern's `:my` lexicals.
    /// There is no undo record: in rakudo they are variables of the running
    /// code, so a backtrack over the write leaves the value as it is.
    // Cost: O(1) when this store holds none or the same map, else O(v),
    // v = the lexicals of `newer`.
    pub(super) fn adopt_lexicals(&mut self, newer: Option<&std::sync::Arc<RegexVarMap>>) {
        let Some(newer) = newer else { return };
        match self.caps.regex_vars_shared() {
            Some(held) if std::sync::Arc::ptr_eq(held, newer) => {}
            None => self.caps.set_regex_vars_shared(Some(newer.clone())),
            Some(_) => {
                let held = self.caps.regex_vars_mut();
                for (name, value) in newer.iter() {
                    match held.get_mut(name) {
                        Some(slot) => *slot = value.clone(),
                        None => {
                            held.insert(name.clone(), value.clone());
                        }
                    }
                }
            }
        }
    }

    /// Replace the lexicals by those of a store that started from them.
    // Cost: O(1).
    pub(super) fn set_lexicals(&mut self, vars: Option<std::sync::Arc<RegexVarMap>>) {
        self.caps.set_regex_vars_shared(vars);
    }

    /// The lexicals, as a shared handle.
    pub(super) fn lexicals(&self) -> Option<std::sync::Arc<RegexVarMap>> {
        self.caps.regex_vars_shared().cloned()
    }

    /// A store over `init` whose undo trail reuses `trail`'s allocation (a
    /// capture level's, recycled when it closed for good).
    pub(super) fn with_trail(init: RegexCaptures, mut trail: Vec<Undo>) -> Self {
        trail.clear();
        CapStore {
            caps: init,
            trail,
            own_regex: false,
        }
    }

    /// The captures and the (spent) undo trail, consuming the store.
    pub(super) fn into_parts(self) -> (RegexCaptures, Vec<Undo>) {
        (self.caps, self.trail)
    }

    /// Start over with no captures and a match starting at `from`, keeping
    /// the trail's allocation (the compiled engine reuses one store across
    /// start positions).
    #[inline]
    pub(super) fn reset_empty(&mut self, from: usize) {
        // Exhaustive, so a new field cannot be left holding the last run's.
        let RegexCaptures {
            named,
            positional,
            from: span_from,
            to,
            capture_start,
            capture_end,
            match_from,
            ast,
            names,
            rare,
        } = &mut self.caps;
        // Each clear is guarded: a run that captured nothing, or whose
        // captures were moved out (`take_caps`), leaves them empty, and an
        // engine entry happens once per admitted start position.
        if !named.is_empty() {
            named.clear();
        }
        if !positional.is_empty() {
            positional.clear();
        }
        *span_from = 0;
        *to = 0;
        *capture_start = None;
        *capture_end = None;
        *match_from = from;
        if ast.is_some() {
            *ast = None;
        }
        *names = Default::default();
        if rare.is_some() {
            *rare = None;
        }
        if !self.trail.is_empty() {
            self.trail.clear();
        }
    }

    /// Move the accumulated captures out, leaving empty ones: the run that
    /// built them is over and the store is reset before its next use
    /// (`reset_empty`), so the result need not be a copy.
    // Cost: O(1).
    #[inline]
    pub(super) fn take_caps(&mut self) -> RegexCaptures {
        std::mem::take(&mut self.caps)
    }

    /// Read access to the accumulated captures (backrefs, code assertions,
    /// argument evaluation, pos_base reads).
    #[inline]
    /// The captures, consuming the store (its undo trail is dropped).
    pub(super) fn into_caps(self) -> RegexCaptures {
        self.caps
    }

    pub(super) fn caps(&self) -> &RegexCaptures {
        &self.caps
    }

    #[inline]
    pub(super) fn caps_mut(&mut self) -> &mut RegexCaptures {
        &mut self.caps
    }

    /// Clone the accumulated captures — used once per complete match to
    /// materialize an engine result. Nested sub-captures are `Arc`-shared, so
    /// this copies only this pattern level's own state.
    pub(super) fn snapshot(&self) -> RegexCaptures {
        self.caps.clone()
    }

    #[inline]
    pub(super) fn mark(&self) -> usize {
        self.trail.len()
    }

    /// Rewind the store to its state at `mark` by undoing records in reverse.
    pub(super) fn rewind(&mut self, mark: usize) {
        while self.trail.len() > mark {
            let rec = self.trail.pop().expect("trail entry");
            let caps = &mut self.caps;
            match rec {
                Undo::PosLen(len) => {
                    caps.positional.truncate(len);
                }
                Undo::PosTail(rec) => {
                    let r = *rec;
                    caps.positional.truncate(r.at);
                    caps.positional.extend(r.slots);
                }
                Undo::NamedTrunc {
                    key,
                    len,
                    present,
                    quantified,
                } => {
                    if !present {
                        caps.named.remove(&key);
                    } else if let Some(slot) = caps.named.get_mut(&key) {
                        slot.nodes.truncate(len);
                        slot.quantified = quantified;
                    }
                }
                Undo::HashCapTrunc { key, len, present } => {
                    if !present {
                        caps.hash_captures_mut().remove(&key);
                    } else if let Some(v) = caps.hash_captures_mut().get_mut(&key) {
                        v.truncate(len);
                    }
                }
                Undo::AliasRestore { key, prev } => match prev {
                    Some(v) => {
                        caps.capture_alias_map_mut().insert(key, v);
                    }
                    None => {
                        caps.capture_alias_map_mut().remove(&key);
                    }
                },
                Undo::CaptureStart(prev) => caps.capture_start = prev,
                Undo::CaptureEnd(prev) => caps.capture_end = prev,
                Undo::Sym(prev) => caps.set_sym(prev),
                Undo::Ast(prev) => caps.ast = prev,
            }
        }
    }

    /// Record the current positional length so appends since this point can
    /// be undone by truncation.
    fn record_pos_lens(&mut self) {
        self.trail.push(Undo::PosLen(self.caps.positional.len()));
    }

    fn record_hash_cap_key(&mut self, key: &str) {
        let (len, present) = match self.caps.hash_captures().get(key) {
            Some(v) => (v.len(), true),
            None => (0, false),
        };
        self.trail.push(Undo::HashCapTrunc {
            key: key.to_string(),
            len,
            present,
        });
    }

    /// Apply a candidate delta (a `RegexCaptures` built relative to an empty
    /// baseline) to the store, recording undo. Merges exactly the fields the
    /// old by-value merge paths handled: named/named_subcaps/named_quantified,
    /// capture_alias_map, the positional slots, hash_captures,
    /// regex_vars, capture markers, and sym. The
    /// per-level metadata (from/to/match_from) are intentionally NOT merged.
    pub(super) fn merge_delta(&mut self, mut delta: RegexCaptures) {
        for (k, v) in delta.named.drain() {
            // One probe of `named`, not two: the undo record wants exactly the
            // slot state the probe below hands out.
            let (present, slot) = self.caps.named.slot_entry(k);
            self.trail.push(Undo::NamedTrunc {
                key: k,
                len: slot.nodes.len(),
                present,
                quantified: slot.quantified,
            });
            slot.nodes.extend(v.nodes);
            slot.quantified |= v.quantified;
        }
        if !delta.positional.is_empty() {
            self.record_pos_lens();
            self.caps.positional.append(&mut delta.positional);
        }
        // Aliases, hash captures and `:my` lexicals all live in the delta's cold
        // payload (`RareCaps`), allocated on first write. A delta that never
        // wrote one has nothing to merge, and the three `take_*` calls below
        // would each build an empty map, iterate it and prune the absent payload
        // — per merged candidate, on the hottest path in the matcher.
        if delta.has_rare() {
            for (k, v) in delta.take_capture_alias_map() {
                self.insert_alias(k, v);
            }
            for (k, v) in delta.take_hash_captures() {
                self.record_hash_cap_key(&k);
                self.caps
                    .hash_captures_mut()
                    .entry(k)
                    .or_default()
                    .extend(v);
            }
            self.adopt_lexicals(delta.regex_vars_shared());
        }
        if delta.capture_start.is_some() {
            self.trail.push(Undo::CaptureStart(self.caps.capture_start));
            self.caps.capture_start = delta.capture_start;
        }
        if delta.capture_end.is_some() {
            self.trail.push(Undo::CaptureEnd(self.caps.capture_end));
            self.caps.capture_end = delta.capture_end;
        }
        if delta.sym().is_some() {
            self.trail.push(Undo::Sym(self.caps.take_sym()));
            self.caps.set_sym(delta.take_sym());
        }
        // An inline `{ make … }` in this pattern (or in a `[ … ]` group / `|`
        // branch of it, whose captures merge into this level) sets the value of
        // the rule node being matched. Last write wins, as in raku.
        if delta.ast.is_some() {
            self.trail.push(Undo::Ast(self.caps.ast.take()));
            self.caps.ast = delta.ast;
        }
    }

    /// Append one span-bearing entry under a capture name.
    pub(super) fn push_named_node(&mut self, key: &str, sub: Arc<CapNode>) {
        self.push_named_node_sym(crate::symbol::Symbol::intern(key), sub);
    }

    /// [`Self::push_named_node`] for an already interned name.
    // Cost: O(n) amortized, n = the names this level has filed.
    pub(super) fn push_named_node_sym(&mut self, key: crate::symbol::Symbol, sub: Arc<CapNode>) {
        let (present, slot) = self.caps.named.slot_entry(key);
        self.trail.push(Undo::NamedTrunc {
            key,
            len: slot.nodes.len(),
            present,
            quantified: slot.quantified,
        });
        slot.nodes.push(sub);
    }

    /// Set the node's `make` value (last write wins, as in raku).
    // Cost: O(1).
    pub(super) fn set_ast(&mut self, ast: Value) {
        self.trail.push(Undo::Ast(self.caps.ast.replace(ast)));
    }

    /// Mark a name as quantified (renders as an Array even for 0/1 entries).
    pub(super) fn insert_named_quantified(&mut self, name: String) {
        self.insert_named_quantified_sym(crate::symbol::Symbol::intern(&name));
    }

    /// [`Self::insert_named_quantified`] for an already interned name.
    // Cost: O(n), n = the names this level has filed.
    pub(super) fn insert_named_quantified_sym(&mut self, name: crate::symbol::Symbol) {
        let (present, slot) = self.caps.named.slot_entry(name);
        if !slot.quantified {
            let len = slot.nodes.len();
            slot.quantified = true;
            self.trail.push(Undo::NamedTrunc {
                key: name,
                len,
                present,
                quantified: false,
            });
        }
    }

    /// Mark quantified every name in `names` and every name filed under since
    /// the trail stood at `since` — what folding those filings' own capture
    /// levels into this one would have marked (a separated quantifier's
    /// iterations, ADR-10488 D3).
    // Cost: O(t + (k + m)·n), t = the trail entries since `since`, k = those
    // that file a name, m = `names`, n = the names this level has filed.
    pub(super) fn mark_filed_quantified(&mut self, since: usize, names: &[crate::symbol::Symbol]) {
        for &name in names {
            self.insert_named_quantified_sym(name);
        }
        let end = self.trail.len();
        for i in since.min(end)..end {
            if let Undo::NamedTrunc { key, .. } = self.trail[i] {
                self.insert_named_quantified_sym(key);
            }
        }
    }

    pub(super) fn insert_alias(&mut self, key: crate::symbol::Symbol, val: crate::symbol::Symbol) {
        let prev = self.caps.capture_alias_map_mut().insert(key, val);
        self.trail.push(Undo::AliasRestore { key, prev });
    }

    pub(super) fn push_hash_capture(&mut self, key: &str, entry: (String, Option<String>)) {
        self.record_hash_cap_key(key);
        self.caps
            .hash_captures_mut()
            .entry(key.to_string())
            .or_default()
            .push(entry);
    }

    /// Append one positional slot.
    pub(super) fn push_positional(&mut self, slot: PosSlot) {
        self.record_pos_lens();
        self.caps.positional.push(slot);
    }

    /// Truncate the positional slots to `to`, saving the removed tail so
    /// rewind can restore it (the `$<name>=(...)` alias surgery drops
    /// the group's auto-positional entry).
    pub(super) fn truncate_positional(&mut self, to: usize) {
        let slots = split_off_clamped(&mut self.caps.positional, to);
        self.trail.push(Undo::PosTail(Box::new(PosTailRec {
            at: self.caps.positional.len(),
            slots,
        })));
    }

    /// Trailed `reserve_nil_capture_slots` (unmatched `(x)?` Nil/empty-list
    /// reservation — see [`super::regex_helpers::capture_group_list_flags`]
    /// for what each `flags` entry means).
    pub(super) fn reserve_nil(&mut self, flags: &[bool]) {
        if flags.is_empty() {
            return;
        }
        self.record_pos_lens();
        super::regex_helpers::reserve_nil_capture_slots(&mut self.caps, flags);
    }

    /// Whether a slot from `base_len` on that `flags` marks as a list is
    /// still a single capture.
    // Cost: O(s), s = the entries of `flags`.
    pub(super) fn has_unlisted_slot(&self, base_len: usize, flags: &[bool]) -> bool {
        self.caps.positional[base_len..]
            .iter()
            .zip(flags)
            .any(|(slot, &list)| list && slot.quantified.is_none())
    }

    /// Trailed: make a list of every slot from `base_len` on that `flags`
    /// marks as one: of its capture, or empty for one that did not match.
    // Cost: O(s), s = the slots from `base_len` on.
    pub(super) fn list_slots(&mut self, base_len: usize, flags: &[bool]) {
        let slots = split_off_clamped(&mut self.caps.positional, base_len);
        let rec = PosTailRec {
            at: self.caps.positional.len(),
            slots,
        };
        for (i, slot) in rec.slots.iter().enumerate() {
            let list = flags.get(i) == Some(&true) && slot.quantified.is_none();
            self.caps.positional.push(if list {
                let mut entries = Vec::new();
                if !slot.nil {
                    slot.push_entries_to(&mut entries);
                }
                PosSlot::folded(entries)
            } else {
                slot.clone()
            });
        }
        self.trail.push(Undo::PosTail(Box::new(rec)));
    }

    /// Trailed `fold_quantified_captures`: save the unfolded tail, then fold.
    pub(super) fn fold_quantified(&mut self, base_len: usize, stride: usize, fold_single: bool) {
        if stride == 0 {
            return;
        }
        // Save the whole tail from base_len so rewind can restore the
        // unfolded state exactly, then re-extend with clones for fold to
        // consume. Rewind truncates to the cut point (removing whatever fold
        // produced above it) and re-extends the saved tail.
        let slots = split_off_clamped(&mut self.caps.positional, base_len);
        let rec = PosTailRec {
            at: self.caps.positional.len(),
            slots,
        };
        self.caps.positional.extend(rec.slots.iter().cloned());
        self.trail.push(Undo::PosTail(Box::new(rec)));
        super::regex_helpers::fold_quantified_captures(
            &mut self.caps,
            base_len,
            stride,
            fold_single,
        );
    }
}

/// `Vec::split_off` clamped: splitting at an index past the end returns empty.
fn split_off_clamped<T>(v: &mut Vec<T>, at: usize) -> Vec<T> {
    if at >= v.len() {
        Vec::new()
    } else {
        v.split_off(at)
    }
}

#[cfg(test)]
mod tests {
    use super::super::super::{NamedSlot, PosSlot, RegexCaptures};
    use super::CapStore;
    

    fn store_with_base() -> CapStore {
        let mut init = RegexCaptures::default();
        init.positional.push(PosSlot::span(0, 1));
        init.named
            .slot_mut(crate::sym!("x"))
            .merge(NamedSlot::leaf(0, 1));
        CapStore::new(init)
    }

    fn assert_base(store: &CapStore) {
        assert_eq!(store.caps().positional.len(), 1);
        assert_eq!(
            (
                store.caps().positional[0].from,
                store.caps().positional[0].to
            ),
            (0, 1)
        );
        assert_eq!(store.caps().named.len(), 1);
        let x = crate::sym!("x");
        assert_eq!(store.caps().named[&x].nodes.len(), 1);
        assert!(!store.caps().named[&x].quantified);
        assert!(store.caps().capture_start.is_none());
        assert!(store.caps().sym().is_none());
    }

    #[test]
    fn merge_delta_rewind_roundtrip() {
        let mut store = store_with_base();
        let m = store.mark();
        let mut delta = RegexCaptures::default();
        delta.positional.push(PosSlot::span(1, 2));
        delta
            .named
            .slot_mut(crate::sym!("x"))
            .merge(NamedSlot::leaf(2, 3));
        let y = delta.named.slot_mut(crate::sym!("y"));
        y.merge(NamedSlot::leaf(3, 4));
        y.quantified = true;
        delta.capture_start = Some(3);
        delta.set_sym(Some(crate::sym!("s")));
        store.merge_delta(delta);
        assert_eq!(store.caps().positional.len(), 2);
        let x = crate::sym!("x");
        let y = crate::sym!("y");
        assert_eq!(store.caps().named[&x].nodes.len(), 2);
        assert_eq!(store.caps().named[&y].nodes.len(), 1);
        assert!(store.caps().named[&y].quantified);
        assert_eq!(store.caps().capture_start, Some(3));
        assert_eq!(store.caps().sym(), Some(crate::sym!("s")));
        store.rewind(m);
        assert_base(&store);
        assert!(!store.caps().named.get(&y).is_some());
    }

    #[test]
    fn truncate_rewind() {
        let mut store = store_with_base();
        let m = store.mark();
        store.push_positional(PosSlot::span(1, 2));
        store.truncate_positional(0);
        assert!(store.caps().positional.is_empty());
        store.push_positional(PosSlot::span(5, 6));
        assert_eq!(
            (
                store.caps().positional[0].from,
                store.caps().positional[0].to
            ),
            (5, 6)
        );
        store.rewind(m);
        assert_base(&store);
    }

    #[test]
    fn fold_rewind_restores_unfolded() {
        let mut store = store_with_base();
        let m = store.mark();
        // Two iterations of a 1-stride capture: entries at idx 1 and 2.
        store.push_positional(PosSlot::span(1, 2));
        store.push_positional(PosSlot::span(2, 3));
        let mf = store.mark();
        store.fold_quantified(1, 1, true);
        assert_eq!(store.caps().positional.len(), 2); // folded into one slot
        assert!(store.caps().positional[1].quantified.is_some());
        store.rewind(mf);
        assert_eq!(store.caps().positional.len(), 3);
        assert_eq!(
            (
                store.caps().positional[2].from,
                store.caps().positional[2].to
            ),
            (2, 3)
        );
        assert!(store.caps().positional[2].quantified.is_none());
        store.rewind(m);
        assert_base(&store);
    }

    #[test]
    fn nested_marks_rewind_in_order() {
        let mut store = store_with_base();
        let m1 = store.mark();
        store.push_named_node(
            "k",
            std::sync::Arc::new(super::super::super::CapNode::default()),
        );
        let m2 = store.mark();
        store.push_named_node(
            "k",
            std::sync::Arc::new(super::super::super::CapNode::default()),
        );
        store.insert_named_quantified("k".to_string());
        store.rewind(m2);
        let k = crate::sym!("k");
        assert_eq!(store.caps().named[&k].nodes.len(), 1);
        assert!(!store.caps().named[&k].quantified);
        store.rewind(m1);
        assert!(!store.caps().named.get(&k).is_some());
    }
}
