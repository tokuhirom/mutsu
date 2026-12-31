//! One env tier: a frame's overlay map, plus the indexes that are a pure
//! function of its **key set** and so may outlive any number of value writes.
//!
//! The map is private and every mutator lives here, which is the whole point:
//! a memo derived from the key set is only safe if no code path can add a key
//! behind its back, and making [`Tier::map`] unreachable is what turns that
//! from a review obligation into a compile-time one. A mutator that can only
//! REMOVE a key leaves the indexes alone: they are supersets by contract, and
//! their readers look each named key up rather than assume it is present.
//!
//! # Why a key-set-scoped memo at all
//!
//! Closure capture (`Interpreter::capture_closure_env` -> [`Env::filtered_flat_capture`])
//! walks every name visible from the creating scope and keeps a handful. After a
//! bare `use Test` a closure created inside a sub visits 96 keys to keep 31, and
//! 49 of the 65 rejects are decided by the key alone: `__mutsu_callable_id::`
//! routine-registration markers, one per routine the import made visible, plus
//! attribute-twigil materializations. That is the cost #7565 is about — the
//! importing scope's ordinary code gets slower in proportion to how much the
//! module exports — and it is paid on *every* closure creation.
//!
//! Those rejects cannot be memoized against the tier's *address*: an armed
//! address memo has to hold the tier's `Arc` to stop the allocator recycling it,
//! and holding it forces `Arc::make_mut` to clone the map on the next ordinary
//! value write, so in a loop that writes a mainline lexical the memo never
//! survives to be read (measured, #7565 and #8019). Hanging the memo off the
//! tier itself has neither problem: identity is structural rather than
//! positional, and a copy-on-write clone carries the memo across because a
//! clone has exactly the key set the original had.
//!
//! [`Env`]: crate::env::Env
//! [`Env::filtered_flat_capture`]: crate::env::Env::filtered_flat_capture

use std::ops::Deref;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, OnceLock};

use crate::symbol::{Symbol, flags};
use crate::value::Value;

/// A single env tier's overlay storage.
// Keyed by interned `Symbol`; `FxHashMap` (non-cryptographic hash over the
// small integer key), not the default `SipHash` — this is the map every env
// lookup probes.
pub type SymMap = rustc_hash::FxHashMap<Symbol, Value>;

/// One env tier: the overlay map plus its key-set-derived indexes.
///
/// `Clone` carries the indexes over deliberately — a clone has the original's
/// key set, which is exactly what they describe. That is what makes them
/// survive `Arc::make_mut`'s copy-on-write.
#[derive(Default)]
pub struct Tier {
    map: SymMap,
    /// Memo of [`Self::capture_candidates`]. Empty until something asks;
    /// reset by every mutation that can ADD a key (see
    /// [`Self::invalidate_key_set`]).
    ///
    /// A *superset* index, never a subset — a removal deliberately leaves it
    /// alone, so a named key may no longer be in the map and the reader looks
    /// each one up rather than trusting it to be present. It must never MISS a
    /// present key, or a closure would silently capture one name fewer than it
    /// should; that is what the private `map` guarantees.
    ///
    /// Boxed: a `Tier` is allocated per copy-on-write clone of any frame
    /// overlay, so the memo costs those allocations one pointer rather than the
    /// index inline.
    capture_candidates: OnceLock<Box<CandidateIndex>>,
    /// Memo of [`Self::dynamic_keys`]: this tier's dynamic-variable keys
    /// (`*x`, `$*OUT`). The same contract as `capture_candidates`: a superset
    /// that is reset by every mutator that can ADD a key and left alone by a
    /// removal, so a reader looks each key up rather than trusting it present.
    dynamic_keys: OnceLock<Box<[Symbol]>>,
    /// Whether a capture has already walked this tier — see
    /// [`Tier::capture_walk`], which builds the memo only on the SECOND ask.
    capture_asked: AtomicBool,
    /// Memo of [`Self::container_ref_keys`] — the keys whose CURRENT VALUE is
    /// a `ContainerRef` cell, not a function of the key set at all. This is
    /// safe with no invalidation whatsoever, for a narrower reason than
    /// `capture_candidates`' "key-set only" contract: it is built and read
    /// exclusively through [`Env::capture_view`], which only ever looks at a
    /// closure's OWN already-captured env (`SubData::env`) — set once when
    /// the closure literal is created and never written to again (the same
    /// discipline `SubData::body` documents). A tier reached the ordinary way
    /// (a live per-call frame overlay its own frame keeps writing to) never
    /// calls this method, so the "value changed after the memo was built"
    /// case this would need to guard against cannot arise. See #7565.
    ///
    /// [`Env::capture_view`]: crate::env::Env::capture_view
    container_ref_keys: OnceLock<Box<[Symbol]>>,
    /// Memo of [`Self::capture_sys`]: the system names a closure capture keeps
    /// from this tier, with their values, as a shared immutable tier of its
    /// own. Unlike `capture_candidates` this depends on VALUES, so every
    /// mutator that can change a memoized entry drops it -- but a write to a
    /// plain user lexical (the common loop write) or to a volatile system name
    /// ([`flags::CAPTURE_VOLATILE`], whose value the memo does not hold) leaves
    /// it alone. See [`CaptureSys`].
    capture_sys: OnceLock<Arc<CaptureSys>>,
    /// Memo of [`Self::frame_capture_sys`], [`Self::capture_sys`] for a call
    /// frame's tier. Dropped with it.
    frame_capture_sys: OnceLock<Arc<CaptureSys>>,
    /// Memo of [`Self::plan_key_index`]: this tier's keys grouped the way an
    /// inline map/grep plan selects them. A function of the key set, reset
    /// with the other key-set memos.
    plan_keys: OnceLock<Box<PlanKeyIndex>>,
    /// A frame root's static link (ADR-12529 phase 3,
    /// [`crate::env::static_link`]). Kept on the root's overlay rather than on
    /// `Env`, so the env -- moved and cloned on every call -- does not grow
    /// for what only a reflective routine's frame has; such a frame's
    /// overlay is its own, never the shared empty one.
    static_link: Option<Arc<crate::env::static_link::StaticLink>>,
    /// On a reflective closure's capture: it was taken while the program
    /// scope itself was running (no call frame in the chain), so the
    /// closure's lexical outer is the program scope, which the closure's frame
    /// then links to (ADR-12529 phase 3).
    program_scope_capture: bool,
    /// On a [`Self::program_scope_capture`]: the lexicals of the nested
    /// blocks the closure was created in (as cells), which the capture
    /// answers ahead of the live program scope -- they shadow or outlive the
    /// program scope's own bindings (#13595).
    program_scope_block_names: Option<Arc<rustc_hash::FxHashSet<Symbol>>>,
    /// On a named sub's code object: the capture holds the cells of the
    /// activation that declared the sub (rakudo's `capturelex`), so the sub's
    /// frame resolves those names there first, past its callers and the
    /// per-name routine stores (ADR-12529 phase 3, #12692).
    activation_capture: bool,
    /// On a reflective closure's capture: it was taken in an `EVAL`'d unit's
    /// mainline, so the capture is that unit's outermost scope -- `UNIT::` of
    /// a frame running the closure answers from it, and the closure's frame
    /// links capture-first rather than to the live program scope (ADR-12529
    /// amendment A1 (c), #18787).
    eval_unit_capture: bool,
    /// On a frame root marked `outer_is_unit` (`Env::mark_outer_is_unit`):
    /// the plain user lexicals the program scope binds that are not visible
    /// to the running code -- those of mainline blocks that do not enclose it
    /// and those a block-scoped `use` imported. A lookup that would continue
    /// at the program scope for one of them finds nothing (#13604).
    unit_hidden: Option<Arc<rustc_hash::FxHashSet<Symbol>>>,
}

/// A tier's keys grouped for an inline map/grep plan's walk of a closure's
/// captured env ([`Tier::plan_key_index`], #19352).
///
/// A plan installs the captured names its body can reach. A body that names
/// only what it mentions reaches a "droppable" key -- one a reader can only
/// get at by naming it or its subject (a type `Foo`, a package variable
/// `@Pkg::X` through `@X`) -- only when it mentions one of those. So the plan
/// needs, from a wide shared layer, just the keys it must always keep plus
/// those its body's mentioned names select, not a visit to every key.
#[derive(Clone, Default)]
pub struct PlanKeyIndex {
    /// Keys with no subject: kept whatever the body mentions.
    pub always: Box<[Symbol]>,
    /// Each droppable key under itself and under its subject.
    pub by_subject: rustc_hash::FxHashMap<Symbol, Vec<Symbol>>,
}

/// What a closure capture takes from one wide env tier, built once per
/// version of that tier's system names and shared by every capture of it
/// (#9170).
///
/// A capture keeps every visible system name (types, constants, dynamics,
/// `__mutsu_*` metadata -- ADR-0094 §4), and copying them into each capture
/// made a closure creation cost O(system names in scope). Held as a tier of
/// its own, the capture reaches them through a shared layer instead
/// ([`crate::env_capture_view::CaptureView`]).
pub struct CaptureSys {
    /// The kept non-volatile system names and their values. Never written
    /// after it is built, so it is safe to share and to memoize over.
    pub sys: Arc<Tier>,
    /// The volatile system names present in the tier ([`flags::CAPTURE_VOLATILE`]).
    /// A capture reads their live values by name, so this records keys only,
    /// as a superset (a removal does not prune it).
    pub volatile: Box<[Symbol]>,
    /// The non-volatile system names a capture of a call frame copies instead
    /// of sharing ([`Tier::frame_capture_sys`]): those whose value the cycle
    /// collector traces. Empty in [`Tier::capture_sys`].
    pub copied: Box<[Symbol]>,
}

impl Clone for Tier {
    fn clone(&self) -> Self {
        Self {
            map: self.map.clone(),
            capture_candidates: self.capture_candidates.clone(),
            dynamic_keys: self.dynamic_keys.clone(),
            capture_asked: AtomicBool::new(self.capture_asked.load(Ordering::Relaxed)),
            container_ref_keys: self.container_ref_keys.clone(),
            capture_sys: self.capture_sys.clone(),
            frame_capture_sys: self.frame_capture_sys.clone(),
            plan_keys: self.plan_keys.clone(),
            static_link: self.static_link.clone(),
            program_scope_capture: self.program_scope_capture,
            program_scope_block_names: self.program_scope_block_names.clone(),
            activation_capture: self.activation_capture,
            eval_unit_capture: self.eval_unit_capture,
            unit_hidden: self.unit_hidden.clone(),
        }
    }
}

/// The candidate list, with the map length it was built at. The length is a
/// debug-only staleness net: an addition invalidates the memo, so a longer map
/// than the one it was built from means a mutator bypassed
/// [`Tier::invalidate_key_set`].
#[derive(Clone)]
struct CandidateIndex {
    keys: Box<[Symbol]>,
    built_at_len: usize,
}

/// How [`Env::filtered_flat_capture`] should enumerate one tier — see
/// [`Tier::capture_walk`].
///
/// [`Env::filtered_flat_capture`]: crate::env::Env::filtered_flat_capture
pub enum CaptureWalk<'a> {
    /// Iterate the tier's whole map and let the filter reject what it rejects.
    Entries,
    /// Iterate these keys and look each one up, skipping the rest of the map
    /// unvisited. Worth its hash probe per key only when the list is much
    /// shorter than the map — the `use Test` case, where it is 43 keys against
    /// 92 (#7565).
    Candidates(&'a [Symbol]),
}

/// True when no closure capture can ever keep `key`, decided by the key alone —
/// the part of the capture filter that does not depend on which closure is
/// being created, factored out so a tier can memoize it once per key set.
///
/// * Attribute-twigil keys (`!x`, `@!x`, `%.x`, ...) are per-frame
///   materializations of `self`'s attributes, not lexicals: the closure must
///   read them through its captured `self` at RUN time, or a creation-time
///   snapshot goes stale the moment the instance mutates.
/// * `__mutsu_callable_id::<pkg>::<name>` is a routine-registration marker, one
///   per named routine visible in the creating scope, and nothing a closure
///   body can name. Every consumer reads it from the LIVE env at call time; the
///   single case that cannot (an escaping closure whose `use`-inside-`EVAL`
///   scope has been popped) is re-added by name in `capture_bare_callees`.
/// * `__mutsu_callable_type` is closure-IDENTITY metadata (the WhateverCode
///   marker), installed on the genuine closure's own env after capture. An
///   ordinary inner block that inherited it would be mis-detected as a
///   WhateverCode.
///
/// `__mutsu_type::<name>` is *shadow metadata*: it says what `<name>` is
/// constrained to and nothing can observe it except through `<name>` itself, so
/// it is decided on its subject's terms rather than its own (#7964).
#[inline]
pub fn capture_never_keeps(key: Symbol) -> bool {
    let mut k = key;
    let mut f = k.flags();
    if f & flags::SHADOW_META != 0 {
        // `None` cannot happen (the flag is a pure string property of the
        // prefix), but keeping the key is the conservative answer.
        let Some(subject) = k.shadow_meta_subject() else {
            return false;
        };
        k = subject;
        f = subject.flags();
    }
    capture_never_keeps_resolved(k, f)
}

/// [`capture_never_keeps`] for a caller that has already resolved the key
/// through its `__mutsu_type::` wrapper and loaded its flags word — the closure
/// capture filter, which needs both anyway. Sharing this tail is what keeps the
/// two askers from drifting apart; drift here would mean a tier skipping a key
/// the filter would have kept, i.e. a silently incomplete closure capture.
#[inline]
pub fn capture_never_keeps_resolved(key: Symbol, flags: u32) -> bool {
    // A dynamic variable (`$*x`) belongs to the call stack: a closure that
    // outlives the frame holding `my $*x` must not keep seeing it.
    const DROP: u32 =
        flags::ATTR_TWIGIL_ENV_KEY | flags::CALLABLE_ID_META | flags::DYNAMIC_VAR_ENV_KEY;
    flags & DROP != 0 || key == crate::symbol::well_known::callable_type()
}

/// True when a tier walk for a closure capture may skip `key` without
/// visiting it: either no capture ever keeps it ([`capture_never_keeps`]), or
/// it is a plain user lexical (or a `__mutsu_type::` shadow of one), which the
/// capture filter keeps exactly when it is one of the closure's free variables.
/// The capture probes those by name (`CompiledCode::capture_probe_keys`), so a
/// wide tier -- a file with thousands of top-level `my`s -- costs every
/// closure creation O(its system names), not O(its declarations) (#9170).
#[inline]
pub fn capture_walk_skips(key: Symbol) -> bool {
    if capture_never_keeps(key) {
        return true;
    }
    let subject = key.shadow_meta_subject().unwrap_or(key);
    subject.flags() & flags::PLAIN_USER_LEXICAL != 0
}

/// Smallest tier the candidate memo is built for — see [`Tier::capture_walk`].
const CANDIDATE_MEMO_MIN_KEYS: usize = 32;

impl Tier {
    /// Wrap an already-built map. Every whole-map rebuild goes through here, so
    /// the indexes start empty exactly as they must — and every key in it is
    /// latched as an env key, which is what lets [`crate::symbol::maybe_env_key`]
    /// treat a clear bit as a proof of absence.
    pub fn new(map: SymMap) -> Self {
        for (key, value) in &map {
            crate::symbol::mark_tier_key(*key);
            note_entry(*key, value);
        }
        Self {
            map,
            capture_candidates: OnceLock::new(),
            dynamic_keys: OnceLock::new(),
            capture_asked: AtomicBool::new(false),
            container_ref_keys: OnceLock::new(),
            capture_sys: OnceLock::new(),
            frame_capture_sys: OnceLock::new(),
            plan_keys: OnceLock::new(),
            static_link: None,
            program_scope_capture: false,
            program_scope_block_names: None,
            activation_capture: false,
            eval_unit_capture: false,
            unit_hidden: None,
        }
    }

    /// See the `program_scope_capture` field.
    // Cost: O(1).
    #[inline]
    pub fn is_program_scope_capture(&self) -> bool {
        self.program_scope_capture
    }

    /// Mark this tier as a capture taken at program scope.
    // Cost: O(1).
    pub fn mark_program_scope_capture(&mut self) {
        self.program_scope_capture = true;
    }

    /// See the `program_scope_block_names` field.
    // Cost: O(1).
    pub fn set_program_scope_block_names(&mut self, names: Arc<rustc_hash::FxHashSet<Symbol>>) {
        self.program_scope_block_names = Some(names);
    }

    /// See the `program_scope_block_names` field.
    // Cost: O(1).
    pub fn program_scope_block_names(&self) -> Option<&Arc<rustc_hash::FxHashSet<Symbol>>> {
        self.program_scope_block_names.as_ref()
    }

    /// See the `activation_capture` field.
    // Cost: O(1).
    #[inline]
    pub fn is_activation_capture(&self) -> bool {
        self.activation_capture
    }

    /// Mark this tier as a named sub's capture of its declaring activation.
    // Cost: O(1).
    pub fn mark_activation_capture(&mut self) {
        self.activation_capture = true;
    }

    /// See the `eval_unit_capture` field.
    // Cost: O(1).
    #[inline]
    pub fn is_eval_unit_capture(&self) -> bool {
        self.eval_unit_capture
    }

    /// Mark this tier as a closure capture taken in an `EVAL`'d unit's mainline.
    // Cost: O(1).
    pub fn mark_eval_unit_capture(&mut self) {
        self.eval_unit_capture = true;
    }

    /// This tier's frame-root static link, if it has one.
    // Cost: O(1).
    #[inline]
    pub fn static_link(&self) -> Option<&crate::env::static_link::StaticLink> {
        self.static_link.as_deref()
    }

    /// See the `unit_hidden` field.
    // Cost: O(1).
    #[inline]
    pub fn unit_hidden(&self) -> Option<&Arc<rustc_hash::FxHashSet<Symbol>>> {
        self.unit_hidden.as_ref()
    }

    /// See the `unit_hidden` field.
    // Cost: O(1).
    pub fn set_unit_hidden(&mut self, hidden: Option<Arc<rustc_hash::FxHashSet<Symbol>>>) {
        self.unit_hidden = hidden;
    }

    /// Install this frame root's static link.
    // Cost: O(1).
    pub fn set_static_link(&mut self, link: Arc<crate::env::static_link::StaticLink>) {
        self.static_link = Some(link);
    }

    /// The system names a closure capture keeps from this tier -- see
    /// [`CaptureSys`]. Built on first ask from the capture-candidate keys and
    /// held until a mutator changes one of the entries it holds.
    // Cost: O(1) when memoized; a build is O(c), c = the tier's candidate keys
    // (O(n) map entries for a tier too narrow to index its candidates).
    pub fn capture_sys(&self) -> &Arc<CaptureSys> {
        self.capture_sys
            .get_or_init(|| Arc::new(self.build_capture_sys(false)))
    }

    /// [`Self::capture_sys`] for a tier of a call frame: a name whose value
    /// holds a collector node is listed in [`CaptureSys::copied`] and left out
    /// of the shared tier.
    ///
    /// A shared tier has several holders, so the collector counts what it
    /// holds as held from outside (`value_gc`). Two closures of one activation
    /// that share a tier holding a cell of that activation (a nested sub's
    /// captured variable, the nested sub itself) and are reachable from the
    /// cell kept each other alive for the rest of the program. The program
    /// scope's own tier lives that long anyway and goes on being shared whole.
    // Cost: as `capture_sys`.
    pub fn frame_capture_sys(&self) -> &Arc<CaptureSys> {
        self.frame_capture_sys
            .get_or_init(|| Arc::new(self.build_capture_sys(true)))
    }

    // Cost: O(c), c = the tier's candidate keys (O(n) map entries for a tier
    // too narrow to index its candidates).
    fn build_capture_sys(&self, copy_nodes: bool) -> CaptureSys {
        let mut sys = SymMap::default();
        let mut volatile = Vec::new();
        let mut copied = Vec::new();
        let mut take = |k: Symbol, v: &Value| {
            if capture_walk_skips(k) {
                return;
            }
            if k.flags() & flags::CAPTURE_VOLATILE != 0 {
                volatile.push(k);
            } else if copy_nodes && v.holds_gc_edge() {
                copied.push(k);
            } else {
                sys.insert(k, v.clone());
            }
        };
        if self.map.len() < CANDIDATE_MEMO_MIN_KEYS {
            for (k, v) in &self.map {
                take(*k, v);
            }
        } else {
            for &k in self.capture_candidates() {
                if let Some(v) = self.map.get(&k) {
                    take(k, v);
                }
            }
        }
        CaptureSys {
            sys: Arc::new(Tier::new(sys)),
            volatile: volatile.into_boxed_slice(),
            copied: copied.into_boxed_slice(),
        }
    }

    /// Drop the [`Self::capture_sys`] memos.
    // Cost: O(1).
    #[inline(always)]
    fn drop_capture_sys(&mut self) {
        self.capture_sys.take();
        self.frame_capture_sys.take();
    }

    /// Drop the [`Self::capture_sys`] memos if a write to `key` can change what
    /// they hold. `new_key` says whether the write added `key`.
    #[inline(always)]
    fn note_capture_sys_write(&mut self, key: Symbol, new_key: bool) {
        let built =
            self.capture_sys.get_mut().is_some() || self.frame_capture_sys.get_mut().is_some();
        if !built || capture_walk_skips(key) {
            return;
        }
        // A volatile name's value is not in the memo, only its presence.
        if new_key || key.flags() & flags::CAPTURE_VOLATILE == 0 {
            self.drop_capture_sys();
        }
    }

    /// This tier's keys whose current value is a `ContainerRef` cell. See the
    /// field's own doc comment for why no invalidation is needed. Computed on
    /// first ask, one linear scan of the map; every later ask (a closure
    /// called more than once) is a slice read.
    pub fn container_ref_keys(&self) -> &[Symbol] {
        self.container_ref_keys.get_or_init(|| {
            self.map
                .iter()
                .filter(|(_, v)| v.is_container_ref())
                .map(|(k, _)| *k)
                .collect()
        })
    }

    /// This tier's keys grouped by `subject_of` (see [`PlanKeyIndex`]):
    /// `None` puts a key in `always`, `Some(subject)` indexes it under itself
    /// and its subject. A superset, like `capture_candidates`: a removal does
    /// not prune it, so a reader looks each key up. The one caller always
    /// passes the same classifier, which is a pure function of the key.
    // Cost: O(1) once built; the build is O(t), t = tier entries.
    pub fn plan_key_index(&self, subject_of: fn(&Symbol) -> Option<Symbol>) -> &PlanKeyIndex {
        self.plan_keys.get_or_init(|| {
            let mut always = Vec::new();
            let mut by_subject: rustc_hash::FxHashMap<Symbol, Vec<Symbol>> =
                rustc_hash::FxHashMap::default();
            for &k in self.map.keys() {
                match subject_of(&k) {
                    None => always.push(k),
                    Some(subject) => {
                        by_subject.entry(k).or_default().push(k);
                        if subject != k {
                            by_subject.entry(subject).or_default().push(k);
                        }
                    }
                }
            }
            Box::new(PlanKeyIndex {
                always: always.into_boxed_slice(),
                by_subject,
            })
        })
    }

    /// This tier's dynamic-variable keys, a superset (a removed key may still
    /// be listed). Computed on first ask and held until the key set changes.
    // Cost: O(1) once built; O(t) the first time after a key was added, t = tier entries.
    pub fn dynamic_keys(&self) -> &[Symbol] {
        self.dynamic_keys.get_or_init(|| {
            self.map
                .keys()
                .copied()
                .filter(|k| k.is_dynamic_var_env_key())
                .collect()
        })
    }

    /// This tier's keys that a closure capture has to visit — everything
    /// [`capture_walk_skips`] does not skip. The skipped plain user lexicals
    /// are probed by name by the capture instead. Computed on first ask and
    /// held until the key set changes.
    pub fn capture_candidates(&self) -> &[Symbol] {
        if let Some(idx) = self.capture_candidates.get() {
            debug_assert!(
                idx.built_at_len >= self.map.len(),
                "capture-candidate memo missed a key added since it was built",
            );
            return &idx.keys;
        }
        // Pre-sized: the list is at most the map's key count, and growing a
        // `Vec` through its doubling ladder for a wide tier was a measurable
        // share of the build (`realloc` on `benchmarks/bench-ctor.raku`).
        let mut keys = Vec::with_capacity(self.map.len());
        keys.extend(self.map.keys().copied().filter(|k| !capture_walk_skips(*k)));
        let keys = keys.into_boxed_slice();
        let built_at_len = self.map.len();
        &self
            .capture_candidates
            .get_or_init(|| Box::new(CandidateIndex { keys, built_at_len }))
            .keys
    }

    /// How a closure capture should enumerate this tier.
    ///
    /// Walking the by-key candidate list costs a hash probe per key, which only
    /// pays when the list is much shorter than the map. Everything else walks
    /// the map exactly as it did before the memo existed — the filter still
    /// rejects the never-keeps, it just does not get to skip them — so a
    /// program with no wide import list pays nothing for this.
    pub fn capture_walk(&self) -> CaptureWalk<'_> {
        // Below this, building the memo cannot pay for itself. The tiers that
        // matter are the wide ones a whole file's names live in; a call frame's
        // own overlay is a handful of entries AND is allocated fresh per call,
        // so it would rebuild the list — a `Vec` collect and its allocation —
        // on every single capture and never read it twice (measured: ~400
        // instructions per closure creation for a 4-entry frame tier, #7565).
        if self.map.len() < CANDIDATE_MEMO_MIN_KEYS {
            return CaptureWalk::Entries;
        }
        // Build on the SECOND ask, never the first — wait for a repeat before
        // paying for a memo. A tier can be both wide and allocated fresh per call: a
        // method frame that flattens its chain gets one, and a capture inside
        // it would build a list, read it once and drop it. That is a pure loss,
        // and it was 2.4% of `benchmarks/bench-ctor.raku` (#7565). A tier worth
        // memoizing is by definition one a second capture comes back to.
        if self.capture_candidates.get().is_none()
            && !self.capture_asked.swap(true, Ordering::Relaxed)
        {
            return CaptureWalk::Entries;
        }
        let candidates = self.capture_candidates();
        // Break-even is around two thirds: skipping a key saves an iterator
        // step and a filter call, and costs a hash probe on each key that is
        // kept. (The index is a superset, so after removals it can be as long
        // as -- or longer than -- the map; that lands on `Entries`, which is
        // right.)
        if candidates.len() * 3 >= self.map.len() * 2 {
            return CaptureWalk::Entries;
        }
        CaptureWalk::Candidates(candidates)
    }

    /// Upper bound on how many of this tier's entries a capture can keep, for
    /// pre-sizing the result map. Reads the memo if it is already there and
    /// never builds it — building is [`Self::capture_walk`]'s decision, and
    /// this runs before it.
    pub fn capture_upper_bound(&self) -> usize {
        match self.capture_candidates.get() {
            Some(idx) => idx.keys.len().min(self.map.len()),
            None => self.map.len(),
        }
    }

    /// Drop every key-set-derived index. Called by each mutator that can ADD a
    /// key; a mutator that can only REMOVE one leaves them alone, because they
    /// are supersets by contract.
    #[inline(always)]
    fn invalidate_key_set(&mut self) {
        // `take` needs no atomic: it has `&mut self`, so the initialized bit is
        // a plain read. It is reached only from a mutator that really did add a
        // key, which on the hot insert path is the rare case.
        self.capture_candidates.take();
        self.dynamic_keys.take();
        self.plan_keys.take();
    }

    /// Drop every memo (the bulk-write escape hatches).
    #[cfg(test)]
    fn invalidate_all(&mut self) {
        self.capture_candidates.take();
        self.drop_capture_sys();
    }

    #[inline]
    pub fn insert(&mut self, key: Symbol, value: Value) -> Option<Value> {
        note_entry(key, &value);
        let prev = self.map.insert(key, value);
        self.note_capture_sys_write(key, prev.is_none());
        if prev.is_none() {
            // A key that was already here was latched when it arrived, so the
            // mark rides along with the index invalidation on the rare
            // (genuinely new key) side rather than costing every value write.
            crate::symbol::mark_tier_key(key);
            self.invalidate_key_set();
        }
        prev
    }

    /// A removal cannot invalidate a superset index — see
    /// [`Self::capture_candidates`].
    #[inline]
    pub fn remove(&mut self, key: &Symbol) -> Option<Value> {
        let prev = self.map.remove(key);
        if prev.is_some() {
            self.note_capture_sys_write(*key, false);
        }
        prev
    }

    /// Store `value` over the key's present value, leaving the key set alone;
    /// `Err(value)` hands the value back when the key is absent. The value is
    /// known, so it passes [`note_entry`] instead of the blanket latch
    /// [`Self::get_mut`] needs.
    // Cost: O(1) expected.
    #[inline]
    pub fn overwrite(&mut self, key: Symbol, value: Value) -> Result<(), Value> {
        self.note_capture_sys_write(key, false);
        match self.map.get_mut(&key) {
            Some(slot) => {
                note_entry(key, &value);
                *slot = value;
                Ok(())
            }
            None => Err(value),
        }
    }

    /// Value-only: the key must already be present, so the key set is unchanged.
    #[inline]
    pub fn get_mut(&mut self, key: &Symbol) -> Option<&mut Value> {
        self.note_capture_sys_write(*key, false);
        // The caller may store anything through the reference (ADR-19638).
        crate::symbol::note_foreign_binding(*key);
        self.map.get_mut(key)
    }

    #[inline]
    pub fn values_mut(&mut self) -> std::collections::hash_map::ValuesMut<'_, Symbol, Value> {
        self.drop_capture_sys();
        // Every value becomes writable (ADR-19638).
        for key in self.map.keys() {
            crate::symbol::note_foreign_binding(*key);
        }
        self.map.values_mut()
    }

    /// Filtering can only remove keys — superset indexes survive it.
    #[inline]
    pub fn retain(&mut self, mut f: impl FnMut(&Symbol, &mut Value) -> bool) {
        // The predicate gets `&mut Value`, so it may write as well as drop.
        self.drop_capture_sys();
        self.map.retain(|key, value| {
            // A kept entry's value may have been rewritten (ADR-19638); a
            // dropped one is gone, which no lookup can mistake for a binding.
            let keep = f(key, value);
            if keep {
                crate::symbol::note_foreign_binding(*key);
            }
            keep
        });
    }

    #[inline]
    pub fn reserve(&mut self, additional: usize) {
        self.map.reserve(additional);
    }

    /// Raw mutable access, for a bulk path that adds keys without naming them.
    /// Drops the indexes up front, since it cannot report what it did, and
    /// latches every key afterwards for the same reason.
    ///
    /// Test-only, and deliberately so: an escape hatch that hands out `&mut
    /// SymMap` is the one shape that could add an env key without
    /// [`crate::symbol::mark_env_key`] seeing it, which is exactly the
    /// invariant [`crate::symbol::maybe_env_key`] rests on. The closure form is
    /// what closes it — there is no borrow to hold past the marking pass.
    #[cfg(test)]
    pub fn with_map_mut<R>(&mut self, f: impl FnOnce(&mut SymMap) -> R) -> R {
        self.invalidate_all();
        let out = f(&mut self.map);
        for (key, value) in &self.map {
            crate::symbol::mark_tier_key(*key);
            note_entry(*key, value);
        }
        out
    }

    /// Unwrap the tier back into its map (`Env::into_iter`).
    pub fn into_map(self) -> SymMap {
        self.map
    }
}

impl Deref for Tier {
    type Target = SymMap;

    #[inline(always)]
    fn deref(&self) -> &SymMap {
        &self.map
    }
}

impl std::fmt::Debug for Tier {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.map.fmt(f)
    }
}

/// The per-entry hook every value stored into a tier passes (`Tier::new`,
/// `Tier::insert`, `Env::rebind_sym`'s in-place store), called before the
/// value is visible:
/// - latch [`flags::FOREIGN_BINDING`] for a value that is not the key's own
///   type object (ADR-19638);
/// - feed a `__mutsu_sigilless_alias::` entry to
///   [`crate::sigilless_alias_index`]: its key bit for every value, its target
///   for a string value.
///
/// Both read the one memoized flag word, so a key whose bit is already set
/// pays two bit tests.
// Cost: O(1) (see `sigilless_alias_index::note_alias_entry` for a new pair).
#[inline(always)]
pub fn note_entry(key: Symbol, value: &Value) {
    let f = key.flags();
    // ADR-19638: a binding to anything but the key's own type object latches
    // `FOREIGN_BINDING` before the value becomes visible.
    if f & flags::FOREIGN_BINDING == 0 && !is_own_type_object(key, value) {
        crate::symbol::latch_foreign_binding(key);
    }
    // Test the key flag first: `as_str()` on a lazy strand string (ADR-0120)
    // flattens it, so probing every stored value would materialize each
    // `"a" x 2**32-1` the moment it is bound to a variable.
    if f & flags::SIGILLESS_ALIAS_KEY != 0 {
        crate::sigilless_alias_index::note_alias_key(key);
        crate::sigilless_alias_index::note_alias_entry(key, value);
    }
}

/// Whether `value` is `Package(key)`, the key's own type object (a class
/// declaration's binding of its name).
// Cost: O(1), a tag probe.
#[inline]
fn is_own_type_object(key: Symbol, value: &Value) -> bool {
    value.is_package_value()
        && matches!(value.view(), crate::value::ValueView::Package(p) if p == key)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn s(name: &str) -> Symbol {
        Symbol::intern(name)
    }

    fn candidates_are_exact(tier: &Tier) -> bool {
        let mut want: Vec<Symbol> = tier
            .keys()
            .copied()
            .filter(|k| !capture_walk_skips(*k))
            .collect();
        let mut got: Vec<Symbol> = tier
            .capture_candidates()
            .iter()
            .copied()
            .filter(|k| tier.contains_key(k))
            .collect();
        want.sort_by_key(|k| k.id());
        got.sort_by_key(|k| k.id());
        want == got
    }

    /// ADR-19638: a key's own type object leaves `FOREIGN_BINDING` clear;
    /// any other value, and any `&mut` hand-out, latches it.
    #[test]
    fn foreign_binding_latch_follows_the_values_written() {
        use crate::symbol::may_bind_foreign;
        let own = s("ForeignLatchOwnType");
        let other = s("ForeignLatchOtherValue");
        let mutated = s("ForeignLatchGetMut");
        let mut tier = Tier::default();
        tier.insert(own, Value::package(own));
        tier.insert(own, Value::package(own));
        assert!(!may_bind_foreign(own), "its own type object is not foreign");
        tier.insert(other, Value::package(own));
        assert!(may_bind_foreign(other), "another type object is foreign");
        tier.insert(mutated, Value::package(mutated));
        assert!(!may_bind_foreign(mutated));
        let _ = tier.get_mut(&mutated);
        assert!(
            may_bind_foreign(mutated),
            "`&mut` access latches whatever is stored"
        );
        let fresh = s("ForeignLatchNew");
        let _ = Tier::new(SymMap::from_iter([(fresh, Value::int(1))]));
        assert!(
            may_bind_foreign(fresh),
            "a whole-map rebuild latches its values"
        );
    }

    #[test]
    fn candidate_memo_drops_the_never_captured_families() {
        let mut tier = Tier::default();
        tier.insert(s("$X"), Value::int(1));
        tier.insert(s("__mutsu_callable_id::GLOBAL::ok"), Value::int(2));
        tier.insert(s("@!attr"), Value::int(3));
        tier.insert(s("__mutsu_callable_type"), Value::int(4));
        // Plain user lexicals (and their type shadows) are left to the
        // capture's by-name probe of its free variables (#9170).
        tier.insert(s("$lower"), Value::int(5));
        tier.insert(s("__mutsu_type::$lower"), Value::int(6));
        let got: Vec<Symbol> = tier.capture_candidates().to_vec();
        assert_eq!(got, vec![s("$X")]);
        assert!(candidates_are_exact(&tier));
    }

    #[test]
    fn a_value_overwrite_keeps_the_memo_and_a_new_key_rebuilds_it() {
        let mut tier = Tier::default();
        tier.insert(s("$X"), Value::int(1));
        let before = tier.capture_candidates().as_ptr();
        // Value-only write: the key set is unchanged, so the memo must survive
        // -- this is the whole point of the index (#7565).
        tier.insert(s("$X"), Value::int(2));
        assert_eq!(tier.capture_candidates().as_ptr(), before);
        tier.insert(s("$Y"), Value::int(3));
        assert!(candidates_are_exact(&tier));
        assert_eq!(tier.capture_candidates().len(), 2);
    }

    #[test]
    fn the_dynamic_key_memo_lists_dynamics_and_follows_added_keys() {
        let mut tier = Tier::default();
        tier.insert(s("$plain"), Value::int(1));
        tier.insert(s("*dv"), Value::int(2));
        assert_eq!(tier.dynamic_keys(), &[s("*dv")]);
        let before = tier.dynamic_keys().as_ptr();
        // A value overwrite keeps the memo; a new dynamic key rebuilds it.
        tier.insert(s("*dv"), Value::int(3));
        assert_eq!(tier.dynamic_keys().as_ptr(), before);
        tier.insert(s("@*dl"), Value::int(4));
        let mut got = tier.dynamic_keys().to_vec();
        got.sort_by_key(|k| k.id());
        let mut want = vec![s("*dv"), s("@*dl")];
        want.sort_by_key(|k| k.id());
        assert_eq!(got, want);
        // A clone has the same keys, so it carries the memo.
        assert_eq!(tier.clone().dynamic_keys().len(), 2);
    }

    #[test]
    fn a_clone_carries_the_memo_because_it_has_the_same_keys() {
        let mut tier = Tier::default();
        tier.insert(s("$X"), Value::int(1));
        let _ = tier.capture_candidates();
        let copy = tier.clone();
        assert_eq!(copy.capture_candidates(), &[s("$X")]);
        assert!(candidates_are_exact(&copy));
    }

    #[test]
    fn a_removal_leaves_a_superset_the_reader_must_re_probe() {
        let mut tier = Tier::default();
        tier.insert(s("$X"), Value::int(1));
        tier.insert(s("$Y"), Value::int(2));
        let _ = tier.capture_candidates();
        tier.remove(&s("$Y"));
        assert_eq!(tier.capture_candidates().len(), 2);
        assert!(candidates_are_exact(&tier));
    }

    #[test]
    fn map_mut_drops_the_memo_because_it_can_add_a_key() {
        let mut tier = Tier::default();
        tier.insert(s("$X"), Value::int(1));
        let _ = tier.capture_candidates();
        tier.with_map_mut(|m| m.insert(s("$Z"), Value::int(9)));
        assert!(candidates_are_exact(&tier));
        assert_eq!(tier.capture_candidates().len(), 2);
        // The bulk path cannot name what it added, so it latches the whole key
        // set afterwards -- without which `maybe_env_key` would answer `false`
        // for a key that is genuinely in an env.
        assert!(crate::symbol::maybe_env_key(s("$Z")));
    }

    /// The latch every env lookup's early-out rests on: a key that reached a
    /// tier is marked, and one that never did is not.
    #[test]
    fn a_key_that_reaches_a_tier_is_latched_and_one_that_never_does_is_not() {
        let mut tier = Tier::default();
        let present = s("$env_key_latch_present");
        let absent = s("$env_key_latch_absent");
        assert!(
            !crate::symbol::maybe_env_key(absent),
            "a freshly interned name nothing has stored under must be provably absent"
        );
        tier.insert(present, Value::int(1));
        assert!(crate::symbol::maybe_env_key(present));
        // Monotonic: removing the only holder does NOT clear the latch, which
        // only means the (correct) walk still runs for it.
        tier.remove(&present);
        assert!(crate::symbol::maybe_env_key(present));
        assert!(!crate::symbol::maybe_env_key(absent));
    }

    fn container_ref(inner: i64) -> Value {
        Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
            Value::int(inner),
        )))
    }

    fn is_container_ref_key(tier: &Tier, key: &str) -> bool {
        tier.container_ref_keys().contains(&s(key))
    }

    #[test]
    fn container_ref_keys_finds_only_the_boxed_entries() {
        let mut tier = Tier::default();
        tier.insert(s("$plain"), Value::int(1));
        tier.insert(s("$boxed"), container_ref(2));
        assert!(is_container_ref_key(&tier, "$boxed"));
        assert!(!is_container_ref_key(&tier, "$plain"));
        assert_eq!(tier.container_ref_keys().len(), 1);
    }

    #[test]
    fn container_ref_keys_memo_is_built_once_and_reused() {
        let mut tier = Tier::default();
        tier.insert(s("$boxed"), container_ref(1));
        let before = tier.container_ref_keys().as_ptr();
        assert_eq!(tier.container_ref_keys().as_ptr(), before);
    }

    #[test]
    fn a_clone_of_a_capture_tier_carries_the_container_ref_memo() {
        let mut tier = Tier::default();
        tier.insert(s("$boxed"), container_ref(1));
        let _ = tier.container_ref_keys();
        let copy = tier.clone();
        assert_eq!(copy.container_ref_keys(), &[s("$boxed")]);
    }
}
