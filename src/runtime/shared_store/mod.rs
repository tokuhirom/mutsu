//! The cross-thread lexical store, scoped to a spawn lineage (ADR-0010).
//!
//! `spawn_clone` gives each spawned thread a store that **chains to its
//! parent's** instead of `Arc::clone`-ing one process-wide map. Sibling
//! lineages therefore have no path to each other: two hyper workers that each
//! declare `my $uri` hold two different entries and cannot clobber one another,
//! while a `start` nested inside one worker still chains up to it and sees that
//! worker's `$uri`.
//!
//! Resolution rules (ADR-0010):
//! - **read** — `own`, else walk up the parent chain.
//! - **write** — the nearest ancestor that already has the name (so a child's
//!   mutation of the parent's `$counter` reaches the parent); this lineage's
//!   `own` if no ancestor has it.
//! - **declare** — always this lineage's `own`, shadowing any ancestor entry.

use crate::value::Value;
use std::sync::{Arc, Mutex, RwLock};



// Lineage-store maps are String-keyed and hit on every spawn's seeding loop;
// use FxHash instead of SipHash (variable names are program identifiers, not
// attacker-controlled data, so HashDoS hardening buys nothing here).
use rustc_hash::FxHashMap as HashMap;

/// One lineage's slice of the cross-thread store, plus a link to the lineage
/// that spawned it.
/// Runtime-internal keys are not lexicals: the atomic element stores, the
/// `state`-variable cells, and the dirty markers are all **explicitly
/// process-wide** shared state whose whole purpose is that every thread sees one
/// of them. `spawn_clone` never migrates them from the env either. They are
/// therefore resolved at the root lineage, not scoped like a `my` variable —
/// lineage-scoping them would give each sibling thread its own `atomicint`
/// counter or its own `state` cell and silently lose updates.
fn is_internal_key(key: &str) -> bool {
    key.starts_with("__mutsu_")
}

/// Whether `key` names a plain user lexical (`x`, `@a`, `%h`, `&f`) rather
/// than a dynamic (`*x`, `@*x`), an attribute alias (`!x`), a twigil'd or
/// special variable, a qualified name or a runtime-internal `__mutsu_*` key.
/// (The invocant binding is a lexical too: no thread reaches it by name.)
///
/// ADR-16595: such a name is never in the store. Code on another thread
/// reaches a lexical through the cell its capture holds, a spawn publishes
/// none, and no operation on a lexical reads or writes the store by name, so
/// a read under one is answered "absent" without touching a lineage and a
/// write is a bug (#17837).
// Cost: O(|key|).
pub(crate) fn is_user_lexical_key(key: &str) -> bool {
    is_user_lexical_key_with(key, None)
}

/// [`is_user_lexical_key`] for a caller that also holds `key`'s symbol: a
/// sigil-less key's qualification is then a memoized flag, not a lookup of
/// its text.
// Cost: O(|key|).
pub(crate) fn is_user_lexical_key_with(key: &str, sym: Option<crate::symbol::Symbol>) -> bool {
    let bare = key.strip_prefix(['@', '%', '&', '$']).unwrap_or(key);
    let mut chars = bare.chars();
    let Some(first) = chars.next() else {
        return false;
    };
    let qualified = match sym {
        Some(sym) if bare.len() == key.len() => crate::qualified::is_qualified(sym),
        _ => crate::qualified::is_qualified_str(bare),
    };
    (first.is_alphabetic() || (first == '_' && bare.len() > 1 && !bare.starts_with("__")))
        && !qualified
        && !bare.contains(['*', '!', '?', '.', '^', '='])
}

/// The ADR-16595 invariant at every store insertion: debug builds stop at a
/// user-lexical key (see [`is_user_lexical_key`]).
// Cost: O(|key|) in a debug build, nothing in a release build.
fn debug_assert_not_lexical(key: &str) {
    debug_assert!(
        !is_user_lexical_key(key),
        "the lineage store must not hold the user lexical `{key}` (ADR-16595)"
    );
}

/// Strip the `__mutsu_atomic_arr::` / `__mutsu_atomic_hash::` lane prefix off
/// an internal key, returning the plain container name it lanes for (e.g.
/// `@a`), or `None` if `key` is not one of these two lanes.
///
/// These two lanes are the odd ones out among `__mutsu_*` internals: unlike
/// `atomicint`/`cas`-on-a-scalar (genuinely process-wide by design) or the
/// `state`-cell/dirty-marker machinery, an array/hash push/element-assign
/// lane exists to serialize concurrent mutation of ONE lexical binding — it
/// must resolve at the lineage that owns that binding's base name, not
/// unconditionally at the root, or two sibling threads' unrelated `my @a`
/// bindings collide through the one root-scoped entry (see
/// `sibling-thread-my-array-merges-through-root-atomic-lane`).
fn atomic_lane_base_name(key: &str) -> Option<&str> {
    key.strip_prefix("__mutsu_atomic_arr::")
        .or_else(|| key.strip_prefix("__mutsu_atomic_hash::"))
}

/// The `__mutsu_atomic_arr::<name>` / `__mutsu_atomic_hash::<name>` lane key
/// for a container name, as a pre-interned `Symbol`, memoized per name symbol.
///
/// Once ANY atomic lane entry exists (see [`atomic_lane_entries_exist`]) the
/// probe is armed for the rest of the process, and every `@`/`%` read and write
/// built its lane key with `format!` — one heap allocation, the whole `core::fmt`
/// machinery, and a matching free, per container access. A `start` block that
/// pushes to a shared array arms it, so any concurrent program pays it: this
/// key and the `^<name>` placeholder key built beside it were together ~1.5%
/// of the RIPEMD profile in `format!` machinery alone (#7571). The
/// `name -> key` mapping never changes, so it is memoized — by
/// [`MetaNs`](crate::meta_ns::MetaNs), the one constructor for these
/// keys (#8087); this is a named shorthand for its two atomic namespaces.
pub(crate) fn atomic_lane_key(name: &str, hash_lane: bool) -> crate::symbol::Symbol {
    crate::meta_ns::MetaNs::atomic_lane(hash_lane).key_for_str(name)
}

/// [`atomic_lane_key`] as a `&'static str`, for the by-name shared-store API.
pub(crate) fn atomic_lane_str_key(name: &str, hash_lane: bool) -> &'static str {
    crate::meta_ns::MetaNs::atomic_lane(hash_lane).str_key_for_str(name)
}

/// Set once any atomic array/hash lane entry has been created anywhere in the
/// process. It is never cleared: `remove` leaving it set only restores the old
/// (always-probe) behaviour, which is correct, just slower.
static ATOMIC_LANE_ENTRY_EXISTS: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// Record that `key` is being inserted, arming the lane probe if it is one.
// Cost: O(|key|).
fn note_inserted_key(key: &str) {
    if let Some(base) = atomic_lane_base_name(key) {
        crate::local_read_names::mark(base);
        ATOMIC_LANE_ENTRY_EXISTS.store(true, std::sync::atomic::Ordering::Relaxed);
    }
}

/// Whether any `__mutsu_atomic_arr::` / `__mutsu_atomic_hash::` lane entry has
/// ever been created.
///
/// Every `@`/`%` variable READ used to build an `__mutsu_atomic_arr::<name>`
/// String from scratch and walk the store chain for it, to see whether a concurrent CAS/push
/// had published an authoritative copy. In a program that never runs an atomic
/// array/hash op — which is nearly every program, and every iteration of
/// bench-ctor — that is one heap allocation plus a hash lookup per read, for a
/// lane that cannot exist. Guarding the probe on this flag keeps the
/// concurrent behaviour identical (the lane must be *written* before any read
/// can want it, and the write arms the flag) while making the common case free.
pub(crate) fn atomic_lane_entries_exist() -> bool {
    ATOMIC_LANE_ENTRY_EXISTS.load(std::sync::atomic::Ordering::Relaxed)
}

/// Source of [`SharedStore::id`].
static NEXT_LINEAGE_ID: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);

#[derive(Debug)]
pub(crate) struct SharedStore {
    own: RwLock<HashMap<String, Value>>,
    /// Names whose entry in `own` was written by a thread (`set`,
    /// `with_entry_mut`) since it was last seeded or declared, mapped to the
    /// [`Self::id`] of the lineage that wrote it last. A seeded entry is only a
    /// snapshot of the spawning binding, not a value any thread published, and
    /// must not be pulled over another thread's own binding of the same bare
    /// name (#12204). Neither must an entry this lineage wrote itself: its own
    /// env already holds that write, and the name may now be a different
    /// binding in an outer frame (a callee's `my $now` written before an
    /// `await` in a caller that has its own `$now`, #11545).
    written: Mutex<HashMap<String, u64>>,
    /// This lineage's process-unique identity, recorded in `written`. Not the
    /// address: a freed lineage's address can be reused by a new one.
    id: u64,
    parent: Option<Arc<SharedStore>>,
    /// The root of the chain. `None` when this store *is* the root.
    root: Option<Arc<SharedStore>>,
}

impl SharedStore {
    /// A root store — the main thread's lineage.
    pub(crate) fn root() -> Arc<Self> {
        Arc::new(Self::detached(None, None))
    }

    fn detached(parent: Option<Arc<Self>>, root: Option<Arc<Self>>) -> Self {
        Self {
            own: RwLock::new(HashMap::default()),
            written: Mutex::new(Default::default()),
            id: NEXT_LINEAGE_ID.fetch_add(1, std::sync::atomic::Ordering::Relaxed),
            parent,
            root,
        }
    }

    /// A child lineage of `parent`. Spawned threads get one of these, so their
    /// own declarations stay private to them while the parent's entries stay
    /// visible and writable through the chain.
    // Cost: O(1).
    pub(crate) fn child_of(parent: &Arc<Self>) -> Arc<Self> {
        Arc::new(Self::detached(
            Some(Arc::clone(parent)),
            Some(parent.root_ref()),
        ))
    }

    /// An `Arc` to the root of this chain (self when this is the root).
    fn root_ref(self: &Arc<Self>) -> Arc<Self> {
        self.root.clone().unwrap_or_else(|| Arc::clone(self))
    }

    /// The lineage an operation on `key` belongs to: the lineage owning the
    /// base name for an atomic array/hash lane key (falling back to root when
    /// no lineage owns it), the root for any other runtime-internal key, this
    /// lineage for a user lexical.
    fn scope_for(&self, key: &str) -> &SharedStore {
        if let Some(base) = atomic_lane_base_name(key) {
            return self
                .owner_of(base)
                .unwrap_or_else(|| self.root.as_deref().unwrap_or(self));
        }
        if is_internal_key(key) {
            self.root.as_deref().unwrap_or(self)
        } else {
            self
        }
    }

    /// The lineage at the top of the chain — the process's root store.
    ///
    /// Atomic primitives (`atomicint`, `cas`, the `__mutsu_atomic_*` element
    /// stores) are **explicitly process-wide shared state**, not the lexical
    /// sharing this store scopes: `my atomicint $x; await (^4).map: { start {
    /// $x⚛++ } }` must have all four threads hit one counter. Lineage-scoping
    /// them would give each sibling its own counter and silently lose updates,
    /// so they resolve here instead. This keeps their semantics exactly as they
    /// were before ADR-0010.
    pub(crate) fn root_store(self: &Arc<Self>) -> Arc<Self> {
        let mut cur = Arc::clone(self);
        while let Some(p) = cur.parent.clone() {
            cur = p;
        }
        cur
    }

    /// The lineage owning `base_name` (e.g. `@a`), falling back to root when
    /// no lineage owns it yet. `Arc`-returning twin of the `owner_of`/
    /// `scope_for` routing for callers that lock `own_map()` directly instead
    /// of going through `get`/`set`/`contains_key` (the
    /// `__mutsu_atomic_arr::`/`__mutsu_atomic_hash::` element-cell machinery
    /// in `builtins_atomic_shared.rs`). Must stay in lockstep with
    /// `scope_for`'s atomic-lane branch or the two paths split-brain.
    pub(crate) fn atomic_lane_scope(self: &Arc<Self>, base_name: &str) -> Arc<Self> {
        // Callers that reach for a lane scope go on to lock `own_map()` and
        // insert the lane entry themselves, bypassing the `set`/`declare`
        // arming below — so arm here too. Arming on the read-only callers as
        // well is deliberate: `true` only restores the always-probe behaviour.
        crate::local_read_names::mark(base_name);
        ATOMIC_LANE_ENTRY_EXISTS.store(true, std::sync::atomic::Ordering::Relaxed);
        let mut cur = Arc::clone(self);
        loop {
            if cur.owns(base_name) {
                return cur;
            }
            match cur.parent.clone() {
                Some(p) => cur = p,
                None => return cur,
            }
        }
    }

    /// This lineage's own map. Only for callers that need to hold the lock
    /// across a read-modify-write on the **root** store (the atomic ops), where
    /// it is exactly the single global map they locked before ADR-0010.
    pub(crate) fn own_map(&self) -> &RwLock<HashMap<String, Value>> {
        &self.own
    }

    /// Read a name: this lineage first, then up the chain. An internal key
    /// resolves at the root instead (see `is_internal_key`).
    pub(crate) fn get(&self, key: &str) -> Option<Value> {
        if is_user_lexical_key(key) {
            return None;
        }
        if is_internal_key(key) {
            return self.scope_for(key).own_get(key);
        }
        self.owner_of(key).and_then(|h| h.own_get(key))
    }

    fn own_get(&self, key: &str) -> Option<Value> {
        self.own.read().unwrap().get(key).cloned()
    }

    pub(crate) fn contains_key(&self, key: &str) -> bool {
        if is_user_lexical_key(key) {
            return false;
        }
        if is_internal_key(key) {
            return self.scope_for(key).owns(key);
        }
        self.owner_of(key).is_some()
    }

    /// True when this lineage itself holds `key` (not an ancestor). A name this
    /// lineage declared is its own, and must not be written through to a parent.
    fn owns(&self, key: &str) -> bool {
        self.own.read().unwrap().contains_key(key)
    }

    /// Write to the nearest lineage that already has the name, so a child's
    /// mutation of a lexical the parent shared with it reaches the parent.
    /// Falls back to this lineage when the name is new (a first write with no
    /// prior declaration behaves as a declaration here).
    pub(crate) fn set(&self, key: &str, value: Value) {
        debug_assert_not_lexical(key);
        note_inserted_key(key);
        let target = self.owner_of(key).unwrap_or_else(|| self.scope_for(key));
        target.own.write().unwrap().insert(key.to_string(), value);
        target
            .written
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .insert(key.to_string(), self.id);
    }

    /// True when the entry `key` resolves to holds nothing another lineage
    /// published for this one to pull: either a mere seed, the spawning
    /// binding's snapshot that no thread has written since (#12204), or a value
    /// this lineage wrote itself (#11545), which its own env already has. Such
    /// an entry says nothing about what this thread's own `key` binding holds.
    // Cost: O(d), d = chain depth (spawn nesting).
    pub(crate) fn is_seed_or_own_write(&self, key: &str) -> bool {
        match self.owner_of(key) {
            Some(h) => h
                .written
                .lock()
                .unwrap_or_else(|e| e.into_inner())
                .get(key)
                .is_none_or(|writer| *writer == self.id),
            _ => false,
        }
    }

    /// Seed a name only if neither this lineage nor an ancestor already has it.
    /// `spawn_clone` migrates the parent env this way: an entry an earlier
    /// thread already updated must not be reset to the spawning env's copy.
    /// Returns whether an entry was actually inserted (the per-spawn seeding
    /// counters distinguish walked-and-skipped from walked-and-inserted).
    pub(crate) fn seed_if_absent(&self, key: &str, value: impl FnOnce() -> Value) -> bool {
        if self.contains_key(key) {
            return false;
        }
        debug_assert_not_lexical(key);
        note_inserted_key(key);
        self.scope_for(key)
            .own
            .write()
            .unwrap()
            .insert(key.to_string(), value());
        true
    }

    /// Fetch `key` when it already holds a cell, else install `make()` in this
    /// lineage and return that. Atomic against a concurrent initialiser in the
    /// *same* lineage (double-checked under `own`'s write lock). A racing
    /// initialiser in an ancestor is not a concern in practice: `state` cells are
    /// seeded into the spawning lineage by `spawn_clone` *before* the child
    /// starts, so children resolve them through the chain and never re-init.
    pub(crate) fn get_or_init_cell(&self, key: &str, make: impl FnOnce() -> Value) -> Value {
        debug_assert_not_lexical(key);
        if let Some(existing) = self.get(key)
            && existing.is_container_ref()
        {
            return existing;
        }
        let target = self.scope_for(key);
        let mut own = target.own.write().unwrap();
        if let Some(existing) = own.get(key)
            && existing.is_container_ref()
        {
            return existing.clone();
        }
        note_inserted_key(key);
        let cell = make();
        own.insert(key.to_string(), cell.clone());
        cell
    }

    /// Walk to the lineage that holds `key`, if any.
    /// Cost: O(d), d = chain depth (spawn nesting).
    fn owner_of(&self, key: &str) -> Option<&SharedStore> {
        if is_internal_key(key) {
            let root = self.scope_for(key);
            return root.owns(key).then_some(root);
        }
        let mut cur = self;
        loop {
            if cur.owns(key) {
                return Some(cur);
            }
            cur = cur.parent.as_deref()?;
        }
    }

    /// Mutate the value under `key` in place, in whichever lineage owns it.
    /// Returns None when the name is nowhere in the chain.
    pub(crate) fn with_entry_mut<R>(
        &self,
        key: &str,
        f: impl FnOnce(&mut Value) -> R,
    ) -> Option<R> {
        let target = self.owner_of(key)?;
        let mut guard = target.own.write().unwrap();
        let r = guard.get_mut(key).map(f);
        if r.is_some() {
            target
                .written
                .lock()
                .unwrap_or_else(|e| e.into_inner())
                .insert(key.to_string(), self.id);
        }
        r
    }

    pub(crate) fn remove(&self, key: &str) {
        if let Some(target) = self.owner_of(key) {
            target.own.write().unwrap().remove(key);
        }
    }

    /// Every name visible from this lineage (own entries shadow ancestors').
    pub(crate) fn visible_keys(&self) -> Vec<String> {
        let mut out: Vec<String> = self.own.read().unwrap().keys().cloned().collect();
        if let Some(p) = &self.parent {
            for k in p.visible_keys() {
                if !out.contains(&k) {
                    out.push(k);
                }
            }
        }
        out
    }

    /// Every value in this lineage AND every ancestor — including entries an
    /// own key shadows. For GC rooting: a shadowed ancestor entry is still
    /// reachable from the lineage that owns it, so it must be visited.
    pub(crate) fn chain_values(&self) -> Vec<Value> {
        let mut out: Vec<Value> = self.own.read().unwrap().values().cloned().collect();
        if let Some(p) = &self.parent {
            out.extend(p.chain_values());
        }
        out
    }

    /// Snapshot every visible (name, value) pair.
    pub(crate) fn visible_entries(&self) -> Vec<(String, Value)> {
        self.visible_keys()
            .into_iter()
            .filter_map(|k| self.get(&k).map(|v| (k, v)))
            .collect()
    }
}
