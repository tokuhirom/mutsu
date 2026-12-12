//! Deferred routine registrations (ADR-19845, as amended by ADR-21203).
//!
//! PROTOTYPE: a precompiled unit's plain, package-qualified `sub` declarations
//! are not registered when the unit's mainline runs from the precompilation
//! cache. Each one is recorded here, keyed by its base name, and registered by
//! the ordinary `RegisterSub` code the first time name resolution asks about
//! that base name (`Interpreter::materialize_pending_base`).
//!
//! The table's accessors assert, in a debug build, that a read never sees a
//! base name with a pending registration: a read site that skipped its
//! materialization point is a located panic instead of a silent miss.

use super::function_table::FunctionTable;
use crate::opcode::{CompiledCode, CompiledFns};
use crate::symbol::Symbol;
use crate::value::Value;
use rustc_hash::FxHashMap;
use std::sync::Arc;

/// Base name -> the registrations deferred under it.
pub(crate) type PendingMap = FxHashMap<Symbol, Vec<PendingRegistration>>;

/// One deferred declaration: the `RegisterSub` ops to replay and the context
/// they ran in.
#[derive(Clone)]
pub(crate) struct PendingRegistration {
    /// The unit mainline the ops belong to.
    pub(crate) code: Arc<CompiledCode>,
    /// That mainline's routine bodies.
    pub(crate) fns: Arc<CompiledFns>,
    /// The `RegisterSub` plan indices, in the order they executed (the hoist
    /// pass, then the in-sequence registration).
    pub(crate) ops: Vec<u32>,
    /// `current_package` when the ops ran.
    pub(crate) package: Symbol,
    /// `current_unit` when the ops ran.
    pub(crate) unit: Symbol,
    /// The registry key the declaration installs (`Pkg::name`).
    pub(crate) key: Symbol,
    /// The module load the ops ran under (`module_load_stack`'s top): the
    /// registration code reads "a module load is running" from it.
    pub(crate) loading_module: Option<String>,
    /// The `?FILE` the ops ran under: the source file a definition is
    /// stamped with, which anchors its compunit, docs and callable id.
    pub(crate) source_file: Option<Value>,
}

/// The cache-served mainline whose registrations defer while it runs.
#[derive(Clone)]
pub(crate) struct RegistrationDeferral {
    pub(crate) code: Arc<CompiledCode>,
    pub(crate) fns: Arc<CompiledFns>,
    /// The routine names (`&name`) the unit's declarator docs document,
    /// taken before the mainline runs: a doc attaches at registration, while
    /// the unit's docs are in hand, so a documented routine stays eager.
    pub(crate) documented: rustc_hash::FxHashSet<String>,
}

/// `MUTSU_EAGER_REGISTRATION=1`: register every routine eagerly, as before
/// ADR-19845.
// Cost: O(1) after the first call.
pub(crate) fn eager_registration() -> bool {
    static EAGER: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *EAGER.get_or_init(|| std::env::var_os("MUTSU_EAGER_REGISTRATION").is_some_and(|v| v != "0"))
}

/// The base name a registry key reduces to, as a symbol.
// Cost: O(1) amortized (memoized per key, `function_key_base_sym`).
pub(crate) fn pending_base_of(key: Symbol) -> Symbol {
    crate::runtime::dispatch_resolve::function_key_base_sym(key)
}

impl FunctionTable {
    /// Whether any registration is pending.
    // Cost: O(1).
    #[inline]
    pub(crate) fn has_pending(&self) -> bool {
        self.pending.is_some()
    }

    /// Whether a registration is pending under `base`.
    // Cost: O(1).
    #[inline]
    pub(crate) fn has_pending_base(&self, base: Symbol) -> bool {
        self.pending.as_ref().is_some_and(|p| p.contains_key(&base))
    }

    /// Whether `key` is registered, looking at materialized entries only.
    // Cost: O(1).
    pub(crate) fn materialized_contains(&self, key: Symbol) -> bool {
        self.map.contains_key(&key)
    }

    /// The materialized definition under `key`, whether or not a registration
    /// under its base name is pending.
    // Cost: O(1).
    pub(crate) fn get_materialized(&self, key: Symbol) -> Option<&Arc<crate::runtime::FunctionDef>> {
        self.map.get(&key)
    }

    /// Whether [`Self::carry_pending_from`] would carry anything: a read-only
    /// probe, so a restore that carries nothing never copies a shared table.
    // Cost: O(1) when the pending maps are shared; otherwise O(p).
    pub(crate) fn would_carry_pending_from(&self, other: &FunctionTable) -> bool {
        let Some(theirs) = other.pending.as_ref() else {
            return false;
        };
        if self
            .pending
            .as_ref()
            .is_some_and(|ours| Arc::ptr_eq(ours, theirs))
        {
            return false;
        }
        theirs
            .values()
            .flatten()
            .any(|entry| !self.contains_key_or_pending(entry.key))
    }

    /// Carry `other`'s pending registrations into this table where this table
    /// neither has them pending nor has their key registered. A scope restore
    /// puts back a table saved before a module load; what that load deferred
    /// is module-owned, like the routines it registered, and must survive the
    /// restore (ADR-21203 §2.3). Returns whether anything was carried.
    // Cost: O(1) when `other` has nothing pending; otherwise O(p), p = its
    // pending entries.
    pub(crate) fn carry_pending_from(&mut self, other: &FunctionTable) -> bool {
        let Some(theirs) = other.pending.as_ref() else {
            return false;
        };
        if self
            .pending
            .as_ref()
            .is_some_and(|ours| Arc::ptr_eq(ours, theirs))
        {
            return false;
        }
        let mut carried = false;
        for (base, entries) in theirs.iter() {
            for entry in entries {
                if self.map.contains_key(&entry.key) || self.contains_key_or_pending(entry.key) {
                    continue;
                }
                let pending = Arc::make_mut(self.pending.get_or_insert_with(Default::default));
                pending.entry(*base).or_default().push(entry.clone());
                carried = true;
            }
        }
        if carried {
            self.renew_version();
        }
        carried
    }

    /// Whether a pending registration installs a key directly under
    /// `package` (`package::name`). Never true for `GLOBAL`: nothing
    /// package-less defers (ADR-21203 §2.2).
    // Cost: O(p), p = pending entries.
    pub(crate) fn has_pending_under(&self, package: &str) -> bool {
        self.pending_keys().any(|key| {
            crate::qualified::package_parent(key).is_some_and(|parent| parent.as_str() == package)
        })
    }

    /// Take the pending registrations that install a key directly under
    /// `package`; see [`Self::has_pending_under`].
    // Cost: O(p), p = pending entries.
    pub(crate) fn take_pending_under(&mut self, package: &str) -> Vec<PendingRegistration> {
        if !self.has_pending_under(package) {
            return Vec::new();
        }
        let Some(pending) = self.pending.as_mut() else {
            return Vec::new();
        };
        let map = Arc::make_mut(pending);
        let mut taken = Vec::new();
        for entries in map.values_mut() {
            let (under, keep): (Vec<_>, Vec<_>) = std::mem::take(entries).into_iter().partition(|e| {
                crate::qualified::package_parent(e.key).is_some_and(|p| p.as_str() == package)
            });
            *entries = keep;
            taken.extend(under);
        }
        map.retain(|_, entries| !entries.is_empty());
        if map.is_empty() {
            self.pending = None;
        }
        self.renew_version();
        taken
    }

    /// Whether `key` is registered or a pending registration will install it.
    // Cost: O(1) amortized, plus O(e), e = entries pending under its base.
    pub(crate) fn contains_key_or_pending(&self, key: Symbol) -> bool {
        self.map.contains_key(&key)
            || self.pending.as_ref().is_some_and(|p| {
                p.get(&pending_base_of(key))
                    .is_some_and(|entries| entries.iter().any(|e| e.key == key))
            })
    }

    /// Record `idx` as a deferred op of the declaration installing `key`,
    /// appending to its entry when one is already pending.
    // Cost: O(e), e = entries pending under `base` (almost always 0 or 1).
    pub(crate) fn push_pending(
        &mut self,
        base: Symbol,
        idx: u32,
        make: impl FnOnce() -> PendingRegistration,
    ) -> bool {
        // Pending content is table content: memos keyed on the version must
        // not survive a deferred declaration any more than a registered one.
        self.renew_version();
        let pending = Arc::make_mut(self.pending.get_or_insert_with(Default::default));
        let entries = pending.entry(base).or_default();
        let entry = make();
        if let Some(existing) = entries
            .iter_mut()
            .find(|e| e.key == entry.key && Arc::ptr_eq(&e.code, &entry.code))
        {
            existing.ops.push(idx);
            return false;
        }
        entries.push(entry);
        true
    }

    /// Take every registration pending under `base`.
    // Cost: O(1) amortized, plus a copy of the pending map when it is shared.
    pub(crate) fn take_pending_base(&mut self, base: Symbol) -> Vec<PendingRegistration> {
        let Some(pending) = self.pending.as_mut() else {
            return Vec::new();
        };
        let taken = Arc::make_mut(pending).remove(&base).unwrap_or_default();
        if pending.is_empty() {
            self.pending = None;
        }
        self.renew_version();
        taken
    }

    /// Take every pending registration.
    // Cost: O(p), p = pending entries.
    pub(crate) fn take_all_pending(&mut self) -> Vec<PendingRegistration> {
        let Some(pending) = self.pending.take() else {
            return Vec::new();
        };
        self.renew_version();
        Arc::unwrap_or_clone(pending)
            .into_values()
            .flatten()
            .collect()
    }

    /// The materialized keys only, for a pass that provably cannot match a
    /// pending registration: every pending key is package-qualified
    /// (ADR-21203 §2.2), and the caller only acts on package-less keys.
    // Cost: O(n), n = materialized entries.
    pub(crate) fn keys_materialized(&self) -> impl Iterator<Item = &Symbol> + '_ {
        self.map.keys()
    }

    /// Every key, materialized or pending, for a key-only question (ADR-21203
    /// §2.1 (d)): a pending entry contributes the key it will install.
    // Cost: O(n + p), n = materialized entries, p = pending entries.
    pub(crate) fn keys_including_pending(&self) -> impl Iterator<Item = &Symbol> + '_ {
        self.map.keys().chain(
            self.pending
                .iter()
                .flat_map(|p| p.values().flatten().map(|e| &e.key)),
        )
    }

    /// The keys the pending registrations will install.
    // Cost: O(p), p = pending entries.
    pub(crate) fn pending_keys(&self) -> impl Iterator<Item = Symbol> + '_ {
        self.pending
            .iter()
            .flat_map(|p| p.values().flatten().map(|e| e.key))
    }

    /// The number of materialized entries; see [`Self::keys_materialized`].
    // Cost: O(1).
    pub(crate) fn len_materialized(&self) -> usize {
        self.map.len()
    }

    /// The materialized entries only; see [`Self::keys_materialized`].
    // Cost: O(n), n = materialized entries.
    pub(crate) fn iter_materialized(
        &self,
    ) -> impl Iterator<Item = (&Symbol, &Arc<crate::runtime::FunctionDef>)> + '_ {
        self.map.iter()
    }

    #[cfg(debug_assertions)]
    pub(super) fn debug_assert_key_materialized(&self, key: &Symbol) {
        if let Some(pending) = &self.pending {
            let base = pending_base_of(*key);
            assert!(
                !pending.contains_key(&base),
                "function table read of `{key}` while a registration under base `{base}` \
                 is pending (ADR-21203: materialize at the choke point first)"
            );
        }
    }

    #[cfg(not(debug_assertions))]
    #[inline]
    pub(super) fn debug_assert_key_materialized(&self, _key: &Symbol) {}

    #[cfg(debug_assertions)]
    pub(super) fn debug_assert_all_materialized(&self) {
        assert!(
            self.pending.is_none(),
            "whole function table read while registrations are pending (ADR-21203)"
        );
    }

    #[cfg(not(debug_assertions))]
    #[inline]
    pub(super) fn debug_assert_all_materialized(&self) {}
}
