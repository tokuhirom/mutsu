//! Deferred routine registrations (ADR-19845, as amended by ADR-21203).
//!
//! A precompiled unit's package-qualified `sub` declarations (plain or
//! `multi`, exported or not) are not registered when the unit's mainline runs
//! from the precompilation cache. Each one is recorded here, keyed by its base name, and registered by
//! the ordinary `RegisterSub` code the first time name resolution asks about
//! that base name (`Interpreter::materialize_pending_base`).
//!
//! The table's accessors assert, in a debug build, that a read never sees a
//! base name with a pending registration: a read site that skipped its
//! materialization point is a located panic instead of a silent miss.

use crate::value::ValueView;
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
    /// The declared `unit module` whose body ran the ops
    /// (`declared_unit_module_here`): export bookkeeping is keyed by it.
    pub(crate) unit_module: Option<String>,
    /// Whether `suppress_exports` was set when the ops ran.
    pub(crate) suppress_exports: bool,
    /// Whether the declaration is a `multi` candidate: `key` then names its
    /// family (`Pkg::name`), and the candidates install `key/<suffix>` keys,
    /// never `key` itself.
    pub(crate) multi: bool,
    /// The export alias families the declaration installs into
    /// (`EXPORT::DEFAULT::name`, `Pkg::EXPORT::DEFAULT::name`, ...): the
    /// same base name as `key`, under other packages.
    pub(crate) alias_keys: Vec<Symbol>,
    /// The signature type aliases an op resolved in its declaring scope when
    /// it was deferred, by plan index: a replay runs outside that scope.
    pub(crate) resolved_signatures: Vec<(u32, ResolvedSignature)>,
}

/// What the alias pass of a `RegisterSub` op (`vm_register_sub_ops`) resolved
/// in the declaring scope.
#[derive(Clone, Debug)]
pub(crate) struct ResolvedSignature {
    /// The signature's type spellings that name an alias, and their targets.
    pub(crate) frame_aliases: Vec<(String, String)>,
    /// The parameters with the aliases resolved, when any was.
    pub(crate) param_defs: Option<Vec<crate::ast::ParamDef>>,
    /// The return type with its alias resolved, when it named one.
    pub(crate) return_type: Option<String>,
}

thread_local! {
    /// The resolved signature of the op a replay is running (plan index and
    /// mainline), handed to the op by [`with_replay_signature`].
    static REPLAY_SIGNATURE: std::cell::RefCell<Option<(u32, usize, ResolvedSignature)>> =
        const { std::cell::RefCell::new(None) };
}

/// Run `f` (the replay of plan op `idx` of `code`) with `resolved` as the
/// op's alias pass result.
// Cost: O(1) plus `f`.
pub(crate) fn with_replay_signature<R>(
    idx: u32,
    code: &CompiledCode,
    resolved: Option<ResolvedSignature>,
    f: impl FnOnce() -> R,
) -> R {
    let key = std::ptr::from_ref(code) as usize;
    let saved = REPLAY_SIGNATURE.with(|cell| cell.replace(resolved.map(|r| (idx, key, r))));
    let result = f();
    REPLAY_SIGNATURE.with(|cell| *cell.borrow_mut() = saved);
    result
}

/// The resolved signature a replay handed to plan op `idx` of `code`.
// Cost: O(1).
pub(crate) fn take_replay_signature(idx: u32, code: &CompiledCode) -> Option<ResolvedSignature> {
    let key = std::ptr::from_ref(code) as usize;
    REPLAY_SIGNATURE.with(|cell| {
        let mut cell = cell.borrow_mut();
        if cell.as_ref().is_some_and(|(i, k, _)| *i == idx && *k == key) {
            cell.take().map(|(_, _, r)| r)
        } else {
            None
        }
    })
}

impl PendingRegistration {
    /// Every key (or, for a `multi`, family) the declaration installs.
    // Cost: O(a), a = alias families.
    pub(crate) fn keys(&self) -> impl Iterator<Item = &Symbol> + '_ {
        std::iter::once(&self.key).chain(self.alias_keys.iter())
    }

    /// Whether the declaration installs exactly `key` (a `multi` installs
    /// only suffixed candidate keys).
    // Cost: O(a), a = alias families.
    fn installs_exact(&self, key: Symbol) -> bool {
        !self.multi && self.keys().any(|k| *k == key)
    }

    /// Whether the declaration installs a key directly under `package`.
    // Cost: O(a), a = alias families.
    fn installs_under(&self, package: &str) -> bool {
        self.keys().any(|key| {
            crate::qualified::package_parent(*key).is_some_and(|parent| parent.as_str() == package)
        })
    }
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
    /// The `sub` chunk of one of the mainline's top-level class bodies
    /// running now (ADR-21203 amendment A2.2): its registration may defer
    /// like a mainline one.
    pub(crate) class_sub_chunk: Option<(Arc<CompiledCode>, Arc<CompiledFns>)>,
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
        self.pending.is_some() || self.aliases.is_some()
    }

    /// Whether a registration is pending under `base`.
    // Cost: O(1).
    #[inline]
    pub(crate) fn has_pending_base(&self, base: Symbol) -> bool {
        self.pending.as_ref().is_some_and(|p| p.contains_key(&base))
            || self.has_pending_alias_base(base)
    }

    /// Whether a registration (not an import alias) is pending under `base`.
    // Cost: O(1).
    #[inline]
    pub(crate) fn has_pending_registration_base(&self, base: Symbol) -> bool {
        self.pending.as_ref().is_some_and(|p| p.contains_key(&base))
    }

    /// Whether `other` holds the very same pending registrations (both none,
    /// or one shared map).
    // Cost: O(1).
    pub(crate) fn same_pending(&self, other: &FunctionTable) -> bool {
        (match (&self.pending, &other.pending) {
            (None, None) => true,
            (Some(a), Some(b)) => Arc::ptr_eq(a, b),
            _ => false,
        }) && self.same_aliases(other)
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
        if other.aliases.is_some() && !self.same_aliases(other) {
            return true;
        }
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
            .any(|entry| !self.carries_already(entry))
    }

    /// Carry `other`'s pending registrations into this table where this table
    /// neither has them pending nor has their key registered. A scope restore
    /// puts back a table saved before a module load; what that load deferred
    /// is module-owned, like the routines it registered, and must survive the
    /// restore (ADR-21203 §2.3). Returns whether anything was carried.
    // Cost: O(1) when `other` has nothing pending; otherwise O(p), p = its
    // pending entries.
    pub(crate) fn carry_pending_from(&mut self, other: &FunctionTable) -> bool {
        let carried_aliases = self.carry_aliases_from(other);
        let Some(theirs) = other.pending.as_ref() else {
            return carried_aliases;
        };
        if self
            .pending
            .as_ref()
            .is_some_and(|ours| Arc::ptr_eq(ours, theirs))
        {
            return carried_aliases;
        }
        let mut carried = false;
        for (base, entries) in theirs.iter() {
            for entry in entries {
                if self.carries_already(entry) {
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
        carried || carried_aliases
    }

    /// Whether this table already has `entry`'s declaration, registered or
    /// pending, so a restore must not carry it in again.
    // Cost: O(1) amortized, plus O(e), e = entries pending under its base.
    fn carries_already(&self, entry: &PendingRegistration) -> bool {
        if self.map.contains_key(&entry.key) {
            return true;
        }
        self.pending.as_ref().is_some_and(|p| {
            p.get(&pending_base_of(entry.key)).is_some_and(|entries| {
                entries
                    .iter()
                    .any(|e| e.key == entry.key && Arc::ptr_eq(&e.code, &entry.code))
            })
        })
    }

    /// Whether a pending registration installs a key directly under
    /// `package` (`package::name`, or an export alias under `package`).
    /// Never true for `GLOBAL`: nothing package-less defers (ADR-21203 §2.2).
    // Cost: O(p), p = pending entries.
    pub(crate) fn has_pending_under(&self, package: &str) -> bool {
        self.pending
            .iter()
            .flat_map(|p| p.values().flatten())
            .any(|e| e.installs_under(package))
            || self.has_alias_under(package)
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
            let (under, keep): (Vec<_>, Vec<_>) = std::mem::take(entries)
                .into_iter()
                .partition(|e| e.installs_under(package));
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
                    .is_some_and(|entries| entries.iter().any(|e| e.installs_exact(key)))
            })
            || self.alias_installs_exact(key)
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
            existing.resolved_signatures.extend(entry.resolved_signatures);
            return false;
        }
        entries.push(entry);
        true
    }

    /// The `multi` flags of the registrations pending under `base` that
    /// install `key` (a plain routine's key, or a `multi`'s family).
    // Cost: O(e), e = entries pending under `base`.
    pub(crate) fn pending_registrations_for(&self, base: Symbol, key: Symbol) -> Vec<bool> {
        self.pending
            .as_ref()
            .and_then(|p| p.get(&base))
            .map(|entries| entries.iter().filter(|e| e.key == key).map(|e| e.multi).collect())
            .unwrap_or_default()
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
                .flat_map(|p| p.values().flatten().flat_map(PendingRegistration::keys)),
        )
        .chain(self.alias_keys())
    }

    /// The keys (a `multi`'s family) the pending registrations will install,
    /// export aliases included.
    // Cost: O(p), p = pending entries.
    pub(crate) fn pending_keys(&self) -> impl Iterator<Item = Symbol> + '_ {
        self.pending
            .iter()
            .flat_map(|p| p.values().flatten().flat_map(|e| e.keys().copied()))
            .chain(self.alias_keys().copied())
    }

    /// The families (`Pkg::name`) of the pending `multi` declarations of the
    /// compunit `unit`.
    // Cost: O(p), p = pending entries.
    pub(crate) fn pending_multi_families_of(
        &self,
        unit: Symbol,
    ) -> impl Iterator<Item = Symbol> + '_ {
        self.pending
            .iter()
            .flat_map(|p| p.values().flatten())
            .filter(move |entry| entry.multi && entry.unit == unit)
            .map(|entry| entry.key)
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
        if self.has_pending() {
            let base = pending_base_of(*key);
            assert!(
                !self.has_pending_base(base),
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
            !self.has_pending(),
            "whole function table read while registrations are pending (ADR-21203)"
        );
    }

    #[cfg(not(debug_assertions))]
    #[inline]
    pub(super) fn debug_assert_all_materialized(&self) {}
}

/// The interpreter context a deferred registration's replay swaps out: it
/// replays at its unit's top level (no routine or block frame, outside any
/// `EVAL`), wherever the first lookup of its name happens.
pub(crate) struct ReplayContextSave {
    /// The `&name` of the running scope that the replayed family has the name
    /// of.
    own_callable: Option<(Symbol, Value)>,
    routine_stack: super::routine_stack::RoutineStack,
    block_scope_depth: usize,
    in_eval: Option<Value>,
}

impl super::Interpreter {
    /// Whether the running code is a unit's top level: what a deferred
    /// registration's replay re-creates (see [`ReplayContextSave`]).
    // Cost: O(1).
    pub(crate) fn at_unit_top_level_for_deferral(&self) -> bool {
        self.block_scope_depth == 0
            && self.routine_stack.is_empty()
            && !self.env.get("__mutsu_in_eval").is_some_and(|v| v.truthy())
    }

    /// Enter the top-level context a replay of the routines named `base` runs
    /// in. The running scope's own `&base` (a parameter, a `my &base`) is not
    /// the unit's: it is put back when the replay is done.
    // Cost: O(1).
    pub(crate) fn enter_replay_context(&mut self, base: Symbol) -> ReplayContextSave {
        let amp = crate::runtime::dispatch_key::amp_sym(base);
        let own_callable = self.env.get_sym(amp).filter(|value| {
            // Anything but the family's own routine, a block with a role mixed
            // in and an object with a `CALL-ME` included.
            match value.deref_container().view() {
                ValueView::Sub(sub) => sub.name != base,
                ValueView::Routine { name, .. } => name != base,
                ValueView::Nil => false,
                _ => true,
            }
        });
        ReplayContextSave {
            own_callable: own_callable.map(|value| (amp, value.clone())),
            routine_stack: std::mem::take(&mut self.routine_stack),
            block_scope_depth: std::mem::replace(&mut self.block_scope_depth, 0),
            in_eval: self.env.remove("__mutsu_in_eval"),
        }
    }

    /// Leave the context [`Self::enter_replay_context`] entered.
    // Cost: O(1).
    pub(crate) fn leave_replay_context(&mut self, saved: ReplayContextSave) {
        if let Some(in_eval) = saved.in_eval {
            self.env.insert("__mutsu_in_eval".to_string(), in_eval);
        }
        if let Some((amp, callable)) = saved.own_callable {
            self.env.insert_sym(amp, callable);
        }
        self.block_scope_depth = saved.block_scope_depth;
        self.routine_stack = saved.routine_stack;
    }
}
