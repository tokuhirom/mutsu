//! Pending import aliases (ADR-21203 §2.4).
//!
//! When a program's top-level `use` imports a family whose registration is
//! still deferred, `import_module` records a pending alias here instead of
//! copying the family's candidates under the importer's keys. The alias is
//! keyed by the importer-side base name, which is the family's own base name,
//! so the first lookup that materializes the family's registrations also runs
//! the alias: the very import step `import_module` would have run
//! (`Interpreter::import_routine_family`), in the importer's captured context.

use super::function_table::FunctionTable;
use super::function_table_pending::pending_base_of;
use crate::symbol::Symbol;
use rustc_hash::{FxHashMap, FxHashSet};
use std::sync::Arc;

/// Importer-side base name -> the imports recorded under it.
pub(crate) type AliasMap = FxHashMap<Symbol, Vec<PendingImportAlias>>;

/// The importer's context one `import_module` call ran in, shared by the
/// aliases it recorded.
pub(crate) struct PendingImportContext {
    /// The module imported from (`import_module`'s `module`).
    pub(crate) module: String,
    /// The `unit` package the module declared, when it differs.
    pub(crate) declared_unit_package: Option<Symbol>,
    /// The module's `unit module` export table (`import_module`'s
    /// `unit_global_subs`).
    pub(crate) unit_global_subs: FxHashMap<String, FxHashSet<String>>,
    /// `current_package` when the import ran.
    pub(crate) package: Symbol,
    /// `current_unit` when the import ran.
    pub(crate) unit: Symbol,
    /// `module_load_stack` when the import ran.
    pub(crate) module_load_stack: Vec<String>,
    /// The import ran inside a module load (ADR-21203 amendment A2.1): what
    /// its replay installs is the importing module's, as the load epilogue
    /// would have recorded it.
    pub(crate) in_module_load: bool,
}

/// One deferred import of an exported routine family.
#[derive(Clone)]
pub(crate) struct PendingImportAlias {
    pub(crate) import: Arc<PendingImportContext>,
    /// The exported name.
    pub(crate) name: String,
    /// The tags it is exported under.
    pub(crate) symbol_tags: FxHashSet<String>,
    /// The package the family is imported into.
    pub(crate) target_pkg: String,
    /// `target_pkg::name`: the importer's key, or for a `multi` its family.
    pub(crate) target_key: Symbol,
    /// Whether the source family is a `multi` (its imports are suffixed
    /// candidate keys, never `target_key` itself).
    pub(crate) multi: bool,
}

impl FunctionTable {
    /// Whether an import is pending under `base`.
    // Cost: O(1).
    #[inline]
    pub(crate) fn has_pending_alias_base(&self, base: Symbol) -> bool {
        self.aliases.as_ref().is_some_and(|a| a.contains_key(&base))
    }

    /// Record a pending import under its importer-side base name.
    // Cost: O(1) amortized, plus a copy of the alias map when it is shared.
    pub(crate) fn push_alias(&mut self, alias: PendingImportAlias) {
        self.renew_version();
        let base = pending_base_of(alias.target_key);
        Arc::make_mut(self.aliases.get_or_insert_with(Default::default))
            .entry(base)
            .or_default()
            .push(alias);
    }

    /// Whether an import of `target_key` is pending.
    // Cost: O(1) amortized, plus O(e), e = imports pending under its base.
    pub(crate) fn has_pending_alias_for(&self, target_key: Symbol) -> bool {
        self.aliases.as_ref().is_some_and(|a| {
            a.get(&pending_base_of(target_key))
                .is_some_and(|entries| entries.iter().any(|e| e.target_key == target_key))
        })
    }

    /// Whether a pending declaration or import installs candidates of the
    /// `multi` family `family` (`Pkg::name`).
    // Cost: O(1) amortized, plus O(e), e = what is pending under its base.
    pub(crate) fn has_pending_multi_family(&self, family: Symbol) -> bool {
        let base = pending_base_of(family);
        self.pending_registrations_for(base, family).contains(&true)
            || self.aliases.as_ref().is_some_and(|a| {
                a.get(&base).is_some_and(|entries| {
                    entries.iter().any(|e| e.multi && e.target_key == family)
                })
            })
    }

    /// Take every import pending under `base`.
    // Cost: O(1) amortized, plus a copy of the alias map when it is shared.
    pub(crate) fn take_aliases_base(&mut self, base: Symbol) -> Vec<PendingImportAlias> {
        let Some(aliases) = self.aliases.as_mut() else {
            return Vec::new();
        };
        let taken = Arc::make_mut(aliases).remove(&base).unwrap_or_default();
        if aliases.is_empty() {
            self.aliases = None;
        }
        self.renew_version();
        taken
    }

    /// Take every pending import.
    // Cost: O(a), a = pending imports.
    pub(crate) fn take_all_aliases(&mut self) -> Vec<PendingImportAlias> {
        let Some(aliases) = self.aliases.take() else {
            return Vec::new();
        };
        self.renew_version();
        Arc::unwrap_or_clone(aliases).into_values().flatten().collect()
    }

    /// Take the pending imports into `package` (`package::name`).
    // Cost: O(a), a = pending imports.
    pub(crate) fn take_aliases_under(&mut self, package: &str) -> Vec<PendingImportAlias> {
        if !self.has_alias_under(package) {
            return Vec::new();
        }
        let Some(aliases) = self.aliases.as_mut() else {
            return Vec::new();
        };
        let map = Arc::make_mut(aliases);
        let mut taken = Vec::new();
        for entries in map.values_mut() {
            let (under, keep): (Vec<_>, Vec<_>) = std::mem::take(entries)
                .into_iter()
                .partition(|e| alias_under(e, package));
            *entries = keep;
            taken.extend(under);
        }
        map.retain(|_, entries| !entries.is_empty());
        if map.is_empty() {
            self.aliases = None;
        }
        self.renew_version();
        taken
    }

    /// Whether a pending import goes into `package`.
    // Cost: O(a), a = pending imports.
    pub(crate) fn has_alias_under(&self, package: &str) -> bool {
        self.aliases
            .iter()
            .flat_map(|a| a.values().flatten())
            .any(|e| alias_under(e, package))
    }

    /// Whether a pending import installs exactly `key` (a `multi` import
    /// installs only suffixed candidate keys).
    // Cost: O(1) amortized, plus O(e), e = imports pending under its base.
    pub(crate) fn alias_installs_exact(&self, key: Symbol) -> bool {
        self.aliases.as_ref().is_some_and(|a| {
            a.get(&pending_base_of(key))
                .is_some_and(|entries| entries.iter().any(|e| !e.multi && e.target_key == key))
        })
    }

    /// The importer keys (a `multi`'s family) the pending imports install.
    // Cost: O(a), a = pending imports.
    pub(crate) fn alias_keys(&self) -> impl Iterator<Item = &Symbol> + '_ {
        self.aliases
            .iter()
            .flat_map(|a| a.values().flatten().map(|e| &e.target_key))
    }

    /// The pending import map, taken out (see
    /// `Interpreter::hide_toplevel_global_routines`).
    // Cost: O(1).
    pub(crate) fn take_alias_map(&mut self) -> Option<Arc<AliasMap>> {
        let taken = self.aliases.take();
        if taken.is_some() {
            self.renew_version();
        }
        taken
    }

    /// Put back a map [`Self::take_alias_map`] took out, keeping any import
    /// recorded since (there is none in practice: a nested load records none).
    // Cost: O(1) when nothing was recorded since; otherwise O(a).
    pub(crate) fn restore_alias_map(&mut self, map: Option<Arc<AliasMap>>) {
        let Some(map) = map else {
            return;
        };
        self.renew_version();
        match self.aliases.take() {
            None => self.aliases = Some(map),
            Some(newer) => {
                let mut merged = Arc::unwrap_or_clone(map);
                for (base, entries) in Arc::unwrap_or_clone(newer) {
                    merged.entry(base).or_default().extend(entries);
                }
                self.aliases = Some(Arc::new(merged));
            }
        }
    }

    /// Carry `other`'s pending imports into this table where this table has
    /// neither the import pending nor its key installed (see
    /// [`Self::carry_pending_from`]). Returns whether anything was carried.
    // Cost: O(1) when the maps are shared or `other` has none; otherwise O(a).
    pub(crate) fn carry_aliases_from(&mut self, other: &FunctionTable) -> bool {
        let Some(theirs) = other.aliases.as_ref() else {
            return false;
        };
        if self.aliases.as_ref().is_some_and(|ours| Arc::ptr_eq(ours, theirs)) {
            return false;
        }
        let mut carried = false;
        for (base, entries) in theirs.iter() {
            for entry in entries {
                if self.map.contains_key(&entry.target_key)
                    || self.has_pending_alias_for(entry.target_key)
                {
                    continue;
                }
                Arc::make_mut(self.aliases.get_or_insert_with(Default::default))
                    .entry(*base)
                    .or_default()
                    .push(entry.clone());
                carried = true;
            }
        }
        if carried {
            self.renew_version();
        }
        carried
    }

    /// Whether `other` holds the very same pending imports.
    // Cost: O(1).
    pub(crate) fn same_aliases(&self, other: &FunctionTable) -> bool {
        match (&self.aliases, &other.aliases) {
            (None, None) => true,
            (Some(a), Some(b)) => Arc::ptr_eq(a, b),
            _ => false,
        }
    }
}

/// Whether `alias` imports into `package`.
// Cost: O(1).
fn alias_under(alias: &PendingImportAlias, package: &str) -> bool {
    crate::qualified::package_parent(alias.target_key).is_some_and(|p| p.as_str() == package)
}
