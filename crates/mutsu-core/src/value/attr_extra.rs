//! `ExtraMap` — the undeclared attributes of one object (`AttrMap::extra`).
//!
//! Nearly every object keeps all its attributes in its layout's slots, so
//! this table is almost always empty. It is allocated on its first insert:
//! an empty one is one null word, cloned and dropped without a call
//! (#22816), where an empty `FxHashMap` cost an out-of-line clone and drop
//! per object and four words inline in every object's node.

use super::Value;
use crate::symbol::Symbol;
use rustc_hash::FxHashMap;

type Table = FxHashMap<Symbol, Value>;

/// A lazily allocated `Symbol -> Value` table.
#[derive(Default)]
pub(super) struct ExtraMap(Option<Box<Table>>);

/// Prints the entries sorted by key, so two equal maps print the same
/// whatever their hash order (the compiler's byte-parity tests compare
/// `Debug` dumps of constants holding objects; #22869).
impl std::fmt::Debug for ExtraMap {
    // Cost: O(e log e), e = entries; debug output only.
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match &self.0 {
            None => f.write_str("ExtraMap(None)"),
            Some(table) => {
                let mut entries: Vec<(String, &Value)> =
                    table.iter().map(|(k, v)| (format!("{k:?}"), v)).collect();
                entries.sort_by(|a, b| a.0.cmp(&b.0));
                f.write_str("ExtraMap(Some(")?;
                let mut map = f.debug_map();
                for (k, v) in &entries {
                    map.key(&format_args!("{k}")).value(v);
                }
                map.finish()?;
                f.write_str("))")
            }
        }
    }
}

impl Clone for ExtraMap {
    // Cost: O(1) when empty; O(e) otherwise, e = entries.
    #[inline]
    fn clone(&self) -> Self {
        match &self.0 {
            Some(table) if !table.is_empty() => Self(Some(table.clone())),
            _ => Self(None),
        }
    }
}

impl ExtraMap {
    /// An empty map with room for `n` keys (none allocated for `n == 0`).
    // Cost: O(n).
    pub(super) fn with_capacity(n: usize) -> Self {
        Self((n > 0).then(|| Box::new(Table::with_capacity_and_hasher(n, Default::default()))))
    }

    /// The table, allocated on first use.
    // Cost: O(1); the first call allocates.
    #[inline]
    fn table_mut(&mut self) -> &mut Table {
        self.0.get_or_insert_with(Box::default)
    }

    /// Room for `n` more keys, so that inserting them grows the table once.
    // Cost: O(e + n), e = entries.
    pub(super) fn reserve(&mut self, n: usize) {
        self.table_mut().reserve(n);
    }

    // Cost: O(1).
    #[inline]
    pub(super) fn is_empty(&self) -> bool {
        self.0.as_ref().is_none_or(|t| t.is_empty())
    }

    // Cost: O(1).
    #[inline]
    pub(super) fn len(&self) -> usize {
        self.0.as_ref().map_or(0, |t| t.len())
    }

    // Cost: O(1) amortized.
    pub(super) fn insert(&mut self, key: Symbol, value: Value) -> Option<Value> {
        self.table_mut().insert(key, value)
    }

    // Cost: O(1).
    #[inline]
    pub(super) fn contains_key(&self, key: &Symbol) -> bool {
        self.0.as_ref().is_some_and(|t| t.contains_key(key))
    }

    // Cost: O(1).
    #[inline]
    pub(super) fn get(&self, key: &Symbol) -> Option<&Value> {
        self.0.as_ref()?.get(key)
    }

    // Cost: O(1).
    #[inline]
    pub(super) fn get_mut(&mut self, key: &Symbol) -> Option<&mut Value> {
        self.0.as_mut()?.get_mut(key)
    }

    // Cost: O(1).
    pub(super) fn remove(&mut self, key: &Symbol) -> Option<Value> {
        self.0.as_mut()?.remove(key)
    }

    // Cost: O(1) amortized; the first call allocates.
    pub(super) fn entry(
        &mut self,
        key: Symbol,
    ) -> std::collections::hash_map::Entry<'_, Symbol, Value> {
        self.table_mut().entry(key)
    }

    // Cost: O(e), e = entries.
    pub(super) fn clear(&mut self) {
        if let Some(t) = self.0.as_mut() {
            t.clear();
        }
    }

    // Cost: O(1) to start; O(e) to exhaust.
    pub(super) fn iter(&self) -> impl Iterator<Item = (&Symbol, &Value)> + '_ {
        self.0.iter().flat_map(|t| t.iter())
    }

    // Cost: O(1) to start; O(e) to exhaust.
    pub(super) fn keys(&self) -> impl Iterator<Item = &Symbol> + '_ {
        self.0.iter().flat_map(|t| t.keys())
    }

    // Cost: O(1) to start; O(e) to exhaust.
    pub(super) fn values_mut(&mut self) -> impl Iterator<Item = &mut Value> + '_ {
        self.0.iter_mut().flat_map(|t| t.values_mut())
    }

    /// The entries by value (an empty table, not allocated, when none).
    // Cost: O(1).
    pub(super) fn into_table(self) -> Table {
        self.0.map(|t| *t).unwrap_or_default()
    }
}

impl FromIterator<(Symbol, Value)> for ExtraMap {
    // Cost: O(n).
    fn from_iter<T: IntoIterator<Item = (Symbol, Value)>>(iter: T) -> Self {
        let table: Table = iter.into_iter().collect();
        Self((!table.is_empty()).then(|| Box::new(table)))
    }
}
