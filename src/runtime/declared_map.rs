//! A name-keyed table that remembers the order its names were declared in.
//!
//! A role's methods are looked up by name, but `R.^methods`, and the
//! `.^methods` of a class that composes the role, list them in the order of
//! the role's body. A plain `HashMap` gives a different order in every run.

use std::collections::HashMap;

#[derive(Debug, Clone)]
pub(crate) struct DeclaredMap<V> {
    entries: Vec<(String, V)>,
    positions: HashMap<String, usize>,
}

impl<V> Default for DeclaredMap<V> {
    // Cost: O(1).
    fn default() -> Self {
        Self {
            entries: Vec::new(),
            positions: HashMap::new(),
        }
    }
}

impl<V> DeclaredMap<V> {
    // Cost: O(1) expected.
    pub(crate) fn contains_key(&self, name: &str) -> bool {
        self.positions.contains_key(name)
    }

    // Cost: O(1) expected.
    pub(crate) fn get(&self, name: &str) -> Option<&V> {
        self.positions.get(name).map(|&at| &self.entries[at].1)
    }

    // Cost: O(1) expected.
    pub(crate) fn get_mut(&mut self, name: &str) -> Option<&mut V> {
        let at = *self.positions.get(name)?;
        Some(&mut self.entries[at].1)
    }

    /// Sets the value of `name`. A name that is there already keeps its place.
    // Cost: O(1) expected.
    pub(crate) fn insert(&mut self, name: String, value: V) {
        if let Some(slot) = self.get_mut(&name) {
            *slot = value;
            return;
        }
        self.positions.insert(name.clone(), self.entries.len());
        self.entries.push((name, value));
    }

    /// The names and their values, in the order of declaration.
    // Cost: O(1); O(n) to run through, n = names.
    pub(crate) fn iter(&self) -> impl Iterator<Item = (&String, &V)> {
        self.entries.iter().map(|(name, value)| (name, value))
    }

    // Cost: as `iter`.
    pub(crate) fn keys(&self) -> impl Iterator<Item = &String> {
        self.entries.iter().map(|(name, _)| name)
    }

    // Cost: as `iter`.
    pub(crate) fn values(&self) -> impl Iterator<Item = &V> {
        self.entries.iter().map(|(_, value)| value)
    }

    // Cost: as `iter`.
    pub(crate) fn values_mut(&mut self) -> impl Iterator<Item = &mut V> {
        self.entries.iter_mut().map(|(_, value)| value)
    }
}

impl<V: Default> DeclaredMap<V> {
    /// The value of `name`, added at the end when the name is new.
    // Cost: O(1) expected.
    pub(crate) fn or_default(&mut self, name: &str) -> &mut V {
        let at = match self.positions.get(name) {
            Some(&at) => at,
            None => {
                self.positions.insert(name.to_string(), self.entries.len());
                self.entries.push((name.to_string(), V::default()));
                self.entries.len() - 1
            }
        };
        &mut self.entries[at].1
    }
}

impl<V> IntoIterator for DeclaredMap<V> {
    type Item = (String, V);
    type IntoIter = std::vec::IntoIter<(String, V)>;

    // Cost: O(1).
    fn into_iter(self) -> Self::IntoIter {
        self.entries.into_iter()
    }
}

impl<V> FromIterator<(String, V)> for DeclaredMap<V> {
    // Cost: O(n), n = entries.
    fn from_iter<I: IntoIterator<Item = (String, V)>>(iter: I) -> Self {
        let mut map = Self::default();
        for (name, value) in iter {
            map.insert(name, value);
        }
        map
    }
}
