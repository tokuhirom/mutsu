//! The resolved return types a routine remembers (ADR-21102 §2.2).

use crate::symbol::Symbol;
use std::sync::Arc;

/// A routine's resolved return type, cached for one registry write
/// generation and one declaring package (ADR-21102 §2.2): the spelling it was
/// resolved from, what `resolve_return_spec_in` made of it, and the type half
/// of the instance type-check memo's key for it (§2.3), `None` when the memo
/// refuses the spec.
#[derive(Debug, Clone)]
pub struct ReturnSpecEntry {
    pub generation: u64,
    pub def_package: Symbol,
    pub spec: Arc<str>,
    pub resolved: Arc<str>,
    pub memo_type: Option<(Symbol, bool)>,
    /// Whether `resolved` names a definite return value (`--> 42`,
    /// `is_definite_return_spec`) rather than a type.
    pub definite: bool,
}

/// The most entries a routine keeps.
const ENTRIES: usize = 8;

/// The [`ReturnSpecEntry`] values a routine keeps, the one used last first. A
/// sub has one package. A method of a role is compiled once and runs for every
/// class that composes the role, each of them its declaring package in turn:
/// with one entry, calls that alternate between two such classes resolved the
/// type again each time (Monad's `Maybe` families, #17228).
///
/// It follows the method-site memo's synchronization (`MethodSiteCaches`): one
/// lock, and entries tagged with the registry's generation. A cloned routine
/// starts cold.
#[derive(Debug, Default)]
pub struct ReturnSpecCache(std::sync::Mutex<Vec<ReturnSpecEntry>>);

impl Clone for ReturnSpecCache {
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl ReturnSpecCache {
    /// The entry for `spec` declared in `def_package`, when it was filled in
    /// `generation`. It becomes the one used last.
    // Cost: O(|spec|) for the spelling compare, one uncontended lock and up
    // to `ENTRIES` word compares.
    pub fn get(&self, generation: u64, def_package: Symbol, spec: &str) -> Option<ReturnSpecEntry> {
        let mut entries = self.0.lock().unwrap_or_else(|e| e.into_inner());
        let at = entries.iter().position(|e| {
            e.generation == generation && e.def_package == def_package && &*e.spec == spec
        })?;
        entries.swap(0, at);
        entries.first().cloned()
    }

    /// The entry filled in `generation` whose spec resolved to `resolved`:
    /// what a method's return check asks once the call has handed it the
    /// resolved spelling alone. The one used last is asked first.
    // Cost: O(|resolved|) per entry of the generation, one uncontended lock.
    pub fn get_resolved(&self, generation: u64, resolved: &str) -> Option<ReturnSpecEntry> {
        let entries = self.0.lock().unwrap_or_else(|e| e.into_inner());
        entries
            .iter()
            .find(|e| e.generation == generation && &*e.resolved == resolved)
            .cloned()
    }

    /// Remember `entry` as the one used last. Entries of another generation
    /// are dropped, and the one in the last place when there is no room.
    // Cost: O(`ENTRIES`), one uncontended lock.
    pub fn set(&self, entry: ReturnSpecEntry) {
        let mut entries = self.0.lock().unwrap_or_else(|e| e.into_inner());
        entries.retain(|e| {
            e.generation == entry.generation
                && !(e.def_package == entry.def_package && e.spec == entry.spec)
        });
        entries.truncate(ENTRIES - 1);
        entries.insert(0, entry);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn entry(generation: u64, package: &str, resolved: &str) -> ReturnSpecEntry {
        ReturnSpecEntry {
            generation,
            def_package: Symbol::intern(package),
            spec: "T".into(),
            resolved: resolved.into(),
            memo_type: None,
            definite: false,
        }
    }

    #[test]
    fn two_packages_keep_an_entry_each() {
        let cache = ReturnSpecCache::default();
        cache.set(entry(1, "A", "A::T"));
        cache.set(entry(1, "B", "B::T"));
        for _ in 0..2 {
            for (package, resolved) in [("A", "A::T"), ("B", "B::T")] {
                let hit = cache.get(1, Symbol::intern(package), "T");
                assert_eq!(
                    hit.map(|e| e.resolved.to_string()),
                    Some(resolved.to_string())
                );
            }
        }
        assert!(cache.get(2, Symbol::intern("A"), "T").is_none());
        assert!(cache.get(1, Symbol::intern("A"), "U").is_none());
    }

    #[test]
    fn a_write_of_the_registry_and_the_limit_drop_entries() {
        let cache = ReturnSpecCache::default();
        for i in 0..ENTRIES + 3 {
            cache.set(entry(1, &format!("P{i}"), "T"));
        }
        assert!(cache.get(1, Symbol::intern("P0"), "T").is_none());
        assert!(cache.get(1, Symbol::intern("P10"), "T").is_some());
        cache.set(entry(2, "A", "T"));
        assert!(cache.get(1, Symbol::intern("P10"), "T").is_none());
        assert_eq!(cache.0.lock().map(|e| e.len()).ok(), Some(1));
    }
}
