//! The per-routine cache of a method's resolved parameter types (ADR-21102
//! extended to parameters): for one registry write generation and one owner
//! class, each typed parameter's resolved constraint and the instance
//! type-check memo's key for it.

use crate::symbol::Symbol;
use std::sync::Arc;

/// One typed parameter's entry: the constraint as resolution spells it in the
/// method's scope, and the type half of the instance memo's key for it
/// (`None` when the memo refuses the type).
#[derive(Debug)]
pub struct ParamTypeKey {
    pub resolved: Arc<str>,
    pub memo: Option<(Symbol, bool)>,
    /// Set when the constraint means the core type of that name here and an
    /// argument's shape can answer it.
    pub inline: Option<super::inline_param_admission::InlineParamAdmission>,
    /// The type object an omitted named parameter without a default binds;
    /// `None` when the general binder has to answer (a subset's refinee is
    /// checked, a `:D` type has none).
    pub omitted: Option<crate::value::Value>,
}

/// Per parameter index, its [`ParamTypeKey`]; `None` for an untyped
/// parameter or the invocant.
pub type ParamTypeKeys = Arc<[Option<ParamTypeKey>]>;

#[derive(Debug)]
struct ParamTypeEntry {
    generation: u64,
    owner: Symbol,
    keys: ParamTypeKeys,
}

/// The most owners a method body keeps keys for.
const ENTRIES: usize = 8;

/// The cache a method body keeps, the owner used last first, synchronized like
/// [`super::ReturnSpecCache`]: one lock, and entries tagged with the
/// registry's generation. A method of a role has several owners, the classes
/// that compose the role. A cloned or decoded chunk starts cold.
#[derive(Debug, Default)]
pub struct ParamTypeCache(std::sync::Mutex<Vec<ParamTypeEntry>>);

impl Clone for ParamTypeCache {
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl ParamTypeCache {
    /// The keys filled for `owner` in `generation`.
    // Cost: one uncontended lock, up to `ENTRIES` word compares and an `Arc`
    // clone.
    pub fn get(&self, generation: u64, owner: Symbol) -> Option<ParamTypeKeys> {
        let mut entries = self.0.lock().unwrap_or_else(|e| e.into_inner());
        let at = entries
            .iter()
            .position(|e| e.generation == generation && e.owner == owner)?;
        entries.swap(0, at);
        entries.first().map(|e| Arc::clone(&e.keys))
    }

    /// Remember the keys of `owner`. Entries of another generation are
    /// dropped, and the one in the last place when there is no room.
    // Cost: O(`ENTRIES`), one uncontended lock.
    pub fn set(&self, generation: u64, owner: Symbol, keys: ParamTypeKeys) {
        let mut entries = self.0.lock().unwrap_or_else(|e| e.into_inner());
        entries.retain(|e| e.generation == generation && e.owner != owner);
        entries.truncate(ENTRIES - 1);
        entries.insert(
            0,
            ParamTypeEntry {
                generation,
                owner,
                keys,
            },
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn two_owners_keep_their_keys() {
        let cache = ParamTypeCache::default();
        let keys = |n: usize| -> ParamTypeKeys { (0..n).map(|_| None).collect() };
        let (a, b) = (Symbol::intern("A"), Symbol::intern("B"));
        cache.set(1, a, keys(1));
        cache.set(1, b, keys(2));
        for _ in 0..2 {
            assert_eq!(cache.get(1, a).map(|k| k.len()), Some(1));
            assert_eq!(cache.get(1, b).map(|k| k.len()), Some(2));
        }
        cache.set(2, a, keys(3));
        assert!(cache.get(1, b).is_none());
        assert_eq!(cache.get(2, a).map(|k| k.len()), Some(3));
    }
}
