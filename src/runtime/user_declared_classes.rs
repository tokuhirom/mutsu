//! The names of the classes the program declared, one table for every thread.
//!
//! The class registry is one world table (ADR-17216): a class composed on one
//! thread, such as the class of `P but R`, is registered for all of them. This
//! set describes the same classes, so it has to be shared the same way. As a
//! copy taken when a thread is spawned, it left a class another thread made
//! registered but not declared: `Mu`'s own attribute rules applied to it, and
//! every method call on its objects took the general path (#17228).

use super::world_cell::WorldCell;
use rustc_hash::FxHashSet;

/// See the module docs, and `TypeState::user_declared_classes` for what the
/// set means.
#[derive(Debug, Default)]
pub(crate) struct UserDeclaredClasses {
    names: WorldCell<FxHashSet<String>>,
}

impl UserDeclaredClasses {
    /// The same table for a spawned thread.
    // Cost: O(1).
    pub(crate) fn share(&self) -> Self {
        Self {
            names: self.names.share(),
        }
    }

    /// Whether the program declared a class `name`.
    // Cost: O(n) expected, n = name.len() (one hash).
    #[inline]
    pub(crate) fn contains(&self, name: &str) -> bool {
        self.names.read().contains(name)
    }

    /// Whether the program declared no class.
    // Cost: O(1).
    #[inline]
    pub(crate) fn is_empty(&self) -> bool {
        self.names.read().is_empty()
    }

    /// All the names, for a walk.
    // Cost: O(1).
    pub(crate) fn names(&self) -> std::cell::Ref<'_, FxHashSet<String>> {
        self.names.read()
    }

    /// Note that the program declared a class `name`.
    // Cost: O(n) expected, n = name.len(); a new name copies the table when
    // another thread holds a snapshot of it.
    pub(crate) fn insert(&self, name: &str) {
        if !self.contains(name) {
            self.names.write(|names| names.insert(name.to_string()));
        }
    }

    /// Take `name` out again. Returns whether it was there.
    // Cost: as for [`Self::insert`].
    pub(crate) fn remove(&self, name: &str) -> bool {
        self.contains(name) && self.names.write(|names| names.remove(name))
    }
}

#[cfg(test)]
mod tests {
    use super::UserDeclaredClasses;

    #[test]
    fn a_name_noted_by_one_holder_is_seen_by_the_other() {
        let here = UserDeclaredClasses::default();
        here.insert("Before");
        let there = here.share();
        assert!(there.contains("Before"));
        there.insert("Later");
        assert!(here.contains("Later"));
        assert!(here.remove("Later"));
        assert!(!here.remove("Later"));
        assert!(!there.contains("Later"));
    }
}
