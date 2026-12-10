//! Methods `.^add_method` installs on a value mixin's composition
//! (`my $s = "x" but R; $s.^add_method("bar", method { ... })`).
//!
//! rakudo adds the method to the mixin's anonymous class, the `.WHAT` of the
//! value, so every value of that composition answers it. A value mixin has no
//! registered class in mutsu: its type is the composition node, a
//! [`MixinOverrides`] shared by every value with the same composition. The
//! methods live on that node, behind their own lock for the same reason as the
//! `.^set_name` name (`mixin_type_name.rs`): the node is written in place,
//! through every alias, and may be shared with other threads.

use super::{MixinOverrides, Value};
use std::collections::HashMap;
use std::sync::PoisonError;
use std::sync::atomic::{AtomicBool, Ordering};

/// The methods added to one composition, by name (`!name` for a private one).
/// Each node owns its own table: a copy of the composition copies the values,
/// so the cycle collector traces every edge from exactly one node.
pub(crate) type AddedMethods = HashMap<String, Value>;

/// Whether any composition has ever been given a method. Until one has, a
/// mixin dispatch answers [`MixinOverrides::added_method`] without taking the
/// lock.
static ANY_ADDED: AtomicBool = AtomicBool::new(false);

impl MixinOverrides {
    /// The method `.^add_method` installed under `name` on this composition.
    // Cost: O(1).
    pub(crate) fn added_method(&self, name: &str) -> Option<Value> {
        if !ANY_ADDED.load(Ordering::Acquire) {
            return None;
        }
        self.added_methods
            .read()
            .unwrap_or_else(PoisonError::into_inner)
            .get(name)
            .cloned()
    }

    /// The names of the methods installed on this composition.
    // Cost: O(k), k = the added methods.
    pub(crate) fn added_method_names(&self) -> Vec<String> {
        if !ANY_ADDED.load(Ordering::Acquire) {
            return Vec::new();
        }
        self.added_methods
            .read()
            .unwrap_or_else(PoisonError::into_inner)
            .keys()
            .cloned()
            .collect()
    }

    /// Install `method` under `name`, visibly through every alias of the node.
    // Cost: O(1) amortized.
    pub(crate) fn add_method(&self, name: &str, method: Value) {
        ANY_ADDED.store(true, Ordering::Release);
        self.added_methods
            .write()
            .unwrap_or_else(PoisonError::into_inner)
            .insert(name.to_string(), method);
    }

    /// A copy of the table, for a copy of this composition to start from.
    // Cost: O(k), k = the added methods.
    pub(crate) fn added_methods_snapshot(&self) -> AddedMethods {
        self.added_methods
            .read()
            .unwrap_or_else(PoisonError::into_inner)
            .clone()
    }

    /// Visit every added method, for the cycle collector.
    // Cost: O(k), k = the added methods.
    pub(crate) fn for_each_added_method(&self, mut f: impl FnMut(&Value)) {
        self.added_methods
            .read()
            .unwrap_or_else(PoisonError::into_inner)
            .values()
            .for_each(&mut f);
    }

    /// Drop the table (the cycle collector's edge release).
    // Cost: O(k), k = the added methods.
    pub(crate) fn clear_added_methods(&mut self) {
        self.added_methods
            .get_mut()
            .unwrap_or_else(PoisonError::into_inner)
            .clear();
    }
}
