//! When an attribute's accessor becomes a method of its class.
//!
//! Rakudo composes the attributes of a class one after another, and
//! `Attribute.compose` adds the accessor. So a hook (`$attr does role {
//! method compose(Mu \package) { ... } }`) finds the accessors of the
//! attributes before its own, and its own once it called the next `compose`:
//! PDF::Content adds a method of its own `unless
//! package.^declares_method($name)`. mutsu registers all accessors with the
//! class body, and hides the later ones while a hook runs.

use super::*;

impl Interpreter {
    /// Hide the accessors of the attributes of `owner` from `attr` on, while
    /// the hook of `attr` runs. `earlier` are the attributes whose hook ran.
    // Cost: O(a * h), a = attributes of the class, h = `earlier`.
    pub(super) fn hide_accessors_from(&mut self, owner: &str, attr: &str, earlier: &[String]) {
        let names = self
            .types
            .registry()
            .classes
            .get(owner)
            .map(|class| {
                class
                    .attributes
                    .iter()
                    .map(|a| a.name.clone())
                    .skip_while(|name| name != attr)
                    .filter(|name| !earlier.contains(name))
                    .collect()
            })
            .unwrap_or_default();
        self.types
            .attributes_to_compose
            .push((owner.to_string(), names));
    }

    /// `Attribute.compose` on the attribute `attr` of `owner`: its accessor is
    /// a method of the class from here on.
    // Cost: O(n), n = attributes that wait.
    pub(crate) fn compose_attribute(&mut self, owner: &str, attr: &str) {
        for (class, names) in &mut self.types.attributes_to_compose {
            if class == owner {
                names.retain(|name| name != attr);
            }
        }
    }

    /// `.^lookup` / `.^find_method` / `.^can` of `name` on a class whose own
    /// method of that name is an accessor that is not composed yet asks the
    /// class's parent, which is answered here; `None` for any other class.
    // Cost: O(1) while no hook runs, else O(n), n = attributes that wait.
    pub(super) fn asked_past_accessor(&mut self, invocant: &Value, name: &str) -> Option<Value> {
        if self.types.attributes_to_compose.is_empty() {
            return None;
        }
        let owner = self.mop_receiver_owner(invocant);
        if !self.types.accessor_waits(&owner, name)
            || self
                .types
                .registry()
                .user_method_overloads(&owner, name)
                .is_some()
        {
            return None;
        }
        let parent = self.types.class_mro(&owner).get(1).copied()?;
        Some(Value::package(parent))
    }
}

impl super::type_state::TypeState {
    /// Whether the accessor `name` of `owner` is not composed yet.
    // Cost: O(1) while no hook runs, else O(n), n = attributes that wait.
    pub(crate) fn accessor_waits(&self, owner: &str, name: &str) -> bool {
        self.attributes_to_compose
            .iter()
            .any(|(class, names)| class == owner && names.iter().any(|n| n == name))
    }
}
