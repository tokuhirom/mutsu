//! The attributes of the class that stands in for a role an `is R` header
//! puns (`install_role_puns`), so a later `R.new` constructs with them
//! (#20512).

use super::*;
use std::collections::HashMap;

impl Interpreter {
    /// The attributes, and their `is built` traits, of `base_role` and the
    /// roles it composes (`composed`, possibly parameterized spellings), the
    /// role's own first.
    // Cost: O(r * a), r = roles, a = attributes per role.
    pub(super) fn punned_role_attributes(
        &self,
        base_role: &str,
        composed: &[String],
    ) -> (
        super::class_attributes::ClassAttributes,
        HashMap<String, crate::ast::BuiltTrait>,
    ) {
        let mut attributes: Vec<ClassAttributeDef> = Vec::new();
        let mut built = HashMap::new();
        let registry = self.registry();
        let names = std::iter::once(base_role)
            .chain(composed.iter().map(|r| r.split_once('[').map_or(r.as_str(), |(b, _)| b)));
        for name in names {
            let Some(role) = registry.roles.get(name) else {
                continue;
            };
            for attr in &role.attributes {
                if !attributes
                    .iter()
                    .any(|a| a.name == attr.name && a.sigil == attr.sigil)
                {
                    attributes.push(attr.clone());
                }
            }
            for (attr_name, &trait_) in &role.attribute_built {
                built.entry(attr_name.clone()).or_insert(trait_);
            }
        }
        (attributes.into(), built)
    }
}
