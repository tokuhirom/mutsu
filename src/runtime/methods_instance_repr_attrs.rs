//! Buildable attributes (public, or private `is built`) in the default
//! instance `.raku` and `.gist` rendering.

use super::*;
use crate::meta_ns::MetaNs;
use crate::value::{AttrMap, MixinOverrides};

impl Interpreter {
    /// Render what [`crate::runtime::type_state::TypeState::collect_public_raku_attr_values`] read, as
    /// `name => value.raku` parts.
    ///
    /// This runs user code (a value's `.raku`, a Proxy's FETCH), so the
    /// caller must not hold the instance's attribute lock any more: a FETCH
    /// that writes an attribute of the same instance (`AttrX::Mooish`'s lazy
    /// builder bumping a counter with `++⚛$!builds`) would wait for that
    /// lock forever.
    // Cost: O(a), a = the values, plus each value's `.raku`.
    pub(crate) fn render_public_raku_attrs(
        &mut self,
        values: Vec<(ClassAttributeDef, Value)>,
    ) -> Result<Vec<String>, RuntimeError> {
        let mut parts = Vec::with_capacity(values.len());
        for (attr, value) in values {
            let value = value.deref_container();
            // `C.new(l => [@a.map(…),])` shows what the unread Seq answers.
            self.reify_nested_for_method(&value, "raku")?;
            let rendered = match self.dispatch_raku_leaf(&value) {
                Ok(text) => text.to_string_value(),
                Err(e) if e.is_dispatch_miss("raku") => value.to_string_value(),
                Err(e) => return Err(e),
            };
            let rendered = if attr.sigil == '$' {
                crate::builtins::methods_0arg::raku_repr::itemize_scalar_repr(&value, rendered)
            } else {
                rendered
            };
            parts.push(format!("{} => {}", attr.name, rendered));
        }
        Ok(parts)
    }
}

impl crate::runtime::type_state::TypeState {
    /// Read the public class and role attributes the default `.raku` and
    /// `.gist` render, from their respective live cells. A role mixed into an
    /// instance does not put its attributes in the wrapped class's attribute
    /// map. Only reads: [`crate::runtime::Interpreter::render_public_raku_attrs`] renders them once
    /// the caller has released the attribute map.
    // Cost: O(a log a + r), a = public attributes, r = composed roles.
    pub(crate) fn collect_public_raku_attr_values(
        &mut self,
        class_name: &str,
        attributes: &AttrMap,
        mixin: Option<&MixinOverrides>,
    ) -> Vec<(ClassAttributeDef, Value)> {
        let class_attrs = self.class_attribute_declarations(class_name);
        // A punned role's temporary class has been withdrawn by the time its
        // instance renders, but its attribute values remain on that instance.
        let class_attrs =
            if class_attrs.is_empty() && self.registry().roles.contains_key(class_name) {
                self.collect_role_attributes_for_class(class_name)
                    .into_iter()
                    .map(|attr| (class_name.to_string(), attr))
                    .collect()
            } else {
                class_attrs
            };
        let mut entries: Vec<(ClassAttributeDef, Option<String>, String)> = Vec::new();
        if let Some(mixins) = mixin {
            let mut seen = std::collections::HashSet::new();
            let mut roles: Vec<(i64, String)> = mixins
                .keys()
                .filter_map(|key| key.strip_prefix("__mutsu_role__"))
                .map(|role| {
                    let seq = mixins
                        .get(MetaNs::RoleSeq.str_key_for_str(role))
                        .and_then(|value| match value.view() {
                            ValueView::Int(seq) => Some(seq),
                            _ => None,
                        })
                        .unwrap_or(i64::MIN);
                    (seq, role.to_string())
                })
                .collect();
            roles.sort_by(|a, b| b.0.cmp(&a.0).then_with(|| a.1.cmp(&b.1)));
            for (_, role) in roles {
                for attr in self.collect_role_attributes_for_class(&role) {
                    if seen.insert((attr.name.clone(), attr.sigil)) {
                        entries.push((attr, Some(role.clone()), role.clone()));
                    }
                }
            }
        }
        // Rakudo renders the most recently mixed role first, then earlier
        // roles, then the class; each owner keeps its declaration order.
        // A punned role also appears as the instance's class. Its attributes
        // share the same cells and must be rendered only once.
        let punned_role = mixin.is_some() && self.registry().roles.contains_key(class_name);
        if !punned_role {
            entries.extend(
                class_attrs
                    .into_iter()
                    .map(|(declarer, attr)| (attr, None, declarer)),
            );
        }
        let mut values = Vec::new();
        for (attr, role, declarer) in entries {
            // Rakudo's `Mu.raku` lists the attributes `.new` builds: the public
            // ones and a private one declared `is built`.
            // A private one hides no public one of a parent, which has an entry
            // of its own.
            let listed = if attr.is_public {
                self.is_attribute_buildable(&declarer, &attr.name)
            } else {
                self.declares_built_attribute(&declarer, &attr.name)
            };
            if !listed {
                continue;
            }
            // Reading a class attribute vivifies it, matching
            // `Attribute.get_value` in Rakudo (#11003).
            let value = match (&role, mixin) {
                (Some(role), Some(mixins)) => mixins.role_attribute(role, &attr.name),
                // Classes that declare one name keep a value each.
                _ => match self.qualified_attr_key(attributes, &declarer, &attr.name) {
                    Some(key) => attributes.get_vivify(key.as_str()).cloned(),
                    None => attributes.get_vivify(attr.name.as_str()).cloned(),
                },
            };
            let Some(value) = value else { continue };
            values.push((attr, value));
        }
        values
    }
}
