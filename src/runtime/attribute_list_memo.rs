//! The `Attribute` objects `.^attributes` lists, remembered per class.
//!
//! Rakudo keeps one meta-object per attribute; building one here formats and
//! resolves names and fills a dozen entries, for every attribute of the class
//! on every call (EEL's state copier asks for each event it copies, #17530).
//!
//! An object is kept only when nothing but the registry decides it, so that it
//! holds for the registry generation it was built under. Built again each time
//! are:
//!
//! - an attribute whose declared type is not a core one: its name is resolved
//!   from the scope that asks;
//! - one whose default is code: its `.build` closes over that scope;
//! - one a trait was applied to, or a class metaclass declares: the registry
//!   already keeps that object, or it has an identity of its own.

use super::*;
use crate::symbol::Symbol;
use std::sync::Arc;

/// One entry of a class's list.
#[derive(Clone)]
enum ListedAttribute {
    Kept(Value),
    /// The attribute at this place in the class's own declarations.
    Built { owner: Symbol, index: usize },
}

/// The lists of one registry write generation, by class and `:local`.
#[derive(Default)]
pub(crate) struct AttributeListMemo {
    generation: u64,
    lists: rustc_hash::FxHashMap<(Symbol, bool), Arc<[ListedAttribute]>>,
}

impl Interpreter {
    /// [`Self::collect_attribute_objects`], for a declared class through the
    /// memo.
    // Cost: O(a), a = attributes listed, plus the building of those the memo
    // does not keep; the first call of a generation builds them all.
    pub(crate) fn listed_attribute_objects(&mut self, class: Symbol, local_only: bool) -> Vec<Value> {
        let generation = self.types.registry_write_generation();
        let memo = &mut self.caches.attribute_lists;
        if memo.generation != generation {
            memo.generation = generation;
            memo.lists.clear();
        }
        let list = match memo.lists.get(&(class, local_only)) {
            Some(list) => Arc::clone(list),
            None => match self.attribute_list(class, local_only) {
                Some(list) => {
                    if self.types.registry_write_generation() == generation {
                        self.caches
                            .attribute_lists
                            .lists
                            .insert((class, local_only), Arc::clone(&list));
                    }
                    list
                }
                None => return self.collect_attribute_objects(class.as_str(), local_only),
            },
        };
        let listed = list
            .iter()
            .filter_map(|entry| match entry {
                ListedAttribute::Kept(object) => Some(object.clone()),
                ListedAttribute::Built { owner, index } => {
                    let attr = {
                        let registry = self.types.registry();
                        registry.classes.get(owner.as_str())?.attributes.get(*index)?.clone()
                    };
                    Some(self.make_attribute_object(&attr, owner.as_str()))
                }
            })
            .collect::<Vec<_>>();
        #[cfg(debug_assertions)]
        self.check_listed_attributes(class, local_only, &listed);
        listed
    }

    /// The list of a class declared in Raku code whose ancestors are too;
    /// `None` for any other, whose attributes come from the models of the
    /// built-in types.
    // Cost: O(a), a = attributes of the class and its ancestors, each built.
    fn attribute_list(&self, class: Symbol, local_only: bool) -> Option<Arc<[ListedAttribute]>> {
        let owners: Vec<Symbol> = {
            let registry = self.types.registry();
            let class_def = registry.classes.get(class.as_str())?;
            if local_only || class_def.mro.is_empty() {
                vec![class]
            } else {
                class_def.mro.to_vec()
            }
        };
        let modelled = |name: &str| {
            name.starts_with("Pod::")
                || name.starts_with("RakuAST::")
                || matches!(name, "Exception" | "Attribute")
        };
        if owners.iter().any(|owner| modelled(owner.as_str())) {
            return None;
        }
        let mut list = Vec::new();
        for owner in owners {
            if matches!(owner.as_str(), "Any" | "Mu") {
                continue;
            }
            let attributes: Vec<ClassAttributeDef> = {
                let registry = self.types.registry();
                match registry.classes.get(owner.as_str()) {
                    Some(class_def) => class_def.attributes.iter().cloned().collect(),
                    None => continue,
                }
            };
            for (index, attr) in attributes.iter().enumerate() {
                list.push(if self.registry_decides_attribute(attr, owner.as_str()) {
                    ListedAttribute::Kept(self.make_attribute_object(attr, owner.as_str()))
                } else {
                    ListedAttribute::Built { owner, index }
                });
            }
        }
        Some(list.into())
    }

    /// Whether the object of `attr` is the same from wherever it is asked for
    /// (see the module doc).
    // Cost: O(n), n = length of the names, plus hashed probes.
    fn registry_decides_attribute(&self, attr: &ClassAttributeDef, owner: &str) -> bool {
        if !(attr.default_is_seed || attr.default_is_trait)
            && attr
                .default
                .as_ref()
                .is_some_and(|default| default.literal().is_none())
        {
            return false;
        }
        let registry = self.types.registry();
        if registry.declare_attribute_classes.contains_key(owner)
            || registry
                .class_attribute_trait_objects
                .contains_key(&(owner.to_string(), attr.name.clone()))
            || registry.class_role_param_bindings.contains_key(owner)
        {
            return false;
        }
        let core = |name: &str| {
            crate::ast::core_named_type::is_core_type_name(name)
                && !registry.classes.contains_key(name)
                && !registry.roles.contains_key(name)
                && !crate::symbol::may_have_lexical_storage(Symbol::intern(name))
        };
        attr.type_constraint.as_deref().is_none_or(core)
            && registry
                .classes
                .get(owner)
                .and_then(|class_def| class_def.attribute_types.get(&attr.name))
                .is_none_or(|name| core(name))
    }

    /// The remembered objects say what freshly built ones do.
    // Cost: as `collect_attribute_objects`.
    #[cfg(debug_assertions)]
    fn check_listed_attributes(&self, class: Symbol, local_only: bool, listed: &[Value]) {
        let facts = |objects: &[Value]| {
            objects
                .iter()
                .map(|object| match object.view() {
                    ValueView::Instance { attributes, .. } => {
                        let map = attributes.as_map();
                        let fact = |key| map.get(key).map(Value::to_string_value);
                        [fact(crate::sym!("name")), fact(crate::sym!("type")), fact(crate::sym!("is_rw"))]
                    }
                    _ => [None, None, None],
                })
                .collect::<Vec<_>>()
        };
        let fresh = self.collect_attribute_objects(class.as_str(), local_only);
        debug_assert_eq!(facts(listed), facts(&fresh), "attributes of {class:?}");
    }
}
