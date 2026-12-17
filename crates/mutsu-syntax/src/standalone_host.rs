//! The object model a parse uses when no interpreter is linked.
//!
//! The RakuAST frontend builds a few runtime objects as it converts a tree: a
//! node's `RakuAST::Origin` (its line and character range), a `Doc::Block`'s
//! config hash, a label. The `mutsu` interpreter makes them real Raku objects
//! through the hooks of [`crate::rakuast::item::ItemHost`]. A tool that links
//! only this crate has no interpreter, so [`crate::parse`] installs this
//! minimal one instead: an object is a class name and its attributes, a hash
//! is its entries, and a node, pair or list handed to the host stays the item
//! it is. Nothing here runs code.
//!
//! Only one object model can be installed in a process, and the first
//! install wins: `mutsu` installs its own before it parses anything.

use std::any::Any;
use std::hash::{Hash, Hasher};
use std::sync::{Arc, RwLock};

use crate::ast::host_value::HostObject;
use crate::ast::{HostValue, Literal};
use crate::rakuast::RakuAstNode;
use crate::rakuast::item::{Item, ItemHost};
use crate::symbol::Symbol;

/// An instance: its class and its attributes, in the order they were set.
#[derive(Debug)]
struct Instance {
    class: Symbol,
    attrs: RwLock<Vec<(String, Item)>>,
}

/// A hash or a `Map`: its entries.
#[derive(Debug)]
struct Hash_ {
    entries: Vec<(String, Item)>,
}

/// A node, pair or list the frontend handed to the host as a literal.
#[derive(Debug)]
struct Held(Item);

// Cost: O(s), s = size of the object's debug rendering.
fn debug_hash(object: &dyn std::fmt::Debug) -> u64 {
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    format!("{object:?}").hash(&mut hasher);
    hasher.finish()
}

impl Instance {
    // Cost: O(a), a = attributes.
    fn snapshot(&self) -> Vec<(String, Item)> {
        self.attrs
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }
}

impl HostObject for Instance {
    // Cost: O(a), a = attributes.
    fn host_hash(&self) -> u64 {
        debug_hash(&(self.class, self.snapshot()))
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    // Cost: O(a), a = attributes.
    fn host_eq(&self, other: &dyn HostObject) -> bool {
        other
            .as_any()
            .downcast_ref::<Instance>()
            .is_some_and(|o| o.class == self.class && o.snapshot() == self.snapshot())
    }
}

impl HostObject for Hash_ {
    // Cost: O(e), e = entries.
    fn host_hash(&self) -> u64 {
        debug_hash(&self.entries)
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    // Cost: O(e), e = entries.
    fn host_eq(&self, other: &dyn HostObject) -> bool {
        other
            .as_any()
            .downcast_ref::<Hash_>()
            .is_some_and(|o| o.entries == self.entries)
    }
}

impl HostObject for Held {
    // Cost: O(n), n = size of the item.
    fn host_hash(&self) -> u64 {
        debug_hash(&self.0)
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    // Cost: O(n), n = size of the smaller item.
    fn host_eq(&self, other: &dyn HostObject) -> bool {
        other
            .as_any()
            .downcast_ref::<Held>()
            .is_some_and(|o| o.0 == self.0)
    }
}

// Cost: O(1).
fn object(object: impl HostObject) -> Item {
    Item::Lit(Literal::from_host(HostValue::from_host(Arc::new(object))))
}

// Cost: O(1).
fn instance(host: &HostValue) -> Option<&Instance> {
    host.object().as_any().downcast_ref::<Instance>()
}

// Cost: O(1).
fn held(host: &HostValue) -> Option<&Item> {
    host.object().as_any().downcast_ref::<Held>().map(|h| &h.0)
}

// Cost: O(1).
fn held_node(host: &HostValue) -> Option<&RakuAstNode> {
    match held(host)? {
        Item::Node(node) => Some(node),
        _ => None,
    }
}

// Cost: O(s), s = size of the item's rendering.
fn to_string(item: &Item) -> String {
    if let Some(node) = item.node_of() {
        return node.class.printed_name().to_string();
    }
    match item.as_host().and_then(instance) {
        Some(object) => object.class.resolve(),
        None => format!("{item:?}"),
    }
}

// Cost: O(1).
fn type_name(item: &Item) -> String {
    match item {
        Item::Node(node) => node.class.printed_name().to_string(),
        Item::Pair(_) => "Pair".to_string(),
        Item::List(_) => "List".to_string(),
        Item::Lit(_) => match item.as_host().and_then(instance) {
            Some(object) => object.class.resolve(),
            None => "Any".to_string(),
        },
    }
}

static HOST: ItemHost = ItemHost {
    to_string,
    list_items: |_| None,
    deref: |host| Item::Lit(Literal::from_host(host.clone())),
    deitemize: |host| Item::Lit(Literal::from_host(host.clone())),
    eqv: |a, b| a == b,
    type_name,
    from_host: |host| match held(host) {
        Some(item) => item.clone(),
        None => Item::Lit(Literal::from_host(host.clone())),
    },
    to_literal: |item| match object(Held(item.clone())) {
        Item::Lit(lit) => lit,
        _ => Literal::NIL,
    },
    attr: |host, name| {
        let object = instance(host)?;
        let attrs = object
            .attrs
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        attrs
            .iter()
            .find(|(k, _)| k == name)
            .map(|(_, v)| v.clone())
    },
    set_attr: |host, name, value| {
        let Some(object) = instance(host) else {
            return false;
        };
        let mut attrs = object
            .attrs
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        match attrs.iter_mut().find(|(k, _)| k == name) {
            Some(slot) => slot.1 = value,
            None => attrs.push((name.to_string(), value)),
        }
        true
    },
    class_name: |host| instance(host).map(|o| o.class),
    make_instance: |class, attrs| {
        object(Instance {
            class,
            attrs: RwLock::new(attrs),
        })
    },
    make_hash: |entries| object(Hash_ { entries }),
    make_map: |entries| object(Hash_ { entries }),
    hash_entries: |host| {
        host.object()
            .as_any()
            .downcast_ref::<Hash_>()
            .map(|h| h.entries.clone())
    },
    raku: to_string,
    debug_name: to_string,
    unmixed: |_| None,
    fill_compunit: |_, _| false,
    replace_node: |_, _| false,
    host_node: held_node,
    host_is_node: |host| held_node(host).is_some(),
    normalize_host: |_, _| Ok(None),
    render_host: |host, indent| {
        held_node(host).map(|node| crate::rakuast::render::render_node(node, indent))
    },
};

/// Install the standalone object model, unless one is installed already.
// Cost: O(1).
pub fn install() {
    crate::rakuast::item::install_item_host(&HOST);
}
