//! The runtime side of a RakuAST field [`Item`]: the `Value` an item stands
//! for, and the item a `Value` becomes when the object model stores it in a
//! tree (ADR-21905 slice 7). A node is shared both ways, so the in-place
//! builders of the model write through the node every holder sees.

use crate::ast::literal::Literal;
use crate::rakuast::Item;
use crate::value::HostValueExt;
use crate::value::LiteralValueExt;
use crate::value::{Value, ValueView};

/// The runtime side of [`Item`] (ADR-21905 slice 8: the syntax crate
/// cannot carry these inherent methods).
pub(crate) trait ItemValueExt: Sized {
    fn from_value(value: impl std::borrow::Borrow<Value>) -> Item;
    fn from_values(values: &[Value]) -> Vec<Item>;
    fn to_value(&self) -> Value;
    fn to_values(items: &[Item]) -> Vec<Value>;
}

impl ItemValueExt for Item {
    /// The item a runtime value becomes in a tree.
    // Cost: O(1) for a node or a scalar; O(n) for a pair or list of n items.
    fn from_value(value: impl std::borrow::Borrow<Value>) -> Item {
        let value = value.borrow();
        match value.view() {
            ValueView::RakuAst(_) => match value.rakuast_arc() {
                Some(node) => Item::Node(node),
                None => Item::Lit(Literal::hosted(value.clone())),
            },
            ValueView::Pair(key, inner) => Item::pair(key.to_string(), Item::from_value(inner)),
            ValueView::ValuePair(key, inner) => {
                Item::pair_of(Item::from_value(key), Item::from_value(inner))
            }
            // The literal kinds a tree spells itself, so the syntax side reads
            // them as such (`RakuAST::Literal.from-value(42+i)`).
            ValueView::Complex(re, im) => Item::Lit(Literal::complex(re, im)),
            ValueView::BigInt(n) => Item::Lit(Literal::bigint((**n).clone())),
            ValueView::Version { .. } => Item::Lit(Literal::version(&value.to_string_value())),
            _ => Item::Lit(Literal::from(value.clone())),
        }
    }

    /// The items runtime values become.
    // Cost: O(n), n = values.
    fn from_values(values: &[Value]) -> Vec<Item> {
        values.iter().map(Item::from_value).collect()
    }

    /// The runtime value the item stands for.
    // Cost: O(1) for a node or a scalar; O(n) for a pair or list of n items.
    fn to_value(&self) -> Value {
        match self {
            Item::Node(node) => Value::rakuast_shared(node.clone()),
            Item::Lit(lit) => lit.to_value(),
            Item::Pair(pair) => match pair.0.as_str() {
                Some(key) => Value::pair(key.to_string(), pair.1.to_value()),
                None => Value::value_pair(pair.0.to_value(), pair.1.to_value()),
            },
            Item::List(items) => Value::array(items.iter().map(Item::to_value).collect()),
        }
    }

    /// The runtime values items stand for.
    // Cost: O(n), n = items.
    fn to_values(items: &[Item]) -> Vec<Value> {
        items.iter().map(Item::to_value).collect()
    }
}

static ITEM_HOST: crate::rakuast::item::ItemHost = crate::rakuast::item::ItemHost {
    to_string: |item| item.to_value().to_string_value(),
    list_items: |host| host.value().as_list_items().map(Item::from_values),
    deref: |host| Item::from_value(host.value().with_deref(|v| v.descalarize().clone())),
    deitemize: |host| Item::from_value(host.value().clone().deitemize_element()),
    eqv: |a, b| a.to_value().eqv(&b.to_value()),
    type_name: |item| crate::value::type_name::value_type_name(&item.to_value()).to_string(),
    to_literal: |item| Literal::hosted(item.to_value()),
    from_host: |host| match host.value().view() {
        ValueView::RakuAst(_) | ValueView::Pair(..) | ValueView::ValuePair(..) => {
            Item::from_value(host.value())
        }
        _ => Item::Lit(Literal::from_host(host.clone())),
    },
    attr: |host, name| match host.value().view() {
        ValueView::Instance { attributes, .. } => {
            attributes.as_map().get(name).map(Item::from_value)
        }
        _ => None,
    },
    set_attr: |host, name, value| match host.value().view() {
        ValueView::Instance { attributes, .. } => {
            attributes.insert(name.to_string(), value.to_value());
            true
        }
        _ => false,
    },
    class_name: |host| match host.value().view() {
        ValueView::Instance { class_name, .. } => Some(class_name),
        _ => None,
    },
    make_instance: |class, attrs| {
        let attrs: crate::value::AttrMap =
            attrs.into_iter().map(|(k, v)| (k, v.to_value())).collect();
        Item::from_value(Value::make_instance(class, attrs))
    },
    make_hash: |entries| {
        let mut map = crate::value::ValueMap::default();
        for (k, v) in entries {
            map.insert(k, v.to_value());
        }
        Item::from_value(Value::hash_bare_values(crate::value::HashData::new(map)))
    },
    make_map: |entries| {
        let mut map = crate::value::ValueMap::default();
        for (k, v) in entries {
            map.insert(k, v.to_value());
        }
        let mut data = crate::value::HashData::new(map);
        data.declared_type = Some("Map".into());
        Item::from_value(Value::hash_bare_values(data))
    },
    hash_entries: |host| match host.value().view() {
        ValueView::Hash(map) => Some(
            map.iter()
                .map(|(k, v)| (k.to_string(), Item::from_value(v)))
                .collect(),
        ),
        _ => None,
    },
    raku: |item| crate::value::raku_repr::raku_value(&item.to_value()),
    unmixed: |host| match host.value().view() {
        ValueView::Mixin(inner, _) => Some(Item::from_value(&**inner)),
        _ => None,
    },
    fill_compunit: |pending, full| pending.to_value().rakuast_fill_compunit(&full.to_value()),
    replace_node: |held, node| held.to_value().replace_rakuast_node(node),
    host_node: |host| value_node_of(host.value()),
    host_is_node: |host| is_node_value(host.value()),
    normalize_host: |host, depth| {
        Ok(normalize_child_value(host.value(), depth)?.map(|v| Item::from_value(&v)))
    },
    debug_name: |item| crate::value::type_name::unbox_debug_name(&item.to_value()).into_owned(),
    render_host: |host, indent| render_host_node(host.value(), indent),
};

/// [`crate::rakuast::item::ItemHost::render_host`].
// Cost: O(n), n = nodes of the rendered tree.
fn render_host_node(value: &Value, indent: usize) -> Option<String> {
    let mut current = value;
    loop {
        match current.view() {
            ValueView::RakuAst(node) => {
                return Some(crate::rakuast::render::render_node(node, indent));
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } => {
                let base = attributes.rakuast_base()?;
                let ValueView::RakuAst(node) = base.view() else {
                    return None;
                };
                let name = class_name.resolve();
                let display = crate::value::user_facing_type_name(&name);
                return Some(crate::rakuast::subclass::gist_at(
                    display.as_ref(),
                    node,
                    indent,
                ));
            }
            ValueView::Mixin(inner, _) => current = inner,
            // A `config` entry of a `Doc::Block`.
            ValueView::Pair(key, value) => {
                let rendered =
                    crate::rakuast::render::render_node_value(&Item::from_value(value), indent)?;
                return Some(format!(":{key}({rendered})"));
            }
            _ => return None,
        }
    }
}

/// Install the runtime's answers about the objects a RakuAST tree holds.
// Cost: O(1).
pub(crate) fn install_item_host() {
    crate::rakuast_model::install();
    crate::rakuast::item::install_item_host(&ITEM_HOST);
}

impl From<&Value> for Item {
    #[inline]
    fn from(value: &Value) -> Self {
        Item::from_value(value)
    }
}

impl From<Value> for Item {
    #[inline]
    fn from(value: Value) -> Self {
        Item::from_value(&value)
    }
}

impl From<&Item> for Value {
    #[inline]
    fn from(item: &Item) -> Self {
        item.to_value()
    }
}

/// [`crate::rakuast::node_accessor`] answered as the runtime value a caller
/// hands on.
// Cost: the accessor's, plus O(1) for the conversion of a node or a scalar.
pub(crate) fn node_accessor_value(
    node: &crate::rakuast::RakuAstNode,
    method: &str,
) -> Option<Value> {
    crate::rakuast::node_accessor(node, method).map(|item| item.to_value())
}

/// The RakuAST node `v` is, seeing through `but` mixins.
// Cost: O(d), d = depth of nested mixins.
fn value_node_of(v: &Value) -> Option<&crate::rakuast::RakuAstNode> {
    match v.view() {
        ValueView::RakuAst(node) => Some(node),
        ValueView::Mixin(inner, _) => value_node_of(inner),
        _ => None,
    }
}

/// Whether `value` is a RakuAST node: a node, a user subclass of a node
/// class, or either with a role mixed in.
// Cost: O(d), d = depth of nested mixins.
pub(crate) fn is_node_value(value: &Value) -> bool {
    let mut current = value;
    loop {
        match current.view() {
            ValueView::RakuAst(_) => return true,
            ValueView::Instance { attributes, .. } => return attributes.rakuast_base().is_some(),
            ValueView::Mixin(inner, _) => current = inner,
            _ => return false,
        }
    }
}

fn normalize_child_value(
    value: &Value,
    depth: usize,
) -> Result<Option<Value>, crate::ast::parse_failure::ParseFailure> {
    crate::grow_and_reenter!(normalize_child_value(value, depth));
    if crate::rakuast::nesting::exceeded(depth, 512) {
        return Err(crate::ast::parse_failure::ParseFailure::new(
            crate::native_stack::DEEP_RECURSION_MESSAGE,
        ));
    }
    match value.view() {
        ValueView::Instance { attributes, .. } => {
            let Some(base) = attributes.rakuast_base() else {
                return Ok(None);
            };
            Ok(Some(
                normalize_child_value(&base, depth + 1)?.unwrap_or(base),
            ))
        }
        ValueView::RakuAst(node) => Ok(crate::rakuast::subclass::normalize_for_lower(
            node,
            depth + 1,
        )?
        .map(|node| Value::rakuast(Box::new(node)))),
        ValueView::Mixin(inner, mixins) => Ok(normalize_child_value(inner, depth + 1)?
            .map(|inner| Value::mixin_with_state(inner, (**mixins).clone()))),
        _ => Ok(None),
    }
}
