//! The native node stored by a user subclass of a RakuAST class.

use super::{Item, RakuAstFieldValue, RakuAstNode, render};
use crate::ast::parse_failure::ParseFailure;

/// Render a node inherited by a user subclass under that subclass's name.
// Cost: O(n), n = constructor text length.
pub fn gist(class_name: &str, node: &RakuAstNode) -> String {
    gist_at(class_name, node, 0)
}

pub(super) fn gist_at(class_name: &str, node: &RakuAstNode, indent: usize) -> String {
    let rendered = render::render_node(node, indent);
    let parent = node.class.printed_name();
    match rendered.strip_prefix(parent) {
        Some(rest) => format!("{class_name}{rest}"),
        None => rendered,
    }
}

/// Whether a field item is a RakuAST node: a node, or a host object that is
/// one (a user subclass of a node class, a node with a role mixed in).
// Cost: O(1) besides the host's check.
pub(crate) fn is_node_item(item: &Item) -> bool {
    match item {
        Item::Node(_) => true,
        Item::Lit(lit) => lit.host().is_some_and(|host| item_is_node(host)),
        _ => false,
    }
}

/// [`super::item::ItemHost::host_is_node`]; `false` with no host.
// Cost: O(1) besides the host's check.
fn item_is_node(host: &crate::ast::HostValue) -> bool {
    super::item::host_is_node(host)
}

/// Replace a user subclass in a child slot with the native node its parent
/// constructor built. Only ancestors of such a slot are cloned; ordinary ASTs
/// stay borrowed throughout lowering.
pub(crate) fn normalize_for_lower(
    node: &RakuAstNode,
    depth: usize,
) -> Result<Option<RakuAstNode>, ParseFailure> {
    crate::grow_and_reenter!(normalize_for_lower(node, depth));
    if super::nesting::exceeded(depth, 512) {
        return Err(ParseFailure::new(
            crate::native_stack::DEEP_RECURSION_MESSAGE,
        ));
    }
    let mut normalized = None;
    for (index, field) in node.fields.iter().enumerate() {
        let replacement = match &field.value {
            RakuAstFieldValue::Node(value) => {
                normalize_child_item(value, depth + 1)?.map(RakuAstFieldValue::Node)
            }
            RakuAstFieldValue::List(items) => {
                let mut changed = None;
                for (item_index, item) in items.iter().enumerate() {
                    if let Some(value) = normalize_child_item(item, depth + 1)? {
                        let output = changed.get_or_insert_with(|| items.clone());
                        output[item_index] = value;
                    }
                }
                changed.map(RakuAstFieldValue::List)
            }
            RakuAstFieldValue::Adverb(_) => None,
        };
        if let Some(replacement) = replacement {
            let output = normalized.get_or_insert_with(|| node.clone());
            output.fields[index].value = replacement;
        }
    }
    Ok(normalized)
}

/// A field item normalized for lowering: a user subclass of a node class
/// becomes the native node its parent constructor built.
// Cost: O(n), n = nodes of the item's tree.
fn normalize_child_item(item: &Item, depth: usize) -> Result<Option<Item>, ParseFailure> {
    match item {
        Item::Node(node) => {
            Ok(normalize_for_lower(node, depth + 1)?.map(|node| Item::rakuast(Box::new(node))))
        }
        Item::Lit(lit) if let Some(host) = lit.host() => super::item::normalize_host(host, depth),
        _ => Ok(None),
    }
}

