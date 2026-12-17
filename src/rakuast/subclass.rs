//! The native node stored by a user subclass of a RakuAST class.

use super::{Item, RakuAstFieldValue, RakuAstNode, render};
use crate::ast::parse_failure::ParseFailure;
use crate::value::HostValueExt;
use crate::value::ItemValueExt;
use crate::value::{Value, ValueView};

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

/// [`is_node_value`] for a field item.
// Cost: O(1).
pub(crate) fn is_node_item(item: &Item) -> bool {
    match item {
        Item::Node(_) => true,
        Item::Lit(lit) => lit.host().is_some_and(|host| is_node_value(host.value())),
        _ => false,
    }
}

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

/// Replace a user subclass in a child slot with the native node its parent
/// constructor built. Only ancestors of such a slot are cloned; ordinary ASTs
/// stay borrowed throughout lowering.
pub(super) fn normalize_for_lower(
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

/// A field item normalized as [`normalize_child_value`] normalizes a value.
// Cost: O(n), n = nodes of the item's tree.
fn normalize_child_item(item: &Item, depth: usize) -> Result<Option<Item>, ParseFailure> {
    match item {
        Item::Node(node) => {
            Ok(normalize_for_lower(node, depth + 1)?.map(|node| Item::rakuast(Box::new(node))))
        }
        Item::Lit(lit) if let Some(host) = lit.host() => {
            Ok(normalize_child_value(host.value(), depth)?.map(|v| Item::from_value(&v)))
        }
        _ => Ok(None),
    }
}

fn normalize_child_value(value: &Value, depth: usize) -> Result<Option<Value>, ParseFailure> {
    crate::grow_and_reenter!(normalize_child_value(value, depth));
    if super::nesting::exceeded(depth, 512) {
        return Err(ParseFailure::new(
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
        ValueView::RakuAst(node) => {
            Ok(normalize_for_lower(node, depth + 1)?.map(|node| Value::rakuast(Box::new(node))))
        }
        ValueView::Mixin(inner, mixins) => Ok(normalize_child_value(inner, depth + 1)?
            .map(|inner| Value::mixin_with_state(inner, (**mixins).clone()))),
        _ => Ok(None),
    }
}
