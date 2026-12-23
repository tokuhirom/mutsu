//! The `type-captures` field of a `Parameter` node (`::T $x`).

use super::{RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::rakuast::Item;

// Cost: O(1).
pub(super) fn type_captures_field(type_capture: RakuAstNode) -> RakuAstField {
    RakuAstField {
        name: Some("type-captures"),
        value: RakuAstFieldValue::List(vec![Item::rakuast(Box::new(type_capture))]),
    }
}

/// Put `type_capture` into the parameter `node`, ahead of its target. Without a
/// target (`::T |`) it leads what is written about the parameter's kind.
// Cost: O(f), f = the node's fields.
pub(super) fn insert(node: &mut RakuAstNode, type_capture: RakuAstNode) {
    let at = node
        .fields
        .iter()
        .position(|field| matches!(field.name, Some("target" | "slurpy" | "optional")))
        .unwrap_or(node.fields.len());
    node.fields.insert(at, type_captures_field(type_capture));
}
