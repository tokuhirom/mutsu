//! The `RakuAST::Type::*` introspection methods raku-doc documents and
//! rakudo 2026.11 answers (#18978): `is-native`, `is-coercive`,
//! `Definedness.name` and `Capture.definite`.

use crate::rakuast::{RakuAstClass, RakuAstNode, node_accessor};
use crate::rakuast::{Item, ItemView};

/// The identifier a `Type::Simple` / `Type::Setting` names, if it is one.
// Cost: O(f), f = fields of the node.
fn type_identifier(node: &RakuAstNode) -> Option<String> {
    crate::rakuast::resolve::type_node_name(node)
}

/// The answer to `method` on the type node `node`, `None` for any other node
/// or method.
// Cost: O(f), f = fields of the node and of its base type.
pub(crate) fn call(node: &RakuAstNode, method: &str) -> Option<Item> {
    use RakuAstClass::*;
    match (node.class, method) {
        // `int`, `uint8`, `num64`, `str`: a native type.
        (TypeSimple | TypeSetting, "is-native") => {
            Some(Item::truth(type_identifier(node).is_some_and(|name| {
                crate::native_types::is_native_array_element_type(&name)
            })))
        }
        // Only a coercion type coerces.
        (
            TypeSimple | TypeSetting | TypeDefinedness | TypeParameterized | TypeSubset
            | TypeCoercion | TypeCapture,
            "is-coercive",
        ) => Some(Item::truth(node.class == TypeCoercion)),
        // `Int:D`: the base type's name with the smiley.
        (TypeDefinedness, "name") => {
            let base = crate::rakuast::infix_origins::child(node, "base-type")?;
            let name = type_identifier(base)?;
            let definite = node_accessor(node, "definite").is_some_and(|v| v.truthy());
            let smiley = if definite { "D" } else { "U" };
            Some(Item::rakuast(Box::new(crate::rakuast::view::name_from_identifier(
                &format!("{name}:{smiley}"),
            ))))
        }
        // `::T:D` is definite, `::T:U` is not, and a capture without a smiley
        // answers the `Bool` type object.
        (TypeCapture, "definite") => {
            let smiley = node_accessor(node, "smiley");
            Some(match smiley.as_ref().map(|v| v.view()) {
                Some(ItemView::Str("D")) => Item::truth(true),
                Some(ItemView::Str("U")) => Item::truth(false),
                _ => Item::package(crate::symbol::Symbol::intern("Bool")),
            })
        }
        _ => None,
    }
}
