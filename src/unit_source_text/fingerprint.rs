//! The fingerprint a CHECK rewrite of `$*CU` is detected by.

use crate::rakuast::{Item, ItemView};

/// A fingerprint of a `$*CU` tree, to tell whether the unit's check closures
/// changed it: its node classes, field names and leaf literals. A node's
/// metadata (its origin and resolution) takes no part, so a resolution whose
/// `compile-time-value` holds a closure is never rendered (#17501: rendering
/// one with `Debug` walked the closure's whole environment).
// Cost: O(n), n = nodes and leaves of the tree.
pub(crate) fn tree_fingerprint(cu: &Item) -> u64 {
    use std::hash::Hasher;
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    fingerprint_item(cu, &mut hasher);
    hasher.finish()
}

// Cost: O(n), n = nodes and leaves under `item`.
fn fingerprint_item(item: &Item, hasher: &mut impl std::hash::Hasher) {
    use crate::rakuast::RakuAstFieldValue;
    use std::hash::Hash;
    match item.view() {
        ItemView::RakuAst(node) => {
            std::mem::discriminant(&node.class).hash(hasher);
            node.fields.len().hash(hasher);
            for field in &node.fields {
                field.name.hash(hasher);
                match &field.value {
                    RakuAstFieldValue::Node(child) => fingerprint_item(child, hasher),
                    RakuAstFieldValue::List(items) => {
                        items.len().hash(hasher);
                        for item in items {
                            fingerprint_item(item, hasher);
                        }
                    }
                    RakuAstFieldValue::Adverb(name) => name.hash(hasher),
                }
            }
        }
        ItemView::Host(_) if let Some(inner) = item.unmixed() => fingerprint_item(&inner, hasher),
        ItemView::Int(i) => i.hash(hasher),
        ItemView::Num(n) => n.to_bits().hash(hasher),
        ItemView::Bool(b) => b.hash(hasher),
        ItemView::Str(s) => s.hash(hasher),
        // Any other leaf (a compile-time value a rewrite embedded) counts by
        // its kind: the nodes around it say where it changed.
        other => std::mem::discriminant(&other).hash(hasher),
    }
}
