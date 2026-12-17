//! The fingerprint a CHECK rewrite of `$*CU` is detected by.

use crate::value::ItemValueExt;
use crate::value::{Value, ValueView};

/// A fingerprint of a `$*CU` tree, to tell whether the unit's check closures
/// changed it: its node classes, field names and leaf literals. A node's
/// metadata (its origin and resolution) takes no part, so a resolution whose
/// `compile-time-value` holds a closure is never rendered (#17501: rendering
/// one with `Debug` walked the closure's whole environment).
// Cost: O(n), n = nodes and leaves of the tree.
pub(crate) fn tree_fingerprint(cu: &Value) -> u64 {
    use std::hash::Hasher;
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    fingerprint_value(cu, &mut hasher);
    hasher.finish()
}

// Cost: O(n), n = nodes and leaves under `value`.
fn fingerprint_value(value: &Value, hasher: &mut impl std::hash::Hasher) {
    use crate::rakuast::RakuAstFieldValue;
    use std::hash::Hash;
    match value.view() {
        ValueView::RakuAst(node) => {
            std::mem::discriminant(&node.class).hash(hasher);
            node.fields.len().hash(hasher);
            for field in &node.fields {
                field.name.hash(hasher);
                match &field.value {
                    RakuAstFieldValue::Node(child) => fingerprint_value(&child.to_value(), hasher),
                    RakuAstFieldValue::List(items) => {
                        items.len().hash(hasher);
                        for item in items {
                            fingerprint_value(&item.to_value(), hasher);
                        }
                    }
                    RakuAstFieldValue::Adverb(name) => name.hash(hasher),
                }
            }
        }
        ValueView::Mixin(inner, _) => fingerprint_value(inner, hasher),
        ValueView::Int(i) => i.hash(hasher),
        ValueView::Num(n) => n.to_bits().hash(hasher),
        ValueView::Bool(b) => b.hash(hasher),
        ValueView::Str(s) => s.as_str().hash(hasher),
        // Any other leaf (a compile-time value a rewrite embedded) counts by
        // its kind: the nodes around it say where it changed.
        other => std::mem::discriminant(&other).hash(hasher),
    }
}
