//! The character range a node's origin records.

use crate::rakuast::Item;
use crate::rakuast::ItemView;
use crate::rakuast::RakuAstNode;

/// `(from, to)` in characters of the unit's source, for a node the parser
/// placed.
// Cost: O(1).
pub(crate) fn of(node: &RakuAstNode) -> Option<(i64, i64)> {
    let origin = node.origin.0.as_ref()?;
    Some((origin.attr_int("from")?, origin.attr_int("to")?))
}

/// [`of`] for a node held as a value (a subclass instance or a mixin
/// answers through the native node it carries).
// Cost: O(1).
pub(crate) fn of_value(value: &Item) -> Option<(i64, i64)> {
    match value.view() {
        ItemView::RakuAst(node) => of(node),
        _ => None,
    }
}
