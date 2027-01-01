//! The shared cell a hash element holds, for a `.VAR` subscript or a bind
//! source (`IndexVarRef`).

use super::*;

/// The cell a hash element holds when it is a caller's container -- a
/// `*%h` slurpy element bound from `:a($y)`, an element bound with `:=` --
/// so `%h<a>.VAR` reflects the `Scalar` it is instead of the value it
/// holds (#18372). `None` for any other receiver or element.
// Cost: O(1) amortized (one key lookup).
pub(crate) fn hash_element_cell(target: &Value, key: &Value) -> Option<Value> {
    let target = target.descalarize();
    let ValueView::Hash(map) = target.view() else {
        return None;
    };
    let text;
    let key = match key.view() {
        ValueView::Str(key) => {
            text = key;
            text.as_str()
        }
        _ => return number_key_cell(&map, key),
    };
    // A bound `Proxy` is the element's container itself (`%h<k> := $p`
    // reflects as `Proxy`); the ordinary read already answers that.
    map.get(key)
        .filter(|v| match v.view() {
            ValueView::ContainerRef(cell) => !matches!(cell.load().view(), ValueView::Proxy { .. }),
            _ => false,
        })
        .cloned()
}

/// [`hash_element_cell`] for a number as the key, which a hash of strings
/// finds by its text: `%m{1}`, `%m<1>`.
// Cost: O(1) amortized (one key lookup and the text of a number).
fn number_key_cell(map: &crate::value::HashData, key: &Value) -> Option<Value> {
    let is_number = match key.view() {
        ValueView::ContainerRef(_) => false,
        // An allomorph (`<1>`).
        ValueView::Mixin(number, _) => number.is_numeric(),
        _ => key.is_numeric(),
    };
    if map.has_typed_keys() || !is_number {
        return None;
    }
    map.get(&key.to_string_value())
        .filter(|entry| entry.is_container_ref())
        .cloned()
}
