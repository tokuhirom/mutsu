//! The pairs of a mutable QuantHash (`BagHash`, `MixHash`, `SetHash`) that
//! still write its weights, and the ones that no longer do.
//!
//! Rakudo hands out a linked pair when a listing is read one item at a time
//! (`for`, `.map`, `$b.list[0]`), and plain pairs when something takes the
//! whole listing at once: an assignment to an array, `.sort`, `.reverse`,
//! `.append`. mutsu lists a QuantHash into linked pairs, so those consumers
//! ask here for the plain ones. The pairs of a `SetHash` are always linked.

use crate::value::quanthash_keys::{quanthash_elem_entry, quanthash_typed_pair};
use crate::value::{Value, ValueView};

/// The current weight behind a linked pair; `None` for any other value.
// Cost: O(1) expected (one weight-map probe).
pub fn live_weight(pair: &Value) -> Option<Value> {
    let source = pair.quanthash_weight_source()?;
    let key = match pair.view() {
        ValueView::Pair(key, _) => Value::str(key.clone()),
        ValueView::ValuePair(key, _) => key.clone(),
        _ => return None,
    };
    let (store_key, _) = quanthash_elem_entry(&key);
    let ValueView::ContainerRef(cell) = source.view() else {
        return None;
    };
    let quanthash = cell.load();
    match quanthash.view() {
        ValueView::Set(set, true) => Some(Value::truth(set.elements.contains(&store_key))),
        ValueView::Bag(bag, true) => Some(
            bag.counts
                .get(&store_key)
                .map(|weight| Value::from_bigint(weight.clone()))
                .unwrap_or_else(|| Value::int(0)),
        ),
        ValueView::Mix(mix, true) => Some(
            mix.weights
                .get(&store_key)
                .map(|weight| crate::value::mix_weight_to_value(weight.clone()))
                .unwrap_or_else(|| Value::int(0)),
        ),
        _ => None,
    }
}

/// The `List` of `items`, the elements of `source`: marked as a listing for
/// [`unlinked_listing`] when `source` is one.
// Cost: as [`is_listing`].
pub fn list_of_items(source: &Value, items: Vec<Value>) -> Value {
    let quanthash_listing = is_listing(source, &items);
    let mut data = crate::value::ArrayData::new(items);
    data.quanthash_listing = quanthash_listing;
    Value::array_with_kind(crate::gc::Gc::new(data), crate::value::ArrayKind::List)
}

/// The `List` of the pairs of a QuantHash.
// Cost: O(e), e = elements.
pub fn listing_of(quanthash: &Value) -> Value {
    list_of_items(quanthash, crate::value::to_list::value_to_list(quanthash))
}

/// Whether `items`, the elements of `list`, are a listing as the QuantHash made
/// it. The Seq of `.map` or `.grep` read the items one at a time, so its pairs
/// stay linked.
// Cost: O(1) for a List; else as [`is_whole_listing`].
fn is_listing(list: &Value, items: &[Value]) -> bool {
    match list.view() {
        ValueView::Array(data, kind) => kind.is_immutable_list() && data.quanthash_listing,
        ValueView::Seq(body) => body.has_bare_values() && is_whole_listing(items),
        ValueView::Slip(_) => is_whole_listing(items),
        ValueView::Bag(_, true) | ValueView::Mix(_, true) => true,
        _ => false,
    }
}

/// Whether `items` are all the pairs of one `BagHash` or `MixHash`, linked to
/// it. Those of a `SetHash` stay linked wherever they go, as in Rakudo.
// Cost: O(1) unless the first item is a linked pair; then O(e), e = items.
fn is_whole_listing(items: &[Value]) -> bool {
    let source_cell = |pair: &Value| match pair.quanthash_weight_source()?.view() {
        ValueView::ContainerRef(cell) => Some(cell.clone()),
        _ => None,
    };
    let Some(cell) = items.first().and_then(source_cell) else {
        return false;
    };
    let elems = match cell.load().view() {
        ValueView::Bag(bag, true) => bag.counts.len(),
        ValueView::Mix(mix, true) => mix.weights.len(),
        _ => return false,
    };
    elems == items.len()
        && items[1..]
            .iter()
            .all(|item| source_cell(item).is_some_and(|other| crate::gc::Gc::ptr_eq(&cell, &other)))
}

/// The plain pairs of `items`, the elements of `list`, when that is the whole
/// listing of a `BagHash` or `MixHash`; `None` when the items are to be kept.
// Cost: O(1) unless the first item is a linked pair; then O(e), e = items.
pub fn unlinked_listing(list: &Value, items: &[Value]) -> Option<Vec<Value>> {
    if !is_listing(list, items) {
        return None;
    }
    let plain = |pair: &Value| match (pair.view(), live_weight(pair)) {
        (ValueView::Pair(key, _), Some(weight)) => {
            quanthash_typed_pair(Value::str(key.clone()), weight)
        }
        (ValueView::ValuePair(key, _), Some(weight)) => quanthash_typed_pair(key.clone(), weight),
        _ => pair.clone(),
    };
    Some(items.iter().map(plain).collect())
}

/// [`crate::value::to_list::value_to_list`] for a consumer that takes the
/// whole list at once: the pairs of a `BagHash` or `MixHash` come unlinked.
// Cost: O(e), e = elements.
pub fn value_to_plain_list(list: &Value) -> Vec<Value> {
    let items = crate::value::to_list::value_to_list(list);
    unlinked_listing(list, &items).unwrap_or(items)
}
