//! The deferred `Seq` a hash's `.keys` / `.values` returns (#19499).
//!
//! Rakudo's `Map.keys` / `.values` are `Seq.new(<mappy iterator>)` over the
//! hash: nothing is copied at the call, and `.elems` asks the iterator's
//! `count-only`. mutsu's Seq holds the hash's handle and copies nothing until
//! its first read, which takes the whole snapshot at once (a `HashMap` has no
//! stable index to resume a live cursor from); later pulls hand it out.
//!
//! The handle is a second reference to the hash node, so a store made while
//! the Seq is still unread copies the node (`Gc::make_mut`) and the Seq keeps
//! the hash as it was at the call: the same snapshot semantics the eager
//! `.keys` had. Rakudo's iterator walks the live hash instead (a store before
//! the first read shows up), which no test may rely on either way; `.elems`
//! and a read of the same Seq always agree.

use crate::value::{Value, ValueView};

/// The elements of `hash`'s `.keys` (or `.values`, when `values`), as
/// `Map.keys` / `Map.values` build them: an object hash's real key objects, a
/// plain hash's decoded `Str` keys; each value with its element container
/// dereferenced.
// Cost: O(e), e = entries.
pub(crate) fn mappy_snapshot(hash: &Value, values: bool) -> Vec<Value> {
    let ValueView::Hash(map) = hash.view() else {
        return Vec::new();
    };
    if values {
        map.values().map(Value::deref_container).collect()
    } else if map.has_typed_keys() {
        map.keys().map(|k| map.typed_key(k)).collect()
    } else {
        map.keys().map(|k| Value::hash_key_decode(k)).collect()
    }
}

/// How many entries `hash` holds now.
// Cost: O(1).
pub(crate) fn mappy_len(hash: &Value) -> usize {
    match hash.view() {
        ValueView::Hash(map) => map.len(),
        _ => 0,
    }
}
