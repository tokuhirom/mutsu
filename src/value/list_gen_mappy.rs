//! The deferred `Seq` a hash's `.keys` / `.values` returns (#19499).
//!
//! Rakudo's `Map.keys` / `.values` are `Seq.new(<mappy iterator>)` over the
//! hash: nothing is copied at the call, and `.elems` asks the iterator's
//! `count-only`. mutsu's Seq holds the hash's handle and copies nothing until
//! its first read, which takes the whole snapshot at once (a `HashMap` has no
//! stable index to resume a live cursor from); later pulls hand it out.
//!
//! The handle is a second reference to the hash node. A store made while the
//! Seq is still unread either writes the node in place (the lean element
//! store), so the first read sees it, as Rakudo's live iterator does, or
//! copies the node first (`Gc::make_mut`), so the Seq keeps the hash as it
//! was at the call, as the eager `.keys` did. Which one is not specified
//! either way; what holds is that `.elems` and a read of the same Seq agree,
//! since both look at the node the Seq holds.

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
