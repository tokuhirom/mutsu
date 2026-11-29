//! The deferred `Seq` a hash's `.keys` / `.values` returns (#19499).
//!
//! Rakudo's `Map.keys` / `.values` are `Seq.new(<mappy iterator>)` over the
//! live hash: nothing is copied at the call, `.elems` asks the iterator's
//! `count-only`, and the first read walks the hash as it then stands
//! (`my $k = %h.keys; %h<c> = 3; say $k.sort` shows `c`). mutsu's hash is a
//! `HashMap`, which has no stable index to resume a live cursor from, so the
//! first pull takes the whole snapshot at once and the later pulls hand it
//! out. `.elems` on an unread Seq answers the hash's count now, which is what
//! that first read will see. (Rakudo's count-only reports the count of the
//! storage the iterator was created over, which differs only after a store
//! grew the hash; that is an implementation detail, not specified.)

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
