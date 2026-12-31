//! The bodies of `nqp::atkey`, `nqp::existskey` and `nqp::bindkey` on a
//! hash storage (ADR-9291 D4): one implementation, shared by the op table's
//! arms (`nqp_ops_builtin`, `nqp_ops_str`) and the VM's direct form for a
//! `Str` key (`vm_nqp_hash_key_ops`), which skips the argument vector and
//! the name-keyed table walk.

use crate::value::{Value, ValueView};

/// NQP's VM null (`nqp::null`, `nqp::atkey` of a missing key): the
/// `VMNull` type object. Unlike `Nil` it survives a scalar assignment, so
/// `my $t = nqp::atkey(%h, "x"); nqp::isnull(nqp::decont($t))` is true, as on
/// rakudo (#22809). It is undefined, so `nqp::ifnull` and `//` take their
/// fallback.
// Cost: O(1).
pub(crate) fn vm_null() -> Value {
    Value::package(crate::sym!("VMNull"))
}

/// The null string (`nqp::null_s`). A `str` or `Str` slot takes it
/// (`box_native::is_null_string`), which it does not of [`vm_null`].
// Cost: O(1).
pub(crate) fn vm_null_string() -> Value {
    Value::package(crate::sym!("VMNullStr"))
}

/// Whether `value` is NQP's null: [`vm_null`], [`vm_null_string`], or `Nil`, which the other
/// absent answers (`getlexdyn` of a missing name, ...) still use.
// Cost: O(1).
pub(crate) fn is_nqp_null(value: &Value) -> bool {
    value.is_nil()
        || matches!(value.view(), ValueView::Package(name)
            if name == crate::sym!("VMNull") || name == crate::sym!("VMNullStr"))
}

/// `nqp::atkey` on `hash` when it is a `Hash` storage, else `None` (the op
/// table dispatches `AT-KEY` then). A Raku Hash's `$!storage` holds Scalar
/// containers in Rakudo, so a present key reads as the value's shared cell
/// (the twin of `atpos` on `$!reified`, #15106). A raw `VMHash` holds bare
/// values and answers them as they are.
// Cost: O(m) expected, m = chars of the key (one probe, two for a present
// key of a Raku Hash).
pub(crate) fn atkey_in_hash(hash: &Value, key: &str) -> Option<Value> {
    let ValueView::Hash(map) = hash.view() else {
        return None;
    };
    if !map.bare_values && !map.storage_cells && map.contains_key(key) {
        hash.promote_storage_cells();
    }
    Some(atkey_in_bare_map(&map, key))
}

/// `nqp::atkey` on a storage that holds bare values (a raw `VMHash`, or one
/// whose cells were already promoted): the value, or null for a missing key.
// Cost: O(m) expected, m = chars of the key (one probe).
pub(crate) fn atkey_in_bare_map(map: &crate::value::HashData, key: &str) -> Value {
    map.get(key).cloned().unwrap_or_else(vm_null)
}

/// `nqp::existskey` on `target`: `false` for anything but a `Hash` storage.
// Cost: O(m) expected, m = chars of the key.
pub(crate) fn existskey_in_hash(target: &Value, key: &str) -> bool {
    match target.view() {
        ValueView::Hash(map) => map.contains_key(key),
        _ => false,
    }
}

/// `nqp::bindkey` / `nqp::deletekey` on `target` when it is a `Hash`
/// storage, else `None`. These mutate the hash IN PLACE, through the shared
/// `Gc`, because that is what nqp callers assume: `abbrev` reaches for a
/// Map's storage once and then builds it with bindkey/deletekey, expecting
/// the Map it already holds to reflect every write. `bindkey` answers the
/// bound value, `deletekey` the removed one.
// Cost: O(m) expected, m = chars of the key; a new key copies its text.
pub(crate) fn bindkey_in_hash(target: &Value, key: &str, val: Option<Value>) -> Option<Value> {
    let ValueView::Hash(hash) = target.view() else {
        return None;
    };
    // SAFETY: audited aliased in-place container write (see
    // value::gc_contents_mut and docs/gc-contents-mut-inventory.md) — no
    // borrow into the hash is live across the write.
    let data = unsafe { crate::value::gc_contents_mut(&hash) };
    Some(match val {
        Some(val) => {
            match data.map.get_mut(key) {
                Some(slot) => *slot = val.clone(),
                None => {
                    data.map.insert(key.to_string(), val.clone());
                }
            }
            val
        }
        None => data.map.remove(key).unwrap_or(Value::NIL),
    })
}
