//! `Map`'s rows (`Hash` inherits them through its MRO).

use super::{Handler, MethodRow, RowFlags};
use crate::value::{RuntimeError, Value, ValueView};

pub(super) static ROWS: &[MethodRow] = &[
    MethodRow {
        owner: "Map",
        name: "list",
        arity: 0,
        handler: Handler::Narrow(list),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Map",
        name: "List",
        arity: 0,
        handler: Handler::Narrow(list),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Map",
        name: "hash",
        arity: 0,
        handler: Handler::Narrow(hash),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Hash",
        name: "default",
        arity: 0,
        handler: Handler::Narrow(default),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Map",
        name: "elems",
        arity: 0,
        handler: Handler::Pure(elems),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Map",
        name: "Bool",
        arity: 0,
        handler: Handler::Pure(bool),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Map",
        name: "keys",
        arity: 0,
        handler: Handler::Pure(keys),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Map",
        name: "values",
        arity: 0,
        handler: Handler::Pure(values),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Map",
        name: "kv",
        arity: 0,
        handler: Handler::Pure(kv),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Map",
        name: "pairs",
        arity: 0,
        handler: Handler::Pure(pairs),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Map",
        name: "antipairs",
        arity: 0,
        handler: Handler::Pure(antipairs),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Map",
        name: "contains",
        arity: 1,
        handler: Handler::Pure(crate::builtins::method_table::str_search::contains),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Map",
        name: "index",
        arity: 1,
        handler: Handler::Pure(crate::builtins::method_table::str_search::index),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Map",
        name: "invert",
        arity: 0,
        handler: Handler::Narrow(invert),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Map",
        name: "Numeric",
        arity: 0,
        handler: Handler::Pure(elems),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Map",
        name: "Int",
        arity: 0,
        handler: Handler::Pure(elems),
        flags: RowFlags::NONE,
        named: &[],
    },
];

// Cost: O(1), the map's length. Also `Map.Numeric` and `Map.Int`: a map
// numifies to its pair count.
fn elems(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    match target.view() {
        ValueView::Hash(items) => Ok(Value::int(items.len() as i64)),
        _ => Err(RuntimeError::new("Map.elems: receiver is not a Map")),
    }
}

// Cost: O(1), an emptiness test.
fn bool(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(Value::truth(target.truthy()))
}

/// `Map.keys`: a Seq of the keys. An object hash (`my %h{Any}`, a QuantHash's
/// `.hash`, a `classify` by non-Str values) yields its real key objects; a
/// plain hash yields its decoded `Str` keys. Deferred like Rakudo's mappy
/// iterator (`list_gen_mappy.rs`): `.elems` copies nothing, and the first
/// read snapshots the hash.
// Cost: O(1); O(e) on the first read, e = pairs.
pub(crate) fn keys(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    if !matches!(target.view(), ValueView::Hash(_)) {
        return Err(RuntimeError::new("Map.keys: receiver is not a Map"));
    }
    Ok(Value::seq_list_gen(
        crate::value::ListGen::mappy(target.clone(), false),
        false,
    ))
}

/// `Map.values`: the values, with any bound element containers dereferenced.
/// Deferred like [`keys`].
// Cost: O(1); O(e) on the first read, e = map entries.
pub(crate) fn values(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    let ValueView::Hash(data) = target.view() else {
        return Err(RuntimeError::new("Map.values: receiver is not a Map"));
    };
    let list = crate::value::ListGen::mappy(target.clone(), true);
    // A `Map`, or a hash that stores bare values (a slurpy `*%_`), has no
    // element containers: its values are handed out as themselves, so a
    // `.map` callback over them cannot assign to its topic (#19839). An
    // ordinary Hash's values are containers in raku; this row is its fallback
    // only.
    if data.declared_type.as_deref() == Some("Map") || data.bare_values {
        return Ok(Value::seq_list_gen_bare_values(list));
    }
    Ok(Value::seq_list_gen(list, false))
}

/// `Map.kv`: the original typed keys where available, interleaved with values.
// Cost: O(e), e = map entries copied into the Seq.
pub(crate) fn kv(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    let ValueView::Hash(map) = target.view() else {
        return Err(RuntimeError::new("Map.kv: receiver is not a Map"));
    };
    let has_typed_keys = map.has_typed_keys();
    let mut result = Vec::with_capacity(map.len() * 2);
    for (key, value) in map.iter() {
        result.push(if has_typed_keys {
            crate::runtime::utils::hash_typed_key(target, key)
        } else {
            Value::hash_key_decode(key)
        });
        result.push(value.deref_container());
    }
    Ok(Value::seq(result))
}

/// `Map.pairs`: a Seq of key/value Pairs, preserving typed keys where present.
// Cost: O(e), e = map entries copied into the Seq.
pub(crate) fn pairs(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    let ValueView::Hash(map) = target.view() else {
        return Err(RuntimeError::new("Map.pairs: receiver is not a Map"));
    };
    let has_typed_keys = map.has_typed_keys();
    Ok(Value::seq(
        map.iter()
            .map(|(key, value)| {
                Value::value_pair(
                    if has_typed_keys {
                        crate::runtime::utils::hash_typed_key(target, key)
                    } else {
                        Value::str(key.clone())
                    },
                    value.deref_container(),
                )
            })
            .collect(),
    ))
}

/// `Map.antipairs`: a Seq of value/key Pairs, preserving typed keys where present.
// Cost: O(e), e = map entries copied into the Seq.
pub(crate) fn antipairs(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    let ValueView::Hash(map) = target.view() else {
        return Err(RuntimeError::new("Map.antipairs: receiver is not a Map"));
    };
    Ok(Value::seq(
        map.iter()
            .map(|(key, value)| {
                Value::value_pair(
                    value.deref_container().deitemize_element(),
                    crate::runtime::utils::hash_typed_key(target, key),
                )
            })
            .collect(),
    ))
}

/// Map's `.invert` shares the Pair-expansion implementation with List and
/// Array; Hash reaches this row through the Map MRO.
// Cost: O(e + v), e = map entries, v = expanded values in entry payloads.
fn invert(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    crate::builtins::methods_0arg::collection::invert_value(target).map(Ok)
}

/// The pairs of a hash as `.list`, `.List` and `.Array` build them: each key
/// as the object it was stored as, each value as it is stored (not
/// decontainerized: `.pairs` is the decontainerizing view).
// Cost: O(e), e = entries.
pub(crate) fn list_pairs(map: &crate::value::HashData) -> Vec<Value> {
    map.iter()
        .map(|(k, v)| map.typed_pair(k, v.clone()))
        .collect()
}

/// `Map.list` and `Map.List`: a Hash is its pairs (`%h.List` is `(:a(1),)`,
/// not `({:a(1)},)`). A mutable Hash exposes its element cells; an immutable
/// Map and a bare-valued hash keep their values bare.
// Cost: O(e + k), e = entries, k = total key bytes for a mutable Hash.
pub(crate) fn list(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    match target.view() {
        ValueView::Hash(map) => Some(Ok(Value::array(
            if map.declared_type.as_deref() != Some("Map") && !map.bare_values {
                hash_element_pairs(target)?
            } else {
                list_pairs(&map)
            },
        ))),
        _ => None,
    }
}

/// A mutable Hash Pair keeps the element's own cell as its value.
// Cost: O(e + k), e = entries, k = total key bytes.
pub(crate) fn hash_element_pairs(target: &Value) -> Option<Vec<Value>> {
    let cells = target.hash_element_cells(|key, cell| (key.to_string(), cell))?;
    let ValueView::Hash(data) = target.view() else {
        return None;
    };
    Some(
        cells
            .into_iter()
            .map(|(key, cell)| Value::value_pair(data.typed_key(&key), cell))
            .collect(),
    )
}

/// `Map.hash`: `.hash` on a hash IS that hash in Associative context,
/// de-itemized, preserving the backing `HashData` and its type metadata.
// Cost: O(1).
pub(crate) fn hash(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    match target.view() {
        ValueView::Hash(_) => Some(Ok(target.clone().with_hash_itemized(false))),
        _ => None,
    }
}

/// `Hash.default`: the value a missing key reads as. A value-carried
/// `is default(...)` takes priority over the type default, so it survives
/// raw-parameter binding and list construction.
// Cost: O(1).
pub(crate) fn default(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    match target.view() {
        // `Map` has no `default`.
        ValueView::Hash(h) if h.declared_type.as_deref() != Some("Map") => Some(Ok(h
            .default
            .as_deref()
            .cloned()
            // A typed container's default is its element type (`my Int @a`).
            .or_else(|| {
                h.value_type
                    .as_deref()
                    // Of a coercion type (`my Int() @a`), its target.
                    .map(|t| crate::type_smiley::split_coercion(t).map_or(t, |(target, _)| target))
                    .map(|t| Value::package(crate::symbol::Symbol::intern(t)))
            })
            .unwrap_or_else(|| Value::package(crate::symbol::wk::any())))),
        _ => None,
    }
}
