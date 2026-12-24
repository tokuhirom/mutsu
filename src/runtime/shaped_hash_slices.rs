//! Slices of a shaped hash: `%h{"a","b";1}` and `%h{*;1}` name an entry for
//! each combination of the keys their dimensions hold, a `*` the keys of the
//! entries there are, as rakudo 2026.11's `Hash::Shaped` does.

use super::methods_shaped_hash::{PrefixOp, dimensions_error, itemized, shaped_hash_parts};
use super::*;
use crate::value::shaped_hash::{shaped_hash_dims, storage_key};

/// An entry a slice names.
struct NamedEntry {
    /// The storage key.
    key: String,
    /// The key list.
    list: Value,
    /// `None` when the hash has no such entry.
    value: Option<Value>,
}

/// Whether `dim` holds the keys of a dimension rather than one key.
// Cost: O(1).
fn is_key_list(dim: &Value) -> bool {
    dim.is_range() || matches!(dim.view(), ValueView::Array(..) | ValueView::Seq(_))
}

/// The keys one dimension of a slice subscript names, a `*` aside.
// Cost: O(k), k = keys.
fn dim_keys(dim: &Value) -> Vec<Value> {
    match dim.view() {
        ValueView::Array(keys, _) => keys.to_vec(),
        _ if is_key_list(dim) => value_to_list(dim),
        _ => vec![dim.clone()],
    }
}

/// The key lists the dimensions `dims` name, the last one running fastest.
// Cost: O(m·d), m = key lists, d = dimensions.
fn named_key_lists(dims: &[Value]) -> Vec<Vec<Value>> {
    let mut lists: Vec<Vec<Value>> = vec![Vec::with_capacity(dims.len())];
    for dim in dims {
        let keys = dim_keys(dim);
        lists = lists
            .into_iter()
            .flat_map(|list| {
                keys.iter().map(move |key| {
                    let mut longer = list.clone();
                    longer.push(key.clone());
                    longer
                })
            })
            .collect();
    }
    lists
}

/// Whether a dimension of the subscript `dims` names several keys.
// Cost: O(d), d = dimensions.
fn is_slice(dims: &[Value]) -> bool {
    dims.iter()
        .any(|dim| is_key_list(dim) || matches!(dim.view(), ValueView::Whatever))
}

// Cost: O(n), n = `items`.
fn list_of(items: Vec<Value>) -> Value {
    Value::array_with_kind(
        crate::gc::Gc::new(crate::value::ArrayData::new(items)),
        crate::value::ArrayKind::List,
    )
}

/// What the subscript of an entry that is not there gives.
// Cost: O(1).
fn missing_value(target: &Value) -> Value {
    let of = target.with_deref(|v| match v.view() {
        ValueView::Hash(hash) => hash.value_type.clone(),
        _ => None,
    });
    Value::package(Symbol::intern(of.as_deref().unwrap_or("Any")))
}

impl Interpreter {
    /// The entries the dimensions `dims` name in the shaped hash `target` of
    /// dimension types `types`.
    // Cost: O(m·d) for m key lists named, or O(n·k) with a `*`, n = entries of
    // the hash, k = keys written in `dims`; d = dimensions.
    fn shaped_hash_named_entries(
        &mut self,
        target: &Value,
        types: &[String],
        dims: &[Value],
    ) -> Result<Vec<NamedEntry>, RuntimeError> {
        let ValueView::Hash(hash) = target.view() else {
            return Ok(Vec::new());
        };
        if !dims
            .iter()
            .any(|dim| matches!(dim.view(), ValueView::Whatever))
        {
            let mut entries = Vec::new();
            for parts in named_key_lists(dims) {
                let (key, list) = self.shaped_hash_key(types, &parts, "access")?;
                let value = hash.map.get(&key).map(Value::deref_container);
                entries.push(NamedEntry { key, list, value });
            }
            return Ok(entries);
        }
        if dims.len() != types.len() {
            return Err(dimensions_error("access", dims.len(), types.len()));
        }
        // The storage keys each dimension accepts; `None` for a `*`.
        let accepted: Vec<Option<Vec<String>>> = dims
            .iter()
            .map(|dim| match dim.view() {
                ValueView::Whatever => None,
                _ => Some(
                    dim_keys(dim)
                        .into_iter()
                        .map(|key| storage_key(&[key]))
                        .collect(),
                ),
            })
            .collect();
        let Some(key_lists) = hash.original_keys.as_ref() else {
            return Ok(Vec::new());
        };
        let entries = hash.map.iter().filter_map(|(key, value)| {
            let list = key_lists.get(key.as_str())?;
            let named = shaped_hash_parts(list)
                .iter()
                .zip(&accepted)
                .all(|(part, keys)| {
                    keys.as_ref()
                        .is_none_or(|keys| keys.contains(&storage_key(std::slice::from_ref(part))))
                });
            named.then(|| NamedEntry {
                key: key.to_string(),
                list: list.clone(),
                value: Some(value.deref_container()),
            })
        });
        Ok(entries.collect())
    }

    /// `shaped_hash_slice_op` for a subscript with an adverb, `None` when
    /// `dims` is no slice; a prefix of a key list is `shaped_hash_prefix_op`'s.
    // Cost: as the one it calls.
    pub(super) fn shaped_hash_subscript_op(
        &mut self,
        target: &Value,
        dims: &[Value],
        op: PrefixOp<'_>,
    ) -> Result<Option<Value>, RuntimeError> {
        if is_slice(dims) {
            self.shaped_hash_slice_op(target, dims, op)
        } else {
            self.shaped_hash_prefix_op(target, dims, op)
        }
    }

    /// Does `op` to the entries the slice `dims` names in `target`. An entry
    /// that is not there counts for a plain read, `:exists`, `:delete` and
    /// the `:!kv` family. `None` when `target` is not a shaped hash.
    // Cost: as `shaped_hash_named_entries`.
    pub(crate) fn shaped_hash_slice_op(
        &mut self,
        target: &Value,
        dims: &[Value],
        op: PrefixOp<'_>,
    ) -> Result<Option<Value>, RuntimeError> {
        let mut target = target.deref_container();
        let Some(types) = shaped_hash_dims(&target) else {
            return Ok(None);
        };
        let entries = self.shaped_hash_named_entries(&target, &types, dims)?;
        let missing = missing_value(&target);
        let adverb = match op {
            PrefixOp::Exists { negated } => {
                let exists = |e: &NamedEntry| Value::truth(e.value.is_some() != negated);
                return Ok(Some(list_of(entries.iter().map(exists).collect())));
            }
            PrefixOp::Delete => {
                target.with_hash_mut(|hash| {
                    let data = crate::value::gc_data_mut(hash);
                    for entry in &entries {
                        data.map.remove(&entry.key);
                        if let Some(keys) = data.original_keys.as_mut() {
                            keys.remove(&entry.key);
                        }
                    }
                });
                ""
            }
            PrefixOp::Read(adverb) => adverb,
        };
        let (shape, all) = match adverb.strip_prefix("not-") {
            Some(shape) => (shape, true),
            None => (adverb, adverb.is_empty()),
        };
        let mut items = Vec::with_capacity(entries.len());
        for NamedEntry { list, value, .. } in entries {
            if value.is_none() && !all {
                continue;
            }
            let value = value.unwrap_or_else(|| missing.clone());
            match shape {
                "kv" => items.extend([itemized(list), value]),
                "p" => items.push(Value::value_pair(list, value)),
                "k" => items.push(itemized(list)),
                _ => items.push(value),
            }
        }
        Ok(Some(list_of(items)))
    }

    /// `%h{"a","b";1} = 5,6` on the shaped hash `target`: the next of `values`
    /// for each key list the dimensions `dims` name, the last dimension
    /// running fastest. An entry past the last value gets the type object of
    /// the hash's values. `stored` receives what each entry was given.
    // Cost: O(n·d), n = entries named, d = dimensions.
    pub(crate) fn shaped_hash_store_slice(
        &mut self,
        target: &mut Value,
        dims: &[Value],
        values: Vec<Value>,
        stored: &mut Vec<Value>,
    ) -> Result<(), RuntimeError> {
        if dims
            .iter()
            .any(|dim| matches!(dim.view(), ValueView::Whatever))
        {
            return Err(RuntimeError::new(
                "Cannot assign to *, as the order of keys is non-deterministic",
            ));
        }
        let missing = missing_value(target);
        let mut values = values.into_iter();
        for list in named_key_lists(dims) {
            let value = values.next().unwrap_or_else(|| missing.clone());
            self.shaped_hash_store(target, &list, value.clone())?;
            stored.push(value);
        }
        Ok(())
    }
}
