//! The subscripts of a shaped hash (#19283; see `value::shaped_hash` for how
//! one is kept): `%h{"a";1}` reads, writes, tests and deletes the entry the
//! key list `("a", 1)` names, as rakudo 2026.11's `Hash::Shaped` does.

use super::*;
use crate::value::shaped_hash::{shaped_hash_dims, storage_key};

/// A key list as the `:k` / `:kv` adverbs report it: one itemized value.
// Cost: O(1).
fn itemized(list: Value) -> Value {
    match list.view() {
        ValueView::Array(items, _) => Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(items.to_vec())),
            crate::value::ArrayKind::ItemList,
        ),
        _ => list,
    }
}

/// The keys one dimension of a slice subscript names, a `*` aside.
// Cost: O(k), k = keys.
fn dim_keys(dim: &Value) -> Vec<Value> {
    match dim.view() {
        ValueView::Array(keys, _) => keys.to_vec(),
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

/// What a partial-depth subscript of a shaped hash does to the entries it
/// names (see [`Interpreter::shaped_hash_prefix_op`]).
#[derive(Clone, Copy)]
pub(crate) enum PrefixOp<'a> {
    /// Read them; the adverb (`""`, `"kv"`, `"p"`, `"k"`, `"v"`) picks the shape.
    Read(&'a str),
    /// `:exists` (`:!exists` when `negated`): one Bool per entry.
    Exists { negated: bool },
    /// `:delete`: remove them and give their values.
    Delete,
}

impl Interpreter {
    /// The storage key and key list of the keys `parts` of the shaped hash of
    /// dimension types `dims`: one key per dimension, each of its type.
    /// `operation` names the subscript in rakudo's dimension errors
    /// (`assign to`, `access`).
    // Cost: O(d), d = dimensions (plus each key's type check).
    pub(crate) fn shaped_hash_key(
        &mut self,
        dims: &[String],
        parts: &[Value],
        operation: &str,
    ) -> Result<(String, Value), RuntimeError> {
        if parts.len() != dims.len() {
            return Err(dimensions_error(operation, parts.len(), dims.len()));
        }
        let mut keys = Vec::with_capacity(parts.len());
        for (i, (part, ty)) in parts.iter().zip(dims).enumerate() {
            let part = part.deref_container();
            if !self.type_matches_value(ty, &part) {
                let repr = self.type_check_got_repr(&part);
                return Err(key_type_error(i + 1, ty, &part, &repr));
            }
            keys.push(part);
        }
        let key = storage_key(&keys);
        Ok((
            key,
            Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(keys)),
                crate::value::ArrayKind::List,
            ),
        ))
    }

    /// A single-key subscript (`%h<a>`, `%h{$keys}`) of a shaped hash whose
    /// key spec is `spec` (`Str;Int`): the key list it names, with rakudo's
    /// dimension and key type errors.
    // Cost: O(d), d = dimensions.
    pub(crate) fn shaped_hash_single_key(
        &mut self,
        spec: &str,
        key: &Value,
        operation: &str,
    ) -> Result<Value, RuntimeError> {
        let dims: Vec<String> = spec.split(';').map(|d| d.trim().to_string()).collect();
        let parts = shaped_hash_parts(key);
        Ok(self.shaped_hash_key(&dims, &parts, operation)?.1)
    }

    /// A subscript of a shaped hash holding fewer keys than it has dimensions
    /// (`%h{"a";"b"}` on `%h{Str;Str;Str}`, or `%h<a>`) names every entry
    /// whose key list starts with those keys, as rakudo 2026.11's
    /// `Hash::Shaped` does: a read gives their values, `:exists` one Bool per
    /// entry, `:delete` the removed values, and an adverb (`:kv`, `:p`, `:k`,
    /// `:v`) shapes the matches the way it does for any slice. Each key is
    /// checked against its dimension's type. `None` when `target` is not a
    /// shaped hash or `parts` names a whole key list.
    // Cost: O(d + n), d = dimensions, n = entries of the hash.
    pub(crate) fn shaped_hash_prefix_op(
        &mut self,
        target: &Value,
        parts: &[Value],
        op: PrefixOp<'_>,
    ) -> Result<Option<Value>, RuntimeError> {
        let Some(dims) = shaped_hash_dims(&target.deref_container()) else {
            return Ok(None);
        };
        if parts.is_empty() || parts.len() >= dims.len() {
            return Ok(None);
        }
        let mut keys = Vec::with_capacity(parts.len());
        for (i, (part, ty)) in parts.iter().zip(&dims).enumerate() {
            let part = part.deref_container();
            if !self.type_matches_value(ty, &part) {
                let repr = self.type_check_got_repr(&part);
                return Err(key_type_error(i + 1, ty, &part, &repr));
            }
            keys.push(part);
        }
        let prefix = storage_key(&keys);
        let mut node = target.deref_container();
        let mut hits: Vec<(Value, Value)> = Vec::new();
        node.with_hash_mut(|hash| {
            let matching: Vec<String> = hash
                .map
                .keys()
                .filter(|k| k.starts_with(&prefix))
                .cloned()
                .collect();
            for key in matching {
                let list = hash
                    .original_keys
                    .as_ref()
                    .and_then(|keys| keys.get(&key))
                    .cloned()
                    .unwrap_or(Value::NIL);
                let value = hash
                    .map
                    .get(&key)
                    .map(|v| v.deref_container())
                    .unwrap_or(Value::NIL);
                if matches!(op, PrefixOp::Delete) {
                    let data = crate::value::gc_data_mut(hash);
                    data.map.remove(&key);
                    if let Some(keys) = data.original_keys.as_mut() {
                        keys.remove(&key);
                    }
                }
                hits.push((list, value));
            }
        });
        let list = |items: Vec<Value>| {
            Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(items)),
                crate::value::ArrayKind::List,
            )
        };
        let items = match op {
            PrefixOp::Exists { negated } => hits.iter().map(|_| Value::truth(!negated)).collect(),
            PrefixOp::Read(adverb) => match adverb {
                "kv" => hits
                    .into_iter()
                    .flat_map(|(k, v)| [itemized(k), v])
                    .collect(),
                "p" => hits
                    .into_iter()
                    .map(|(k, v)| Value::value_pair(k, v))
                    .collect(),
                "k" => hits.into_iter().map(|(k, _)| itemized(k)).collect(),
                _ => hits.into_iter().map(|(_, v)| v).collect(),
            },
            PrefixOp::Delete => hits.into_iter().map(|(_, v)| v).collect(),
        };
        Ok(Some(list(items)))
    }

    /// Validates the subscript `key` of a shaped hash whose key spec is
    /// `spec`: a whole key list, or a prefix of one (see
    /// [`Self::shaped_hash_prefix_op`]).
    // Cost: O(d), d = dimensions.
    pub(crate) fn shaped_hash_validate_index(
        &mut self,
        spec: &str,
        key: &Value,
    ) -> Result<(), RuntimeError> {
        let dims: Vec<String> = spec.split(';').map(|d| d.trim().to_string()).collect();
        let parts = shaped_hash_parts(key);
        if parts.len() < dims.len() {
            for (i, (part, ty)) in parts.iter().zip(&dims).enumerate() {
                let part = part.deref_container();
                if !self.type_matches_value(ty, &part) {
                    let repr = self.type_check_got_repr(&part);
                    return Err(key_type_error(i + 1, ty, &part, &repr));
                }
            }
            return Ok(());
        }
        self.shaped_hash_key(&dims, &parts, "access").map(|_| ())
    }

    /// `%h{a;b}:kv` (also `:k`, `:p`, `:v`) on the shaped hash `target`: the
    /// entries a whole or partial key list names, shaped by the adverb; an
    /// absent entry gives the empty list. `None` when `target` is not a
    /// shaped hash.
    // Cost: O(d + n), d = dimensions, n = entries of the hash.
    pub(crate) fn shaped_hash_adverb_read(
        &mut self,
        target: &Value,
        parts: &[Value],
        adverb: &str,
    ) -> Result<Option<Value>, RuntimeError> {
        let target = target.deref_container();
        let Some(dims) = shaped_hash_dims(&target) else {
            return Ok(None);
        };
        if parts.len() < dims.len() {
            return self.shaped_hash_prefix_op(&target, parts, PrefixOp::Read(adverb));
        }
        let (key, list) = self.shaped_hash_key(&dims, parts, "access")?;
        let ValueView::Hash(hash) = target.view() else {
            return Ok(None);
        };
        let items = match hash.map.get(&key) {
            None => Vec::new(),
            Some(value) => {
                let value = value.deref_container();
                match adverb {
                    "kv" => vec![itemized(list), value],
                    "p" => vec![Value::value_pair(list, value)],
                    "k" => vec![itemized(list)],
                    _ => vec![value],
                }
            }
        };
        // A whole key list names one entry: `:k` / `:v` / `:kv` / `:p` answer
        // it bare, not wrapped in a list (`%h{"a";"b"}:v` is `5`).
        if items.len() == 1 && adverb != "kv" {
            return Ok(Some(items.into_iter().next().unwrap_or(Value::NIL)));
        }
        Ok(Some(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(items)),
            crate::value::ArrayKind::List,
        )))
    }

    /// `%h{a;b}` on the shaped hash `target`: the value the key list names, or
    /// the value type object when there is no such entry.
    // Cost: O(d), d = dimensions.
    pub(crate) fn shaped_hash_read(
        &mut self,
        target: &Value,
        parts: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        let target = target.deref_container();
        let Some(dims) = shaped_hash_dims(&target) else {
            return Ok(None);
        };
        if let Some(values) = self.shaped_hash_prefix_op(&target, parts, PrefixOp::Read(""))? {
            return Ok(Some(values));
        }
        let (key, _) = self.shaped_hash_key(&dims, parts, "access")?;
        let ValueView::Hash(hash) = target.view() else {
            return Ok(None);
        };
        Ok(Some(match hash.map.get(&key) {
            Some(value) => value.deref_container(),
            None => Value::package(Symbol::intern(hash.value_type.as_deref().unwrap_or("Any"))),
        }))
    }

    /// `%h{"a","b";1}` or `%h{*;1}` on the shaped hash `target`: the value of
    /// each key list the dimensions `dims` name. A `*` names the keys of the
    /// entries there are. `None` when `target` is not a shaped hash.
    // Cost: O(m·d) for m key lists named, or O(n·k) with a `*`, n = entries of
    // the hash, k = keys written in `dims`; d = dimensions.
    pub(crate) fn shaped_hash_read_slice(
        &mut self,
        target: &Value,
        dims: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        let target = target.deref_container();
        let Some(types) = shaped_hash_dims(&target) else {
            return Ok(None);
        };
        if !dims
            .iter()
            .any(|dim| matches!(dim.view(), ValueView::Whatever))
        {
            let mut values = Vec::new();
            for list in named_key_lists(dims) {
                values.extend(self.shaped_hash_read(&target, &list)?);
            }
            return Ok(Some(Value::array(values)));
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
        let ValueView::Hash(hash) = target.view() else {
            return Ok(None);
        };
        let Some(key_lists) = hash.original_keys.as_ref() else {
            return Ok(Some(Value::array(Vec::new())));
        };
        let values = hash.map.iter().filter(|(key, _)| {
            key_lists.get(key.as_str()).is_some_and(|list| {
                let parts = shaped_hash_parts(list);
                parts.iter().zip(&accepted).all(|(part, keys)| {
                    keys.as_ref()
                        .is_none_or(|keys| keys.contains(&storage_key(std::slice::from_ref(part))))
                })
            })
        });
        Ok(Some(Value::array(
            values
                .map(|(_, value)| value.deref_container())
                .collect::<Vec<_>>(),
        )))
    }

    /// `%h{a;b} = value` on the shaped hash `target`. `false` when `target`
    /// is not a shaped hash.
    // Cost: O(d), d = dimensions (plus the value's type check).
    pub(crate) fn shaped_hash_store(
        &mut self,
        target: &mut Value,
        parts: &[Value],
        value: Value,
    ) -> Result<bool, RuntimeError> {
        let Some(dims) = target.with_deref(shaped_hash_dims) else {
            return Ok(false);
        };
        let (key, list) = self.shaped_hash_key(&dims, parts, "assign to")?;
        let value_type = target.with_deref(|v| match v.view() {
            ValueView::Hash(hash) => hash.value_type.clone(),
            _ => None,
        });
        if let Some(of) = value_type
            && !value.is_nil()
            && !self.declared_type_accepts(&of, &value)?
        {
            return Err(self.type_check_assignment_failure("", &of, &value));
        }
        let value = Self::itemize_value_for_element_store(value);
        let mut node = target.deref_container();
        node.with_hash_mut(|hash| {
            let data = crate::value::gc_data_mut(hash);
            Value::hash_insert_through(&mut data.map, key.clone(), value);
            data.original_keys
                .get_or_insert_with(ValueMap::default)
                .insert(key, list);
        });
        Ok(true)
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
        let missing = target.with_deref(|v| match v.view() {
            ValueView::Hash(hash) => hash.value_type.clone(),
            _ => None,
        });
        let missing = Value::package(Symbol::intern(missing.as_deref().unwrap_or("Any")));
        let mut values = values.into_iter();
        for list in named_key_lists(dims) {
            let value = values.next().unwrap_or_else(|| missing.clone());
            self.shaped_hash_store(target, &list, value.clone())?;
            stored.push(value);
        }
        Ok(())
    }

    /// The entries of a hash assigned to a shaped hash variable
    /// (`my %h{Str;Int} = ("a", 1) => 5`), filed under their key lists with
    /// each key and value checked; `original` holds the key objects the
    /// source hash recorded.
    // Cost: O(n·d), n = entries, d = dimensions.
    pub(crate) fn coerce_shaped_hash_entries(
        &mut self,
        source: &crate::value::HashData,
        original: Option<&ValueMap>,
        dims: &[String],
        value_type: Option<&str>,
    ) -> Result<Value, RuntimeError> {
        let mut map = crate::value::user_key_map::with_capacity(source.map.len());
        let mut keys = ValueMap::default();
        for (key, value) in source.map.iter() {
            let key_object = original
                .and_then(|orig| orig.get(key))
                .cloned()
                .unwrap_or_else(|| Value::hash_key_decode(key));
            let parts = shaped_hash_parts(&key_object);
            let (stored, list) = self.shaped_hash_key(dims, &parts, "assign to")?;
            let value = value.deref_container();
            if let Some(of) = value_type
                && !value.is_nil()
                && !self.declared_type_accepts(of, &value)?
            {
                return Err(self.type_check_assignment_failure("", of, &value));
            }
            map.insert(stored.clone(), Self::itemize_value_for_element_store(value));
            keys.insert(stored, list);
        }
        Ok(crate::runtime::utils::set_hash_original_keys(
            Value::hash(map),
            keys,
        ))
    }

    /// `%h{a;b}:exists` / `:delete` on the shaped hash `target`: whether the
    /// entry exists, and with `delete` its removed value. `None` when
    /// `target` is not a shaped hash.
    // Cost: O(d), d = dimensions.
    pub(crate) fn shaped_hash_exists_or_delete(
        &mut self,
        target: &mut Value,
        parts: &[Value],
        delete: bool,
    ) -> Result<Option<(bool, Value)>, RuntimeError> {
        let Some(dims) = target.with_deref(shaped_hash_dims) else {
            return Ok(None);
        };
        let operation = if delete { "delete from" } else { "access" };
        let (key, _) = self.shaped_hash_key(&dims, parts, operation)?;
        let mut node = target.deref_container();
        let mut found = (false, Value::NIL);
        node.with_hash_mut(|hash| {
            if !delete {
                found = (hash.map.contains_key(&key), Value::NIL);
                return;
            }
            let data = crate::value::gc_data_mut(hash);
            if let Some(old) = data.map.remove(&key) {
                if let Some(keys) = data.original_keys.as_mut() {
                    keys.remove(&key);
                }
                found = (true, old.deref_container());
            }
        });
        Ok(Some(found))
    }
}

/// The keys of a shaped hash subscript given as one value: a list or a
/// Seq gives one key per dimension, anything else is a single key.
// Cost: O(k), k = keys.
pub(crate) fn shaped_hash_parts(key: &Value) -> Vec<Value> {
    let key = key.deref_container();
    let key = match key.view() {
        ValueView::Scalar(inner) => inner.deref_container(),
        _ => key,
    };
    match key.view() {
        ValueView::Array(items, _) => items.to_vec(),
        ValueView::Seq(_) => value_to_list(&key),
        _ => vec![key],
    }
}

/// rakudo's `X::NotEnoughDimensions` / `X::TooManyDimensions` for a shaped
/// hash subscript of `got` keys where `needed` are declared.
// Cost: O(1).
fn dimensions_error(operation: &str, got: usize, needed: usize) -> RuntimeError {
    let (class, message) = if got < needed {
        (
            "X::NotEnoughDimensions",
            format!("Cannot {operation} a {needed} dimension hash with only {got} dimensions"),
        )
    } else {
        (
            "X::TooManyDimensions",
            format!("Cannot {operation} a {needed} dimension hash with {got} dimensions"),
        )
    };
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("operation".to_string(), Value::str(operation.to_string()));
    attrs.insert("aggregate".to_string(), Value::str_from("hash"));
    attrs.insert("got-dimensions".to_string(), Value::int(got as i64));
    attrs.insert("needed-dimensions".to_string(), Value::int(needed as i64));
    attrs.insert("message".to_string(), Value::str(message.clone()));
    let mut err = RuntimeError::new(message);
    err.exception = Some(Box::new(Value::make_instance(Symbol::intern(class), attrs)));
    err
}

/// rakudo's `X::TypeCheck::Binding` for a key of the wrong type in dimension
/// `dim` (1-based).
// Cost: O(1).
fn key_type_error(dim: usize, expected: &str, got: &Value, repr: &str) -> RuntimeError {
    let got_type = crate::runtime::utils::got_type_name(got);
    let message = format!(
        "Type check failed in binding to 'key of dimension {dim}'; expected {expected} but got {got_type}{}",
        if repr.is_empty() {
            String::new()
        } else {
            format!(" {repr}")
        }
    );
    let mut attrs = std::collections::HashMap::new();
    attrs.insert(
        "symbol".to_string(),
        Value::str(format!("key of dimension {dim}")),
    );
    attrs.insert("got".to_string(), got.clone());
    attrs.insert(
        "expected".to_string(),
        crate::value::expected_type_object(expected),
    );
    attrs.insert("message".to_string(), Value::str(message.clone()));
    let mut err = RuntimeError::new(message);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::TypeCheck::Binding"),
        attrs,
    )));
    err
}
