use super::*;
use crate::value::ValueMap;

impl Interpreter {
    /// Collect key-value pairs from Hash.push/append arguments.
    /// Arguments can be Pair values or alternating key, value flat lists. A
    /// key left without a value is dropped and sets `trailing`, for the
    /// caller's `Trailing item in Hash.push` warning (#21718).
    // Cost: O(n), n = the arguments' elements.
    pub(crate) fn hash_push_collect_pairs(
        args: Vec<Value>,
        trailing: &mut bool,
    ) -> Vec<(String, Value)> {
        let mut pairs = Vec::new();
        let mut iter = args.into_iter().peekable();
        while let Some(arg) = iter.next() {
            // A Pair read from a `$` variable (`my $p = a => 1; %h.push(($p,))`)
            // arrives in its container; look through it.
            let arg = arg.deref_container().into_descalarized();
            match arg.view() {
                // Named-flavour Pairs are named arguments at the call boundary,
                // not entries for Hash.push/append's positional `+new` capture.
                // Positional Pair data is represented by ValuePair below.
                ValueView::Pair(..) => {}
                ValueView::ValuePair(k, v) => {
                    pairs.push((k.to_string_value(), v.clone()));
                }
                ValueView::Array(items, ..) => {
                    // Recursively collect pairs from array elements
                    let inner_pairs = Self::hash_push_collect_pairs(items.to_vec(), trailing);
                    pairs.extend(inner_pairs);
                }
                ValueView::Seq(items) => {
                    // A Seq/Slip of pairs (e.g. from `%h.push: %x.invert`) is
                    // flattened like an array, not stringified as one key.
                    let inner_pairs = Self::hash_push_collect_pairs(items.to_vec(), trailing);
                    pairs.extend(inner_pairs);
                }
                ValueView::Slip(items) => {
                    // A Seq/Slip of pairs (e.g. from `%h.push: %x.invert`) is
                    // flattened like an array, not stringified as one key.
                    let inner_pairs = Self::hash_push_collect_pairs(items.to_vec(), trailing);
                    pairs.extend(inner_pairs);
                }
                ValueView::Hash(h) => {
                    for (k, v) in h.iter() {
                        pairs.push((k.clone(), v.clone()));
                    }
                }
                // A `Stash` is a `Map` of its symbols (`%h.append(Pkg::)`, CompUnit::Util's
                // `%sym.append($EXPORT<DEFAULT>.WHO)`).
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } if crate::value::types::is_stash_class_name(class_name.as_str())
                    && attributes
                        .as_map()
                        .get(crate::sym!("symbols"))
                        .is_some_and(|v| matches!(v.view(), ValueView::Hash(_))) =>
                {
                    if let Some(symbols) = attributes.as_map().get(crate::sym!("symbols"))
                        && let ValueView::Hash(h) = symbols.view()
                    {
                        for (k, v) in h.iter() {
                            pairs.push((k.clone(), v.clone()));
                        }
                    }
                }
                _ => {
                    // Alternating key, value
                    let Some(val) = iter.next() else {
                        *trailing = true;
                        break;
                    };
                    pairs.push((arg.to_string_value(), val));
                }
            }
        }
        pairs
    }

    /// Like [`Self::hash_push_collect_pairs`] but preserves the original key *value*
    /// (not its stringification), so typed object hashes can type-check the key
    /// and store it under its `.WHICH` key. The first element of each tuple is
    /// the key value, the second the value.
    // Cost: O(n), n = the arguments' elements.
    pub(crate) fn hash_push_collect_pairs_kv(
        args: Vec<Value>,
        trailing: &mut bool,
    ) -> Vec<(Value, Value)> {
        let mut pairs = Vec::new();
        let mut iter = args.into_iter().peekable();
        while let Some(arg) = iter.next() {
            // A Pair read from a `$` variable (`my $p = a => 1; %h.push(($p,))`)
            // arrives in its container; look through it.
            let arg = arg.deref_container().into_descalarized();
            match arg.view() {
                // See hash_push_collect_pairs: named arguments are not part of
                // the positional `+new` capture.
                ValueView::Pair(..) => {}
                ValueView::ValuePair(k, v) => {
                    pairs.push((k.clone(), v.clone()));
                }
                ValueView::Array(items, ..) => {
                    pairs.extend(Self::hash_push_collect_pairs_kv(items.to_vec(), trailing));
                }
                ValueView::Seq(items) => {
                    pairs.extend(Self::hash_push_collect_pairs_kv(items.to_vec(), trailing));
                }
                ValueView::Slip(items) => {
                    pairs.extend(Self::hash_push_collect_pairs_kv(items.to_vec(), trailing));
                }
                ValueView::Hash(h) => {
                    for (k, v) in h.map.iter() {
                        let key = h
                            .original_keys
                            .as_ref()
                            .and_then(|o| o.get(k).cloned())
                            .unwrap_or_else(|| Value::str(k.clone()));
                        pairs.push((key, v.clone()));
                    }
                }
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } if crate::value::types::is_stash_class_name(class_name.as_str())
                    && attributes
                        .as_map()
                        .get(crate::sym!("symbols"))
                        .is_some_and(|v| matches!(v.view(), ValueView::Hash(_))) =>
                {
                    if let Some(symbols) = attributes.as_map().get(crate::sym!("symbols"))
                        && let ValueView::Hash(h) = symbols.view()
                    {
                        for (k, v) in h.map.iter() {
                            pairs.push((Value::str(k.clone()), v.clone()));
                        }
                    }
                }
                _ => {
                    let Some(val) = iter.next() else {
                        *trailing = true;
                        break;
                    };
                    pairs.push((arg.clone(), val));
                }
            }
        }
        pairs
    }

    /// Insert a key-value pair into a hash with push/append semantics.
    /// push: if key exists, stack the new value (existing becomes [existing, new])
    /// append: if key exists, flatten arrays when appending
    // Cost: O(1) amortized when the key holds an unshared Array (in-place extend); O(m) copying a shared one, m = its length.
    pub(crate) fn hash_push_insert(hash: &mut ValueMap, key: String, value: Value, is_push: bool) {
        // ADR-0040 slice 1: itemize the value at the store, same as a plain
        // `%h<k> = v` element assign (`%h.push('a' => [1,2]); %h<a>.raku` is
        // `$[1, 2]` in raku, not `[1, 2]`).
        let value = value.itemize_for_hash_element();
        // An Array that only this slot owns is the stack of earlier pushes:
        // extend it in place. Copying it per push made N pushes onto one key
        // O(N^2) (#15367). A shared Array (a pushed `@a`, a `my $r = %h<k>`
        // alias) keeps the copying path below, so no other holder sees the push.
        if let Some(slot) = hash.get_mut(&key) {
            let appended = slot
                .with_array_mut(|gc, kind| {
                    if !kind.is_real_array() || crate::gc::Gc::strong_count_of(gc) != 1 {
                        return false;
                    }
                    let items = crate::gc::Gc::make_mut(gc);
                    match value.view() {
                        ValueView::Array(new_items, ..) if !is_push => {
                            items.extend(new_items.iter().cloned());
                        }
                        _ => items.push(value.clone()),
                    }
                    true
                })
                .unwrap_or(false);
            if appended {
                return;
            }
        }
        if let Some(existing) = hash.get(&key) {
            // Hash elements are itemized in Scalar containers. If a prior read
            // (for example `.values`) shared the stack Array, the in-place path
            // above is skipped; inspect the contained value before deciding
            // whether to copy that stack or start a new one.
            let new_val = existing.with_deref(|existing| match existing.view() {
                // For `push` only a real Array is a stack of earlier pushes; an
                // immutable List value (`push('k' => ('a','b'))`) is one element
                // to wrap. `append` flattens a List value into the stack.
                ValueView::Array(arr, kind) if kind.is_real_array() || !is_push => {
                    let mut items = arr.to_vec();
                    if is_push {
                        // push: add value as-is (could be nested array)
                        items.push(value);
                    } else {
                        // append: flatten arrays
                        match value.view() {
                            ValueView::Array(new_items, ..) => {
                                items.extend(new_items.iter().cloned());
                            }
                            _ => items.push(value.clone()),
                        }
                    }
                    Value::real_array(items)
                }
                _ => {
                    // First duplicate: create array [existing, new]
                    if is_push {
                        Value::real_array(vec![existing.clone(), value])
                    } else {
                        // append: flatten arrays
                        let mut items = vec![existing.clone()];
                        match value.view() {
                            ValueView::Array(new_items, ..) => {
                                items.extend(new_items.iter().cloned());
                            }
                            _ => items.push(value.clone()),
                        }
                        Value::real_array(items)
                    }
                }
            });
            hash.insert(key, new_val.itemize_for_hash_element());
        } else {
            hash.insert(key, value);
        }
    }

    /// Insert with the element constraint of a typed hash.  `Hash() %h` uses
    /// `append` to merge duplicate Hash-valued entries, rather than producing
    /// an Array that would violate the value constraint (`%options.append: %o`
    /// is the common nested-options pattern).
    pub(crate) fn hash_push_insert_typed(
        hash: &mut ValueMap,
        key: String,
        value: Value,
        is_push: bool,
        value_type: Option<&str>,
    ) {
        if !is_push
            && matches!(value_type, Some("Hash" | "Hash()"))
            && let Some(existing) = hash.get(&key)
            && let ValueView::Hash(old) = existing.view()
            && let ValueView::Hash(new) = value.view()
        {
            let mut merged = (**old).clone();
            for (nested_key, nested_value) in new.iter() {
                merged.map.insert(nested_key.clone(), nested_value.clone());
            }
            hash.insert(key, Value::hash_with_data(Value::hash_arc(merged)));
            return;
        }
        Self::hash_push_insert(hash, key, value, is_push);
    }
}
