use super::*;
use crate::value::ValueMap;

impl Interpreter {
    /// The pairs `Hash.push`/`append`'s `args` name, by string key; `trailing`
    /// is set when a key is left without a value ([`Self::hash_push_collect_pairs_kv`]).
    // Cost: O(n), n = the elements the arguments list.
    pub(crate) fn hash_push_collect_pairs(
        args: Vec<Value>,
        trailing: &mut bool,
    ) -> Vec<(String, Value)> {
        Self::hash_push_collect_pairs_kv(args, trailing)
            .into_iter()
            .map(|(key, value)| (key.to_string_value(), value))
            .collect()
    }

    /// The `(key, value)` pairs `Hash.push`/`append`'s `args` name, each key as
    /// the value it is, so an object hash can check it and store it under its
    /// `.WHICH`.
    ///
    /// The methods take `+values`: one argument is listed, unless it is an
    /// item, and several are the elements themselves. A `Pair` element is an
    /// entry; any other is a key, whose value is the element after it,
    /// whatever that is. `trailing` is set when there is none.
    // Cost: O(n), n = the elements the arguments list.
    pub(crate) fn hash_push_collect_pairs_kv(
        args: Vec<Value>,
        trailing: &mut bool,
    ) -> Vec<(Value, Value)> {
        // A named-flavour Pair is a named argument at the call boundary, not
        // one of the positional `+values`.
        let mut args: Vec<Value> = args
            .into_iter()
            .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
            .collect();
        if let [only] = args.as_slice()
            && let Some(listed) = hash_push_single_argument(only)
        {
            args = listed;
        }
        let mut pairs = Vec::with_capacity(args.len());
        let mut elements = args.into_iter();
        while let Some(element) = elements.next() {
            // A Pair read from a `$` variable (`my $p = a => 1; %h.push(($p,))`)
            // arrives in its container; look through it.
            let bare = element.deref_container().into_descalarized();
            if let ValueView::ValuePair(key, value) = bare.view() {
                pairs.push((key.clone(), value.clone()));
            } else if let ValueView::Pair(key, value) = bare.view() {
                pairs.push((Value::str(key.to_string()), value.clone()));
            } else if let Some(value) = elements.next() {
                pairs.push((bare, value));
            } else {
                *trailing = true;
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
            && matches!(value_type, Some("Hash" | "Hash(Any)"))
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

/// The elements of `arg`, the one argument of a `+values` slurpy, or `None`
/// for an item, which is one element itself.
// Cost: O(n), n = its elements.
fn hash_push_single_argument(arg: &Value) -> Option<Vec<Value>> {
    if matches!(arg.view(), ValueView::Scalar(_)) || arg.container_ref_is_itemized() {
        return None;
    }
    let arg = arg.deref_container();
    match arg.view() {
        ValueView::Array(items, kind) => (!kind.is_itemized()).then(|| items.to_vec()),
        ValueView::Seq(_) if arg.is_item_seq() => None,
ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
 Some(items.to_vec())
}
        ValueView::Slip(items) => Some(items.to_vec()),
        ValueView::Hash(_) if arg.hash_is_itemized() => None,
        ValueView::Hash(h) => Some(
            h.iter()
                .map(|(key, value)| h.typed_pair(key, value.clone()))
                .collect(),
        ),
        // A `Stash` is a `Map` of its symbols (`%h.append(Pkg::)`, CompUnit::Util's
        // `%sym.append($EXPORT<DEFAULT>.WHO)`).
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if crate::value::types::is_stash_class_name(class_name.as_str()) => {
            let symbols = attributes.as_map().get(crate::sym!("symbols")).cloned()?;
            hash_push_single_argument(&symbols)
        }
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. }
        | ValueView::Set(..)
        | ValueView::Bag(..)
        | ValueView::Mix(..)
        | ValueView::LazyList(_) => Some(crate::runtime::utils::value_to_list(&arg)),
        _ => None,
    }
}
