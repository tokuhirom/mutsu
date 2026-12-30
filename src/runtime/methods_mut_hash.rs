use super::*;
use crate::value::ValueMap;

impl Interpreter {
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
            let bare = crate::builtins::map_hash_coerce::into_contained_pair(
                element.deref_container().into_descalarized(),
            );
            if let ValueView::ValuePair(key, value) = bare.view() {
                pairs.push((key.clone(), value.deref_container()));
            } else if let ValueView::Pair(key, value) = bare.view() {
                pairs.push((Value::str(key.to_string()), value.deref_container()));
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
    // Cost: O(a) amortized, a = elements added; plus O(m) for `.append` onto a List of m elements.
    pub(crate) fn hash_push_insert(hash: &mut ValueMap, key: String, value: Value, is_push: bool) {
        // ADR-0040 slice 1: itemize the value at the store, same as a plain
        // `%h<k> = v` element assign (`%h.push('a' => [1,2]); %h<a>.raku` is
        // `$[1, 2]` in raku, not `[1, 2]`).
        let value = value.itemize_for_hash_element();
        let Some(slot) = hash.get_mut(&key) else {
            hash.insert(key, value);
            return;
        };
        // Collected first: `value` can be the very Array that is extended.
        let added = stacked_items(&value, is_push);
        let stacked = slot.with_deref(|existing| match existing.view() {
            // The push goes into the Array the key holds, which every other
            // holder of it (`%h<a> = @a`, `my $r = %h<a>`) sees.
            ValueView::Array(array, kind) if is_push_stack(&array, kind) => {
                existing.with_array_inplace(|array, _| array.extend(added));
                None
            }
            // The first values of the key: `append` flattens them too, and so
            // does a Slip (`%h<a> = |@b`).
            _ => {
                let mut items = stacked_items(existing, is_push);
                items.extend(added);
                Some(items)
            }
        });
        if let Some(items) = stacked {
            let stack = Value::real_array(items).itemize_for_hash_element();
            if slot.is_element_share_word() {
                *slot = stack;
            } else {
                // Through the container of an entry a name is bound to.
                Value::hash_insert_through(hash, key, stack);
            }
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

/// Whether a repeated key's values are pushed into the Array it holds: a native
/// `array[int]` is no `Array`, so it becomes the first item of a new one.
// Cost: O(1).
pub(crate) fn is_push_stack(array: &crate::value::ArrayData, kind: crate::value::ArrayKind) -> bool {
    kind.is_real_array()
        && !array
            .declared_type
            .as_deref()
            .is_some_and(|declared| declared.starts_with("array["))
}

/// What stacking `value` onto the values of a key adds: the elements of a Slip,
/// those of any list, hash or finite Range for an `append`, else `value`. They
/// are values: the Array has containers of its own.
// Cost: O(n), n = elements added.
pub(crate) fn stacked_items(value: &Value, is_push: bool) -> Vec<Value> {
    let listed = value.descalarize();
    match listed.view() {
        ValueView::Slip(items) => return items.iter().map(Value::deref_container).collect(),
        _ if is_push => {}
        ValueView::Array(items, ..) => {
            return items.iter().map(Value::deref_container).collect();
        }
        ValueView::Hash(hash) => {
            return hash
                .iter()
                .map(|(key, value)| hash.typed_pair(key, value.clone()))
                .collect();
        }
        ValueView::Seq(_) | ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
            return crate::runtime::value_to_list(listed);
        }
        // An endless Range is added as it is.
        _ if listed.is_range() && !crate::value::flat::is_infinite_range(listed) => {
            return crate::runtime::value_to_list(listed);
        }
        _ => {}
    }
    vec![value.clone()]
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
