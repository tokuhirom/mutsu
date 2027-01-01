// Pure `.Hash` / `.Map` coercions over List/Array/Seq/Set/Bag/Mix/Pair receivers.
//
// Like `quanthash_coerce`, these carry no interpreter state (env / registry /
// type-metadata side table): they fold a value's elements into a Hash purely
// from the input. `.Map` additionally embeds the `Map` declared-type *in the
// `Hash` Arc* (container metadata has travelled in the value since
// #2952, not in the pointer-keyed `instance_type_metadata` side table), so it is
// a pure value op too. Single authoritative impl shared by the bytecode VM
// (native dispatch) and the tree-walking interpreter fallback.
//
// Spec: https://docs.raku.org/routine/Hash and https://docs.raku.org/routine/Map

use crate::runtime::Interpreter;
use crate::runtime::utils::set_hash_original_keys;
use crate::value::ValueMap;
use crate::value::container_lock::ContainerStructGuard;
use crate::value::{RuntimeError, Value, ValueView};
use std::collections::HashMap;

/// Build an `X::Hash::Store::OddNumber` error for an odd element count.
fn make_odd_number_error(items: &[Value]) -> RuntimeError {
    odd_number_error(items.len(), items.last())
}

/// How rakudo's `X::Hash::Store::OddNumber` shows the element it stopped at:
/// `Nil`, `type object 'Any'` for a type object, else its `.raku`
/// (`"a"`, `1.5`, `$[1]`). An element container is rendered as the value it
/// reads as — an itemized holder's hash as `${:a(1)}` (ADR-0079) — never as the
/// container's string form.
fn odd_element_repr(v: &Value) -> String {
    let v = &v.deref_container();
    match v.view() {
        ValueView::Nil => "Nil".to_string(),
        ValueView::Package(name) => format!(
            "type object '{}'",
            crate::value::user_facing_type_name(name.as_str())
        ),
        ValueView::Enum { enum_type, key, .. } => {
            crate::qualified::qualified_text(enum_type, key).to_string()
        }
        _ => match crate::builtins::methods_0arg::native_method_0arg(v, crate::sym!("raku")) {
            Some(Ok(r)) => r.to_string_value(),
            _ => v.to_string_value(),
        },
    }
}

/// Whether `value` is a code object, which a hash cannot be filled from.
// Cost: O(1).
pub(crate) fn is_code(value: &Value) -> bool {
    matches!(
        value.deref_container().view(),
        ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
    )
}

/// Whether `value` is a code object or a regex, which is one too.
// Cost: O(1).
pub(crate) fn is_code_or_regex(value: &Value) -> bool {
    is_code(value)
        || value.with_deref(|value| {
            matches!(
                value.view(),
                ValueView::Regex(_) | ValueView::RegexWithAdverbs(_)
            )
        })
}

/// What storing one code object in a `what` (`Hash`, `Map`) dies with: a block
/// that was meant as a hash composer.
// Cost: O(1).
pub(crate) fn code_only_error(what: &str) -> RuntimeError {
    RuntimeError::new(format!(
        "Cannot use a Callable as the only argument to store in a {what}.  If the\n\
         intent was to store the contents of a Hash, one should probably use the\n\
         %( ) hash constructor instead of {{ }}.  Causes of {{ }} misinterpretation:\n\
         - using ';' instead of ',' to separate values, as these imply statements\n\
         - using '$_' or any placeholder variable, as they imply a block scope"
    ))
}

/// The `X::Hash::Store::OddNumber` for a hash initializer of `count` elements
/// whose last one is `last`, in rakudo's wording: `Only saw: ...` for a single
/// element, `Found N (implicit) elements: / Last element seen: ...` otherwise.
// Cost: O(|last|), the rendering of one element.
pub(crate) fn odd_number_error(count: usize, last: Option<&Value>) -> RuntimeError {
    if count == 1 && last.is_some_and(is_code_or_regex) {
        return code_only_error("Hash");
    }
    let last = last
        .map(odd_element_repr)
        .unwrap_or_else(|| "Nil".to_string());
    odd_number_error_showing(count, &last)
}

/// [`odd_number_error`] for a last element that reads as `last`.
// Cost: O(|last|).
pub(crate) fn odd_number_error_showing(count: usize, last: &str) -> RuntimeError {
    let message = if count == 1 {
        format!(
            "Odd number of elements found where hash initializer expected:\n\
             Only saw: {}",
            last
        )
    } else {
        format!(
            "Odd number of elements found where hash initializer expected:\n\
             Found {} (implicit) elements:\nLast element seen: {}",
            count, last
        )
    };
    let mut attrs = HashMap::new();
    attrs.insert("message".to_string(), Value::str(message.clone()));
    let ex = Value::make_instance(crate::sym!("X::Hash::Store::OddNumber"), attrs);
    RuntimeError {
        exception: Some(Box::new(ex)),
        ..RuntimeError::new(message)
    }
}

/// The `X::Hash::Store::OddNumber` a `Hash()` coercion type (`my Hash() $h =
/// 'a'`, `sub f(Hash() $h)`) raises for `value`, or `None` when the value is a
/// valid hash initializer. The coercion calls `.Hash`, which dies on a lone
/// scalar and on a list with an odd number of non-Pair elements — exactly as
/// `to_hash(_, true)` does. A Hash item inside the list contributes its pairs,
/// as it does in list assignment to a hash.
// Cost: O(n), n = element count of a list value; O(1) otherwise.
pub(crate) fn hash_coercion_odd_error(value: &Value) -> Option<RuntimeError> {
    let value = value.clone().into_descalarized();
    let value = crate::runtime::utils::finite_range_list(&value).unwrap_or(value);
    match value.view() {
        ValueView::Array(items, ..) => list_odd_error(items.as_ref()),
        ValueView::Seq(items) => list_odd_error(&items),
        ValueView::Slip(items) => list_odd_error(items.as_ref()),
        ValueView::Str(_)
        | ValueView::Int(_)
        | ValueView::BigInt(_)
        | ValueView::Num(_)
        | ValueView::Rat(..)
        | ValueView::BigRat(..)
        | ValueView::FatRat(..)
        | ValueView::Enum { .. }
        | ValueView::Bool(_) => Some(make_odd_number_error(std::slice::from_ref(&value))),
        _ => None,
    }
}

/// Whether a hash initializer's items end with a key that has no value. The
/// items are consumed in order, as `items_to_hash` does: a Pair or a Hash/Map
/// in key position stands alone, any other item is a key that takes the next
/// item as its value *whatever that is* (`'c', {x => 1}` is `c => {x => 1}`).
// Cost: O(n), n = number of items.
fn has_dangling_key(items: &[Value]) -> bool {
    let mut i = 0;
    while i < items.len() {
        if matches!(
            items[i].view(),
            ValueView::Pair(..) | ValueView::ValuePair(..) | ValueView::Hash(_)
        ) {
            i += 1;
        } else if i + 1 == items.len() {
            return true;
        } else {
            i += 2;
        }
    }
    false
}

fn list_odd_error(items: &[Value]) -> Option<RuntimeError> {
    let items: Vec<Value> = items
        .iter()
        .map(unwrap_contained_pair)
        .map(|v| stash_symbols(&v).unwrap_or(v))
        .collect();
    has_dangling_key(&items).then(|| make_odd_number_error(&items))
}

/// The value a hash initializer sees for one list item: an itemized Pair
/// (`Scalar`) is unwrapped to its Pair, and a `ContainerRef` always yields its
/// contents (ADR-0079 slice 4).
///
/// The `ContainerRef` case is unconditional because the holder's itemization
/// lives on the word, not on the cell: a `$`-scalar or `Array`-element holder
/// is a `ContainerRefItemized` word (or holds a value ADR-0040 itemized at the
/// store), so its dereference is an itemized value that stays opaque here and
/// still dies "Odd number" like raku; a plain word holds a value that flattens,
/// as a `List` element does. Any other `Scalar` contents pass through as-is.
// Cost: O(1).
pub(crate) fn unwrap_contained_pair(v: &Value) -> Value {
    match v.view() {
        ValueView::Scalar(inner)
            if matches!(inner.view(), ValueView::Pair(..) | ValueView::ValuePair(..)) =>
        {
            inner.clone()
        }
        ValueView::ContainerRef(_) => {
            let held = v.deref_container();
            subclass_pair(&held).unwrap_or(held)
        }
        _ => subclass_pair(v).unwrap_or_else(|| v.clone()),
    }
}

/// The `Pair` an object of a class derived from `Pair` is.
// Cost: O(1).
pub(crate) fn subclass_pair(v: &Value) -> Option<Value> {
    if v.is_lazy_match_value() {
        return None;
    }
    let ValueView::Instance { attributes, .. } = v.view() else {
        return None;
    };
    attributes
        .as_map()
        .get(crate::symbol::wk::pair_payload())
        .cloned()
}

/// [`unwrap_contained_pair`] of an item the caller owns, which is handed back
/// as it is when nothing contains it.
// Cost: O(1).
pub(crate) fn into_contained_pair(v: Value) -> Value {
    if matches!(
        v.view(),
        ValueView::Scalar(_) | ValueView::ContainerRef(_) | ValueView::Instance { .. }
    ) {
        unwrap_contained_pair(&v)
    } else {
        subclass_pair(&v).unwrap_or(v)
    }
}

/// A Pair's value as the element of a freshly built Hash: read out of the
/// Pair's Scalar cell (if it aliases one) and itemized as any Hash element
/// store does, so the new Hash does not share the source variable's container.
// Cost: O(1).
pub(crate) fn pair_value_for_new_hash(v: &Value) -> Value {
    if v.is_container_ref() || v.is_hash_entry_ref_value() {
        v.deref_container().itemize_for_element_store()
    } else {
        v.clone()
    }
}

/// A Pair's value as the hash initializer takes it: a routine's read-only
/// cell and an element that does not exist (`q => %h<z>`) are read, any other
/// container is shared.
// Cost: O(1), plus O(p) for a missing element, p = length of its path.
fn pair_value_of_item(v: &Value) -> Value {
    if v.is_hash_entry_ref_value() {
        v.hash_entry_read()
    } else {
        v.clone().without_readonly_cell()
    }
}

/// The symbol table of a package stash (`Foo::`) or pseudo-stash item, which
/// mutsu holds as an `Instance` of `Stash`/`PseudoStash` carrying a `symbols`
/// Hash. Such an item is a Map in Raku, so a hash initializer flattens it.
// Cost: O(1).
pub(crate) fn stash_symbols(v: &Value) -> Option<Value> {
    match v.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if crate::value::types::is_stash_class_name(class_name.as_str()) => {
            attributes.as_map().get(crate::sym!("symbols")).cloned()
        }
        _ => None,
    }
}

/// The hash an instance coerces to by its keys: a package stash's symbols, or
/// an `IO::Path::Parts`'s three parts by name (Rakudo hashes it through its
/// `iterator`, which yields the part pairs; ADR-11276 §9.114).
// Cost: O(1) for a stash (its symbol map, shared); O(1) for the three parts.
pub(crate) fn hash_contents(v: &Value) -> Option<Value> {
    if let Some(symbols) = stash_symbols(v) {
        return Some(symbols);
    }
    if v.dispatch_shape() != Some(crate::value::DispatchShape::IoPathParts) {
        return None;
    }
    let ValueView::Instance { attributes, .. } = v.view() else {
        return None;
    };
    let attrs = attributes.as_map();
    let parts: ValueMap = crate::runtime::utils::io_path_parts_keys()
        .iter()
        .map(|key| {
            (
                key.to_string(),
                attrs.get(*key).cloned().unwrap_or(Value::NIL),
            )
        })
        .collect();
    Some(Value::hash(parts))
}

/// The entries of `hash` as their element containers; `None` for a hash that
/// holds its values bare.
// Cost: O(n), n = entries.
fn hash_entries_to_share(
    hash: &Value,
    data: &crate::value::HashData,
) -> Option<Vec<(String, Value)>> {
    if data.bare_values || data.declared_type.as_deref() == Some("Map") {
        return None;
    }
    hash.hash_element_cells(|key, cell| (key.to_string(), cell))
}

/// Convert a slice of items to a Hash, optionally checking for odd element
/// count. With `share` (`.Map`) an entry keeps the container its Pair holds; a
/// Hash has element containers of its own.
// Cost: as `items_to_hash_with`.
fn items_to_hash(items: &[Value], check_odd: bool, share: bool) -> Result<Value, RuntimeError> {
    items_to_hash_with(items, check_odd, share, |_, value| value.deref_container())
}

/// [`items_to_hash`], where `listed_value` gives the entry for a value that
/// follows its key in the list, from its index and the item.
// Cost: O(n + k), n = items, k = total key bytes; plus `listed_value` for each
// value that follows a key.
pub(crate) fn items_to_hash_with(
    items: &[Value],
    check_odd: bool,
    share: bool,
    listed_value: impl Fn(usize, &Value) -> Value,
) -> Result<Value, RuntimeError> {
    // An itemized Pair (`$(:a(1))` = `Scalar`) or a Pair held in a `:=` element
    // cell (`ContainerRef`, e.g. a classify bucket element) still counts as a
    // hash initializer pair; an itemized *hash* stays opaque (raku dies "Odd
    // number"), so only Pair contents are unwrapped.
    let items: Vec<Value> = items
        .iter()
        .map(unwrap_contained_pair)
        .map(|v| stash_symbols(&v).unwrap_or(v))
        .collect();
    if check_odd && has_dangling_key(&items) {
        return Err(make_odd_number_error(&items));
    }
    let pair_value = if share {
        pair_value_of_item
    } else {
        pair_value_for_new_hash
    };
    let mut map = ValueMap::default();
    let mut iter = items.iter().enumerate();
    while let Some((_, item)) = iter.next() {
        match item.view() {
            // A routine's read-only parameter cell (`sub id($v) { $v }`) is a
            // value, not a container the new Hash may share.
            ValueView::Pair(k, v) => {
                map.insert(k.clone(), pair_value(v));
            }
            ValueView::ValuePair(k, v) => {
                map.insert(k.to_string_value(), pair_value(v));
            }
            // A non-itemized Hash/Map/Stash item contributes its pairs, as in
            // list assignment to a hash (`sub EXPORT(--> Map()) { Foo::, ... }`).
            // A Map takes the element containers themselves.
            ValueView::Hash(inner) => {
                if share && let Some(cells) = hash_entries_to_share(item, &inner) {
                    map.extend(cells);
                } else {
                    for (k, v) in inner.iter() {
                        map.insert(k.clone(), v.clone());
                    }
                }
            }
            _ => {
                let key = item.to_string_value();
                let value = iter
                    .next()
                    .map_or(Value::NIL, |(at, value)| listed_value(at, value));
                map.insert(key, value);
            }
        }
    }
    Ok(Value::hash(map))
}

/// A QuantHash as a Hash of display-string keys, with each element that is no
/// string recorded beside its key so that `.keys` keeps its type: what the
/// hyper operators and `.Map` work on.
// Cost: O(e), e = elements.
pub(crate) fn quanthash_text_hash(target: &Value) -> Value {
    let mut map = ValueMap::default();
    let mut original_keys = ValueMap::default();
    let entries = crate::builtins::associative_entries(target).unwrap_or_default();
    for (element, weight) in entries {
        let display = element.to_string_value();
        map.insert(display.clone(), weight);
        if !matches!(element.view(), ValueView::Str(_)) {
            original_keys.insert(display, element);
        }
    }
    let result = Value::hash(map);
    if original_keys.is_empty() {
        return result;
    }
    original_keys.insert("__mutsu_setty_origin".to_string(), Value::TRUE);
    set_hash_original_keys(result, original_keys)
}

/// A QuantHash as the object hash rakudo's coercions give: its elements are
/// the keys, by identity. `.hash` (`typed`) declares the type of the weights
/// (`Hash[UInt,Mu,Any]`), `.Hash` is a `my Any %{Mu}`.
// Cost: O(e), e = elements.
pub(crate) fn quanthash_object_hash(target: &Value, typed: bool) -> Value {
    let mut map = ValueMap::default();
    let mut original_keys = ValueMap::default();
    let entries = crate::builtins::associative_entries(target).unwrap_or_default();
    for (element, weight) in entries {
        let key = crate::value::which_key::value_which_key(&element);
        map.insert(key.clone(), weight);
        original_keys.insert(key, element);
    }
    let weight_type = match target.view() {
        ValueView::Set(..) => "Bool",
        ValueView::Bag(..) => "UInt",
        _ => "Real",
    };
    let mut result = set_hash_original_keys(Value::hash(map), original_keys);
    result.with_hash_mut(|arc| {
        let data = crate::gc::Gc::make_mut(arc);
        data.key_type = Some("Mu".to_string());
        if typed {
            data.value_type = Some(weight_type.to_string());
            data.declared_type = Some(format!("Hash[{weight_type},Mu,Any]"));
        } else {
            data.value_type = Some("Any".to_string());
        }
    });
    result
}

/// The numbers of a `Blob` or a `Uni`, which is a list of them to `.Hash` and
/// one item to `.Map`; `None` for any other value.
// Cost: O(e), e = elements; O(1) for any other value.
pub(crate) fn number_string_items(value: &Value) -> Option<Vec<Value>> {
    match value.view() {
        ValueView::Uni(uni) => Some(
            uni.codepoints()
                .into_iter()
                .map(|cp| Value::int(i64::from(cp)))
                .collect(),
        ),
        ValueView::Instance { attributes, .. } if Interpreter::is_buf_value(value) => {
            Some(crate::value::value_buf::buf_elems_or_empty(&attributes))
        }
        _ => None,
    }
}

/// Coerce `target` to a `Hash`. `check_odd` controls the odd-element check for
/// flat list receivers. Mirrors the interpreter's `dispatch_to_hash_impl`.
/// Cost: O(e), e = elements (or pairs) of the invocant, one hash insert each;
/// O(1) on a plain Hash (identity).
pub(crate) fn to_hash(target: Value, check_odd: bool) -> Result<Value, RuntimeError> {
    hash_of(target, check_odd, false)
}

/// [`to_hash`]; `share` as in [`items_to_hash`].
// Cost: as `to_hash`.
fn hash_of(target: Value, check_odd: bool, share: bool) -> Result<Value, RuntimeError> {
    // A stash is a Map of its symbols (`Test::EXPORT::ALL::.Hash`).
    if let Some(symbols) = hash_contents(&target) {
        return hash_of(symbols, check_odd, share);
    }
    if let Some(numbers) = number_string_items(&target) {
        return items_to_hash(&numbers, check_odd, share);
    }
    // A `Range` is the list of its elements; an endless one has no hash.
    if target.is_range() && !crate::builtins::methods_0arg::is_infinite_range(&target) {
        return items_to_hash(
            &crate::runtime::utils::value_to_list(&target),
            check_odd,
            share,
        );
    }
    match target.view() {
        ValueView::Hash(map) => {
            // A Map (a Hash carrying the `Map` declared-type) coerces to a fresh
            // *mutable* Hash, dropping its immutability; a plain Hash is returned
            // by identity (raku's `%h.Hash =:= %h`).
            let is_map = Interpreter::hashdata_type_info(&map)
                .and_then(|info| info.declared_type)
                .is_some_and(|dt| dt == "Map");
            if is_map {
                let mut result = target.clone();
                result.with_hash_mut(|arc| {
                    let data = crate::gc::Gc::make_mut(arc);
                    data.declared_type = None;
                    data.bare_values = false;
                    // The containers a Map keeps are its Pairs' own.
                    for value in data.map.values_mut() {
                        *value = value.deref_container().itemize_for_hash_element();
                    }
                });
                Ok(result)
            } else {
                // Identity over the SAME `HashData` `Gc`, but not the holder's
                // `$`: a method call decontainerizes its invocant, so
                // `(my $h = %hh).Hash` is the hash itself (`{...}`, not
                // `${...}`) -- the same rule `.hash` applies.
                Ok(target.clone().with_hash_itemized(false))
            }
        }
        // A pure walk of an Array another thread may restructure: hold its
        // stripe (ADR-0068, #13079).
        ValueView::Array(items, ..) => {
            let _read = ContainerStructGuard::acquire_for(None, &target);
            items_to_hash(items.as_ref(), check_odd, share)
        }
        ValueView::Seq(items) => items_to_hash(&items, check_odd, share),
        ValueView::Slip(items) => items_to_hash(items.as_ref(), check_odd, share),
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
            Ok(quanthash_object_hash(&target, false))
        }
        ValueView::Instance { .. } if target.is_match_instance() => {
            // %($/) returns the named captures Map.
            Ok(target
                .match_named_map()
                .unwrap_or_else(|| Value::hash(ValueMap::default())))
        }
        // A bare `Pair` receiver is one key/value binding, not an odd-length
        // item list. BOTH pair flavours have to be here: since ADR-0021 the
        // *data* flavour a literal mints is `ValuePair`, and `Pair` is only the
        // call-site named-argument marker — so matching `Pair` alone made
        // `(a => 1).Hash` (and `.Map`, and `.hash`) die with "Odd number of
        // elements". Keyed exactly as `items_to_hash` keys a pair item: a
        // non-`Str` key stringifies (raku: `(1 => "a").Hash` is `{"1" => "a"}`).
        _ => {
            if check_odd {
                let pair_value = if share {
                    pair_value_of_item
                } else {
                    pair_value_for_new_hash
                };
                match target.view() {
                    // The new Hash gets its own element container: a Pair
                    // built from `k => $v` holds `$v`'s cell, and storing
                    // that cell made `$pair.Hash<k> = 5` write `$v` (raku
                    // copies the value, as `my %h = $pair` does; #19776).
                    ValueView::Pair(k, v) => {
                        let mut map = ValueMap::default();
                        map.insert(k.to_string(), pair_value(v));
                        return Ok(Value::hash(map));
                    }
                    ValueView::ValuePair(k, v) => {
                        let mut map = ValueMap::default();
                        map.insert(k.to_string_value(), pair_value(v));
                        return Ok(Value::hash(map));
                    }
                    _ => {}
                }
                return Err(make_odd_number_error(std::slice::from_ref(&target)));
            }
            let mut map = ValueMap::default();
            map.insert(target.to_string_value(), Value::TRUE);
            Ok(Value::hash(map))
        }
    }
}

/// Coerce `target` to a `Map`: decontainerize a Hash's values (or fold any other
/// receiver to a Hash) and embed the `Map` declared-type in the resulting
/// `Hash` Arc. An already-`Map` Hash is returned by identity (its
/// pointer-based `.WHICH` is preserved). Mirrors the interpreter's
/// `dispatch_to_map` + `tag_container_metadata(..., declared_type="Map")`.
/// Cost: O(e), e = pairs of the invocant (one decont + insert each); O(1)
/// on an existing Map (identity).
pub(crate) fn to_map(target: Value) -> Result<Value, RuntimeError> {
    // A stash is a Map of its symbols: `sub EXPORT(--> Map()) { Mod::EXPORT::ALL:: }`.
    if let Some(symbols) = hash_contents(&target) {
        return to_map(symbols);
    }
    if number_string_items(&target).is_some() {
        return Err(make_odd_number_error(std::slice::from_ref(&target)));
    }
    if is_code(&target) {
        return Err(code_only_error("Map"));
    }
    let mut result = 'hash: {
        if let ValueView::Hash(map) = target.view() {
            // Already a Map (embedded declared-type): identity, no re-tag.
            if Interpreter::hashdata_type_info(&map)
                .and_then(|info| info.declared_type)
                .is_some_and(|dt| dt == "Map")
            {
                return Ok(target.clone());
            }
            // Decontainerize values (Map values are not wrapped in Scalar).
            // An object hash stores `.WHICH` keys — a plain `.Map` is
            // Str-keyed, so stringify each original key object (raku:
            // `my %h{Any} = 1 => "a"; %h.Map.keys` is `("1",)`).
            // A pure walk of a Hash another thread may rehash: hold its
            // stripe (ADR-0068, #13079).
            let _read = ContainerStructGuard::acquire_for(None, &target);
            let typed = map.has_typed_keys();
            let deconted: ValueMap = map
                .iter()
                .map(|(k, v)| {
                    // ADR-0040 slices 1-2: a Hash value that is an aggregate
                    // carries its itemization as an `ArrayKind`/flag, not only
                    // as a `Scalar` wrapper, so the decont has to cover those
                    // kinds too (`my %h = a => [1,2]; %h.Map<a>.raku` is
                    // `[1, 2]`, and `Foo.new(|%args.Map)` must bind `@.a` to
                    // three elements, not to one itemized array).
                    let deconted = v.clone().deitemize_element();
                    let key = if typed {
                        map.typed_key(k).to_string_value()
                    } else {
                        k.clone()
                    };
                    (key, deconted)
                })
                .collect();
            break 'hash Value::hash_bare_values(deconted);
        }
        // Any other receiver (a list of Pairs, a Set/Bag/Mix, a bare Pair)
        // folds to a Hash first — which itemizes on the way in, since that is
        // what a `Hash` store does — and then needs the SAME decont: raku's
        // `(a => (1,2,3)).Map<a>` is `(1, 2, 3)`, which is what lets
        // `C.new(|(a => (1,2,3)).Map)` bind `Int @.a` element-wise
        // (roast/S32-hash/map.t "Map does not introduce bogus Scalar
        // containers"). `to_hash` always returns a FRESH hash here — the
        // by-identity arm is the `ValueView::Hash` branch above — so the
        // values can be deconted in place, keeping whatever metadata the
        // coercion attached (a Set/Bag origin's `original_keys`, say).
        let mut hashed = match target.view() {
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
                let mut texts = quanthash_text_hash(&target);
                // A Map's keys are strings.
                texts.with_hash_mut(|arc| {
                    crate::gc::Gc::make_mut(arc).original_keys = None;
                });
                texts
            }
            _ => hash_of(target, true, true)?,
        };
        hashed.with_hash_mut(|arc| {
            let data = crate::gc::Gc::make_mut(arc);
            for v in data.map.values_mut() {
                // A container (`a => $x`) stays the entry.
                if !v.is_container_ref() || v.is_element_share_word() {
                    *v = v.clone().deitemize_element();
                }
            }
            data.bare_values = true;
        });
        hashed
    };
    // Embed the `Map` declared-type in the Hash Arc (pure; no side table).
    result.with_hash_mut(|arc| {
        if arc.declared_type.as_deref() != Some("Map") {
            let data = crate::gc::Gc::make_mut(arc);
            data.declared_type = Some("Map".to_string());
        }
    });
    Ok(result)
}
