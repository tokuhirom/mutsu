//! `Hash.push` and `Hash.append` (ADR-11276 §9.23).
//!
//! Both merge the pairs of their arguments into the hash: a key that is already
//! there turns its value into an `Array` of the old and the new one (`append`
//! flattens an `Array` argument into that stack). The arguments are Rakudo's
//! `+new` capture: a `Pair`, a list, `Seq` or `Slip` of them, a `Hash`, or an
//! alternating `key, value` list.
//!
//! The write goes **in place** through the hash's shared `Gc` node (container
//! identity, ADR-0013 §3), so every holder sees it. What the place adds is the
//! name: a typed or object hash (`my Int %h{Rat}`) declares its key and value
//! types on the variable as well as on the container, a `%h` may hold a shared
//! `ContainerRef` cell (a `%r := %h` rebind, an `rw` argument, having been
//! passed to a Raku-level routine), and a name that does not resolve to a hash
//! at all gets a fresh one. A detached hash (`f().push(...)`) has the container's
//! own metadata and nothing else.

use crate::builtins::method_table::{Handler, MethodRow, Named, ReceiverPlace, RowFlags};
use crate::runtime::Interpreter;
use crate::runtime::methods_mut_hash::{is_push_stack, stacked_items};
use crate::value::{RuntimeError, Value, ValueMap, ValueView};

macro_rules! row {
    ($name:literal, $handler:ident) => {
        MethodRow {
            owner: "Hash",
            name: $name,
            arity: 0,
            handler: Handler::Mut($handler),
            flags: RowFlags::SLURPY,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[row!("push", push_row), row!("append", append_row)];

/// `Hash.push`: a repeated key stacks the new value after the old ones.
// Cost: O(p), p = pairs the arguments name (one hash insert each).
fn push_row(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    Some(push_or_append(interp, place, true, args))
}

/// `Hash.append`: a repeated key stacks the new value after the old ones, and
/// an `Array` value is flattened into the stack.
// Cost: O(p), p = pairs the arguments name (one hash insert each).
fn append_row(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    Some(push_or_append(interp, place, false, args))
}

/// The pairs `args` name, warning `Trailing item in Hash.push` (or
/// `.append`) for a key left without a value, which is dropped (#21718).
// Cost: O(n), n = the arguments' elements.
fn collect_pairs(
    interp: &mut Interpreter,
    args: &[Value],
    is_push: bool,
) -> Result<Vec<(String, Value)>, RuntimeError> {
    let mut trailing = false;
    let pairs = Interpreter::hash_push_collect_pairs_kv(args.to_vec(), &mut trailing)
        .into_iter()
        .map(|(key, value)| Ok((interp.plain_hash_key(&key)?, value)))
        .collect::<Result<Vec<_>, RuntimeError>>()?;
    if trailing {
        warn_trailing_item(interp, "Hash", is_push)?;
    }
    Ok(pairs)
}

/// Give each pushed `Nil` the value the hash `stored` resets an element to: its
/// `is default`, else the type object of `value_type`, else `Any` (#23288).
// Cost: O(p), p = the pushed values.
fn decay_nil_values<'v>(
    interp: &Interpreter,
    stored: Option<&Value>,
    value_type: Option<&str>,
    values: impl Iterator<Item = &'v mut Value>,
) {
    let mut nil_value = None;
    for value in values.filter(|v| v.deref_container().is_nil()) {
        *value = nil_value
            .get_or_insert_with(|| {
                let default = match stored.map(Value::view) {
                    Some(ValueView::Hash(h)) => h.default.as_deref().cloned(),
                    _ => None,
                };
                default.unwrap_or_else(|| match value_type {
                    Some(tc) if !tc.is_empty() => interp.nominal_element_type_object(tc),
                    _ => Value::package(crate::symbol::wk::any()),
                })
            })
            .clone();
    }
}

/// Raise the resumable `Trailing item in Hash.push` / `.append` warning;
/// `type_name` is the hash's type as rakudo names it (`Hash[Int]`).
// Cost: O(1) plus a CONTROL handler's work.
pub(crate) fn warn_trailing_item(
    interp: &mut Interpreter,
    type_name: &str,
    is_push: bool,
) -> Result<(), RuntimeError> {
    let method = if is_push { "push" } else { "append" };
    interp
        .raise_resumable_warning(
            &format!("Trailing item in {type_name}.{method}"),
            Value::NIL,
        )
        .map(|_| ())
}

/// Merge the pairs `args` name into the receiver, in place.
// Cost: O(p), p = pairs the arguments name (one hash insert each); typed and
// object hashes add one type check per pair.
fn push_or_append(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    is_push: bool,
    args: &[Value],
) -> Result<Value, RuntimeError> {
    // `push`/`append` are `Hash` methods; a `Map` has only `Any`'s, whose one
    // candidate takes an undefined invocant.
    if matches!(
        place.value().deref_container().descalarize().view(),
        ValueView::Hash(h) if h.declared_type.as_deref() == Some("Map")
    ) {
        return Err(
            crate::runtime::methods_signature_errors::builtin_method_no_match(
                place.value(),
                if is_push { "push" } else { "append" },
                args,
            ),
        );
    }
    // A name that does not lead to the hash, such as a loop topic that lives in
    // a local slot only: the receiver the call read shares the caller's
    // container, so it is written as it is.
    let is_hash = |value: &Value| matches!(value.view(), ValueView::Hash(_));
    let mut receiver = place.value().deref_container().descalarize().clone();
    if is_hash(&receiver) && !place.slot(interp).is_some_and(|v| is_hash(v)) {
        return push_or_append(
            interp,
            &mut ReceiverPlace::detached(&mut receiver),
            is_push,
            args,
        );
    }
    if let [pair] = args
        && let Some(answer) = push_new_entry(interp, place, pair, is_push)
    {
        return Ok(answer);
    }
    // The pairs come from iterating the arguments, which consumes a Seq.
    let owned: Vec<Value>;
    let args = if args.iter().any(Value::is_seq_value) {
        owned = args
            .iter()
            .map(|arg| interp.own_seq_for_store(arg.clone(), '@'))
            .collect::<Result<_, _>>()?;
        &owned[..]
    } else {
        args
    };
    // What the type error names: the variable; a hash with none is a `$` container.
    let name = place.name().map(str::to_string);
    let shown = name.clone().unwrap_or_else(|| "$".to_string());
    // The declared constraints: the hash's own metadata is authoritative (it
    // travels with the container), the variable's is the fallback.
    let var_key = name
        .as_deref()
        .and_then(|n| interp.var_hash_key_constraint(n));
    let var_value = name.as_deref().and_then(|n| interp.var_type_constraint(n));
    let stored = place.slot(interp).map(|v| v.clone());
    let (key_constraint, value_constraint, is_object_hash) = match stored.as_ref().map(Value::view)
    {
        Some(ValueView::Hash(h)) => (
            h.key_type.clone().or_else(|| var_key.clone()),
            h.value_type.clone().or_else(|| var_value.clone()),
            h.key_type.is_some() || var_key.is_some(),
        ),
        _ => (var_key.clone(), var_value, var_key.is_some()),
    };
    let needs_typed_push = is_object_hash
        || value_constraint
            .as_deref()
            .is_some_and(|c| !matches!(c, "" | "Any" | "Mu"));
    if needs_typed_push {
        return typed_push(
            interp,
            place,
            is_push,
            args,
            &shown,
            stored.as_ref(),
            key_constraint,
            value_constraint,
            is_object_hash,
        );
    }

    let hash_present = stored
        .as_ref()
        .is_some_and(|slot| matches!(slot.view(), ValueView::Hash(_)));
    if hash_present {
        let mut pairs = collect_pairs(interp, args, is_push)?;
        decay_nil_values(
            interp,
            stored.as_ref(),
            None,
            pairs.iter_mut().map(|(_, value)| value),
        );
        for (key, value) in &pairs {
            check_stacked(interp, stored.as_ref(), key, value, is_push)?;
        }
        // `slot` resolves to the same hash `stored` was cloned from.
        return Ok(place
            .slot(interp)
            .expect("the hash resolved above")
            .with_hash_mut(|arc_hash| {
                // Container identity (§3): push through a shared node.
                let hash = crate::value::gc_data_mut(arc_hash);
                for (k, v) in pairs {
                    Interpreter::hash_push_insert(hash, k, v, is_push);
                }
                Value::hash_with_data(arc_hash.clone())
            })
            .expect("the slot is a hash"));
    }

    // The name does not resolve to a hash: build one from the receiver as the
    // call read it, and bind it under the name.
    let mut hash: ValueMap = match place.value().view() {
        ValueView::Hash(h) => h.map.clone(),
        _ => ValueMap::default(),
    };
    let mut pairs = collect_pairs(interp, args, is_push)?;
    decay_nil_values(interp, None, None, pairs.iter_mut().map(|(_, value)| value));
    for (k, v) in pairs {
        Interpreter::hash_push_insert(&mut hash, k, v, is_push);
    }
    let result = Value::hash_with_data(Value::hash_arc(hash));
    place.assign(interp, result.clone());
    Ok(result)
}

/// `push` or `append` of one Pair whose `Str` key an untyped hash does not
/// hold yet: nothing is stacked, and no type has to take the value. `None`
/// leaves the hash as it is.
// Cost: O(k) expected, k = length of the key.
fn push_new_entry(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    pair: &Value,
    is_push: bool,
) -> Option<Value> {
    let ValueView::ValuePair(key, value) = pair.view() else {
        return None;
    };
    let ValueView::Str(key) = key.view() else {
        return None;
    };
    if let Some(name) = place.name()
        && (interp.var_hash_key_constraint(name).is_some()
            || interp.var_type_constraint(name).is_some())
    {
        return None;
    }
    let value = value.deref_container();
    if value.is_nil() {
        return None;
    }
    let slot = place.slot(interp)?;
    let ValueView::Hash(hash) = slot.view() else {
        return None;
    };
    let untyped = hash.key_type.is_none()
        && !hash.has_typed_keys()
        && matches!(hash.value_type.as_deref(), None | Some("" | "Any" | "Mu"));
    if !untyped || hash.map.contains_key(key.as_str()) {
        return None;
    }
    drop(hash);
    slot.with_hash_mut(|arc_hash| {
        // Container identity (§3): push through a shared node.
        let hash = crate::value::gc_data_mut(arc_hash);
        Interpreter::hash_push_insert(hash, key.to_string(), value, is_push);
        Value::hash_with_data(arc_hash.clone())
    })
}

/// Refuse a value that the typed Array under `key` (`%h<a> = my Int @`) does
/// not take: the push goes into that Array.
// Cost: O(1), plus one type check per added element for a typed Array.
fn check_stacked(
    interp: &mut Interpreter,
    stored: Option<&Value>,
    key: &str,
    value: &Value,
    is_push: bool,
) -> Result<(), RuntimeError> {
    match stored.map(Value::view) {
        Some(ValueView::Hash(h)) => check_stacked_onto(interp, h.map.get(key), value, is_push),
        _ => Ok(()),
    }
}

/// [`check_stacked`] for the entry `held` itself.
// Cost: as `check_stacked`.
fn check_stacked_onto(
    interp: &mut Interpreter,
    held: Option<&Value>,
    value: &Value,
    is_push: bool,
) -> Result<(), RuntimeError> {
    let stack = held.and_then(|held| {
        held.with_deref(|held| match held.view() {
            ValueView::Array(items, kind) if is_push_stack(&items, kind) => {
                Some((items.value_type.clone(), items.shape.is_some()))
            }
            _ => None,
        })
    });
    if matches!(stack, Some((_, true))) {
        return Err(RuntimeError::illegal_on_fixed_dimension_array(if is_push {
            "push"
        } else {
            "append"
        }));
    }
    let element_type = stack.and_then(|(element_type, _)| element_type);
    let Some(element_type) = element_type.filter(|t| !matches!(t.as_str(), "" | "Any" | "Mu"))
    else {
        return Ok(());
    };
    let refused = |interp: &mut Interpreter, item: &Value| {
        if interp.declared_type_accepts(&element_type, item)? {
            return Ok(());
        }
        Err(interp.type_check_element_failure("", &element_type, item))
    };
    stacked_items(value, is_push)
        .iter()
        .try_for_each(|item| refused(interp, item))
}

/// The Array that a new key of a hash of `array_type` elements gets for the
/// pushed `value`: `.append` takes the elements of an Array value.
// Cost: O(n) element type checks, n = elements of the result.
fn pushed_array(
    interp: &mut Interpreter,
    array_type: &str,
    value: &Value,
    is_push: bool,
) -> Result<Value, RuntimeError> {
    let items = stacked_items(value, is_push);
    let element_type = array_type
        .strip_prefix("Array[")
        .and_then(|rest| rest.strip_suffix(']'));
    let Some(element_type) = element_type else {
        return Ok(Value::real_array(items));
    };
    for item in &items {
        if !interp.declared_type_accepts(element_type, item)? {
            return Err(interp.type_check_element_failure("", element_type, item));
        }
    }
    Ok(interp.tag_container_metadata(
        Value::real_array(items),
        crate::runtime::ContainerTypeInfo {
            value_type: element_type.to_string(),
            key_type: None,
            declared_type: None,
        },
    ))
}

/// The typed / object-hash arm: type-check each pushed key against the key
/// constraint and each value against the element type, and reject a push that
/// would turn a scalar-typed value into an array (a repeated key).
// Cost: O(p) type checks and inserts, p = pairs the arguments name.
#[allow(clippy::too_many_arguments)]
fn typed_push(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    is_push: bool,
    args: &[Value],
    shown: &str,
    stored: Option<&Value>,
    key_constraint: Option<String>,
    value_constraint: Option<String>,
    is_object_hash: bool,
) -> Result<Value, RuntimeError> {
    let mut trailing = false;
    let mut kv_pairs = Interpreter::hash_push_collect_pairs_kv(args.to_vec(), &mut trailing);
    decay_nil_values(
        interp,
        stored,
        value_constraint.as_deref(),
        kv_pairs.iter_mut().map(|(_, value)| value),
    );
    if trailing {
        let value = value_constraint.as_deref().unwrap_or("Any");
        let type_name = match key_constraint.as_deref() {
            Some(key) => format!("Hash[{value},{key}]"),
            None => format!("Hash[{value}]"),
        };
        warn_trailing_item(interp, &type_name, is_push)?;
    }
    // Each key of a shaped hash is a list of one key per dimension.
    if let Some(dims) = stored.and_then(crate::value::shaped_hash::shaped_hash_dims) {
        for (key, _) in &kv_pairs {
            interp.shaped_hash_key(
                &dims,
                &crate::runtime::methods_shaped_hash::shaped_hash_parts(key),
                "access",
            )?;
        }
    }
    // Snapshot the existing stored value for each pushed key so the
    // duplicate-key array-conflict check can run before the mutable borrow
    // (`type_matches_value` needs `&mut Interpreter`).
    let existing: Vec<Option<Value>> = {
        let h = match stored.map(Value::view) {
            Some(ValueView::Hash(h)) => Some(h),
            _ => None,
        };
        kv_pairs
            .iter()
            .map(|(k, _)| {
                let wk = if is_object_hash {
                    crate::runtime::utils::value_which_key(k)
                } else {
                    k.to_string_value()
                };
                h.as_ref().and_then(|h| h.map.get(&wk).cloned())
            })
            .collect()
    };
    // A new key of a hash of Arrays takes an Array of the pushed value
    // (`my Array %h; %h.push("a" => 5)`).
    if let Some(vc) = &value_constraint
        && (vc == "Array" || vc.starts_with("Array["))
    {
        let mut named: std::collections::HashSet<String> = std::collections::HashSet::new();
        for (i, (k, v)) in kv_pairs.iter_mut().enumerate() {
            let stored_key = if is_object_hash {
                crate::runtime::utils::value_which_key(k)
            } else {
                k.to_string_value()
            };
            if existing[i].is_none() && named.insert(stored_key) {
                *v = pushed_array(interp, vc, v, is_push)?;
            }
        }
    }
    // What a key that an earlier pair named will hold by then.
    let mut pushed: ValueMap = ValueMap::default();
    for (i, (k, v)) in kv_pairs.iter().enumerate() {
        if let Some(kc) = &key_constraint
            && !matches!(kc.as_str(), "" | "Any" | "Mu")
            && !interp.declared_type_accepts(kc, k)?
        {
            return Err(interp.typecheck_binding_parameter_failure("key", kc, k));
        }
        if let Some(vc) = &value_constraint
            && !matches!(vc.as_str(), "" | "Any" | "Mu")
        {
            let stored_key = if is_object_hash {
                crate::runtime::utils::value_which_key(k)
            } else {
                k.to_string_value()
            };
            let held = pushed.get(&stored_key).or(existing[i].as_ref());
            // A typed Hash-valued append merges two nested hashes, so it does
            // not turn the value into an Array. Other duplicate keys still need
            // the resulting Array checked against the element constraint.
            let merges_hashes = !is_push
                && matches!(vc.as_str(), "Hash" | "Hash(Any)")
                && held.is_some_and(|ex| {
                    matches!(ex.view(), ValueView::Hash(_))
                        && matches!(v.view(), ValueView::Hash(_))
                });
            let Some(ex) = held.filter(|_| !merges_hashes) else {
                // A key of its own keeps the value as it is.
                if !interp.declared_type_accepts(vc, v)? {
                    let element = if shown.starts_with('%') && !is_object_hash {
                        &format!("{shown}{{'{}'}}", k.to_string_value())
                    } else {
                        shown
                    };
                    return Err(interp.type_check_element_failure(element, vc, v));
                }
                pushed.insert(stored_key, v.clone());
                continue;
            };
            let ex = ex.deref_container();
            let mut items = match ex.view() {
                ValueView::Array(arr, ..) => arr.to_vec(),
                _ => vec![ex.clone()],
            };
            match v.view() {
                ValueView::Array(more, ..) if !is_push => items.extend(more.iter().cloned()),
                _ => items.push(v.clone()),
            }
            let resulting = Value::real_array(items);
            // The Array the key holds has the type already; what is pushed into
            // it is checked below.
            let extends_array = matches!(
                ex.view(),
                ValueView::Array(_, kind) if kind.is_real_array()
            );
            if !extends_array && !interp.declared_type_accepts(vc, &resulting)? {
                return Err(interp.type_check_element_failure(shown, vc, &resulting));
            }
            pushed.insert(stored_key, resulting);
        }
    }
    if let Some(vc) = &value_constraint
        && interp.types.coercion_of(vc).is_some()
    {
        for (_, v) in &mut kv_pairs {
            *v = interp.coerced_element(vc, v.clone())?;
        }
    }
    for (i, (_, value)) in kv_pairs.iter().enumerate() {
        check_stacked_onto(interp, existing[i].as_ref(), value, is_push)?;
    }
    let hash_present = place
        .slot(interp)
        .is_some_and(|slot| matches!(slot.view(), ValueView::Hash(_)));
    if hash_present {
        return Ok(place
            .slot(interp)
            .expect("the hash resolved above")
            .with_hash_mut(|arc_hash| {
                // Container identity (§3): push through a shared node.
                let hash = crate::value::gc_data_mut(arc_hash);
                for (k, v) in kv_pairs {
                    let wk = if is_object_hash {
                        crate::runtime::utils::value_which_key(&k)
                    } else {
                        k.to_string_value()
                    };
                    if is_object_hash {
                        hash.original_keys
                            .get_or_insert_with(ValueMap::default)
                            .insert(wk.clone(), k);
                    }
                    Interpreter::hash_push_insert_typed(
                        hash,
                        wk,
                        v,
                        is_push,
                        value_constraint.as_deref(),
                    );
                }
                Value::hash_with_data(arc_hash.clone())
            })
            .expect("the slot is a hash"));
    }
    // No existing hash under the name: build a fresh typed hash from the
    // pushed pairs (preserving the constraints).
    let mut map = ValueMap::default();
    let mut orig = ValueMap::default();
    for (k, v) in kv_pairs {
        let wk = if is_object_hash {
            crate::runtime::utils::value_which_key(&k)
        } else {
            k.to_string_value()
        };
        if is_object_hash {
            orig.insert(wk.clone(), k);
        }
        Interpreter::hash_push_insert_typed(&mut map, wk, v, is_push, value_constraint.as_deref());
    }
    let mut hd = crate::value::HashData::new(map);
    if is_object_hash {
        hd.original_keys = Some(orig);
        hd.key_type = key_constraint;
    }
    hd.value_type = value_constraint;
    let result = Value::hash_with_data(crate::gc::Gc::new(hd));
    place.assign(interp, result.clone());
    Ok(result)
}
