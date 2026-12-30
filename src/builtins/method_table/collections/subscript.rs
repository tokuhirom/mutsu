//! The associative subscript protocol of the collections (ADR-11276 §10,
//! slice 3C): `AT-KEY` and `EXISTS-KEY` on `Hash`, `Map`, the six quant
//! hashes, `Pair` and `Capture`, and the comparisons the `ACCEPTS` rows
//! (`accepts`) make for a built-in topic.
//!
//! The rows take any plain argument (a key may be any object), and the
//! cascade's own arms for the same calls delegate here for the receivers the
//! table does not answer (an argument it does not admit, an itemized hash).

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};
use num_bigint::BigInt;
use num_traits::Zero;

macro_rules! row {
    ($owner:literal, $name:literal, $handler:ident, checked) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: 1,
            handler: Handler::Interp($handler),
            flags: RowFlags::ANY_ARGS.or(RowFlags::OBJECT_ARGS),
            named: &[],
        }
    };
    ($owner:literal, $name:literal, $handler:ident) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: 1,
            handler: Handler::Narrow($handler),
            // A key may be any object, a user object included.
            flags: RowFlags::ANY_ARGS.or(RowFlags::OBJECT_ARGS),
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    row!("Hash", "AT-KEY", at_key_checked, checked),
    // A Map value is a Hash value and `Hash` declares `AT-KEY` itself, so no
    // shape reaches `Map`'s row: it is the table's statement of Rakudo's
    // declaration, found by owner only.
    MethodRow {
        owner: "Map",
        name: "AT-KEY",
        arity: 1,
        handler: Handler::Interp(at_key_checked),
        flags: RowFlags::ANY_ARGS
            .or(RowFlags::OBJECT_ARGS)
            .or(RowFlags::OWNER_ONLY),
        named: &[],
    },
    row!("Set", "AT-KEY", at_element, checked),
    row!("SetHash", "AT-KEY", at_element, checked),
    row!("Bag", "AT-KEY", at_element, checked),
    row!("BagHash", "AT-KEY", at_element, checked),
    row!("Mix", "AT-KEY", at_element, checked),
    row!("MixHash", "AT-KEY", at_element, checked),
    row!("Pair", "AT-KEY", at_key),
    row!("Capture", "AT-KEY", at_key),
    row!("Map", "EXISTS-KEY", exists_key_checked, checked),
    row!("Set", "EXISTS-KEY", exists_key),
    row!("SetHash", "EXISTS-KEY", exists_key),
    row!("Bag", "EXISTS-KEY", exists_key),
    row!("BagHash", "EXISTS-KEY", exists_key),
    row!("Mix", "EXISTS-KEY", exists_key),
    row!("MixHash", "EXISTS-KEY", exists_key),
    row!("Pair", "EXISTS-KEY", exists_key),
    row!("Capture", "EXISTS-KEY", exists_key),
];

/// Bind the key before the hash's lookup can vivify an element container.
// Cost: O(T + k) expected, T = key type check/coercion, k = key string length.
fn at_key_checked(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    // A `Hash` asks an undefined key for its text again to make the entry.
    let key = if target.is_immutable_map() {
        Ok(args[0].clone())
    } else {
        interp.hash_key_through_str(target, args[0].clone())
    };
    let key = match key.and_then(|key| interp.prepare_hash_key_arg(target, key)) {
        Ok(key) => key,
        Err(error) => return Some(Err(error)),
    };
    at_key(target, &[key])
}

/// `.AT-KEY` of a quant hash: its key is checked by, or coerced to, the
/// element type of a parameterized one.
// Cost: O(T + k) expected, T = element type check/coercion, k = the key's
// string length.
fn at_element(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    match interp.quanthash_keys(target, args.to_vec()) {
        Ok(keys) => at_key(target, &keys),
        Err(error) => Some(Err(error)),
    }
}

/// Bind the key before the hash's existence probe.
// Cost: O(T + k) expected, T = key type check/coercion, k = key string length.
fn exists_key_checked(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let key = match interp.prepare_hash_key_arg(target, args[0].clone()) {
        Ok(key) => key,
        Err(error) => return Some(Err(error)),
    };
    exists_key(target, &[key])
}

/// `.AT-KEY($key)`: the value stored under `key`, or the type's default
/// (`Nil` for a Hash, `0`/`False` for the quant hashes).
// Cost: O(1) expected; O(k) in the key's string form, k = chars.
pub(crate) fn at_key(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let arg = &args[0];
    match target.view() {
        ValueView::Hash(map) => {
            if let Some(slot) = hash_element_container(target, arg) {
                return Some(Ok(slot));
            }
            // An object hash stores `.WHICH` keys (fall back to the plain
            // string key for the ordinary Str-keyed hash).
            let v = if map.key_type.is_some() {
                let which = crate::runtime::utils::value_which_key(arg);
                map.get(&which).cloned()
            } else {
                None
            };
            let v = v.or_else(|| map.get(&arg.to_string_value()).cloned());
            Some(Ok(v.unwrap_or(Value::NIL)))
        }
        ValueView::Set(data, _) => {
            let (key, _) = crate::runtime::utils::quanthash_elem_entry(arg);
            Some(Ok(Value::truth(data.elements.contains(&key))))
        }
        ValueView::Bag(data, _) => {
            let (key, _) = crate::runtime::utils::quanthash_elem_entry(arg);
            let count = data.counts.get(&key).cloned().unwrap_or_else(BigInt::zero);
            Some(Ok(Value::from_bigint(count)))
        }
        ValueView::Mix(data, _) => {
            let (key, _) = crate::runtime::utils::quanthash_elem_entry(arg);
            let weight = data.weights.get(&key).cloned().unwrap_or_default();
            Some(Ok(crate::value::mix_weight_to_value(weight)))
        }
        // A `Pair` does `Associative` with a single entry.
        ValueView::Pair(key, value) => Some(Ok(if *key == arg.to_string_value() {
            value.clone()
        } else {
            Value::NIL
        })),
        ValueView::ValuePair(key, value) => {
            Some(Ok(if key.to_string_value() == arg.to_string_value() {
                (*value).clone()
            } else {
                Value::NIL
            }))
        }
        // A `Capture`'s named part.
        ValueView::Capture { named, .. } => Some(Ok(named
            .get(&arg.to_string_value())
            .cloned()
            .unwrap_or(Value::NIL))),
        _ => None,
    }
}

/// The element container `Hash.AT-KEY` answers: rakudo's `Hash.AT-KEY` is
/// `is raw`, so `my $c := %h.AT-KEY($k)` and a `callsame` from a user
/// `AT-KEY` stay assignable. The stored leaf is promoted to a shared cell in
/// place (`hash_slot_ref`); a missing key gets the lazy vivification token,
/// which creates the entry only on the first write and reads as the hash's
/// default until then. `None` when `target` is not a hash whose elements are
/// containers: a `Map` (its elements are values), a `PseudoStash`, a hash
/// bound to bare values.
// Cost: O(k) expected, k = the key's string length (one or two probes).
pub(crate) fn hash_element_container(target: &Value, arg: &Value) -> Option<Value> {
    let ValueView::Hash(map) = target.view() else {
        return None;
    };
    // A `PseudoStash` (`MY::`, `CALLER::`) is a lexical lookup, not a store:
    // its `AT-KEY` answers the symbol, or `Nil` for a missing one.
    if matches!(map.declared_type.as_deref(), Some("Map" | "PseudoStash")) || map.bare_values {
        return None;
    }
    let key = if map.key_type.is_some() {
        let which = crate::runtime::utils::value_which_key(arg);
        if map.contains_key(&which) {
            which
        } else {
            let plain = arg.to_string_value();
            if !map.contains_key(&plain) {
                // A missing key's deferred token carries only the `.WHICH`
                // string: record the key object now so the write through the
                // token stores under it, as a `:=` bind to `%oh{$k}` does
                // (`IndexAutovivifyLazy`). Rakudo::Slippy::Semilist's
                // `%oh{||@objects} = v` (#21875).
                target.hash_record_original_key(&which, arg);
                return target.hash_slot_ref(&which, true);
            }
            plain
        }
    } else {
        arg.to_string_value()
    };
    target.hash_slot_ref(&key, true)
}

/// `.EXISTS-KEY($key)`: whether `key` is stored.
// Cost: O(1) expected; O(k) in the key's string form, k = chars.
pub(crate) fn exists_key(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let arg = &args[0];
    match target.view() {
        ValueView::Hash(map) => {
            // An object hash stores `.WHICH` keys (fall back to the plain
            // string key for the ordinary Str-keyed hash).
            let found = (map.key_type.is_some()
                && map.contains_key(&crate::runtime::utils::value_which_key(arg)))
                || map.contains_key(&arg.to_string_value());
            Some(Ok(Value::truth(found)))
        }
        ValueView::Set(data, _) => {
            let (key, _) = crate::runtime::utils::quanthash_elem_entry(arg);
            Some(Ok(Value::truth(data.elements.contains(&key))))
        }
        ValueView::Bag(data, _) => {
            let (key, _) = crate::runtime::utils::quanthash_elem_entry(arg);
            Some(Ok(Value::truth(data.counts.contains_key(&key))))
        }
        ValueView::Mix(data, _) => {
            let (key, _) = crate::runtime::utils::quanthash_elem_entry(arg);
            Some(Ok(Value::truth(data.weights.contains_key(&key))))
        }
        ValueView::Pair(key, _) => Some(Ok(Value::truth(*key == arg.to_string_value()))),
        ValueView::ValuePair(key, _) => Some(Ok(Value::truth(
            key.to_string_value() == arg.to_string_value(),
        ))),
        ValueView::Capture { named, .. } => {
            Some(Ok(Value::truth(named.contains_key(&arg.to_string_value()))))
        }
        _ => None,
    }
}

/// `Set`/`Bag`/`Mix` `.ACCEPTS($other)`: equal contents (the same kind of
/// quant hash, the same elements and counts or weights).
// Cost: O(e), e = elements of the receiver.
pub(crate) fn accepts_quant(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let result = match (target.view(), args[0].view()) {
        (ValueView::Set(set1, _), ValueView::Set(set2, _)) => {
            set1.len() == set2.len() && set1.iter().all(|k| set2.contains(k))
        }
        (ValueView::Bag(bag1, _), ValueView::Bag(bag2, _)) => {
            bag1.len() == bag2.len() && bag1.iter().all(|(k, v)| bag2.get(k) == Some(v))
        }
        (ValueView::Mix(mix1, _), ValueView::Mix(mix2, _)) => {
            mix1.len() == mix2.len()
                && mix1.iter().all(|(k, v)| {
                    mix2.get(k)
                        .cloned()
                        .is_some_and(|v2| (v.to_f64() - v2.to_f64()).abs() < f64::EPSILON)
                })
        }
        (ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..), _) => false,
        _ => return None,
    };
    Some(Ok(Value::truth(result)))
}

/// `Range.ACCEPTS($other)`: containment of a value, or the subset check of a
/// range.
// Cost: O(1) for numeric ends; O(n) for a string range or a range subset
// check, n = chars of the endpoints.
pub(crate) fn accepts_range(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !target.is_range() {
        return None;
    }
    let arg = args[0].descalarize();
    let result = if arg.is_range() {
        // Range ~~ Range: subset check -- delegate to pure_smart_match
        crate::vm::vm_smart_match::pure_smart_match(arg, target).unwrap_or(false)
    } else {
        // Value ~~ Range: containment check
        Interpreter::value_in_range(arg, target)
    };
    Some(Ok(Value::truth(result)))
}
