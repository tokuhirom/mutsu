//! The quant hashes' rows (ADR-11276 §10, slice 3C): `Set`, `SetHash`, `Bag`,
//! `BagHash`, `Mix` and `MixHash`.
//!
//! Each owner has its own row for a method Rakudo declares on it; the six
//! share one handler per method, which decides by the receiver's kind
//! (`ValueView::Set`/`Bag`/`Mix`, the mutable and immutable forms alike).

use super::{Handler, MethodRow, RowFlags};
use crate::runtime::utils::quanthash_typed_pair;
use crate::value::{MixWeight, RuntimeError, Value, ValueView, mix_weight_to_value};

/// One row of a pure, no-argument method.
macro_rules! row {
    ($owner:literal, $name:literal, $handler:ident) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: 0,
            handler: Handler::Narrow($handler),
            flags: RowFlags::NONE,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    // The key/value views, declared on every quant hash.
    row!("Set", "keys", keys),
    row!("SetHash", "keys", keys),
    row!("Bag", "keys", keys),
    row!("BagHash", "keys", keys),
    row!("Mix", "keys", keys),
    row!("MixHash", "keys", keys),
    row!("Set", "values", values),
    row!("SetHash", "values", values),
    row!("Bag", "values", values),
    row!("BagHash", "values", values),
    row!("Mix", "values", values),
    row!("MixHash", "values", values),
    row!("Set", "kv", kv),
    row!("SetHash", "kv", kv),
    row!("Bag", "kv", kv),
    row!("BagHash", "kv", kv),
    row!("Mix", "kv", kv),
    row!("MixHash", "kv", kv),
    row!("Set", "pairs", pairs),
    row!("SetHash", "pairs", pairs),
    row!("Bag", "pairs", pairs),
    row!("BagHash", "pairs", pairs),
    row!("Mix", "pairs", pairs),
    row!("MixHash", "pairs", pairs),
    row!("Set", "antipairs", antipairs),
    row!("SetHash", "antipairs", antipairs),
    row!("Bag", "antipairs", antipairs),
    row!("BagHash", "antipairs", antipairs),
    row!("Mix", "antipairs", antipairs),
    row!("MixHash", "antipairs", antipairs),
    // `Baggy`'s own.
    row!("Bag", "kxxv", kxxv),
    row!("BagHash", "kxxv", kxxv),
    row!("Mix", "kxxv", kxxv),
    row!("MixHash", "kxxv", kxxv),
    row!("Bag", "invert", invert),
    row!("BagHash", "invert", invert),
    row!("Mix", "invert", invert),
    row!("MixHash", "invert", invert),
    // Sizes and the default.
    row!("Set", "total", total),
    row!("SetHash", "total", total),
    row!("Bag", "total", total),
    row!("BagHash", "total", total),
    row!("Mix", "total", total),
    row!("MixHash", "total", total),
    // `QuantHash`'s numeric coercions, composed into each: the total, as
    // the type each coercion names.
    row!("Set", "Numeric", total),
    row!("SetHash", "Numeric", total),
    row!("Bag", "Numeric", total),
    row!("BagHash", "Numeric", total),
    row!("Mix", "Numeric", total),
    row!("MixHash", "Numeric", total),
    row!("Set", "Real", total),
    row!("SetHash", "Real", total),
    row!("Bag", "Real", total),
    row!("BagHash", "Real", total),
    row!("Mix", "Real", total),
    row!("MixHash", "Real", total),
    row!("Set", "Int", total_int),
    row!("SetHash", "Int", total_int),
    row!("Bag", "Int", total_int),
    row!("BagHash", "Int", total_int),
    row!("Mix", "Int", total_int),
    row!("MixHash", "Int", total_int),
    row!("Set", "Num", total_num),
    row!("SetHash", "Num", total_num),
    row!("Bag", "Num", total_num),
    row!("BagHash", "Num", total_num),
    row!("Mix", "Num", total_num),
    row!("MixHash", "Num", total_num),
    row!("Set", "elems", elems),
    row!("SetHash", "elems", elems),
    row!("Bag", "elems", elems),
    row!("BagHash", "elems", elems),
    row!("Mix", "elems", elems),
    row!("MixHash", "elems", elems),
    row!("Set", "default", default),
    row!("SetHash", "default", default),
    row!("Bag", "default", default),
    row!("BagHash", "default", default),
    row!("Mix", "default", default),
    row!("MixHash", "default", default),
    row!("Set", "list", list),
    row!("SetHash", "list", list),
    row!("Bag", "list", list),
    row!("BagHash", "list", list),
    row!("Mix", "list", list),
    row!("MixHash", "list", list),
    row!("Set", "hash", hash),
    row!("SetHash", "hash", hash),
    row!("Bag", "hash", hash),
    row!("BagHash", "hash", hash),
    row!("Mix", "hash", hash),
    row!("MixHash", "hash", hash),
];

/// `.keys`: the elements, as the objects they were stored as.
// Cost: O(e), e = elements.
pub(crate) fn keys(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    Some(Ok(Value::seq(match target.view() {
        ValueView::Set(s, _) => s.iter().map(|k| s.typed_key(k)).collect(),
        ValueView::Bag(b, _) => b.keys().map(|k| b.typed_key(k)).collect(),
        ValueView::Mix(m, _) => m.keys().map(|k| m.typed_key(k)).collect(),
        _ => return None,
    })))
}

/// `.values`: `True` per element of a `Set`, the counts of a `Bag`, the
/// weights of a `Mix`.
// Cost: O(e), e = elements.
pub(crate) fn values(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    Some(Ok(Value::seq(match target.view() {
        ValueView::Set(s, _) => s.iter().map(|_| Value::TRUE).collect(),
        ValueView::Bag(b, _) => b.values().map(|v| Value::from_bigint(v.clone())).collect(),
        ValueView::Mix(m, _) => m.values().map(|v| mix_weight_to_value(v.clone())).collect(),
        _ => return None,
    })))
}

/// `.kv`: each element followed by its count (or weight, or `True`).
// Cost: O(e), e = elements.
pub(crate) fn kv(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let mut kv = Vec::new();
    match target.view() {
        ValueView::Set(s, _) => {
            for k in s.iter() {
                kv.push(s.typed_key(k));
                kv.push(Value::TRUE);
            }
        }
        ValueView::Bag(b, _) => {
            for (k, v) in b.iter() {
                kv.push(b.typed_key(k));
                kv.push(Value::from_bigint(v.clone()));
            }
        }
        ValueView::Mix(m, _) => {
            for (k, v) in m.iter() {
                kv.push(m.typed_key(k));
                kv.push(mix_weight_to_value(v.clone()));
            }
        }
        _ => return None,
    }
    Some(Ok(Value::seq(kv)))
}

/// `.pairs`: `element => count` (the pair keeps the element's object key).
// Cost: O(e), e = elements.
pub(crate) fn pairs(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    Some(Ok(Value::seq(match target.view() {
        // The value of a `SetHash` pair is a container.
        ValueView::Set(s, mutable) => {
            let present = crate::value::quanthash_keys::set_pair_value(mutable);
            s.iter()
                .map(|k| quanthash_typed_pair(s.typed_key(k), present.clone()))
                .collect()
        }
        ValueView::Bag(b, _) => b
            .iter()
            .map(|(k, v)| quanthash_typed_pair(b.typed_key(k), Value::from_bigint(v.clone())))
            .collect(),
        ValueView::Mix(m, _) => m
            .iter()
            .map(|(k, v)| quanthash_typed_pair(m.typed_key(k), mix_weight_to_value(v.clone())))
            .collect(),
        _ => return None,
    })))
}

/// `.antipairs`: `count => element`.
// Cost: O(e), e = elements.
pub(crate) fn antipairs(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    Some(Ok(Value::seq(match target.view() {
        ValueView::Bag(b, _) => b
            .iter()
            .map(|(k, v)| Value::value_pair(Value::from_bigint(v.clone()), b.typed_key(k)))
            .collect(),
        ValueView::Set(s, _) => s
            .iter()
            .map(|k| Value::value_pair(Value::TRUE, s.typed_key(k)))
            .collect(),
        ValueView::Mix(m, _) => m
            .iter()
            .map(|(k, v)| Value::value_pair(mix_weight_to_value(v.clone()), m.typed_key(k)))
            .collect(),
        _ => return None,
    })))
}

/// `Baggy.kxxv`: each element repeated as often as its count (a `Mix` weight
/// is floored, a negative one repeats nothing).
// Cost: O(n), n = elements produced, counting repeats.
pub(crate) fn kxxv(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let mut result = Vec::new();
    match target.view() {
        ValueView::Bag(items, _) => {
            for (k, count) in items.iter() {
                for _ in 0..crate::runtime::utils::bigint_to_i64_sat(count) {
                    result.push(items.typed_key(k));
                }
            }
        }
        ValueView::Mix(_, mutable) => {
            let owner = if mutable { "MixHash" } else { "Mix" };
            return Some(Err(RuntimeError::new(format!(
                ".kxxv is not supported on a {owner}"
            ))));
        }
        _ => return None,
    }
    // A `Seq`, as the other `Baggy` listings (`kv`, `pairs`, `keys`) are.
    Some(Ok(Value::seq(result)))
}

/// `Baggy.invert`: the one `invert` every `Map`-like shares.
// Cost: O(e), e = elements.
pub(crate) fn invert(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    super::list::invert(target, args)
}

/// `.total`, and `Baggy.Numeric`: the sum of the counts or weights; a `Set`
/// totals its element count.
// Cost: O(e), e = elements (one pass over the weights).
pub(crate) fn total(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    Some(Ok(match target.view() {
        ValueView::Set(s, _) => Value::int(s.len() as i64),
        ValueView::Bag(b, _) => Value::from_bigint(b.values().sum::<num_bigint::BigInt>()),
        ValueView::Mix(m, _) => {
            // Sort values before summing to ensure deterministic results
            // regardless of HashMap iteration order: a weight that only
            // decodes to `Num` still sums non-associatively (e.g.
            // 1.1+1.1+3.3+3.3 vs 1.1+3.3+1.1+3.3).
            let mut vals: Vec<MixWeight> = m.values().cloned().collect();
            vals.sort_by(|a, b| a.to_f64().total_cmp(&b.to_f64()));
            // Sum under the numeric tower and decode the total the same way
            // every other weight read-out does, so `.total` is `Int` for a
            // whole total and an exact `Rat` for a decimal one. The old
            // `f64_to_rat` reconstruction snapped anything within 1e-10 of a
            // whole number, turning `(a => 1.00000000001).Mix.total` into 1.
            crate::builtins::mix_weight::sum(vals).to_value()
        }
        _ => return None,
    }))
}

/// `QuantHash.Int`: the total, truncated (`(a => 1.5).Mix.Int` is `1`).
// Cost: O(e), e = elements (the total).
pub(crate) fn total_int(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let total = total(target, args)?.ok()?;
    crate::builtins::method_table::scalars::coerce::int_of(&total).map(Ok)
}

/// `QuantHash.Num`: the total as a `Num`.
// Cost: O(e), e = elements (the total).
pub(crate) fn total_num(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let total = total(target, args)?.ok()?;
    Some(Ok(Value::num(total.to_f64())))
}

/// `.elems`: the number of distinct elements.
// Cost: O(1).
pub(crate) fn elems(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    Some(Ok(Value::int(match target.view() {
        ValueView::Set(s, _) => s.len(),
        ValueView::Bag(b, _) => b.len(),
        ValueView::Mix(m, _) => m.len(),
        _ => return None,
    } as i64)))
}

/// `.default`: what a missing element is: `False` for a `Set`, `0` for the
/// others.
// Cost: O(1).
pub(crate) fn default(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    Some(Ok(match target.view() {
        ValueView::Set(..) => Value::FALSE,
        ValueView::Bag(..) | ValueView::Mix(..) => Value::int(0),
        _ => return None,
    }))
}

/// `.hash`: the object hash of the elements, typed by their weights.
// Cost: O(e), e = elements.
pub(crate) fn hash(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    match target.view() {
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => Some(Ok(
            crate::builtins::map_hash_coerce::quanthash_object_hash(target, true),
        )),
        _ => None,
    }
}

/// `.list` and `.List`: the pairs, as `value_to_list` reads them.
// Cost: O(e), e = elements.
pub(crate) fn list(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    match target.view() {
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => Some(Ok(Value::array(
            crate::runtime::utils::value_to_list(target),
        ))),
        _ => None,
    }
}
