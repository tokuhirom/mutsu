//! How a set operator reads one operand: the three QuantHash coercions
//! (`.Set` / `.Bag` / `.Mix` of an operand) shared by every set operator and
//! every form of it (#9451).
//!
//! Each operator promotes both operands to the higher of their levels (Set <
//! Bag < Mix) and folds them there, so an operand is only ever read as a key
//! set ([`coerce_to_set`]), a count map ([`operand_bag_counts`]) or a weight
//! map ([`operand_mix_weights`]). There used to be a private copy of those
//! reads per operator and per form, and they disagreed: `(a => 2, "b", "b")`
//! weighed `a` as 2 under `(+)` but was taken as one opaque Pair element under
//! `(-)`, and the `[∪]` form counted `b` once where `∪` counted it twice.
use super::*;
use crate::builtins::quanthash_coerce::{mix_pair_weight_value, pair_weight};
use crate::value::{MixWeight, ValueMap};

/// A set operator's promotion level.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum SetLevel {
    Set,
    Bag,
    Mix,
}

/// The value a set operator folds for `val`: its `Scalar` container and any
/// role mixin stripped (see [`quanthash_operand`]), and a Baggy subclass
/// instance (`class Foo is Bag`) replaced by the QuantHash it carries in
/// `__baggy_data__`.
pub(crate) fn set_operand(val: &Value) -> Value {
    // The rows of `Z` and `X` hold the containers of their items.
    let held = val.deref_container();
    let val = quanthash_operand(&held);
    // A multi-dimensional shaped array contributes its leaves (#14308).
    if let Some(leaves) = crate::value::shaped_array::shaped_array_leaves_list(val) {
        return leaves;
    }
    if let ValueView::Instance { attributes, .. } = val.view()
        && let Some(inner) = attributes.as_map().get(crate::symbol::wk::baggy_data())
    {
        return quanthash_operand(inner).clone();
    }
    // A `Blob` or a `Uni` is the list of its numbers.
    if let Some(numbers) = crate::builtins::map_hash_coerce::number_string_items(val) {
        return Value::array(numbers);
    }
    // An object of a list class is the list it holds.
    if let Some(list) = val.list_subclass_storage() {
        return list;
    }
    val.clone()
}

/// The level an operand promotes a set operator to. A QuantHash type object
/// is an ordinary element here (`(Bag) ∪ (Bag)` is `Set(Bag)`); only `(+)`
/// promotes on one -- see `SetOp::operand_level`.
pub(crate) fn set_level(val: &Value) -> SetLevel {
    match set_operand(val).view() {
        ValueView::Mix(_, _) => SetLevel::Mix,
        ValueView::Bag(_, _) => SetLevel::Bag,
        _ => SetLevel::Set,
    }
}

/// The level a QuantHash type object names (`Mix`/`MixHash` -> Mix,
/// `Bag`/`BagHash` -> Bag), if `val` is one.
pub(crate) fn type_object_set_level(val: &Value) -> Option<SetLevel> {
    match set_operand(val).view() {
        ValueView::Package(sym) => match sym.as_str() {
            "Mix" | "MixHash" => Some(SetLevel::Mix),
            "Bag" | "BagHash" => Some(SetLevel::Bag),
            _ => None,
        },
        _ => None,
    }
}

/// Whether coercing `val` would have to reify an infinite list. `-Inf..0` is
/// lazy too: Rakudo would iterate it forever.
pub(crate) fn is_lazy_set_operand(val: &Value) -> bool {
    fn infinite(v: &Value) -> bool {
        match v.view() {
            ValueView::HyperWhatever | ValueView::Whatever => true,
            ValueView::Num(n) => n.is_infinite(),
            ValueView::Rat(_, d) | ValueView::FatRat(_, d) => d == 0,
            ValueView::Mixin(inner, _) => infinite(inner),
            _ => false,
        }
    }
    match set_operand(val).view() {
        ValueView::LazyList(_) => true,
        ValueView::Array(_, kind) => kind.is_lazy(),
        ValueView::Range(_, end)
        | ValueView::RangeExcl(_, end)
        | ValueView::RangeExclStart(_, end)
        | ValueView::RangeExclBoth(_, end) => end == i64::MAX,
        ValueView::GenericRange { start, end, .. } => infinite(start) || infinite(end),
        _ => false,
    }
}

/// Add one list element's weight to a count map: a Pair weighs its value,
/// anything else counts once.
fn bag_add_item(
    result: &mut HashMap<String, BigInt>,
    originals: &mut ValueMap,
    item: &Value,
) -> Result<(), RuntimeError> {
    let item = held_pair(item);
    match item.view() {
        ValueView::Pair(k, v) => {
            *result.entry(str_elem_key(k)).or_default() += pair_weight(v)?;
        }
        ValueView::ValuePair(k, v) => {
            let (key, elem) = quanthash_elem_entry(k);
            record_quanthash_original(originals, &key, &elem);
            *result.entry(key).or_default() += pair_weight(v)?;
        }
        _ => {
            let (key, elem) = quanthash_elem_entry(&item);
            record_quanthash_original(originals, &key, &elem);
            *result.entry(key).or_default() += 1;
        }
    }
    Ok(())
}

/// An operand read as a Bag: element -> count, positive counts only.
/// Counts are arbitrary-precision (`BagData.counts` is a `BigInt` map). A
/// weight that stands for no number is refused, as `.Bag` refuses it.
// Cost: O(n), n = elements of `val`.
pub(crate) fn operand_bag_counts(
    val: &Value,
    originals: &mut ValueMap,
) -> Result<HashMap<String, BigInt>, RuntimeError> {
    let val = &set_operand(val);
    let mut result: HashMap<String, BigInt> = match val.view() {
        ValueView::Bag(b, _) => {
            extend_quanthash_originals(originals, &b.original_keys);
            resolve_bag_tab_keys(&b)
        }
        ValueView::Set(s, _) => {
            extend_quanthash_originals(originals, &s.original_keys);
            s.iter().map(|k| (k.clone(), BigInt::from(1))).collect()
        }
        ValueView::Mix(m, _) => {
            extend_quanthash_originals(originals, &m.original_keys);
            m.iter()
                .map(|(k, v)| (k.clone(), BigInt::from(v.to_f64() as i64)))
                .collect()
        }
        ValueView::Hash(map) => {
            let mut result = HashMap::new();
            for (k, v) in map.iter() {
                let key = hash_elem_key(&map, k, originals);
                *result.entry(key).or_default() += pair_weight(v)?;
            }
            result
        }
        _ if val.as_list_items().is_some() || val.is_range() => {
            let mut result = HashMap::new();
            for item in quanthash_operand_list(val) {
                bag_add_item(&mut result, originals, &item)?;
            }
            result
        }
        _ => {
            let mut result = HashMap::new();
            bag_add_item(&mut result, originals, val)?;
            result
        }
    };
    result.retain(|_, v| v.is_positive());
    Ok(result)
}

/// The Mix weight of a Pair value or a Hash value, as `.Mix` reads it.
// Cost: O(1); O(n) for a text of n chars.
fn mix_weight_of(v: &Value) -> Result<MixWeight, RuntimeError> {
    let weight = mix_pair_weight_value(v)?;
    Ok(MixWeight::from_value(&weight).unwrap_or_else(|| MixWeight::Num(weight.to_f64())))
}

/// Add one list element's weight to a weight map: a Pair weighs its value,
/// anything else counts once.
fn mix_add_item(
    result: &mut HashMap<String, MixWeight>,
    originals: &mut ValueMap,
    item: &Value,
) -> Result<(), RuntimeError> {
    let item = held_pair(item);
    let (key, weight) = match item.view() {
        ValueView::Pair(k, v) => (str_elem_key(k), mix_weight_of(v)?),
        ValueView::ValuePair(k, v) => {
            let (key, elem) = quanthash_elem_entry(k);
            record_quanthash_original(originals, &key, &elem);
            (key, mix_weight_of(v)?)
        }
        _ => {
            let (key, elem) = quanthash_elem_entry(&item);
            record_quanthash_original(originals, &key, &elem);
            (key, MixWeight::Int(1))
        }
    };
    let e = result.entry(key).or_insert(MixWeight::Int(0));
    *e = crate::builtins::mix_weight::add(e.clone(), weight);
    Ok(())
}

/// An operand read as a Mix: element -> weight, non-zero weights only.
// Cost: O(n), n = elements of `val`.
pub(crate) fn operand_mix_weights(
    val: &Value,
    originals: &mut ValueMap,
) -> Result<HashMap<String, MixWeight>, RuntimeError> {
    let val = &set_operand(val);
    let mut result: HashMap<String, MixWeight> = match val.view() {
        ValueView::Mix(m, _) => {
            extend_quanthash_originals(originals, &m.original_keys);
            m.weights.clone()
        }
        ValueView::Bag(b, _) => {
            extend_quanthash_originals(originals, &b.original_keys);
            resolve_bag_tab_keys(&b)
                .iter()
                .map(|(k, v)| (k.clone(), MixWeight::from_bigint(v)))
                .collect()
        }
        ValueView::Set(s, _) => {
            extend_quanthash_originals(originals, &s.original_keys);
            s.iter().map(|k| (k.clone(), MixWeight::Int(1))).collect()
        }
        ValueView::Hash(map) => {
            let mut result = HashMap::new();
            for (k, v) in map.iter() {
                let key = hash_elem_key(&map, k, originals);
                let e = result.entry(key).or_insert(MixWeight::Int(0));
                *e = crate::builtins::mix_weight::add(e.clone(), mix_weight_of(v)?);
            }
            result
        }
        _ if val.as_list_items().is_some() || val.is_range() => {
            let mut result = HashMap::new();
            for item in quanthash_operand_list(val) {
                mix_add_item(&mut result, originals, &item)?;
            }
            result
        }
        _ => {
            let mut result = HashMap::new();
            mix_add_item(&mut result, originals, val)?;
            result
        }
    };
    result.retain(|_, v| *v != 0.0);
    Ok(result)
}
