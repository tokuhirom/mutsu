//! Hyper operators over Set/Bag/Mix operands.
//!
//! Rakudo hypers a QuantHash as the Associative it is: over its keys, with
//! the dwim arrows picking the key set exactly as for a Hash, and the result
//! rebuilt as the type of the operand that donates the structure. mutsu
//! used to walk a QuantHash as a list of Pairs and nest the per-pair results
//! (`set(1,2) «∪» set(3)` answered `(1 => 3 => Set.new(True), ...)`, #9482).
//! Here a QuantHash operand is projected to its `.Hash` -- the one coercion
//! `builtins::map_hash_coerce::to_hash` implements -- the Hash hyper runs, and
//! the result is folded back into the donor's QuantHash type.

use super::vm_string_regex_ops::QuantKind;
use super::*;
use crate::value::ValueMap;

impl Interpreter {
    /// Hyper `op` over a pair of operands one of which is a QuantHash; `None`
    /// when neither is, so the caller carries on with its own cases.
    // Cost: O(e_l + e_r) operator applications, e = keys of each operand.
    pub(super) fn hyper_quanthash_pair(
        &mut self,
        op: crate::compiled_operator::InfixRef<'_>,
        left: &Value,
        right: &Value,
        dwim_left: bool,
        dwim_right: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        if quanthash_kind(left).is_none() && quanthash_kind(right).is_none() {
            return Ok(None);
        }
        let result_kind = hyper_quanthash_result(left, right);
        // A key a QuantHash lacks reads as its absent weight -- `False` for a
        // Set, 0 for a Bag/Mix -- the way rakudo's hyper reads it through
        // AT-KEY: `mix(<a b>) »*« mix(<a>)` is `("a"=>1).Mix`, not
        // `("a"=>1,"b"=>1).Mix`. A plain Hash side reads its own AT-KEY
        // default (`Any`), so `bag(<a b>) »*« {a=>2}` is `("a"=>2).Bag`.
        let absent = |v: &Value| match (quanthash_kind(v), v.view()) {
            (Some((QuantKind::Set, _)), _) => Value::FALSE,
            (Some(_), _) => Value::int(0),
            (None, ValueView::Hash(map)) => crate::vm::vm_hyper_ops::hash_absent_value(&map),
            (None, _) => Value::package(crate::sym!("Any")),
        };
        let missing = [absent(left), absent(right)];
        let left = quanthash_to_hash(left)?;
        let right = quanthash_to_hash(right)?;
        let result = match (left.view(), right.view()) {
            (ValueView::Hash(la), ValueView::Hash(ra)) => self.hyper_hash_pair(
                op,
                &la,
                &ra,
                dwim_left,
                dwim_right,
                [&missing[0], &missing[1]],
            )?,
            // A QuantHash against a scalar broadcasts the scalar over its keys.
            _ => self.hyper_op_pair(op, &left, &right, dwim_left, dwim_right)?,
        };
        Ok(Some(match result_kind {
            Some((kind, mutable)) => hash_to_quanthash(result, kind, mutable),
            None => result,
        }))
    }

    /// `++«$b`, `--«$b`, `-«$b`: a prefix operator over the weights of a
    /// QuantHash, `None` for any other operand. The steps change the operand;
    /// the others answer a new QuantHash of its type.
    // Cost: O(e) operator applications, e = elements of the operand.
    pub(crate) fn hyper_prefix_quanthash(
        &mut self,
        op: &str,
        routine: &str,
        operand: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let operand = operand.deref_container();
        let operand = operand.descalarize();
        let Some((kind, mutable)) = quanthash_kind(operand) else {
            return Ok(None);
        };
        if matches!(op, "++" | "--") {
            step_quanthash_weights(operand, routine)?;
            return Ok(Some(quanthash_copy(operand)));
        }
        let hash = quanthash_to_hash(operand)?;
        let ValueView::Hash(map) = hash.view() else {
            return Ok(None);
        };
        let mut results = ValueMap::default();
        for (key, weight) in map.iter() {
            results.insert(
                key.clone(),
                self.call_function(routine, vec![weight.clone()])?,
            );
        }
        let mut result = Value::hash(results);
        if let Some(originals) = map.original_keys.clone() {
            result = crate::runtime::utils::set_hash_original_keys(result, originals);
        }
        Ok(Some(hash_to_quanthash(result, kind, mutable)))
    }
}

/// A QuantHash with the elements of `v` and an identity of its own.
// Cost: O(e), e = elements.
pub(crate) fn quanthash_copy(v: &Value) -> Value {
    match v.view() {
        ValueView::Set(set, true) => Value::set_hash_typed(
            set.elements.clone(),
            set.original_keys.clone().unwrap_or_default(),
        ),
        ValueView::Bag(bag, true) => Value::bag_hash_typed_big(
            bag.counts.clone(),
            bag.original_keys.clone().unwrap_or_default(),
        ),
        ValueView::Mix(mix, true) => Value::mix_hash_with_original_keys(
            mix.iter().map(|(k, w)| (k.clone(), w.clone())).collect(),
            mix.original_keys.clone().unwrap_or_default(),
        ),
        _ => v.clone(),
    }
}

/// Step every weight of a mutable QuantHash where it is stored, as the
/// routine `op` (`postfix:<++>`, `prefix:<-->`, ...) says: a count that
/// reaches 0 drops its element. An immutable one has no weight to step.
// Cost: O(e), e = elements.
pub(crate) fn step_quanthash_weights(target: &Value, op: &str) -> Result<(), RuntimeError> {
    let up = op.contains("++");
    let weights: Vec<(String, Value)> = match target.view() {
        // A step up leaves an element an element.
        ValueView::Set(set, true) => {
            let present = Value::truth(up);
            set.elements
                .iter()
                .map(|k| (k.clone(), present.clone()))
                .collect()
        }
        ValueView::Bag(bag, true) => {
            let delta = num_bigint::BigInt::from(if up { 1 } else { -1 });
            bag.counts
                .iter()
                .map(|(k, c)| (k.clone(), Value::from_bigint(c + &delta)))
                .collect()
        }
        ValueView::Mix(mix, true) => {
            let delta = crate::value::MixWeight::Int(if up { 1 } else { -1 });
            mix.iter()
                .map(|(k, w)| {
                    let stepped = crate::builtins::mix_weight::add(w.clone(), delta.clone());
                    (
                        k.clone(),
                        crate::vm::vm_var_delete_ops::mix_weight_as_value(stepped),
                    )
                })
                .collect()
        }
        _ => {
            // Rakudo names the weights it steps `Int:D` for every kind.
            return Err(
                crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(
                    op,
                    Some(&Value::int(1)),
                ),
            );
        }
    };
    for (key, weight) in weights {
        crate::vm::vm_loop_writeback_quant::store_quanthash_weight(target, key, None, &weight)?;
    }
    Ok(())
}

/// The QuantHash kind and mutability a hyper result is rebuilt as, when a
/// Set/Bag/Mix operand takes part: the left operand's when it is
/// Associative, else the right one's. So `bag(...) »+« %h` is a Bag,
/// `%h »+« bag(...)` a Hash and `1 «+« bag(...)` a Bag, as in rakudo.
// Cost: O(1).
pub(super) fn hyper_quanthash_result(left: &Value, right: &Value) -> Option<(QuantKind, bool)> {
    match left.view() {
        ValueView::Hash(..) => None,
        _ => quanthash_kind(left).or_else(|| quanthash_kind(right)),
    }
}

/// The QuantHash kind and mutability of a value, if it is a Set/Bag/Mix.
// Cost: O(1).
pub(super) fn quanthash_kind(v: &Value) -> Option<(QuantKind, bool)> {
    match v.view() {
        ValueView::Set(_, m) => Some((QuantKind::Set, m)),
        ValueView::Bag(_, m) => Some((QuantKind::Bag, m)),
        ValueView::Mix(_, m) => Some((QuantKind::Mix, m)),
        _ => None,
    }
}

/// A QuantHash operand as the `element => weight` Hash its `.Hash`
/// coercion gives (Set membership `True`, Bag/Mix weights); any other
/// operand is returned unchanged (a scalar still broadcasts).
// Cost: O(e), e = elements of a QuantHash operand; O(1) otherwise.
pub(super) fn quanthash_to_hash(v: &Value) -> Result<Value, RuntimeError> {
    if quanthash_kind(v).is_some() {
        Ok(crate::builtins::map_hash_coerce::quanthash_text_hash(v))
    } else {
        Ok(v.clone())
    }
}

/// Rebuild a QuantHash of the given kind/mutability from a hyper result
/// Hash, applying Rakudo's QuantHash coercion: a Set keeps the truthy
/// keys, a Bag the strictly-positive integer weights, a Mix the non-zero
/// weights. A key the Hash records as a typed element (`set(1)`'s `Int`
/// 1, kept in its `original_keys`) stays that element.
// Cost: O(k), k = keys of the result Hash.
pub(super) fn hash_to_quanthash(v: Value, kind: QuantKind, mutable: bool) -> Value {
    let ValueView::Hash(map) = v.view() else {
        return v;
    };
    let mut original_keys = ValueMap::default();
    // Each surviving key as its QuantHash store key (the element's
    // `.WHICH`), recording a non-Str element so it keeps its type.
    let mut store_key = |display: &str| -> String {
        let element = map
            .original_keys
            .as_ref()
            .and_then(|orig| orig.get(display))
            .cloned()
            .unwrap_or_else(|| Value::str(display.to_string()));
        let key = crate::runtime::utils::value_which_key(&element);
        if !matches!(element.view(), ValueView::Str(_)) {
            original_keys.insert(key.clone(), element);
        }
        key
    };
    match kind {
        QuantKind::Set => {
            let elems: std::collections::HashSet<String> = map
                .iter()
                .filter(|(_, val)| val.truthy())
                .map(|(k, _)| store_key(k))
                .collect();
            match (original_keys.is_empty(), mutable) {
                (true, false) => Value::set(elems),
                (true, true) => Value::set_hash(elems),
                (false, false) => Value::set_typed(elems, original_keys),
                (false, true) => Value::set_hash_typed(elems, original_keys),
            }
        }
        QuantKind::Bag => {
            let counts: std::collections::HashMap<String, i64> = map
                .iter()
                .filter_map(|(k, val)| {
                    let c = crate::runtime::utils::to_int(val);
                    (c > 0).then(|| (store_key(k), c))
                })
                .collect();
            match (original_keys.is_empty(), mutable) {
                (true, false) => Value::bag(counts),
                (true, true) => Value::bag_hash(counts),
                (false, false) => Value::bag_typed(counts, original_keys),
                (false, true) => Value::bag_hash_typed(counts, original_keys),
            }
        }
        QuantKind::Mix => {
            let weights: std::collections::HashMap<String, f64> = map
                .iter()
                .filter_map(|(k, val)| {
                    crate::runtime::utils::to_float_value(val).map(|w| (store_key(k), w))
                })
                .collect();
            match (original_keys.is_empty(), mutable) {
                (true, false) => Value::mix(weights),
                (true, true) => Value::mix_hash(weights),
                (false, false) => Value::mix_with_original_keys(weights, original_keys),
                (false, true) => Value::mix_hash_with_original_keys(weights, original_keys),
            }
        }
    }
}

/// A weight of the immutable QuantHash `v`, which names what an assignment
/// to its weights cannot modify. `None` for a mutable or an empty one.
// Cost: O(1).
pub(super) fn fixed_weight(v: &Value) -> Option<Value> {
    match v.view() {
        ValueView::Set(set, false) => set.elements.iter().next().map(|_| Value::TRUE),
        ValueView::Bag(bag, false) => bag.counts.values().next().cloned().map(Value::from_bigint),
        ValueView::Mix(mix, false) => mix.weights.values().next().map(|w| w.to_value()),
        _ => None,
    }
}

/// Give the mutable QuantHash `target` the weights of `result`, a QuantHash
/// too, where they are stored. An element `result` lacks came out as no weight.
// Cost: O(t + r), t and r = elements of each.
pub(super) fn store_all_weights(target: &Value, result: &Value) -> Result<(), RuntimeError> {
    let weights = keyed_weights(result);
    let mut gone = keyed_weights(target);
    gone.retain(|key, _| !weights.contains_key(key));
    let none = Value::int(0);
    for key in gone.into_keys() {
        crate::vm::vm_loop_writeback_quant::store_quanthash_weight(target, key, None, &none)?;
    }
    let elements = match result.view() {
        ValueView::Set(set, _) => set.original_keys.clone(),
        ValueView::Bag(bag, _) => bag.original_keys.clone(),
        ValueView::Mix(mix, _) => mix.original_keys.clone(),
        _ => None,
    };
    for (key, weight) in weights {
        let element = elements.as_ref().and_then(|elements| elements.get(&key));
        crate::vm::vm_loop_writeback_quant::store_quanthash_weight(target, key, element, &weight)?;
    }
    Ok(())
}

/// The weights of a QuantHash by the keys it stores them under.
// Cost: O(e), e = elements.
fn keyed_weights(v: &Value) -> std::collections::HashMap<String, Value> {
    match v.view() {
        ValueView::Set(set, _) => {
            let keys = set.elements.iter();
            keys.map(|k| (k.clone(), Value::TRUE)).collect()
        }
        ValueView::Bag(bag, _) => {
            let counts = bag.counts.iter();
            counts
                .map(|(k, n)| (k.clone(), Value::from_bigint(n.clone())))
                .collect()
        }
        ValueView::Mix(mix, _) => mix.iter().map(|(k, w)| (k.clone(), w.to_value())).collect(),
        _ => Default::default(),
    }
}
