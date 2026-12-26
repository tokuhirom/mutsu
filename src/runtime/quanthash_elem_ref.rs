//! The container a subscript of a mutable QuantHash hands out (#23213).
//!
//! A `BagHash`/`MixHash`/`SetHash` weight is no element cell: a zero weight
//! removes the key, and a missing key reads as `0` / `False`. Rakudo's
//! `AT-KEY` there answers a `Proxy` whose FETCH reads the weight and whose
//! STORE sets it, so `my $x := $bag<a>`, `for $bag<a b> { $_ = 5 }` and an
//! `is rw` argument all write the QuantHash. This is that Proxy: its two
//! routines are native, and it keeps the QuantHash and the key object as its
//! attributes. Both read the live node on every access.

use super::*;
use crate::symbol::Symbol;

/// The routine a weight reference FETCHes through.
const FETCH: &str = "__mutsu_quanthash_elemref_fetch";
/// The routine a weight reference STOREs through.
const STORE: &str = "__mutsu_quanthash_elemref_store";

/// Whether `v` is a `SetHash`, `BagHash` or `MixHash`.
// Cost: O(1).
pub(crate) fn is_mutable_quanthash(v: &Value) -> bool {
    matches!(
        v.view(),
        ValueView::Set(_, true) | ValueView::Bag(_, true) | ValueView::Mix(_, true)
    )
}

/// A reference to the weight of `key` in the mutable QuantHash `holder`.
// Cost: O(1).
pub(crate) fn quanthash_elem_ref(holder: Value, key: Value) -> Value {
    let proxy = crate::sym!("Proxy");
    let empty = crate::sym!("");
    let mut attrs = crate::value::AttrMap::new();
    attrs.insert(crate::sym!("target"), holder);
    attrs.insert(crate::sym!("key"), key);
    Value::proxy_parts(
        Value::routine_parts(empty, Symbol::intern(FETCH), false),
        Value::routine_parts(empty, Symbol::intern(STORE), false),
        Some((proxy, crate::value::proxy_subclass_attrs(proxy, attrs))),
        false,
    )
}

/// The QuantHash and the key a weight reference addresses.
// Cost: O(1).
fn parts(proxy: Option<&Value>) -> Result<(Value, Value), RuntimeError> {
    if let Some(ValueView::Proxy {
        subclass: Some((_, attrs)),
        ..
    }) = proxy.map(Value::view)
    {
        let attrs = attrs.as_map();
        if let (Some(target), Some(key)) = (attrs.get("target"), attrs.get("key")) {
            return Ok((target.clone(), key.clone()));
        }
    }
    Err(RuntimeError::new(
        "a QuantHash element reference was invoked without its element",
    ))
}

/// The QuantHash and the key `value` addresses when it is a weight reference.
// Cost: O(1).
pub(crate) fn referenced_element(value: &Value) -> Option<(Value, Value)> {
    let ValueView::Proxy { fetcher, .. } = value.view() else {
        return None;
    };
    let ValueView::Routine { name, .. } = fetcher.view() else {
        return None;
    };
    if name != crate::sym!("__mutsu_quanthash_elemref_fetch") {
        return None;
    }
    parts(Some(value)).ok()
}

/// The weight `value` reads when it is a weight reference.
// Cost: O(1) expected.
pub(crate) fn fetch_quanthash_elem_ref(value: &Value) -> Option<Value> {
    let (target, key) = referenced_element(value)?;
    Some(weight_of(&target, &key))
}

/// The weight of `key` in `target`: `0` or `False` for a missing one.
// Cost: O(1) expected.
pub(crate) fn weight_of(target: &Value, key: &Value) -> Value {
    let (key, _) = crate::runtime::utils::quanthash_elem_entry(key);
    match target.view() {
        ValueView::Set(set, _) => Value::truth(set.contains(&key)),
        ValueView::Bag(bag, _) => {
            Value::from_bigint(bag.counts.get(&key).cloned().unwrap_or_default())
        }
        ValueView::Mix(mix, _) => crate::value::mix_weight_to_value(
            mix.weights.get(&key).cloned().unwrap_or_default(),
        ),
        _ => Value::NIL,
    }
}

impl Interpreter {
    /// Dispatch one of the two routines a weight reference calls; `None` for
    /// any other name.
    // Cost: O(1) expected per access.
    pub(crate) fn try_quanthash_elem_ref_routine(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if name != FETCH && name != STORE {
            return None;
        }
        let (target, key) = match parts(args.first()) {
            Ok(parts) => parts,
            Err(error) => return Some(Err(error)),
        };
        if name == FETCH {
            return Some(Ok(weight_of(&target, &key)));
        }
        let value = args.get(1).cloned().unwrap_or(Value::NIL);
        Some(self.call_method_with_values(
            target,
            "ASSIGN-KEY",
            vec![key, value.deref_container()],
        ))
    }
}
