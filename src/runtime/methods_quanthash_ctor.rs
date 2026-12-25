//! Native construction of the QuantHash family (`Set`/`SetHash`/`Bag`/`BagHash`/
//! `Mix`/`MixHash`) `.new`.
//!
//! These constructors are pure value assembly — element counting plus optional
//! parameterized-element type checking and container-type metadata tagging — with
//! no env / registry / user-code dependency. The VM's `.new` dispatch
//! (`vm_call_method_compiled.rs`) calls [`Interpreter::try_native_quanthash_construct`]
//! as a focused native fast path, and the interpreter's generic `dispatch_new`
//! delegates to the same single impl, so the two stay byte-identical (the
//! "1 operation = 1 implementation" rule). §D state-ownership.

use std::collections::{HashMap, HashSet};

use crate::runtime::utils::{
    quanthash_elem_entry, quanthash_insert_set, record_quanthash_original,
};
use crate::runtime::{ContainerTypeInfo, Interpreter};
use crate::symbol::Symbol;
use crate::value::ValueMap;
use crate::value::{RuntimeError, Value, ValueView};

impl Interpreter {


    /// Apply a parameterized QuantHash's element type to its flattened element
    /// list. A coercion parameter (`Int()`, `Date()`) coerces each element,
    /// propagating the coercion's own exception on failure (`X::Str::Numeric`,
    /// `X::Temporal::InvalidFormat`, ...); a plain nominal parameter type-checks
    /// each element and throws `X::TypeCheck::Binding` on a mismatch. `Any`/`Mu`
    /// and lowercase (type-capture) parameters are no-ops. A `Pair`
    /// element is an ordinary element checked as a whole (`.new` never reads
    /// Pairs as key/weight; only `.new-from-pairs` does).
    pub(crate) fn apply_quanthash_element_param(
        &mut self,
        type_args: &Option<Vec<String>>,
        items: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        let Some(constraint) = type_args.as_ref().and_then(|ta| ta.first()) else {
            return Ok(items);
        };
        if !constraint.starts_with(char::is_uppercase) || constraint == "Any" || constraint == "Mu"
        {
            return Ok(items);
        }
        if let Some((target, _source)) = crate::runtime::types::parse_coercion_type(constraint) {
            // A coercion parameter `T(...)` coerces each element with `.T`, the
            // same as `T($x)`. Using the coercion *method* (not the lenient
            // internal `coerce_value`) makes a bad element throw the coercion's
            // own exception — `X::Str::Numeric` for `Int()`, `X::Temporal::
            // InvalidFormat` for `Date()` — instead of silently yielding a
            // fallback value.
            let target = target.to_string();
            let mut out = Vec::with_capacity(items.len());
            for item in items {
                let coerced = self.call_method_with_values(item, &target, vec![])?;
                // A soft-failing coercion (e.g. `"a".Int`) returns a Failure; in
                // the `.new` construction context it must throw its wrapped
                // exception, so sink it into an Err.
                out.push(Self::sink_failure_to_error(coerced)?);
            }
            return Ok(out);
        }
        for item in &items {
            let check_val = item.clone();
            if !self.type_matches_value(constraint, &check_val) {
                let got_type = crate::value::what_type_name(&check_val);
                let got_repr = check_val.to_string_value();
                let msg = format!(
                    "Type check failed in binding; expected {} but got {} (\"{}\")",
                    constraint, got_type, got_repr,
                );
                let mut attrs = std::collections::HashMap::new();
                attrs.insert("message".to_string(), Value::str(msg.clone()));
                attrs.insert("operation".to_string(), Value::str_from("binding"));
                attrs.insert("got".to_string(), check_val.clone());
                attrs.insert(
                    "expected".to_string(),
                    Value::package(Symbol::intern(constraint)),
                );
                let ex = Value::make_instance(crate::sym!("X::TypeCheck::Binding"), attrs);
                let mut err = RuntimeError::new(msg);
                err.exception = Some(Box::new(ex));
                return Err(err);
            }
        }
        Ok(items)
    }

    /// Record the element type of a freshly built `Set[T]` / `Bag[T]` /
    /// `Mix[T]` (or `*Hash[T]`), so that a later element store can check its
    /// key. The weight of a Mix is always `Real`.
    // Cost: O(1).
    pub(crate) fn tag_quanthash_type(
        &mut self,
        built: Value,
        type_name: &str,
        base: &str,
        type_args: &Option<Vec<String>>,
    ) -> Value {
        let element = type_args.as_ref().and_then(|args| args.first());
        let mixy = matches!(base, "Mix" | "MixHash");
        let element = element.filter(|of| {
            !mixy || of.starts_with(char::is_uppercase) && *of != "Any" && *of != "Mu"
        });
        let info = match element {
            Some(of) => ContainerTypeInfo {
                value_type: if mixy { "Real".to_string() } else { of.clone() },
                key_type: Some(of.clone()),
                declared_type: Some(type_name.to_string()),
            },
            None if base == "MixHash" => ContainerTypeInfo {
                value_type: "Real".to_string(),
                key_type: None,
                declared_type: Some("MixHash".to_string()),
            },
            None => return built,
        };
        self.tag_container_metadata(built, info)
    }

    /// The pairs given to `.new-from-pairs`, their keys coerced or checked by
    /// the element type of a parameterized QuantHash.
    // Cost: O(p), p = pairs, plus one coercion or type check each.
    pub(super) fn pairs_with_element_type(
        &mut self,
        type_args: &Option<Vec<String>>,
        items: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        if type_args.is_none() {
            return Ok(items);
        }
        let split: Vec<Option<(Value, Value)>> =
            items.iter().map(crate::builtins::pair_key_value).collect();
        let keys = items
            .into_iter()
            .zip(&split)
            .map(|(item, pair)| pair.as_ref().map_or(item, |(key, _)| key.clone()))
            .collect();
        let keys = self.apply_quanthash_element_param(type_args, keys)?;
        Ok(keys
            .into_iter()
            .zip(split)
            .map(|(key, pair)| match pair {
                Some((_, weight)) => Value::value_pair(key, weight),
                None => key,
            })
            .collect())
    }

    /// VM `.new` fast-path entry: if `class_name` (parametric name stripped to
    /// its base) is a QuantHash type, construct it natively and return
    /// `Some(result)`; otherwise return `None` so the caller falls through
    /// unchanged. `args` is borrowed and only cloned when the type actually
    /// matches, so a non-QuantHash `Package.new` pays nothing.
    pub(crate) fn try_native_quanthash_construct_for_package(
        &mut self,
        class_name: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let cn = class_name.resolve();
        let (base, type_args) = match Self::parse_parametric_type_name(&cn) {
            Some((base, ta)) => (base, Some(ta)),
            None => (cn.clone(), None),
        };
        if !is_quanthash_ctor_type(&base) {
            return None;
        }
        Some(self.try_native_quanthash_construct(class_name, &base, &type_args, args.to_vec()))
    }

    /// Construct a QuantHash (`Set`/`SetHash`/`Bag`/`BagHash`/`Mix`/`MixHash`)
    /// `.new(...)` natively. `base_class_name` is the parametric-stripped class
    /// name (so `MixHash[Int]` arrives as `MixHash`); `class_name` is the full
    /// resolved `Symbol` (used for the `declared_type` metadata of a parameterized
    /// variant). Must only be called for a QuantHash type (see
    /// [`is_quanthash_ctor_type`]).
    pub(crate) fn try_native_quanthash_construct(
        &mut self,
        class_name: Symbol,
        base_class_name: &str,
        type_args: &Option<Vec<String>>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        // Clone so the moved arm bodies (lifted verbatim from `dispatch_new`) keep
        // their owned-`Option` `type_args` references unchanged.
        let type_args = type_args.clone();
        for arg in &args {
            self.reify_hyper_stage(arg)?;
        }
        match base_class_name {
            "Set" | "SetHash" => {
                let args = crate::runtime::methods_object_native_ctors_io::strip_named_pair_args(args);
                // Check for lazy inputs
                for a in &args {
                    if Self::is_lazy_for_coerce(a) {
                        return Err(RuntimeError::cannot_lazy_what(base_class_name));
                    }
                }
                // Set/SetHash.new treats each element as an opaque value
                // (does NOT decompose Pairs like the .Set/.SetHash coercion does).
                // Single arg: if QuantHash, treat as single element; otherwise iterate.
                // Multiple args: each is a single element.
                // Flatten the elements, then apply the parameterized element
                // type (coercion or nominal check) before counting.
                let items = quanthash_flatten_items(&args);
                let items = self.apply_quanthash_element_param(&type_args, items)?;
                let mut elems = HashSet::new();
                let mut original_keys: ValueMap = ValueMap::default();
                for item in &items {
                    quanthash_insert_set(&mut elems, &mut original_keys, item);
                }
                let is_mutable = base_class_name == "SetHash";
                let result = if is_mutable {
                    Value::set_hash_typed(elems, original_keys)
                } else {
                    Value::set_typed(elems, original_keys)
                };
                Ok(self.tag_quanthash_type(
                    result,
                    &class_name.resolve(),
                    base_class_name,
                    &type_args,
                ))
            }
            "Bag" | "BagHash" => {
                let args = crate::runtime::methods_object_native_ctors_io::strip_named_pair_args(args);
                // Check for lazy inputs
                for a in &args {
                    if Self::is_lazy_for_coerce(a) {
                        return Err(RuntimeError::cannot_lazy_what(base_class_name));
                    }
                }
                // BagHash.new(|c) takes a Capture:
                // - Single arg: iterate over it (flatten lists/arrays/hashes,
                //   but NOT QuantHash types which are single elements)
                // - Multiple args: each arg is a single element (no flattening)
                // Check for lazy/infinite arguments
                let is_lazy_arg = |v: &Value| -> bool {
                    match v.view() {
                        ValueView::LazyList(_) => true,
                        ValueView::Array(_, kind) if kind.is_lazy() => true,
                        ValueView::Range(_, end)
                        | ValueView::RangeExcl(_, end)
                        | ValueView::RangeExclStart(_, end)
                        | ValueView::RangeExclBoth(_, end) => end == i64::MAX,
                        ValueView::GenericRange { end, .. } => match end.as_ref().view() {
                            ValueView::HyperWhatever => true,
                            ValueView::Num(n) => n.is_infinite() && n.is_sign_positive(),
                            _ => {
                                let n = end.to_f64();
                                n.is_infinite() && n.is_sign_positive()
                            }
                        },
                        _ => false,
                    }
                };
                if args.iter().any(is_lazy_arg) {
                    let mut attrs = ValueMap::default();
                    attrs.insert(
                        "action".to_string(),
                        Value::str(".new-from-pairs".to_string()),
                    );
                    attrs.insert("what".to_string(), Value::str(base_class_name.to_string()));
                    return Err(RuntimeError::typed("X::Cannot::Lazy", attrs));
                }
                // Flatten the elements, then apply the parameterized element type.
                let items = quanthash_flatten_items(&args);
                let items = self.apply_quanthash_element_param(&type_args, items)?;
                let mut counts: HashMap<String, i64> = HashMap::new();
                let mut original_keys: ValueMap = ValueMap::default();
                for item in &items {
                    let (key, elem) = quanthash_elem_entry(item);
                    record_quanthash_original(&mut original_keys, &key, &elem);
                    *counts.entry(key).or_insert(0) += 1;
                }
                let result = if base_class_name == "BagHash" {
                    Value::bag_hash_typed(counts, original_keys)
                } else {
                    Value::bag_typed(counts, original_keys)
                };
                Ok(self.tag_quanthash_type(
                    result,
                    &class_name.resolve(),
                    base_class_name,
                    &type_args,
                ))
            }
            "Mix" | "MixHash" => {
                let args = crate::runtime::methods_object_native_ctors_io::strip_named_pair_args(args);
                // MixHash.new treats all positional arguments as elements
                // to count. Pairs are NOT decomposed into key=>weight;
                // they are stringified and treated as individual elements.
                // Only .MixHash coercion decomposes pairs.
                // QuantHash types (Set, Bag, Mix) are treated as single
                // elements, not flattened.
                // Check for lazy iterables
                for arg in &args {
                    if Self::is_lazy_for_set_ops(arg) {
                        return Err(RuntimeError::cannot_lazy_what(base_class_name));
                    }
                }
                // Flatten the elements, then apply the parameterized element type.
                let items = quanthash_flatten_items(&args);
                let items = self.apply_quanthash_element_param(&type_args, items)?;
                let mut weights: HashMap<String, f64> = HashMap::new();
                let mut original_keys: ValueMap = ValueMap::default();
                for item in &items {
                    let (key, elem) = quanthash_elem_entry(item);
                    record_quanthash_original(&mut original_keys, &key, &elem);
                    *weights.entry(key).or_insert(0.0) += 1.0;
                }
                // Use `base_class_name` (not `class_name.resolve()`) so a
                // parameterized `MixHash[T]` is still recognized as the mutable
                // variant — `class_name.resolve()` would be "MixHash[T]".
                let is_hash_variant = base_class_name == "MixHash";
                let result = if is_hash_variant {
                    Value::mix_hash_with_original_keys(weights, original_keys)
                } else {
                    Value::mix_with_original_keys(weights, original_keys)
                };
                Ok(self.tag_quanthash_type(
                    result,
                    &class_name.resolve(),
                    base_class_name,
                    &type_args,
                ))
            }
            other => unreachable!(
                "try_native_quanthash_construct called with non-QuantHash type {other:?}"
            ),
        }
    }
}

/// True for the six QuantHash type names this module constructs natively.
pub(crate) fn is_quanthash_ctor_type(base_class_name: &str) -> bool {
    matches!(
        base_class_name,
        "Set" | "SetHash" | "Bag" | "BagHash" | "Mix" | "MixHash"
    )
}

/// Flatten `.new` positional args into the element list a QuantHash counts:
/// a lone QuantHash argument is a single opaque element, any other single
/// argument is iterated, and multiple arguments are each one element.
fn quanthash_flatten_items(args: &[Value]) -> Vec<Value> {
    if args.len() == 1 {
        let arg = &args[0];
        if matches!(
            arg.view(),
            ValueView::Set(_, _) | ValueView::Bag(_, _) | ValueView::Mix(_, _)
        ) {
            vec![arg.clone()]
        } else {
            crate::runtime::Interpreter::value_to_list(arg)
        }
    } else {
        // ADR-0054 S4: a `Slip` value always flattens into a slurpy
        // positional list context, regardless of call-site `|` syntax --
        // see the identical note in `builtin_map`/`builtin_grep`
        // (`src/runtime/builtins_collection_mapgrep.rs`). `Bag.new`/
        // `Set.new`/`Mix.new` (and any `does Baggy`/`does Setty` class
        // without its own `new`, via `construct_baggy_instance`) bind
        // their elements through this same multi-arg path, so an
        // ordinary (non-`|`) Slip argument here (e.g.
        // `Bag.new($existing.Slip, 4)`) must still flatten.
        args.iter()
            .flat_map(|a| match a.view() {
                ValueView::Slip(items) => items.iter().cloned().collect::<Vec<_>>(),
                _ => vec![a.clone()],
            })
            .collect()
    }
}
