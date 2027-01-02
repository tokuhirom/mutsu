//! The native-base resolution (ADR-11276 §9.79, §9.111): built-in methods on an
//! instance of a user class deriving from a built-in scalar type, `Pair` or
//! quant hash.
//!
//! `class MyInt is Int {}; MyInt.new(5)` is an ordinary instance whose integer
//! lives in the reserved `__mutsu_int_value` attribute, `class MyNum is Num {}`
//! one whose float lives in `__mutsu_num_value`, and `class MyStr is Str {}`
//! one whose string lives in `__mutsu_str_value`
//! (`runtime::seed_native_subclass_payloads`). Rakudo's subclass inherits every
//! method of its base, so the method table answers such an instance with the
//! rows of its payload's shape, the payload as the invocant
//! ([`redirect`], called by the table's guard step), and the cascades answer
//! it on the payload too ([`dispatch`]) until they are gone. Without this an
//! instance has no shape, and each cascade arm re-implemented "stringify the
//! instance" on its own (ADR-11276 §9.78).
//!
//! User methods (including attribute accessors) never reach here: the native
//! fast path is bypassed when the class or its MRO declares the method.

use crate::symbol::{Symbol, wk};
use crate::value::{RuntimeError, Value, ValueView};

pub(crate) use crate::value::numeric_payload::{
    COMPLEX_PAYLOAD, INT_PAYLOAD, NUM_PAYLOAD, RAT_PAYLOAD, numeric_payload_of,
    numeric_subclass_payload,
};

/// Whether the receiver is a built-in class with a shape of its own and a
/// payload (`Format`, a `Str` subclass; ADR-11276 §9.153) whose own row
/// answers `method`: the payload answers only what the class does not declare.
// Cost: O(1), a tag probe and one table lookup.
fn own_row_answers(target: &Value, method: crate::symbol::Symbol, arity: usize) -> bool {
    target.dispatch_shape().is_some_and(|shape| {
        crate::builtins::method_table::resolve(
            crate::builtins::method_table::Receiver::instance(shape),
            method,
            arity,
        )
        .is_some()
    })
}

/// Methods whose answer is about the subclass instance itself (its type,
/// identity or representation), which the payload must not answer for it.
// Cost: O(1), one match on the name.
fn answered_by_the_instance(method: &str) -> bool {
    matches!(
        method,
        "WHAT"
            | "WHO"
            | "HOW"
            | "WHY"
            | "WHICH"
            | "WHERE"
            | "VAR"
            | "DEFINITE"
            | "raku"
            | "gist"
            | "Str"
            | "Stringy"
            | "clone"
            | "item"
            | "self"
            | "Capture"
            | "new"
            | "bless"
            // These hand the object itself on.
            | "take"
            | "emit"
            | "return"
            // Type tests ask about the subclass: `MyStr.new.isa(MyStr)` is
            // True, which the `Str` payload cannot know (#12907).
            | "isa"
            | "does"
            | "can"
    )
}

/// Whether `payload` is a number or a text.
// Cost: O(1).
fn is_scalar_payload(payload: &Value) -> bool {
    matches!(
        payload.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Rat(..)
            | ValueView::BigRat(..)
            | ValueView::Complex(..)
            | ValueView::Str(_)
    )
}

/// The container methods that `Any` refuses on a defined value which is no
/// container: the refusal names the class of the object, not of its payload.
// Cost: O(1), one match on the name.
fn refused_by_a_scalar(method: &str) -> bool {
    matches!(
        method,
        "push"
            | "append"
            | "unshift"
            | "prepend"
            | "AT-KEY"
            | "ASSIGN-KEY"
            | "BIND-KEY"
            | "BIND-POS"
    )
}

/// The coercer that answers the instance itself on a subclass of the payload's
/// type (`MyInt.new(5).Int` is the `MyInt`, as Rakudo's `Int.Int` is `self`),
/// next to `Numeric` and `Real` for a numeric payload.
// Cost: O(1).
fn returns_the_instance(payload: &Value, method: &str) -> bool {
    match payload.view() {
        ValueView::Int(_) | ValueView::BigInt(_) => matches!(method, "Int" | "Numeric" | "Real"),
        ValueView::Num(_) => matches!(method, "Num" | "Numeric" | "Real"),
        ValueView::Rat(..) | ValueView::BigRat(..) => {
            matches!(method, "Rat" | "Numeric" | "Real")
        }
        ValueView::Pair(..) | ValueView::ValuePair(..) => method == "Pair",
        ValueView::Set(_, mutable) => method == if mutable { "SetHash" } else { "Set" },
        ValueView::Bag(_, mutable) => method == if mutable { "BagHash" } else { "Bag" },
        ValueView::Mix(_, mutable) => method == if mutable { "MixHash" } else { "Mix" },
        // `Str.Str` and `Str.Stringy` are `self`: `S.new(value => "x").Str` is
        // the `S` (ADR-11276 §9.183).
        ValueView::Str(_) => matches!(method, "Str" | "Stringy"),
        ValueView::Version { .. } => method == "Version",
        _ => false,
    }
}

/// The built-in value an instance of a user class deriving from a built-in
/// type carries: a scalar payload ([`native_base_payload`]), the `Pair` of an
/// `is Pair` subclass (`__mutsu_pair_value`, see `dispatch_new_unallocated`),
/// the `Range` or `Version` of an `is Range` or `is Version` subclass, or the
/// `Bag`/`Set`/`Mix` of a quant-hash subclass (`__baggy_data__`).
///
/// [`native_base_payload`]: crate::value::numeric_payload::native_base_payload
// Cost: O(1) (at most seven attribute-map lookups).
pub(crate) fn subclass_payload(target: &Value) -> Option<Value> {
    if let Some(payload) = crate::value::numeric_payload::native_base_payload(target) {
        return Some(payload);
    }
    if target.is_lazy_match_value() {
        return None;
    }
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    let map = attributes.as_map();
    map.get(wk::pair_payload())
        .or_else(|| map.get(wk::range_payload()))
        .or_else(|| map.get(wk::seq_payload()))
        .or_else(|| map.get(wk::version_payload()))
        .or_else(|| map.get(wk::depspec_payload()))
        .or_else(|| map.get(crate::sym!("__mutsu_signature_value")))
        .or_else(|| map.get(crate::symbol::wk::baggy_data()))
        .cloned()
        .or_else(|| capture_payload(&map))
}

/// The pair an instance of an `is Pair` class carries.
// Cost: O(1).
pub(crate) fn pair_of(value: &Value) -> Option<Value> {
    match value.view() {
        ValueView::Instance { attributes, .. } => {
            attributes.as_map().get(wk::pair_payload()).cloned()
        }
        _ => None,
    }
}

/// The reserved attribute an instance of a user subclass of `Signature`
/// carries its signature in.
pub(crate) const SIGNATURE_PAYLOAD: &str = "__mutsu_signature_value";

/// The `Capture` an instance of a user `Capture` subclass stands for: its
/// positionals, and the nameds its live hash node holds now.
// Cost: O(1) without a hash node; O(n) with one, n = its pairs.
fn capture_payload(map: &crate::value::AttrMap) -> Option<Value> {
    let payload = map.get(wk::capture_payload())?;
    let Some(node) = map.get(wk::capture_hash()) else {
        return Some(payload.clone());
    };
    let (ValueView::Capture { positional, .. }, ValueView::Hash(hash)) =
        (payload.view(), node.view())
    else {
        return Some(payload.clone());
    };
    Some(Value::capture(positional.to_vec(), hash.map.clone()))
}

/// The reserved attribute an instance of a user subclass of `Range` carries
/// its range in (#14015).
pub(crate) const RANGE_PAYLOAD: &str = "__mutsu_range_value";

/// The reserved attribute an instance of a user subclass of `Seq` carries
/// its sequence in.
pub(crate) const SEQ_PAYLOAD: &str = "__mutsu_seq_value";

/// The reserved attribute an instance of a user subclass of `Version` carries
/// its version in (#8070).
pub(crate) const VERSION_PAYLOAD: &str = "__mutsu_version_value";

/// The reserved attribute an instance of a user subclass of `Capture` carries
/// its capture in (#16888).
pub(crate) const CAPTURE_PAYLOAD: &str = "__mutsu_capture_value";

/// The reserved attribute an instance of a user subclass of `Capture` keeps
/// its nameds in: a hash node of its own, which nqp code shares with a `Hash`
/// through `%!hash` (`runtime::capture_storage`, #16888).
pub(crate) const CAPTURE_HASH: &str = "__mutsu_capture_hash";

/// The reserved attribute an instance of a user subclass of
/// `CompUnit::DependencySpecification` carries its specification in (#14850).
pub(crate) const DEPSPEC_PAYLOAD: &str = "__mutsu_depspec_value";

/// Whether `target` is an instance of a `Seq` or `Range` subclass: a value
/// that iterates the sequence or range it carries.
// Cost: O(1), two attribute-map lookups.
pub(crate) fn has_iterable_payload(target: &Value) -> bool {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return false;
    };
    let map = attributes.as_map();
    map.contains_key(wk::seq_payload()) || map.contains_key(wk::range_payload())
}

/// Whether `target` is an instance of an `is Pair`, `is Seq`, `is Range` or quant-hash subclass:
/// its base's methods (`Pair.Hash`, inherited from `Any`) answer on the
/// payload, so `Any`'s rows read through the instance's own MRO walk must not
/// answer for it (`shapeless_row`).
// Cost: O(1), four attribute-map lookups.
pub(crate) fn has_collection_payload(target: &Value) -> bool {
    // A lazy Match carries no payload; its `view()` would materialize it.
    if target.is_lazy_match_value() {
        return false;
    }
    let ValueView::Instance { attributes, .. } = target.view() else {
        return false;
    };
    let map = attributes.as_map();
    map.contains_key(wk::pair_payload())
        || map.contains_key(wk::seq_payload())
        || map.contains_key(wk::range_payload())
        || map.contains_key(crate::symbol::wk::baggy_data())
}

/// The value standing in for `target` as the invocant of the built-in
/// `method`: the payload of an instance of a user class deriving from a
/// built-in scalar type, unless the method answers about the instance itself.
/// `None` for every other receiver, and for a plain user class, which keeps
/// `X::Method::NotFound`.
// Cost: O(1) for a non-instance receiver; for an instance at most five
// attribute-map lookups.
#[inline]
pub(crate) fn redirect(target: &Value, method: &str) -> Option<Value> {
    if !matches!(target.view(), ValueView::Instance { .. }) {
        return None;
    }
    let by_the_instance = answered_by_the_instance(method);
    // Only a text method may still be the payload's.
    if by_the_instance && !matches!(method, "Str" | "Stringy" | "gist" | "raku") {
        return None;
    }
    let payload = subclass_payload(target)?;
    if matches!(method, "numerator" | "denominator") && own_component(target, method).is_some() {
        return None;
    }
    if refused_by_a_scalar(method) && is_scalar_payload(&payload) {
        return None;
    }
    if by_the_instance && !stringifies_as_payload(&payload, method) {
        return None;
    }
    if prints_the_instance(&payload, method)
        || keeps_the_text_class(&payload, method)
        || lists_the_instance(&payload, method)
    {
        return None;
    }
    (!returns_the_instance(&payload, method)).then_some(payload)
}

/// The `numerator` or the `denominator` a rational object holds beside its
/// value, because an integer alone does not stand for it
/// (`Rat.bless(numerator => 3 but Role, ...)`).
// Cost: O(1).
pub(crate) fn own_component(target: &Value, method: &str) -> Option<Value> {
    match target.view() {
        ValueView::Instance { attributes, .. } => attributes.as_map().get(method).cloned(),
        _ => None,
    }
}

/// Whether `method` is a string coercion an `is Pair` or `is Range` subclass
/// answers with its payload's (`P.new(:key<a>, :value(3)).Str` is `a\t3`,
/// Rakudo's `Pair.Str`; a `Range` subclass also renders as its range). A
/// scalar subclass renders itself through the value renderers.
// Cost: O(1).
fn stringifies_as_payload(payload: &Value, method: &str) -> bool {
    match method {
        // `Mu.Stringy` of a pair asks the class for its `Str`.
        "Stringy"
            if matches!(
                payload.view(),
                ValueView::Pair(..) | ValueView::ValuePair(..)
            ) =>
        {
            false
        }
        "Str" | "Stringy" => {
            payload.is_range()
                || matches!(
                    payload.view(),
                    ValueView::Pair(..) | ValueView::ValuePair(..) | ValueView::Capture { .. }
                )
        }
        // An `is Range` subclass renders as its range (`Q.new(1,5).raku` is
        // `1..5` in Rakudo, #14015).
        "gist" | "raku" => payload.is_range(),
        _ => false,
    }
}

/// The `Set`, `Bag` or `Mix` an instance of a quant-hash subclass carries.
// Cost: O(1).
pub(crate) fn quanthash_payload(value: &Value) -> Option<Value> {
    let ValueView::Instance { attributes, .. } = value.view() else {
        return None;
    };
    attributes
        .as_map()
        .get(crate::symbol::wk::baggy_data())
        .cloned()
}

/// The `Range` an instance of a `Range` subclass carries.
// Cost: O(1).
pub(crate) fn range_payload(value: &Value) -> Option<Value> {
    let ValueView::Instance { attributes, .. } = value.view() else {
        return None;
    };
    attributes.as_map().get(RANGE_PAYLOAD).cloned()
}

/// Whether `method` is the coercer to the quant-hash type `target`'s class
/// derives from, which answers `target` itself.
// Cost: O(1).
pub(crate) fn answers_itself(target: &Value, method: &str) -> bool {
    quanthash_payload(target).is_some_and(|payload| returns_the_instance(&payload, method))
}

/// Whether `method` prints the `gist` of a quant-hash subclass, which names
/// the subclass (`B(x)`), where the payload's names the base (#23644).
// Cost: O(1).
fn prints_the_instance(payload: &Value, method: &str) -> bool {
    matches!(method, "say" | "note")
        && matches!(
            payload.view(),
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
        )
}

/// Whether `method` of an object that holds a number or a text is `Any`'s on
/// `self.list`, the list of that one object: its elements are the object, not
/// the value it holds (`scalar_subclass_answer`).
// Cost: O(1), one match on the name.
pub(crate) fn lists_the_instance(payload: &Value, method: &str) -> bool {
    matches!(
        method,
        "list"
            | "pairs"
            | "kv"
            | "antipairs"
            | "values"
            | "Slip"
            | "flat"
            | "cache"
            | "eager"
            | "pick"
            | "roll"
            | "head"
            | "tail"
            | "batch"
            | "rotor"
            | "combinations"
            | "permutations"
            | "unique"
            | "squish"
            | "sum"
            | "produce"
            | "reduce"
            | "classify"
            | "categorize"
            | "reverse"
            | "first"
            | "min"
            | "max"
            | "sort"
            | "grep"
            | "iterator"
    ) && matches!(
        payload.view(),
        ValueView::Str(_)
            | ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Rat(..)
            | ValueView::BigRat(..)
            | ValueView::Complex(..)
    )
}

/// Whether `method` of an object of an `is Str` class makes its texts objects
/// of that class: Rakudo boxes them as `self` is (`nqp::box_s($text, self)`).
/// The interpreter answers those (`scalar_subclass_answer`).
// Cost: O(1), one match on the name.
pub(crate) fn keeps_the_text_class(payload: &Value, method: &str) -> bool {
    payload.is_str_value()
        && matches!(
            method,
            "uc" | "lc"
                | "tc"
                | "tclc"
                | "fc"
                | "flip"
                | "trim"
                | "trim-leading"
                | "trim-trailing"
                | "chop"
                | "chomp"
                | "substr"
                | "wordcase"
                | "samecase"
                | "samemark"
                | "samespace"
                | "subst"
                | "trans"
                | "indent"
                | "succ"
                | "pred"
                | "words"
                | "lines"
                | "comb"
                | "split"
        )
}

/// Answer a native method called on an instance with a native base, in the
/// cascades: the coercers that return the instance itself, and every other
/// method the payload answers natively, on the payload. `None` leaves the call
/// to the ordinary instance dispatch.
// Cost: O(1) plus the delegated native method's own cost.
pub(crate) fn dispatch(
    target: &Value,
    method_sym: Symbol,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    let method = method_sym.as_str();
    let payload = subclass_payload(target)?;
    if payload.is_seq_value() {
        return None;
    }
    if args.is_empty() && returns_the_instance(&payload, method) {
        return Some(Ok(target.clone()));
    }
    if answered_by_the_instance(method)
        || (matches!(method, "numerator" | "denominator")
            && own_component(target, method).is_some())
        || prints_the_instance(&payload, method)
        || keeps_the_text_class(&payload, method)
        || lists_the_instance(&payload, method)
        || own_row_answers(target, method_sym, args.len())
    {
        return None;
    }
    match args {
        [] => super::methods_0arg::native_method_0arg(&payload, method_sym),
        [arg] => super::native_method_1arg(&payload, method_sym, arg),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use crate::symbol::wk;

    /// The well-known symbols the payload readers look up are the very keys
    /// the payloads are stored under.
    #[test]
    fn wk_payload_keys_match_their_constants() {
        use crate::value::numeric_payload::{
            COMPLEX_PAYLOAD, INT_PAYLOAD, NUM_PAYLOAD, RAT_PAYLOAD, STR_PAYLOAD,
        };
        let pairs = [
            (wk::int_payload(), INT_PAYLOAD),
            (wk::num_payload(), NUM_PAYLOAD),
            (wk::rat_payload(), RAT_PAYLOAD),
            (wk::complex_payload(), COMPLEX_PAYLOAD),
            (wk::str_payload(), STR_PAYLOAD),
            (
                wk::native_backing(),
                crate::value::types::NATIVE_BACKING_ATTR,
            ),
            (wk::range_payload(), super::RANGE_PAYLOAD),
            (wk::seq_payload(), super::SEQ_PAYLOAD),
            (wk::version_payload(), super::VERSION_PAYLOAD),
            (wk::depspec_payload(), super::DEPSPEC_PAYLOAD),
            (wk::capture_payload(), super::CAPTURE_PAYLOAD),
            (wk::capture_hash(), super::CAPTURE_HASH),
            (
                wk::repo_subclass(),
                crate::builtins::method_table::carried_state::REPO_SUBCLASS,
            ),
        ];
        for (sym, key) in pairs {
            assert_eq!(sym.as_str(), key);
        }
        assert_eq!(wk::pair_payload().as_str(), "__mutsu_pair_value");
        assert_eq!(
            wk::supplier_subclass().as_str(),
            crate::builtins::method_table::supplier_scheduler::SUPPLIER_SUBCLASS
        );
        assert_eq!(wk::proc_async_state().as_str(), "__mutsu_proc_async_state");
    }
}
