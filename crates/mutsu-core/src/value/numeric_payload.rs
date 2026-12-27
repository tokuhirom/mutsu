//! The native payload of an instance of a user subclass of `Int`, `Num`,
//! `Rat`, `FatRat` or `Complex` (`class MyInt is Int {}`), kept in a reserved attribute. Below the
//! builtins so `Value`'s own coercions read it without naming
//! `builtins::native_base` (#10779), which answers the native methods.

use crate::symbol::wk;
use crate::value::{InstanceAttrs, Value, ValueView};

/// The reserved attribute an `is Int` subclass instance keeps its payload in.
pub const INT_PAYLOAD: &str = "__mutsu_int_value";
/// The reserved attribute an `is Num` subclass instance keeps its payload in.
pub const NUM_PAYLOAD: &str = "__mutsu_num_value";
/// The reserved attribute an `is Rat` or `is FatRat` subclass instance keeps
/// its payload in.
pub const RAT_PAYLOAD: &str = "__mutsu_rat_value";
/// The reserved attribute an `is Complex` subclass instance keeps its payload in.
pub const COMPLEX_PAYLOAD: &str = "__mutsu_complex_value";
/// The reserved attribute an `is Str` subclass instance keeps its payload in
/// (seeded by `runtime::seed_native_subclass_payloads`).
pub const STR_PAYLOAD: &str = "__mutsu_str_value";

/// The native payload (an `Int`, a `Num`, a `Rat`, a `FatRat` or a `Complex`) of an instance's
/// attribute map, when the instance is of a user subclass of one of them.
// Cost: O(1) (at most four attribute-map lookups).
pub fn numeric_payload_of(attributes: &InstanceAttrs) -> Option<Value> {
    let map = attributes.as_map();
    map.get(wk::int_payload())
        .or_else(|| map.get(wk::num_payload()))
        .or_else(|| map.get(wk::rat_payload()))
        .or_else(|| map.get(wk::complex_payload()))
        .cloned()
}

/// The native payload of an instance of a user subclass of `Int`, `Num`,
/// `Rat`, `FatRat` or `Complex`.
// Cost: O(1) (at most four attribute-map lookups).
pub fn numeric_subclass_payload(target: &Value) -> Option<Value> {
    match target.view() {
        ValueView::Instance { attributes, .. } => numeric_payload_of(&attributes),
        _ => None,
    }
}

/// The native payload of an instance of a user class deriving from a
/// built-in scalar type (`class MyStr is Str {}`, `class MyInt is Int {}`):
/// the value whose methods the instance inherits. A numeric payload wins over
/// a `Str` one (an allomorph subclass carries both), and a payload boxed by a
/// coercion into such a class (`MyStr("x")`, `types::NATIVE_BACKING_ATTR`) is
/// the last resort, for the types with no reserved attribute of their own.
// Cost: O(1) (at most six attribute-map lookups).
pub fn native_base_payload(target: &Value) -> Option<Value> {
    // A lazy Match carries no payload; its `view()` would materialize it.
    if target.is_lazy_match_value() {
        return None;
    }
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    let map = attributes.as_map();
    map.get(wk::int_payload())
        .or_else(|| map.get(wk::num_payload()))
        .or_else(|| map.get(wk::rat_payload()))
        .or_else(|| map.get(wk::complex_payload()))
        .or_else(|| map.get(wk::str_payload()))
        .or_else(|| map.get(wk::native_backing()))
        .cloned()
}

/// What identifies an instance of a user subclass of an immutable built-in
/// type: the number, the text, the `Version`, the pair, the range or the `Set`,
/// `Bag` or `Mix` it holds. `None` for an instance that is identified as an
/// object.
// Cost: O(1) (at most eleven attribute-map lookups).
pub fn identity_payload_of(attributes: &InstanceAttrs) -> Option<Value> {
    if let Some(number) = numeric_payload_of(attributes) {
        return Some(number);
    }
    let map = attributes.as_map();
    if let Some(held) = map
        .get(wk::str_payload())
        .or_else(|| map.get(wk::version_payload()))
        .or_else(|| map.get(wk::pair_payload()))
        .or_else(|| map.get(wk::range_payload()))
    {
        return Some(held.clone());
    }
    let elements = map.get(wk::baggy_data())?.deref_container();
    matches!(
        elements.view(),
        ValueView::Set(_, false) | ValueView::Bag(_, false) | ValueView::Mix(_, false)
    )
    .then_some(elements)
}
