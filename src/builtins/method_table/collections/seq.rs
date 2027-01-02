//! `Seq`'s own rows (ADR-11276 remainder: the `Seq` shape).
//!
//! A row is reached only by a *settled* `Seq` (`DispatchShape::Seq`): reified,
//! not lazy, not a `List` view, and only through the entries that run after the
//! consumption step (`reify_or_consume_seq_target`) has decided what the call
//! does to the body. The rows answer from the elements the step left in it, so a
//! method that consumes a `Seq` still consumes it.
//!
//! Most rows share the handler of the `List` or `Range` row for the same name:
//! a settled `Seq` reads as its elements.

use super::{Handler, MethodRow, RowFlags, lazy, list, positional};
use crate::builtins::methods_0arg::coercion::value_to_capture;
use crate::builtins::methods_0arg::is_value_lazy;
use crate::value::{RuntimeError, Value, ValueView};

macro_rules! pure {
    ($name:literal, $handler:path $(, $flags:expr)?) => {
        MethodRow {
            owner: "Seq",
            name: $name,
            arity: 0,
            handler: Handler::Pure($handler),
            flags: RowFlags::NONE$(.or($flags))?,
            named: &[],
        }
    };
}

macro_rules! narrow {
    ($name:literal, $handler:path $(, $flags:expr)?) => {
        MethodRow {
            owner: "Seq",
            name: $name,
            arity: 0,
            handler: Handler::Narrow($handler),
            flags: RowFlags::NONE$(.or($flags))?,
            named: &[],
        }
    };
}

macro_rules! narrow_at {
    ($name:literal, $arity:literal, $handler:path $(, $flags:expr)?) => {
        MethodRow {
            owner: "Seq",
            name: $name,
            arity: $arity,
            handler: Handler::Narrow($handler),
            flags: RowFlags::NONE$(.or($flags))?,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    narrow!("elems", elems),
    // `Seq.Int` is `self.cache.Int`, the element count (§9.164).
    pure!("Int", list::elems),
    pure!("end", list::end),
    pure!("Bool", list::bool),
    narrow!("item", lazy::item, RowFlags::LAZY_OK),
    lazy::hyper_row(
        "Seq",
        "hyper",
        Handler::Named(lazy::hyper),
        RowFlags::CONSUMES,
    ),
    lazy::hyper_row(
        "Seq",
        "race",
        Handler::Named(lazy::race),
        RowFlags::CONSUMES,
    ),
    narrow!("lazy", lazy::lazy, RowFlags::CONSUMES),
    MethodRow {
        owner: "Seq",
        name: "lazy-if",
        arity: 1,
        handler: Handler::Narrow(lazy::lazy_if),
        flags: RowFlags::ANY_ARGS,
        named: &[],
    },
    narrow!("is-lazy", is_lazy, RowFlags::LAZY_OK),
    narrow!("Slip", slip, RowFlags::CONSUMES),
    narrow!("List", list_type, RowFlags::CONSUMES),
    narrow!("list", list_value),
    narrow!("Array", array_value, RowFlags::CONSUMES),
    narrow!("cache", cache, RowFlags::LAZY_OK),
    narrow!("Capture", capture, RowFlags::CONSUMES),
    narrow!("reverse", list::reverse, RowFlags::CONSUMES),
    narrow!("sink", sink, RowFlags::CONSUMES),
    narrow!("head", super::terminals::head_one, RowFlags::CONSUMES),
    narrow_at!(
        "head",
        1,
        list::head,
        RowFlags::CONSUMES.or(RowFlags::ANY_ARGS)
    ),
    narrow_at!(
        "join",
        0,
        list::join,
        RowFlags::CONSUMES.or(RowFlags::PULL_ONE)
    ),
    narrow_at!(
        "join",
        1,
        list::join,
        RowFlags::CONSUMES.or(RowFlags::PULL_ONE)
    ),
    narrow_at!("AT-POS", 1, positional::at_pos),
    narrow_at!("EXISTS-POS", 1, positional::exists_pos),
];

/// `Seq.elems`: the reified element count. A `Seq.new($iterator)` nothing has
/// pulled declines, so the call reaches `dispatch_elems_method`, which asks the
/// iterator's `count-only` instead of draining it.
// Cost: O(1), a length read on the reified items.
fn elems(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if let ValueView::Seq(body) = target.view()
        && body.unpulled_iterator().is_some()
    {
        return None;
    }
    Some(list::elems(target, args))
}

/// `Seq.is-lazy`: read its flag without consuming; a body already handed
/// away refuses even when the pure row is invoked directly.
// Cost: O(1).
pub(crate) fn is_lazy(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    if let ValueView::Seq(body) = target.view()
        && body.is_consumed()
    {
        return Some(Err(crate::value::seq_consumed_error()));
    }
    Some(Ok(Value::truth(is_value_lazy(target))))
}

/// The elements of a `Seq` for a coercion that keeps it reusable (Rakudo's
/// `Seq.List`/`.Slip`/`.list`/`.Array` go through `.cache`): marks the body
/// cached so a later touch is served from the stored elements.
// Cost: O(e), e = elements copied.
fn cached_items(target: &Value) -> Option<Result<Vec<Value>, RuntimeError>> {
    with_cached_items(target, <[Value]>::to_vec)
}

/// [`cached_items`] read in place by `read`.
// Cost: O(1) plus `read`.
fn with_cached_items<T>(
    target: &Value,
    read: impl FnOnce(&[Value]) -> T,
) -> Option<Result<T, RuntimeError>> {
    let ValueView::Seq(items) = target.view() else {
        return None;
    };
    if items.is_consumed() && !items.is_cached() {
        return Some(Err(crate::value::seq_consumed_error()));
    }
    // TODO: implement proper @-sigil parameter caching separately, and make
    // `.List` on an uncached Seq consume it (strict Raku semantics).
    items.mark_cache_requested();
    Some(Ok(read(&items)))
}

/// `Seq.Slip`.
// Cost: O(e), e = elements.
pub(crate) fn slip(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    cached_items(target).map(|items| items.map(Value::slip))
}

/// `Seq.List`.
// Cost: O(e), e = elements.
pub(crate) fn list_type(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    if let Some(view) = lazy_gather_list_view(target) {
        return Some(Ok(view));
    }
    list_answer(target)
}

/// A List view over a gather that is still being pulled (ADR-11678 §2.4), or
/// over a `.map`/`.grep` pipeline not yet run to its end (#17773), is already
/// the List `.list` / `.List` answer: it reifies from its source as it is
/// read, so copying its (partial) elements would truncate it.
// Cost: O(1).
fn lazy_gather_list_view(target: &Value) -> Option<Value> {
    use crate::value::SeqView;
    let ValueView::Seq(body) = target.view() else {
        return None;
    };
    if !matches!(body.view(), SeqView::List | SeqView::ItemList)
        || !(body.is_gather_source()
            || body.is_map_grep_source()
            || body.unpulled_iterator().is_some())
    {
        return None;
    }
    Some(Value::seq_body(body.as_list_view()))
}

/// The `List` of a Seq's elements.
// Cost: O(e), e = elements.
fn list_answer(target: &Value) -> Option<Result<Value, RuntimeError>> {
    let list = |items| crate::value::quanthash_weights::list_of_items(target, items);
    cached_items(target).map(|items| items.map(list))
}

/// `Seq.list`/`Seq.Array`: `.Array` builds a real Array, whose elements are
/// `Scalar` containers, so aggregates itemize on the way in
/// (`((1,2),(3,4)).Seq.Array[0].raku` is `$(1, 2)`); `.list` builds a List.
// Cost: O(e), e = elements.
pub(crate) fn listify(target: &Value, want_array: bool) -> Option<Result<Value, RuntimeError>> {
    use crate::value::quanthash_weights::unlinked_listing;
    if !want_array && let Some(view) = lazy_gather_list_view(target) {
        return Some(Ok(view));
    }
    if !want_array {
        return list_answer(target);
    }
    let items = with_cached_items(target, |items| items.iter().map(fresh_element).collect());
    items.map(|items: Result<Vec<Value>, _>| {
        let items = items?;
        let items = Value::real_array(unlinked_listing(target, &items).unwrap_or(items));
        Ok(crate::runtime::utils::itemize_real_array_elements(items))
    })
}

/// What a fresh `Array` stores for `item`: its value. The elements of
/// `@a.flat`, `@a.grep(...)` or `%h.values` are the containers of the source,
/// and a slot that kept one would write through to it (#23330).
// Cost: O(1).
pub(crate) fn stored_element(item: Value) -> Value {
    if item.is_container_ref() || item.is_hash_entry_ref_value() {
        item.deref_container()
    } else {
        item
    }
}

/// The elements of a fresh `Array` from a `List`/`Seq`: each slot is a new
/// container ([`stored_element`]) whose default is `Any`, so `Nil` decays to it
/// (`(Nil, 3).Array` is `[Any, 3]`).
// Cost: O(e), e = elements.
pub(crate) fn nil_to_any_items(items: impl IntoIterator<Item = Value>) -> Vec<Value> {
    items
        .into_iter()
        .map(|v| nil_to_any(stored_element(v)))
        .collect()
}

/// [`nil_to_any_items`] for one element read in place: a container's value is
/// copied without a copy of the container.
// Cost: O(1).
fn fresh_element(item: &Value) -> Value {
    nil_to_any(
        if item.is_container_ref() || item.is_hash_entry_ref_value() {
            item.deref_container()
        } else {
            item.clone()
        },
    )
}

/// `Any` for a `Nil`, else the value itself.
// Cost: O(1).
pub(crate) fn nil_to_any(value: Value) -> Value {
    if value.is_nil() {
        Value::package(crate::symbol::wk::any())
    } else {
        value
    }
}

fn list_value(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    args.is_empty().then(|| listify(target, false))?
}

fn array_value(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    args.is_empty().then(|| listify(target, true))?
}

/// `Seq.cache`: rakudo's `.cache` is itself lazy and returns a `List`-typed value,
/// not a `Seq`-typed one. Flag the body so the next touch reifies-and-keeps instead
/// of consuming, and return a second handle over the SAME core (ADR-0038 phase 3):
/// both observe a later reification, and a reified body shares its elements.
// Cost: O(1).
pub(crate) fn cache(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    let ValueView::Seq(body) = target.view() else {
        return None;
    };
    body.mark_cache_requested();
    let body = std::sync::Arc::clone(&body);
    Some(Ok(Value::seq_list_view(&body)))
}

/// `Seq.Capture`: the elements as positional arguments.
// Cost: O(e), e = elements.
fn capture(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    args.is_empty().then(|| value_to_capture(target))
}

/// `Seq.sink` of a settled `Seq`: nothing is left to pull.
// Cost: O(1).
fn sink(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    let ValueView::Seq(body) = target.view() else {
        return None;
    };
    // No pull to run: a settled body is reified, so `sink`'s closure is unreachable.
    let _ = body.sink_explicit(|_, _| unreachable!("a settled Seq has no source to pull"));
    Some(Ok(Value::NIL))
}
