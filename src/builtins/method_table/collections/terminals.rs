//! The list terminals on the owners Rakudo declares them on (ADR-11276 slice 3C
//! remainder): the handlers are the ones `Any`, `List` and `Seq` already use,
//! registered once more on the declaring owner so the table, `.^can` and the
//! resolver see them where Rakudo does. Every handler declines what it does not
//! cover, so a receiver it declines takes the cascade as before.

use super::{Handler, MethodRow, RowFlags, list, list_aggregate, list_transform};
use crate::runtime;
use crate::value::{RuntimeError, Value, ValueView};

const fn narrow(
    owner: &'static str,
    name: &'static str,
    arity: u8,
    handler: crate::builtins::method_table::NarrowFn,
) -> MethodRow {
    MethodRow {
        owner,
        name,
        arity,
        handler: Handler::Narrow(handler),
        flags: RowFlags::NONE,
        named: &[],
    }
}

/// `Any.head` and `Any.tail` are `self.list.head` / `self.list.tail`, which a
/// type object answers too (`Int.head` is `Int`, `Int.tail(2)` is `(Int,)`).
const fn any_type_object_ok(
    name: &'static str,
    arity: u8,
    handler: crate::builtins::method_table::NarrowFn,
    extra: RowFlags,
) -> MethodRow {
    MethodRow {
        owner: "Any",
        name,
        arity,
        handler: Handler::Narrow(handler),
        flags: RowFlags::TYPE_OBJECT_OK.or(extra),
        named: &[],
    }
}

/// A row whose count argument may also be an allomorph (`.head(<2>)`, what a
/// command-line argument is) or a number with a role.
const fn counted(
    owner: &'static str,
    name: &'static str,
    handler: crate::builtins::method_table::NarrowFn,
    flags: RowFlags,
) -> MethodRow {
    MethodRow {
        owner,
        name,
        arity: 1,
        handler: Handler::Narrow(handler),
        flags: RowFlags::ANY_ARGS.or(flags),
        named: &[],
    }
}

pub(super) static ROWS: &[MethodRow] = &[
    any_type_object_ok("head", 0, head_one, RowFlags::NONE),
    narrow("List", "head", 0, head_one),
    narrow("Map", "head", 0, head_one),
    any_type_object_ok("tail", 0, tail_one, RowFlags::CONSUMES),
    any_type_object_ok(
        "head",
        1,
        list::head,
        RowFlags::ANY_ARGS.or(RowFlags::LIVE_VIEW),
    ),
    any_type_object_ok("tail", 1, list::tail, RowFlags::CONSUMES),
    narrow("List", "tail", 0, tail_one),
    narrow("Array", "tail", 0, tail_one),
    counted("List", "head", list::head, RowFlags::LIVE_VIEW),
    counted("Map", "head", list::head, RowFlags::NONE),
    narrow("List", "tail", 1, list::tail),
    narrow("Array", "tail", 1, list::tail),
    narrow("List", "sum", 0, list_aggregate::sum),
    list_transform::flat_row("Map"),
    list_transform::flat_row("Range"),
];

/// `.head` with no count: the first element, `Nil` when there is none. Every
/// owner's row (`Any`, `List`, `Map`, `Seq`) and the receivers with no shape
/// (through `method_table::answer_shapeless`) share it. A user-class instance
/// declines: its own `head` attribute or method, or its list, is the
/// interpreter's to find. A built-in class with a shape (`Date`) reads as one
/// element, itself.
// Cost: O(1) on an Array, a List, a reified Seq or a Range; O(e) on any other
// list-like, e = elements of the invocant (decomposed into a Vec to read one
// slot).
pub(crate) fn head_one(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    if reads_through_interpreter(target) {
        return None;
    }
    let first = |items: &[Value]| items.first().cloned().unwrap_or(Value::NIL);
    Some(Ok(match target.view() {
        ValueView::Instance { class_name, .. } if user_instance(class_name) => return None,
        // Argless `.head` reads the backing store raw (Rakudo's Array.head
        // candidate): a hole at index 0 yields `Nil`, not the vivified `Any`
        // that iteration (`for @a`, `.head(n)`) would produce. An `Array`'s
        // element comes back as its container, as rakudo's `Array.head` hands
        // out the element itself: `$_ = 9 with @a.head` and `my $x := @a.head`
        // write into `@a`.
        ValueView::Array(items, kind) => {
            if items.hole_at(0) || items.is_empty() {
                Value::NIL
            } else if !kind.is_immutable_list() {
                target
                    .array_slot_ref(0, true)
                    .unwrap_or_else(|| items.first().cloned().unwrap_or(Value::NIL))
            } else {
                items.first().cloned().unwrap_or(Value::NIL)
            }
        }
        ValueView::Range(start, end) if start > end => Value::NIL,
        ValueView::Range(start, _) => Value::int(start),
        ValueView::RangeExcl(start, end) if start >= end => Value::NIL,
        ValueView::RangeExcl(start, _) => Value::int(start),
        ValueView::RangeExclBoth(start, end) if start + 1 >= end => Value::NIL,
        ValueView::RangeExclBoth(start, _) => Value::int(start + 1),
        ValueView::RangeExclStart(start, end) if start >= end => Value::NIL,
        ValueView::RangeExclStart(start, _) => Value::int(start + 1),
        ValueView::GenericRange { .. }
            if let Some(first) = runtime::unbounded_range::first(target) =>
        {
            first
        }
        ValueView::GenericRange {
            start, excl_start, ..
        } => {
            let items = runtime::value_to_list(target);
            if items.is_empty() {
                Value::NIL
            } else if excl_start {
                match start.view() {
                    ValueView::Int(n) => Value::int(n + 1),
                    _ => first(&items),
                }
            } else {
                start.range_endpoint()
            }
        }
        // ADR-0040: decompose the RECEIVER into its own elements, ignoring its
        // own itemization (see `value_to_list_for_receiver`'s doc comment).
        _ => runtime::with_receiver_items(target, first),
    }))
}

/// `.tail` with no count: the last element, `Nil` when there is none (the
/// `Any`, `List` and `Array` rows). A user-class instance declines, as for
/// [`head_one`].
// Cost: O(1) on an Array, a List or a reified Seq; O(e) otherwise, e =
// elements of the invocant (decomposed into a Vec to read the last slot).
pub(crate) fn tail_one(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    // A lazy list cannot be tailed: the interpreter raises `X::Cannot::Lazy`
    // (`dispatch_tail`), and reads a `Seq.new($iterator)` body.
    if reads_through_interpreter(target) || is_lazy_tail_target(target) || unpulled_seq(target) {
        return None;
    }
    let last = |items: &[Value]| items.last().cloned().unwrap_or(Value::NIL);
    Some(Ok(match target.view() {
        ValueView::Instance { class_name, .. } if user_instance(class_name) => return None,
        // As for `.head`: an `Array`'s last element comes back as its container.
        ValueView::Array(items, kind) => match items.len().checked_sub(1) {
            Some(i) if !kind.is_immutable_list() && !items.hole_at(i) => target
                .array_slot_ref(i, true)
                .unwrap_or_else(|| items.last().cloned().unwrap_or(Value::NIL)),
            _ => items.last().cloned().unwrap_or(Value::NIL),
        },
        _ => runtime::with_receiver_items(target, last),
    }))
}

/// Whether an instance of `class` is one of a class with no dispatch shape (a
/// user class, `Supply`) or an opaque one (a `Lock`), whose list or own method
/// only the interpreter finds.
// Cost: O(1), one hash lookup.
fn user_instance(class: crate::symbol::Symbol) -> bool {
    crate::value::DispatchShape::from_instance_class(class).is_none_or(|shape| shape.is_opaque())
}

/// Whether `target` is a buffer-backed positional mixin (upstream NativeCall's
/// `CArray[T]`), which reads its elements through its own `.list`: only the
/// interpreter can call it (`call_method_with_values_inner`).
// Cost: O(1).
fn reads_through_interpreter(target: &Value) -> bool {
    matches!(target.view(), ValueView::Mixin(..))
        && crate::value::value_buf::buf_target(target).is_some()
}

/// Whether `target` is a `Seq` whose source has not been pulled (a
/// `Seq.new($iterator)` body): its elements, or a predictive iterator's
/// `count-only`, are the interpreter's to read (`dispatch_tail`, §9.186).
// Cost: O(1).
pub(crate) fn unpulled_seq(target: &Value) -> bool {
    matches!(target.view(), ValueView::Seq(body) if body.has_deferred_source())
}

/// Whether `.tail` on `target` must raise `X::Cannot::Lazy`: a lazy list or a
/// Range with an infinite end.
// Cost: O(1).
pub(crate) fn is_lazy_tail_target(target: &Value) -> bool {
    match target.view() {
        ValueView::LazyList(_) => true,
        ValueView::Range(_, end)
        | ValueView::RangeExcl(_, end)
        | ValueView::RangeExclStart(_, end)
        | ValueView::RangeExclBoth(_, end) => end == i64::MAX,
        // `NaN..1` has no elements at all.
        ValueView::GenericRange { .. } if crate::value::flat::is_range_from_nan(target) => false,
        ValueView::GenericRange { start, end, .. } => {
            let start_f = start.to_f64();
            let end_f = end.to_f64();
            !start_f.is_finite() || !end_f.is_finite() || start_f.is_nan() || end_f.is_nan()
        }
        _ => false,
    }
}

/// `.first` with no matcher: the first element of the invocant's list, `Nil`
/// when there is none. A user-class instance is its own one-element list.
// Cost: O(1) on an Array, a List or a reified Seq; O(e) otherwise, e =
// elements of the invocant.
pub(crate) fn first_one(target: &Value) -> Value {
    match target.view() {
        ValueView::Instance { class_name, .. } if user_instance(class_name) => target.clone(),
        // A mutable `Array` hands out the element's container (`@a.first.VAR`
        // is a `Scalar`), as `.head` does.
        ValueView::Array(items, kind) => {
            if !kind.is_immutable_list() && !items.is_empty() && !items.hole_at(0) {
                target
                    .array_slot_ref(0, true)
                    .unwrap_or_else(|| items.first().cloned().unwrap_or(Value::NIL))
            } else {
                items.first().cloned().unwrap_or(Value::NIL)
            }
        }
        // An allomorph, or a number or string with a role, is its own one element.
        ValueView::Mixin(inner, _)
            if inner.is_numeric() || matches!(inner.view(), ValueView::Str(_)) =>
        {
            target.clone()
        }
        // A role mixed into a list (`(1, 2) but R`) lists as what it wraps.
        ValueView::Mixin(inner, _) => first_one(inner),
        _ => runtime::with_receiver_items(target, |items| {
            items.first().cloned().unwrap_or(Value::NIL)
        }),
    }
}
