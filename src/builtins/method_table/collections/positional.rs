//! Plain `List`/`Array` representation conversions.

use super::{Handler, MethodRow, RowFlags};
use crate::value::{RuntimeError, Value, ValueView};

pub(super) static ROWS: &[MethodRow] = &[
    // `.Slip`: the elements as a Slip.
    MethodRow {
        owner: "List",
        name: "Slip",
        arity: 0,
        handler: Handler::Narrow(slip),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Array",
        name: "Slip",
        arity: 0,
        handler: Handler::Narrow(slip),
        flags: RowFlags::NONE,
        named: &[],
    },
    // `Array` declares its own `List`.
    MethodRow {
        owner: "Array",
        name: "List",
        arity: 0,
        handler: Handler::Narrow(list_type),
        flags: RowFlags::NONE,
        named: &[],
    },
    // The positional subscript protocol of the list-likes.
    // `List.AT-POS` and `Array.AT-POS` are interpreter rows: `builtin_at_pos` answers
    // them with the subscript opcode itself (`@a.AT-POS(-1)` is an `X::OutOfRange`
    // failure, a typed array past its end is its type).
    MethodRow {
        owner: "List",
        name: "AT-POS",
        arity: 1,
        handler: Handler::Interp(at_pos_interp),
        flags: RowFlags::ANY_ARGS,
        named: &[],
    },
    MethodRow {
        owner: "Array",
        name: "AT-POS",
        arity: 1,
        handler: Handler::Interp(at_pos_interp),
        flags: RowFlags::ANY_ARGS,
        named: &[],
    },
    MethodRow {
        owner: "Range",
        name: "AT-POS",
        arity: 1,
        handler: Handler::Narrow(at_pos),
        // `Int:D $pos`; any other index is `Any`'s (`index_arg`).
        flags: RowFlags::INDEX_ARG,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "EXISTS-POS",
        arity: 1,
        handler: Handler::Narrow(exists_pos),
        // `Int:D $pos`; any other index is `Any`'s (`index_arg`).
        flags: RowFlags::INDEX_ARG,
        named: &[],
    },
    MethodRow {
        owner: "Range",
        name: "EXISTS-POS",
        arity: 1,
        handler: Handler::Narrow(exists_pos),
        // `Int:D $pos`; any other index is `Any`'s (`index_arg`).
        flags: RowFlags::INDEX_ARG,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "list",
        arity: 0,
        handler: Handler::Narrow(list),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "List",
        arity: 0,
        handler: Handler::Narrow(list_type),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "Array",
        arity: 0,
        handler: Handler::Narrow(array),
        flags: RowFlags::NONE,
        named: &[],
    },
];

fn plain_array(
    target: &Value,
) -> Option<(
    crate::gc::Gc<crate::value::ArrayData>,
    crate::value::ArrayKind,
)> {
    let ValueView::Array(items, kind) = target.view() else {
        return None;
    };
    if crate::runtime::utils::is_shaped_array(target) || kind.is_lazy() {
        return None;
    }
    Some((items.clone(), kind))
}

/// `.list` preserves an already plain positional value and removes itemization
/// from an itemized one.
// Cost: O(1), the backing positional storage is shared; O(e), e = elements,
// for a native array.
pub(crate) fn list(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    let (items, kind) = plain_array(target)?;
    // A native array (`my uint32 @b`) is no `List`: its `.list` is a `List` of
    // its elements, where an `Array` is its own list (#14077).
    // The copy sheds the container's type metadata, which the shared storage
    // would keep.
    if is_native_array(target) {
        return Some(Ok(Value::array(items.to_vec())));
    }
    if kind.is_itemized() {
        Some(Ok(Value::array_with_kind(
            items.clone(),
            kind.decontainerize(),
        )))
    } else {
        Some(Ok(target.clone()))
    }
}

/// Whether `target` is a native array (`array[uint32]`, `array[str]`, ...).
// Cost: O(1).
pub(crate) fn is_native_array(target: &Value) -> bool {
    crate::runtime::embedded_container_type_info(target).is_some_and(|info| {
        crate::native_types::is_native_array_element_type(&info.value_type)
            || info
                .declared_type
                .as_deref()
                .is_some_and(|declared| declared == "array" || declared.starts_with("array["))
    })
}

/// `.List` returns a List view, decontainerizing real Array elements.
// Cost: O(e), e = elements copied from a real Array; O(1) for a plain List.
fn list_type(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    let (items, kind) = plain_array(target)?;
    if matches!(
        kind,
        crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList
    ) && items.initialized.is_none()
    {
        return Some(Ok(Value::array_with_kind(
            items.clone(),
            crate::value::ArrayKind::List,
        )));
    }
    let values = items
        .iter()
        .enumerate()
        .map(|(index, value)| {
            if items.hole_at(index) {
                Value::NIL
            } else if kind.is_real_array() {
                value.clone().deitemize_element()
            } else {
                value.clone()
            }
        })
        .collect();
    Some(Ok(Value::array(values)))
}

/// `.Array` always creates a fresh real Array for a plain positional value.
// Cost: O(e), e = elements copied and itemized.
fn array(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    let (items, _) = plain_array(target)?;
    let plain = crate::value::quanthash_weights::unlinked_listing(target, items.as_slice());
    let items = plain.as_deref().unwrap_or(items.as_slice());
    Some(Ok(crate::runtime::utils::itemize_real_array_elements(
        Value::real_array(super::seq::nil_to_any_items(items.iter().cloned())),
    )))
}

/// The index a positional-subscript argument stands for, or the answer every
/// receiver gives for an argument that is no index. A `Str` or `Rat` index is
/// coerced to an `Int`, as Rakudo's `AT-POS(Any)` candidate does
/// (`.AT-POS("1")` reads element 1). A `Str` that is not a number is declined
/// to the general path, which dies on it as Rakudo does; answering `Nil` here
/// made the reply depend on which path the call took (`.AT-POS("a", :zzz)`
/// was `Nil`, #9905). A negative index is an `X::OutOfRange` failure, as in
/// Rakudo; any other argument that is no index is `Nil`.
// Cost: O(d), d = chars of a Str index; O(1) otherwise.
pub(crate) fn at_pos_index(arg: &Value) -> Result<usize, Option<Result<Value, RuntimeError>>> {
    let out_of_range = |got: i64| {
        Err(Some(Ok(RuntimeError::out_of_range_failure(
            "Index",
            Value::int(got),
            "0..^Inf",
        ))))
    };
    match arg.view() {
        ValueView::Int(i) if i >= 0 => Ok(i as usize),
        ValueView::Int(i) => out_of_range(i),
        ValueView::Num(f) if f >= 0.0 => Ok(f as usize),
        ValueView::Num(f) if f < 0.0 && f.is_finite() => out_of_range(f.floor() as i64),
        ValueView::Rat(n, d) if d > 0 && n >= 0 => Ok((n / d) as usize),
        ValueView::Rat(n, d) if d > 0 => out_of_range(n.div_euclid(d)),
        ValueView::Str(s) => match s.trim().parse::<f64>() {
            Ok(f) if f >= 0.0 => Ok(f as usize),
            Ok(f) if f.is_finite() => out_of_range(f.floor() as i64),
            Ok(_) => Err(Some(Ok(Value::NIL))),
            Err(_) => Err(None),
        },
        _ => Err(Some(Ok(Value::NIL))),
    }
}

/// The position `ASSIGN-POS` stores at for `index`: a `Str` or a `Rat` is read
/// as its `Int`, as `AT-POS` reads it. `None` for a negative one and for a
/// value that is no index.
// Cost: O(d), d = chars of a `Str`; else O(1).
pub(crate) fn assigned_position(index: &Value) -> Option<usize> {
    crate::runtime::methods::pos_index(index).or_else(|| at_pos_index(index.descalarize()).ok())
}

/// Element `idx` of a Range or of a list, or `None` for any other receiver.
// Cost: O(1) for a list or an unbounded range; O(e) for another range
// (materialized), e = elements.
pub(crate) fn at_pos_of(target: &Value, idx: usize) -> Option<Result<Value, RuntimeError>> {
    // A Range is not array-backed; index its (possibly lazy) element
    // sequence directly.
    if crate::builtins::arith::range::range_bounds(target).is_some() {
        return Some(Ok(range_at_pos(target, idx)));
    }
    target
        .as_list_items()
        .map(|items| Ok(items.get(idx).cloned().unwrap_or(Value::NIL)))
}

/// `.AT-POS($pos)` of a `List` or an `Array`: the subscript opcode's answer.
// Cost: see `Interpreter::builtin_at_pos`.
fn at_pos_interp(
    interp: &mut crate::runtime::Interpreter,
    target: &Value,
    args: &[Value],
    _named: crate::builtins::method_table::Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    if !matches!(target.view(), ValueView::Array(..)) {
        return None;
    }
    if let Some(failure) = args
        .first()
        .and_then(|index| crate::builtins::method_table::index_arg::no_position(target, index))
    {
        return Some(Ok(failure));
    }
    interp.builtin_at_pos(target, args)
}

/// `.AT-POS($pos)` of a list or a Range.
// Cost: see [`at_pos_of`].
pub(crate) fn at_pos(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    // A shaped array has bounds.
    if let Some(refused) = crate::runtime::methods_array_pos_rows::array_pos_late(
        target,
        crate::runtime::methods_array_pos_rows::ArrayPosMethod::At,
        args,
    ) {
        return Some(refused);
    }
    // `<42>`: a value with something mixed in is a list of one, as it is without.
    if let ValueView::Mixin(inner, _) = target.view()
        && matches!(
            inner.view(),
            ValueView::Int(_) | ValueView::Num(_) | ValueView::Rat(..) | ValueView::Str(_)
        )
    {
        return super::any_subscript::at_pos(target, args);
    }
    if let Some(failure) = crate::builtins::method_table::index_arg::no_position(target, &args[0]) {
        return Some(Ok(failure));
    }
    match at_pos_index(&args[0]) {
        Ok(idx) => at_pos_of(target, idx),
        Err(answer) => answer,
    }
}

/// `.EXISTS-POS($pos)` of a list or a Range, or `None` for a receiver that
/// is neither (`Any.EXISTS-POS` is the cascade's). An argument that is no
/// index, or a negative one, is `False` for every receiver.
// Cost: O(1) for a list; O(e) for a range other than an unbounded one,
// e = elements (counted by materializing).
pub(crate) fn exists_pos(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if let Some(failure) = crate::builtins::method_table::index_arg::no_position(target, &args[0]) {
        return Some(Ok(failure));
    }
    let idx = match args[0].view() {
        ValueView::Int(i) => i,
        ValueView::Num(f) => f as i64,
        // A `Str` that is no number dies in Rakudo (the cascade's coercion).
        ValueView::Str(s) if s.trim().parse::<f64>().is_err() => return None,
        _ => return Some(Ok(Value::FALSE)),
    };
    if idx < 0 {
        return Some(Ok(Value::FALSE));
    }
    // On a Range, an index exists when it is below the element count. A lazy
    // (infinite) range cannot report `.elems`, so -- like raku --
    // `.EXISTS-POS` on it throws X::Cannot::Lazy.
    if crate::builtins::arith::range::range_bounds(target).is_some() {
        return match range_elem_count(target) {
            None => {
                let mut attrs = std::collections::HashMap::new();
                attrs.insert(
                    "message".to_string(),
                    Value::str("Cannot .elems a lazy list".to_string()),
                );
                let ex = Value::make_instance(crate::sym!("X::Cannot::Lazy"), attrs);
                let mut err = RuntimeError::new("Cannot .elems a lazy list");
                err.exception = Some(Box::new(ex));
                Some(Err(err))
            }
            Some(n) => Some(Ok(Value::truth((idx as usize) < n))),
        };
    }
    // An in-range slot of a mutable array may still be a hole -- a deleted
    // element or an unassigned gap -- and raku reports those as absent. A
    // shaped array is no exception: it is fixed-size, but `my @a[3]` starts
    // with every slot unassigned, so `@a.EXISTS-POS(0)` is False until
    // something is written there.
    if let ValueView::Array(data, ..) = target.view() {
        let i = idx as usize;
        return Some(Ok(Value::truth(i < data.len() && !data.hole_at(i))));
    }
    target
        .as_list_items()
        .map(|items| Ok(Value::truth((idx as usize) < items.len())))
}

/// The 0-based `n`th element of a Range, or Nil when `idx` is past the end.
/// An infinite integer range (`a..*`) is indexed arithmetically; every other
/// range materializes its (finite) element list.
fn range_at_pos(range: &Value, idx: usize) -> Value {
    if crate::value::flat::is_infinite_range(range) {
        // Element `idx` of an unbounded range of any element type: `first +
        // idx` for a numeric start, `idx` `.succ` steps otherwise.
        let Some(first) = crate::runtime::unbounded_range::first(range) else {
            return Value::NIL;
        };
        if let Some(v) = crate::runtime::unbounded_range::nth(&first, idx) {
            return v;
        }
        let mut steps = crate::runtime::unbounded_range::Steps::new(range);
        return steps
            .as_mut()
            .and_then(|s| s.take(idx + 1).pop())
            .unwrap_or(Value::NIL);
    }
    crate::runtime::value_to_list(range)
        .get(idx)
        .cloned()
        .unwrap_or(Value::NIL)
}

/// Number of elements in a Range, or None when the range is infinite.
fn range_elem_count(range: &Value) -> Option<usize> {
    if crate::value::flat::is_infinite_range(range) {
        return None;
    }
    Some(crate::runtime::value_to_list(range).len())
}

/// `.Slip` of a plain positional value: its elements as a Slip. An array
/// hole reads as the container's `is default(...)` value (Rakudo: `.List`
/// keeps holes as `Nil`, `.Slip` uses the default); with no custom default a
/// hole, or a deleted slot's literal `Nil`, surfaces as `Any` in a real
/// array, while an immutable List keeps its `Nil` elements
/// (`(Nil,).Slip` is `slip(Nil,)`).
// Cost: O(e), e = elements.
pub(crate) fn slip(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Array(items, kind) = target.view() else {
        return None;
    };
    // A row view of a multi-dimensional shaped array slips its elements' own
    // containers, as an Array's iterator does: `for @a[1] <-> $x` aliases the
    // row's elements (#19322).
    if crate::value::shaped_array::is_row_view(target)
        && let Some(cells) = crate::runtime::Interpreter::array_element_cells(target)
    {
        return Some(Ok(Value::slip(cells)));
    }
    let vec: Vec<Value> = if let Some(def) = items.default.as_deref() {
        items
            .iter()
            .enumerate()
            .map(|(i, v)| {
                if items.hole_at(i) {
                    def.clone()
                } else {
                    v.clone()
                }
            })
            .collect()
    } else {
        items
            .iter()
            .map(|v| match v.view() {
                ValueView::Nil if kind.is_real_array() => Value::package(crate::symbol::wk::any()),
                _ => v.clone(),
            })
            .collect()
    };
    Some(Ok(Value::slip_arc(std::sync::Arc::new(vec))))
}
