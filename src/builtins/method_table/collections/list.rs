//! Positional collection rows. List.reverse and Array.reverse share a
//! handler because Rakudo declares the method on both types; counted
//! Any.head and Any.tail use the same handlers in the table and cascade.

use super::{Handler, MethodRow, RowFlags};
use crate::runtime;
use crate::value::{RuntimeError, Value, ValueView};
use num_traits::ToPrimitive;

pub(super) static ROWS: &[MethodRow] = &[
    MethodRow {
        owner: "Array",
        name: "default",
        arity: 0,
        handler: Handler::Narrow(default),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "elems",
        arity: 0,
        handler: Handler::Pure(elems),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "end",
        arity: 0,
        handler: Handler::Pure(end),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "reverse",
        arity: 0,
        handler: Handler::Narrow(reverse),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Array",
        name: "reverse",
        arity: 0,
        handler: Handler::Narrow(reverse),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "invert",
        arity: 0,
        handler: Handler::Narrow(super::any_views::invert),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "Bool",
        arity: 0,
        handler: Handler::Pure(bool),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "join",
        arity: 0,
        handler: Handler::Narrow(join),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "join",
        arity: 1,
        handler: Handler::Narrow(join),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "keys",
        arity: 0,
        handler: Handler::Pure(keys),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "Numeric",
        arity: 0,
        handler: Handler::Pure(elems),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "Int",
        arity: 0,
        handler: Handler::Pure(elems),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "values",
        arity: 0,
        handler: Handler::Pure(values),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "kv",
        arity: 0,
        handler: Handler::Pure(kv),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "pairs",
        arity: 0,
        handler: Handler::Pure(pairs),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "antipairs",
        arity: 0,
        handler: Handler::Pure(antipairs),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "eager",
        arity: 0,
        handler: Handler::Narrow(eager),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "item",
        arity: 0,
        handler: Handler::Narrow(item),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "sink",
        arity: 0,
        handler: Handler::Narrow(sink),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "FLATTENABLE_LIST",
        arity: 0,
        handler: Handler::Narrow(flattenable_list),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "is-lazy",
        arity: 0,
        handler: Handler::Narrow(is_lazy),
        flags: RowFlags::NONE,
        named: &[],
    },
];

fn len(target: &Value) -> i64 {
    target.as_list_items().map_or(0, |items| items.len() as i64)
}

// Cost: O(1), a length read on the reified items. Also `List.Numeric` and
// `List.Int`: a list numifies to its element count.
pub(crate) fn elems(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    // An unread Seq whose source knows its count (`%h.keys`, `@a.keys`)
    // answers without reifying (#19499).
    if let ValueView::Seq(body) = target.view()
        && let Some(count) = body.unread_known_count()
    {
        return Ok(count);
    }
    Ok(Value::int(len(target)))
}

// Cost: O(1), a length read on the reified items.
pub(crate) fn end(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    if let ValueView::Seq(body) = target.view()
        && let Some(count) = body.unread_known_count()
    {
        return Ok(Value::from_bigint(count.to_bigint() - 1));
    }
    Ok(Value::int(len(target) - 1))
}

/// `List.keys`: the lazy Seq of the list's indices, a counting iterator over
/// its live length (Rakudo's `Seq.new(Rakudo::Iterator.CountOnly...)`).
// Cost: O(1); O(1) per key pulled.
pub(crate) fn keys(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(Value::seq_list_gen(
        crate::value::ListGen::positional(
            target.clone(),
            crate::value::PositionalMode::Keys,
            false,
        ),
        false,
    ))
}

// Cost: O(1); O(1) per value pulled.
pub(crate) fn values(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    // A List over a gather or a `.map`/`.grep` that is still being pulled
    // (ADR-11678) is its own `.values`: it reifies as it is read.
    if let ValueView::Seq(body) = target.view()
        && (body.is_gather_source() || body.is_map_grep_source())
    {
        return Ok(target.clone());
    }
    Ok(Value::seq_list_gen(
        crate::value::ListGen::positional(
            target.clone(),
            crate::value::PositionalMode::Values,
            false,
        ),
        false,
    ))
}

// Cost: O(1); O(1) per key/value pulled.
pub(crate) fn kv(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    let pairs =
        crate::value::ListGen::positional(target.clone(), crate::value::PositionalMode::Kv, false);
    // A List's bare items have no container for a callback's topic.
    Ok(
        if matches!(
            target.view(),
            ValueView::Array(_, crate::value::ArrayKind::List)
        ) {
            Value::seq_list_gen_bare_values(pairs)
        } else {
            Value::seq_list_gen(pairs, false)
        },
    )
}

// Cost: O(1); O(1) per pair pulled.
pub(crate) fn pairs(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(Value::seq_list_gen(
        crate::value::ListGen::positional(
            target.clone(),
            crate::value::PositionalMode::Pairs,
            false,
        ),
        false,
    ))
}

// Cost: O(1); O(1) per antipair pulled.
pub(crate) fn antipairs(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(Value::seq_list_gen(
        crate::value::ListGen::positional(
            target.clone(),
            crate::value::PositionalMode::Antipairs,
            false,
        ),
        false,
    ))
}

// Cost: O(1), a plain positional value is already eager: itself, no longer
// itemized.
pub(crate) fn eager(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    match target.view() {
        ValueView::Array(_, kind) if !kind.is_lazy() => {
            Some(Ok(target.clone().deitemize_element()))
        }
        _ => None,
    }
}

// Cost: O(1), itemization flips the shared positional representation tag.
pub(crate) fn item(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    match target.view() {
        ValueView::Array(_, kind) if !kind.is_lazy() => Some(Ok(target.clone().item())),
        _ => None,
    }
}

// Cost: O(1), an eager positional value has nothing to pull when sunk.
pub(crate) fn sink(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    match target.view() {
        ValueView::Array(_, kind) if !kind.is_lazy() => Some(Ok(Value::NIL)),
        _ => None,
    }
}

// Cost: O(1), a plain List/Array is not lazy.
pub(crate) fn is_lazy(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    match target.view() {
        ValueView::Array(_, kind) if !kind.is_lazy() => Some(Ok(Value::FALSE)),
        _ => None,
    }
}

/// `List.FLATTENABLE_LIST`: the list's reified elements as a plain list
/// (Rakudo answers its low-level element buffer; a metaclass such as
/// Inline::Perl5's `ClassHOW` keeps it as an immutable method list). A lazy
/// receiver declines to the lazy step, which reifies it first.
// Cost: O(e), e = elements copied.
pub(crate) fn flattenable_list(
    target: &Value,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    match target.view() {
        ValueView::Array(items, kind) if !kind.is_lazy() => {
            Some(Ok(Value::array(items.as_slice().to_vec())))
        }
        _ => None,
    }
}

// Cost: O(1), an emptiness test.
pub(crate) fn bool(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(Value::truth(target.truthy()))
}

/// The counted `Any.head` implementation shared by its row and the native
/// cascade. It decomposes the receiver's own elements, independent of the
/// itemization it carries as an element of another container (ADR-0040
/// slices 1-2).
// Cost: O(k) on Array/List, k = selected elements; O(e) otherwise,
// e = receiver elements materialized before selecting a window.
pub(crate) fn head(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let [arg] = args else {
        return None;
    };
    // A buffer-backed positional mixin (upstream NativeCall's `CArray[T]`) reads
    // its elements through its own `.list`, which needs the interpreter: this
    // pure entry would take the mixin for one item. The caller routes it
    // (`call_method_with_values_inner`).
    if matches!(target.view(), ValueView::Mixin(..))
        && crate::value::value_buf::buf_target(target).is_some()
    {
        return None;
    }
    let n: i64 = match arg.view() {
        ValueView::Int(i) => i,
        // Everything there is, as `.head(*)`: a range without an end stays lazy.
        ValueView::Num(f) if f == f64::INFINITY && crate::builtins::is_infinite_range(target) => {
            return None;
        }
        ValueView::Rat(num, den) => {
            if den == 0 {
                0
            } else {
                num / den
            }
        }
        ValueView::Num(f) => f as i64,
        ValueView::BigInt(bi) => {
            // For very large BigInts that don't fit in i64:
            // negative => treat as negative (returns empty), positive => clamp to MAX
            bi.to_i64()
                .unwrap_or(if bi.sign() == num_bigint::Sign::Minus {
                    -1
                } else {
                    i64::MAX
                })
        }
        // `Any.head(Int(Cool) $n)`: `"2"`, `True`, an enum value.
        ValueView::Str(_) | ValueView::Mixin(..) | ValueView::Bool(_) | ValueView::Enum { .. } => {
            crate::runtime::to_float_value(arg)? as i64
        }
        _ => return None,
    };
    if n <= 0 {
        return Some(Ok(Value::seq(vec![])));
    }
    let n = n as usize;
    match target.view() {
        // Read as the Seq is, so it has the elements a later `push` added. A
        // native array answers a native array instead.
        ValueView::Array(_, kind)
            if kind.is_real_array()
                && !crate::builtins::method_table::native_array_result::is_native_array(target) =>
        {
            Some(Ok(Value::seq_list_gen(
                crate::value::ListGen::window(target.clone().deitemize_element(), 0, Some(n)),
                true,
            )))
        }
        ValueView::Array(items, kind) => {
            let count = n.min(items.len());
            let values = if kind.is_immutable_list() {
                items[..count].to_vec()
            } else {
                (0..count)
                    .map(|i| {
                        target
                            .array_slot_ref(i, true)
                            .unwrap_or_else(|| items[i].clone())
                    })
                    .collect()
            };
            Some(Ok(Value::seq(values)))
        }
        ValueView::Range(a, b) if b != i64::MAX => {
            let items: Vec<Value> = (a..=b).take(n).map(Value::int).collect();
            Some(Ok(Value::seq(items)))
        }
        // An unbounded range of any element type: step `n` times.
        _ if let Some(mut steps) = crate::runtime::unbounded_range::Steps::new(target) => {
            Some(Ok(Value::seq(steps.take(n))))
        }
        // More permutations than Rakudo makes: none of them can be read.
        ValueView::LazyList(list) if list.refused_permutations().is_some() => {
            Some(crate::runtime::utils::refuse_permutations(&list).map(|()| Value::seq(vec![])))
        }
        _ => Some(Ok(Value::seq(runtime::with_receiver_items(
            target,
            |items| items[..n.min(items.len())].to_vec(),
        )))),
    }
}

/// The counted `Any.tail` implementation shared by its row and the native
/// cascade, preserving mutable Array element cells.
// Cost: O(k) on Array/List, k = selected elements; O(e) otherwise,
// e = receiver elements materialized before selecting a window.
pub(crate) fn tail(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let [arg] = args else {
        return None;
    };
    if matches!(target.view(), ValueView::Instance { class_name, .. } if crate::value::supply_class::is_supply_class(class_name))
        || super::terminals::is_lazy_tail_target(target)
        || super::terminals::unpulled_seq(target)
    {
        return None;
    }
    let n = match arg.view() {
        ValueView::Int(i) if i > 0 => usize::try_from(i).unwrap_or(usize::MAX),
        ValueView::Int(_) => return Some(Ok(Value::seq(Vec::new()))),
        _ => return None,
    };
    match target.view() {
        ValueView::Array(items, kind) => {
            let start = items.len().saturating_sub(n);
            let values = if kind.is_immutable_list() {
                items[start..].to_vec()
            } else {
                (start..items.len())
                    .map(|i| {
                        target
                            .array_slot_ref(i, true)
                            .unwrap_or_else(|| items[i].clone())
                    })
                    .collect()
            };
            Some(Ok(Value::seq(values)))
        }
        // An instance that does not decompose (a `CArray`, whose elements are
        // its own `list`) reads as one element, itself; `Any.tail(n)` is
        // `self.list.tail(n)`, which the interpreter answers.
        ValueView::Instance { .. } | ValueView::Mixin(..)
            if runtime::with_receiver_items(target, |items| {
                items.len() == 1
                    && matches!(
                        items[0].view(),
                        ValueView::Instance { .. } | ValueView::Mixin(..)
                    )
            }) =>
        {
            None
        }
        _ => Some(Ok(Value::seq(runtime::with_receiver_items(
            target,
            |items| items[items.len().saturating_sub(n)..].to_vec(),
        )))),
    }
}

/// `.reverse` of a range between two numbers: it steps down from the upper
/// end, so `(1..4.5).reverse` is `4.5 3.5 2.5 1.5` and not its list turned
/// round.
// Cost: O(e), e = elements.
fn fractional_range_reversed(
    start: &Value,
    end: &Value,
    excl_start: bool,
    excl_end: bool,
) -> Value {
    use crate::value::compare::compare_values;
    let below = |value: Value| crate::builtins::arith::arith_sub(value, Value::int(1));
    let mut current = if excl_end {
        below(end.clone())
    } else {
        end.clone()
    };
    let lowest = i32::from(excl_start);
    let mut items = Vec::new();
    while compare_values(&current, start) >= lowest
        && items.len() < crate::value::to_list::MAX_RANGE_EXPAND as usize
    {
        let next = below(current.clone());
        items.push(std::mem::replace(&mut current, next));
    }
    Value::seq(items)
}

/// What `.reverse` of a range without an end answers.
// Cost: O(1).
fn endless_reverse_failure() -> Value {
    let mut attrs = std::collections::HashMap::new();
    attrs.insert(
        "exception".to_string(),
        crate::runtime::utils::cannot_lazy_exception(".reverse", ""),
    );
    crate::value::failure_class::new_failure(attrs)
}

/// The one implementation used by the List row and the native cascade. The
/// cascade still reaches it for receivers without a List or Array dispatch
/// shape.
// Cost: O(e), e = elements copied or reached while reversing the receiver.
pub(crate) fn reverse(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    match target.view() {
        ValueView::Array(items, kind) => {
            // Multi-dimensional shaped arrays cannot be reversed.
            if kind.is_shaped()
                && let Some(shape) = crate::runtime::utils::shaped_array_shape(target)
                && shape.len() > 1
            {
                return Some(Err(RuntimeError::illegal_on_fixed_dimension_array(
                    "reverse",
                )));
            }
            // .reverse returns a Seq in Raku, not an Array: reverse a copy of
            // the live elements rather than the receiver's element vector.
            let mut reversed =
                crate::value::quanthash_weights::unlinked_listing(target, items.as_slice())
                    .unwrap_or_else(|| items.as_slice().to_vec());
            reversed.reverse();
            // A List's bare items have no container for a callback's topic.
            Some(Ok(if kind == crate::value::ArrayKind::List {
                Value::seq_bare_values(reversed)
            } else {
                Value::seq(reversed)
            }))
        }
        ValueView::Range(a, b)
        | ValueView::RangeExcl(a, b)
        | ValueView::RangeExclStart(a, b)
        | ValueView::RangeExclBoth(a, b) => {
            if b == i64::MAX || a == i64::MIN {
                Some(Ok(endless_reverse_failure()))
            } else {
                let mut reversed = crate::runtime::utils::value_to_list(target);
                reversed.reverse();
                Some(Ok(Value::seq(reversed)))
            }
        }
        ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } => {
            if let (ValueView::Str(from), ValueView::Str(to)) = (start.view(), end.view()) {
                let reversed = crate::value::string_range::string_range_reversed(
                    &from, &to, excl_start, excl_end,
                )
                .and_then(|steps| {
                    steps
                        .take(crate::value::to_list::MAX_RANGE_EXPAND as usize)
                        .map(|s| s.map(Value::str))
                        .collect::<Result<Vec<_>, _>>()
                });
                return Some(match reversed {
                    Ok(items) => Ok(Value::seq(items)),
                    Err(_) => Err(RuntimeError::new("Decrement out of range")),
                });
            }
            // For example, 1 .. -Inf is empty and reverses to an empty list.
            let end_is_neg_inf = matches!(
                end.as_ref().view(),
                ValueView::Num(n) if n.is_infinite() && n.is_sign_negative()
            );
            if end_is_neg_inf {
                return Some(Ok(Value::seq(Vec::new())));
            }
            if crate::builtins::methods_0arg::is_infinite_range(target) {
                return Some(Ok(endless_reverse_failure()));
            }
            if start.is_numeric() && end.is_numeric() {
                return Some(Ok(fractional_range_reversed(
                    start, end, excl_start, excl_end,
                )));
            }
            let mut items = crate::runtime::utils::value_to_list(target);
            if items.len() == 1
                && matches!(
                    items.first().map(Value::view),
                    Some(ValueView::GenericRange { .. })
                )
            {
                None
            } else {
                items.reverse();
                Some(Ok(Value::seq(items)))
            }
        }
        // Any.reverse is self.list.reverse, so a non-Iterable is a one-element
        // list. String character reversal is .flip.
        ValueView::Str(_)
        | ValueView::Int(_)
        | ValueView::BigInt(_)
        | ValueView::Num(_)
        | ValueView::Bool(_)
        | ValueView::Rat(..)
        | ValueView::FatRat(..)
        | ValueView::BigRat(..)
        | ValueView::Complex(..)
        | ValueView::Pair(..)
        | ValueView::ValuePair(..)
        | ValueView::Version { .. } => Some(Ok(Value::seq(vec![target.clone()]))),
        // `Capture.list` is its positionals; the named arguments do not show.
        ValueView::Capture { positional, .. } => {
            let mut reversed = positional.to_vec();
            reversed.reverse();
            Some(Ok(Value::seq(reversed)))
        }
        ValueView::Seq(_) => {
            let mut reversed = crate::value::quanthash_weights::value_to_plain_list(target);
            reversed.reverse();
            Some(Ok(Value::seq(reversed)))
        }
        ValueView::Slip(items) => {
            let mut reversed = items.to_vec();
            reversed.reverse();
            Some(Ok(Value::seq(reversed)))
        }
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if crate::runtime::utils::is_buf_or_blob_class(class_name.as_str()) => {
            let mut bytes = crate::value::value_buf::buf_elems_or_empty(&attributes);
            bytes.reverse();
            Some(Ok(crate::value::value_buf::make_buf(class_name, bytes)))
        }
        _ => None,
    }
}

/// The List and Array `.invert` implementation shared by the method row and
/// the native cascade. Other collection kinds keep their specialized paths.
// Cost: O(e + v), e = input elements, v = expanded values in Pair payloads.
pub(crate) fn invert(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    crate::builtins::methods_0arg::collection::invert_value(target).map(Ok)
}

/// `List.join($sep = "")` on a plain list or array, or `None` when an element
/// needs more than the pure stringification (see [`join_items`]), is a
/// `Proxy`, or is undefined: Rakudo warns for each undefined element, which
/// only the interpreter path can do (#11838).
// Cost: O(e + t), e = elements (walked once more for a Proxy, one container
// level per step), t = total chars of the result.
pub(crate) fn join(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if crate::runtime::builtin_method_wrap::str_is_wrapped() {
        return None;
    }
    let sep = args.first().map(Value::to_string_value).unwrap_or_default();
    // Every element a plain `Str` or `Int` (`.split(...).join(...)`):
    // none can be a Proxy, a zero-denominator Rational or need a user `Str`,
    // so the receiver-wide walks below have nothing to find.
    if let Some(items) = target.as_list_items()
        && let Some(joined) = crate::builtins::str_prim::join_plain_values(items, &sep)
    {
        return Some(Ok(Value::str(joined)));
    }
    // `.join` stringifies every element, so a zero-denominator Rational among
    // them dies like its own `.Str` (GH #9621).
    if let Err(err) = crate::runtime::utils::check_str_coercion_zero_denominator(target) {
        return Some(Err(err));
    }
    // A `Proxy` element renders as its FETCHed value, which only the
    // interpreter can run (ADR-0040 §9.2); the full path resolves it first.
    if crate::runtime::Interpreter::value_has_proxy(target) {
        return None;
    }
    let items = join_source_items(target)?;
    join_items(&items, &sep).map(Ok)
}

/// The elements `.join` reads from a list-like receiver: a hole in an array
/// with an `is default(...)` value reads as that value, not the `Any` marker
/// the slot holds. `None` for a receiver with no reified items.
// Cost: O(1) when the receiver has no default; O(e) otherwise, e = elements.
pub(crate) fn join_source_items(target: &Value) -> Option<std::borrow::Cow<'_, [Value]>> {
    if let ValueView::Array(data, kind) = target.view()
        && let std::borrow::Cow::Owned(resolved) = data.items_with_default(kind)
    {
        return Some(std::borrow::Cow::Owned(resolved));
    }
    target.as_list_items().map(std::borrow::Cow::Borrowed)
}

/// Whether `v` is a `.WHICH` result of a built-in class, whose text no user
/// method can change.
// Cost: O(1).
fn is_plain_objat(v: &Value) -> bool {
    v.as_instance()
        .is_some_and(|peek| crate::sym_in!(peek.class_name, "ObjAt" | "ValueObjAt"))
}

/// Join already-reified elements with `sep`, or `None` when an element needs
/// the interpreter to stringify it: an instance or mixin (a user `Str` may
/// apply, also when nested in an inner list), a Junction (the whole `join`
/// threads over its eigenstates), or a deferred Seq whose callback has not
/// run. The one implementation the `List.join` row and the cascade arms share.
// Cost: O(e + t), e = elements, t = total chars of the result.
pub(crate) fn join_items(items: &[Value], sep: &str) -> Option<Value> {
    // A wrapped `Str` answers for the elements.
    if crate::runtime::builtin_method_wrap::str_is_wrapped() {
        return None;
    }
    // All plain `Str` or `Int`: read each in place, with no per-element probe or copy.
    if let Some(joined) = crate::builtins::str_prim::join_plain_values(items, sep) {
        return Some(Value::str(joined));
    }
    // `.WHICH` results (`@a>>.WHICH.join('|')`, a cache key): their texts.
    if items.first().is_some_and(is_plain_objat)
        && let Some(texts) = items
            .iter()
            .map(|v| is_plain_objat(v).then(|| crate::builtins::method_table::objat_str(v))?)
            .collect::<Option<Vec<Value>>>()
        && let Some(joined) = crate::builtins::str_prim::join_plain_values(&texts, sep)
    {
        return Some(Value::str(joined));
    }
    if items.iter().any(|v| {
        v.with_deref(|inner| {
            let inner = inner.descalarize();
            // A plain `ObjAt` / `ValueObjAt` (a `.WHICH` result) stringifies to
            // its identity text, which no user method can change: a subclass
            // or a role mixin has another class name.
            if let ValueView::Instance { class_name, .. } = inner.view()
                && crate::sym_in!(class_name, "ObjAt" | "ValueObjAt")
            {
                return false;
            }
            matches!(
                inner.view(),
                ValueView::Instance { .. }
                    | ValueView::Mixin(..)
                    | ValueView::Junction { .. }
                    | ValueView::LazyList(_)
                    | ValueView::LazyThunk(_)
                    | ValueView::Nil
                    | ValueView::Package(_)
            ) || inner.is_regex_shape()
                // The place of an element that does not exist yet reads as
                // undefined.
                || inner.is_hash_entry_ref_value()
                || inner
                    .seq_body_of()
                    .is_some_and(|body| body.awaits_vm_reify())
        }) || crate::value::gist::str_needs_dispatch(v)
            || crate::Interpreter::list_str_needs_interpreter(v)
    }) {
        return None;
    }
    let parts: Vec<String> = items.iter().map(Value::to_str_context).collect();
    Some(Value::str(crate::builtins::str_prim::join(&parts, sep)))
}

/// `Array.default`: the value an unassigned element reads as. A
/// value-carried `is default(...)` takes priority over the type default, so
/// it survives raw-parameter binding and list construction.
// Cost: O(1).
pub(crate) fn default(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    match target.view() {
        // A native `array` has no such method.
        ValueView::Array(..) if super::positional::is_native_array(target) => None,
        ValueView::Array(a, _) => Some(Ok(a
            .default
            .as_deref()
            .cloned()
            .map(Value::deitemize_element)
            // A typed container's default is its element type (`my Int @a`).
            .or_else(|| {
                a.value_type
                    .as_deref()
                    // Of a coercion type (`my Int() @a`), its target.
                    .map(|t| crate::type_smiley::split_coercion(t).map_or(t, |(target, _)| target))
                    .map(|t| Value::package(crate::symbol::Symbol::intern(t)))
            })
            .unwrap_or_else(|| Value::package(crate::symbol::wk::any())))),
        _ => None,
    }
}
