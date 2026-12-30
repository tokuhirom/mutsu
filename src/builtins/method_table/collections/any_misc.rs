//! `Any.serial`, `Any.batch` and `List.chrs` (ADR-11276 slice 3C remainder,
//! #12389 item 4). Each handler is the one body the cascade's arm calls too.

use super::{Handler, MethodRow, RowFlags};
use crate::value::JunctionKind;

macro_rules! junction_row {
    ($name:literal, $handler:ident) => {
        MethodRow {
            owner: "Any",
            name: $name,
            arity: 0,
            handler: Handler::Interp($handler),
            flags: RowFlags::TYPE_OBJECT_OK.or(RowFlags::CONSUMES),
            named: &[],
        }
    };
}
use crate::builtins::method_table::Named;
use crate::value::{RuntimeError, Value, ValueView};

pub(super) static ROWS: &[MethodRow] = &[
    // `Any.any`/`all`/`one`/`none`: a junction of the receiver's list
    // (ADR-11276 §9.134); a type object is a one-item list.
    junction_row!("any", any),
    junction_row!("all", all),
    junction_row!("one", one),
    junction_row!("none", none),
    // `Any.tree`: an `Iterable`'s elements treed level by level, any other
    // value itself (ADR-11276 §9.112).
    MethodRow {
        owner: "Any",
        name: "tree",
        arity: 0,
        handler: Handler::Pure(tree),
        flags: RowFlags::TYPE_OBJECT_OK.or(RowFlags::CONSUMES),
        named: &[],
    },
    // `Any.nl-out`: the default newline separator, which `IO::Handle`
    // overrides with its own.
    MethodRow {
        owner: "Any",
        name: "nl-out",
        arity: 0,
        handler: Handler::Pure(nl_out),
        flags: RowFlags::TYPE_OBJECT_OK,
        named: &[],
    },
    // `$!.pending` (S04): the unhandled `Failure`s of the program. Rakudo has
    // no such method; mutsu answers it on any receiver, as `$!` may hold an
    // exception or nothing (`roast/S04-exceptions/pending.t`).
    MethodRow {
        owner: "Any",
        name: "pending",
        arity: 0,
        handler: Handler::Pure(pending),
        flags: RowFlags::TYPE_OBJECT_OK,
        named: &[],
    },
    MethodRow {
        owner: "Any",
        name: "serial",
        arity: 0,
        handler: Handler::Pure(serial),
        flags: RowFlags::TYPE_OBJECT_OK,
        named: &[],
    },
    MethodRow {
        owner: "Any",
        name: "batch",
        arity: 1,
        handler: Handler::Narrow(batch),
        flags: RowFlags::LIVE_VIEW
            .or(RowFlags::CONSUMES)
            .or(RowFlags::ANY_ARGS)
            .or(RowFlags::DEFINITE_MULTI),
        named: &[],
    },
    // `batch(:$elems!)`, Rakudo's named candidate (ADR-11276 §9.100).
    MethodRow {
        owner: "Any",
        name: "batch",
        arity: 0,
        handler: Handler::Named(batch_elems),
        flags: RowFlags::LIVE_VIEW
            .or(RowFlags::CONSUMES)
            .or(RowFlags::DEFINITE_MULTI),
        named: &["elems"],
    },
    MethodRow {
        owner: "List",
        name: "Supply",
        arity: 0,
        handler: Handler::Narrow(supply),
        flags: RowFlags::RANDOM,
        named: &[],
    },
    // `Any.chrs` is `self.list.chrs`: a number, a numeric string, a `Range`
    // or a `Seq` reaches it (ADR-11276 §9.112).
    MethodRow {
        owner: "Any",
        name: "chrs",
        arity: 0,
        handler: Handler::Pure(chrs),
        flags: RowFlags::NONE,
        named: &[],
    },
    // `Cool` declares it too (`self.list.chrs`).
    MethodRow {
        owner: "Cool",
        name: "chrs",
        arity: 0,
        handler: Handler::Pure(chrs),
        flags: RowFlags::CONSUMES,
        named: &[],
    },
    MethodRow {
        owner: "List",
        name: "chrs",
        arity: 0,
        handler: Handler::Pure(chrs),
        flags: RowFlags::NONE,
        named: &[],
    },
];

/// `Any.serial`: an ordinary value is already its own serial (non-parallel)
/// form, so it answers the invocant's *value* (like `.self`, issue #8490).
/// Only a hyper/race pipeline has a distinct serial form, which the hyper
/// method dispatch handles before reaching here.
// Cost: O(1).
pub(crate) fn serial(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(target.clone().deitemize_element())
}

/// `List.chrs`: the string of the characters whose codepoints the elements
/// (or the range's integers, or the lone invocant) name.
// Cost: O(e), e = elements of the invocant list.
pub(crate) fn chrs(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    // `Any` has the proto alone: only a `Cool` and a list have a candidate.
    let type_name = crate::runtime::methods_signature_errors::builtin_receiver_type_name(target);
    let is_a = |class| crate::runtime::Interpreter::type_matches(class, &type_name);
    if crate::runtime::Interpreter::is_builtin_type(&type_name)
        && !target.is_nil()
        && !target.is_match_instance()
        && !matches!(target.view(), ValueView::Enum { .. })
        && !is_a("Cool")
        && !is_a("List")
    {
        return Err(
            crate::runtime::methods_signature_errors::make_no_candidates_error("chrs", target, &[]),
        );
    }
    if matches!(target.view(), ValueView::Package(_)) {
        return Err(
            crate::runtime::methods_signature_errors::builtin_method_no_match(target, "chrs", &[]),
        );
    }
    let val_to_i64 = |v: &Value| -> Result<i64, RuntimeError> {
        // An `IntStr` (`<67 97>` elements) reads as its integer part.
        let v = crate::value::rat_parts::unwrap_mixin(v.deref_container());
        Ok(match v.view() {
            ValueView::Int(i) => i,
            ValueView::Bool(b) => i64::from(b),
            ValueView::BigInt(n) => return Err(RuntimeError::cannot_unbox_bigint(n.bits())),
            ValueView::Num(f) => f as i64,
            ValueView::Enum { .. } => crate::runtime::to_int(&v),
            ValueView::Str(s) => match crate::runtime::str_numeric::parse_raku_str_to_numeric(&s) {
                Some(number) => match number.view() {
                    ValueView::Int(i) => i,
                    ValueView::BigInt(n) => {
                        return Err(RuntimeError::cannot_unbox_bigint(n.bits()));
                    }
                    _ => {
                        return Err(RuntimeError::new(format!(
                            "This type cannot unbox to a native integer: P6opaque, {}",
                            crate::value::what_type_name(&number)
                        )));
                    }
                },
                None => 0,
            },
            _ => 0,
        })
    };
    // A string that is no number names no codepoint (`"a".chrs`).
    let no_number = |elem: &Value| -> Option<Value> {
        let elem = crate::value::rat_parts::unwrap_mixin(elem.deref_container());
        let ValueView::Str(s) = elem.view() else {
            return None;
        };
        crate::runtime::str_numeric::parse_raku_str_to_numeric(&s)
            .is_none()
            .then(|| crate::builtins::methods_0arg::str_numeric_failure(&s))
    };
    // An element that is neither an `Int` nor a `Str` (a `Match`, a `Rat`,
    // ...) cannot be converted: `chrs` answers a `Failure` (#13195).
    let refused = |elems: &[Value]| -> Option<Value> {
        elems.iter().enumerate().find_map(|(index, elem)| {
            if let Some(failure) = no_number(elem) {
                return Some(failure);
            }
            // An element may be a variable's container (`(111, $a).chrs`).
            let elem = elem.deref_container();
            // An `IntStr` is an `Int` (and a `Str`); `RatStr`/`NumStr` are neither.
            let base = match elem.view() {
                ValueView::Mixin(inner, _) if matches!(inner.view(), ValueView::Int(_)) => {
                    inner.as_ref().clone()
                }
                _ => elem.clone(),
            };
            (!matches!(
                base.view(),
                ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Bool(_)
                    | ValueView::Str(_)
                    | ValueView::Enum { .. }
            ))
            .then(|| {
                RuntimeError::type_check_operation_failure(
                    &format!("converting element #{index} to .chr"),
                    elem.clone(),
                    "Int",
                )
            })
        })
    };
    let elements = match target.view() {
        ValueView::Seq(items) => items.to_vec(),
        // A list in a Scalar (`$(65, 66).chrs`) is read like any other.
        _ => match target.as_list_items() {
            Some(items) => items.to_vec(),
            None => crate::runtime::utils::value_to_list(target),
        },
    };
    if let Some(failure) = refused(&elements) {
        return Ok(failure);
    }
    let items = elements
        .iter()
        .map(&val_to_i64)
        .collect::<Result<Vec<i64>, _>>()?;
    let mut s = String::with_capacity(items.len());
    for &code in &items {
        // A literal U+10FFFD is escaped (ADR-17800).
        crate::grapheme_break::push_codepoint(
            &mut s,
            crate::builtins::str_prim::codepoint::chr_char(code)?,
        );
    }
    Ok(Value::str(crate::builtins::nfc(s)))
}

/// `Any.batch(N)` and the named `.batch(:elems(N))`: the invocant's elements in
/// sublists of at most `N`. An `Array` batches lazily through a live cursor
/// (`Rakudo::Iterator.Batch`); a `Blob`/`Buf` batches its element values.
// Cost: O(1) per call on an Array (lazy, `ListGen::Batch`), O(n) per batch
// pulled; O(e) on any other invocant, e = elements (decomposed, then chunked
// eagerly; a lazy invocant throws X::Cannot::Lazy before reaching here).
pub(crate) fn batch(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let [arg] = args else { return None };
    let n = match arg.view() {
        ValueView::Int(i) => i,
        ValueView::Mixin(inner, _) if crate::value::types::is_built_in_number(inner) => {
            inner.to_f64() as i64
        }
        ValueView::Pair(key, val) if key == "elems" || key == "batch" => val.to_f64() as i64,
        _ => return None,
    };
    if n < 1 {
        let message =
            format!("Batching sublist length is out of range. Is: {n}, should be in 1..^Inf");
        let mut attrs = std::collections::HashMap::new();
        attrs.insert(
            "what".to_string(),
            Value::str_from("Batching sublist length"),
        );
        attrs.insert("got".to_string(), Value::int(n));
        attrs.insert("range".to_string(), Value::str_from("1..^Inf"));
        attrs.insert("message".to_string(), Value::str(message.clone()));
        let ex = Value::make_instance(crate::sym!("X::OutOfRange"), attrs);
        let mut err = RuntimeError::new(message);
        err.exception = Some(Box::new(ex));
        return Some(Err(err));
    }
    let n = n as usize;
    let viewed = match target.view() {
        ValueView::Seq(body) => body.take_viewed_array(),
        _ => None,
    };
    let cells = viewed.as_ref().is_some_and(|(_, cells)| *cells);
    let target = viewed.as_ref().map_or(target, |(array, _)| array);
    if let ValueView::Array(_, kind) = target.view()
        && !kind.is_shaped()
    {
        return Some(Ok(Value::seq_list_gen(
            crate::value::ListGen::batch(target.clone(), n, cells),
            false,
        )));
    }
    let items = crate::runtime::Interpreter::buf_as_byte_items(target)
        .unwrap_or_else(|| crate::runtime::value_to_list_for_receiver(target));
    let batches: Vec<Value> = items
        .chunks(n)
        .map(|chunk| Value::array(chunk.to_vec()))
        .collect();
    Some(Ok(Value::seq(batches)))
}

/// `Any.batch(:$elems!)`: as [`batch`] with the named size. Without `:elems`
/// no candidate binds (`.batch()` is `X::Multi::NoMatch` in Rakudo).
// Cost: as `batch`.
fn batch_elems(
    target: &Value,
    _args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let Some(elems) = named.get("elems") else {
        return Some(Err(
            crate::runtime::methods_signature_errors::builtin_method_no_match(
                target, "batch", _args,
            ),
        ));
    };
    batch(target, &[Value::pair("elems".to_string(), elems.clone())])
}

/// `List.Supply`: a (non-live) `Supply` that emits the invocant's elements.
// Cost: O(e), e = elements of the invocant (a range is expanded through
// `value_to_list`, which caps it).
fn supply(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    supply_of(target).map(Ok)
}

/// The `Supply` of `target`'s elements, or `None` for a lazy list or a
/// `Channel`, which the interpreter drains.
// Cost: O(e), e = elements of the invocant.
pub(crate) fn supply_of(target: &Value) -> Option<Value> {
    if matches!(
        target.view(),
        ValueView::LazyList(_) | ValueView::Channel(_)
    ) {
        return None;
    }
    let values = match target.view() {
        ValueView::Array(items, ..) => items.to_vec(),
        ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
            items.to_vec()
        }
        // Route Range-family sources through `value_to_list`, which caps at
        // `MAX_RANGE_EXPAND` instead of expanding `(a..=i64::MAX)` directly
        // (`(1..Inf).Supply` once `capacity overflow`-panicked).
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. } => crate::runtime::utils::value_to_list(target),
        _ => crate::runtime::Interpreter::buf_as_byte_items(target)
            .unwrap_or_else(|| vec![target.clone()]),
    };
    // `Supply.from-list(self.list)`.
    let values = values
        .into_iter()
        .map(crate::runtime::Interpreter::as_supplied_item)
        .collect();
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("values".to_string(), Value::array(values));
    attrs.insert("taps".to_string(), Value::array(Vec::new()));
    attrs.insert("live".to_string(), Value::FALSE);
    Some(Value::make_instance(crate::sym!("Supply"), attrs))
}

/// `Any.tree`: every level of the receiver's elements as a `Seq`, a
/// non-`Iterable` receiver itself.
// Cost: O(1) on an Array (a lazy `ListGen::Tree`); O(e) on a Seq, Slip, Hash
// or Range, e = elements of the first level.
fn tree(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(crate::value::flat::tree_to_depth(target, usize::MAX))
}

/// A junction of `kind` over `target`'s list. A list held in a scalar
/// (`my $l = (1, 2); $l.any`) is the list, not one item of it. An object of a
/// class that is `Positional` or `Iterable` (a `CArray`, a user collection) is
/// its `.list`, as `Any.all` is `self.list.all`.
// Cost: O(n) plus one `.list` call for such an object, n = elements of the list.
fn junction_of(
    i: &mut crate::runtime::Interpreter,
    kind: JunctionKind,
    target: &Value,
) -> Option<Result<Value, RuntimeError>> {
    let target = target.clone().deitemize_for_sigil_bind();
    // An `Iterable` object is iterated, not listed: `Any.all` reads its
    // `.iterator` (the `.list` of an `Iterable`-only object is itself).
    if matches!(
        target.view(),
        ValueView::Instance { .. } | ValueView::Mixin(..)
    ) && i.type_matches_value("Iterable", &target)
        && matches!(target.view(), ValueView::Instance { class_name, .. }
            if i.has_user_method_including_role(class_name.as_str(), "iterator"))
    {
        return Some(
            i.drive_user_iterator_items(&target)
                .map(|items| Value::junction(kind, items)),
        );
    }
    let target = if matches!(
        target.view(),
        ValueView::Instance { .. } | ValueView::Mixin(..)
    ) && (i.type_matches_value("Positional", &target)
        || i.type_matches_value("Iterable", &target))
    {
        match i.call_method_with_values(target, "list", Vec::new()) {
            Ok(list) => list,
            Err(err) => return Some(Err(err)),
        }
    } else {
        target
    };
    Some(Ok(Value::junction(
        kind,
        crate::runtime::Interpreter::value_to_list(&target)
            .into_iter()
            .map(Value::deitemize_element)
            .collect(),
    )))
}

// Cost: O(n), n = elements of the receiver's list.
fn any(
    i: &mut crate::runtime::Interpreter,
    t: &Value,
    _: &[Value],
    _: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    junction_of(i, JunctionKind::Any, t)
}

// Cost: O(n), n = elements of the receiver's list.
fn all(
    i: &mut crate::runtime::Interpreter,
    t: &Value,
    _: &[Value],
    _: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    junction_of(i, JunctionKind::All, t)
}

// Cost: O(n), n = elements of the receiver's list.
fn one(
    i: &mut crate::runtime::Interpreter,
    t: &Value,
    _: &[Value],
    _: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    junction_of(i, JunctionKind::One, t)
}

// Cost: O(n), n = elements of the receiver's list.
fn none(
    i: &mut crate::runtime::Interpreter,
    t: &Value,
    _: &[Value],
    _: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    junction_of(i, JunctionKind::None, t)
}

/// `Any.nl-out`.
// Cost: O(1).
pub(super) fn nl_out(_target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(Value::str_from("\n"))
}

/// `pending`: a list of the `Failure`s not yet handled.
// Cost: O(f), f = pending failures.
pub(super) fn pending(_target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(Value::array_with_kind(
        crate::gc::Gc::new(crate::value::ArrayData::new(
            crate::value::get_pending_failures(),
        )),
        crate::value::ArrayKind::List,
    ))
}
