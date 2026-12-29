//! The `Buf` mutators (ADR-11276 §8.3, slice 3F remainder): `push`, `append`,
//! `unshift`, `prepend`, `pop`, `shift`, `splice` and `reallocate`.
//!
//! Rakudo declares them on `Buf`. `Blob` declares only the protos of `push`,
//! `append`, `unshift` and `prepend`, whose candidates all want a `Buf:D`, so
//! a `Blob` or encoding-buffer receiver gets `X::Multi::NoMatch` from `Blob`'s
//! rows here and no row at all for `pop`, `shift` and `reallocate`
//! (`X::Method::NotFound`). The recognition table folds `Buf`/`Blob`/`utf8`
//! into one owner; what the rows add is the receiver's mutability.
//!
//! A named binding is written through the interpreter's by-name routines
//! (`buf_mutate_method`, `buf_pop_shift_splice`, `buf_reallocate`), which
//! re-seat the binding through its shared cell. A receiver with no name (an
//! accessor's result, an element, a chained call such as
//! `Buf.new($s.encode).append($body)`) has no binding to re-seat: the edit
//! goes through the buffer's shared storage alone.

use crate::builtins::method_table::{Handler, MethodRow, Named, ReceiverPlace, RowFlags};
use crate::runtime::{BufOp, Interpreter};
use crate::value::value_buf::{
    buf_attrs_extended, buf_elem_at, buf_elems_or_empty, buf_len_or_zero, make_buf, pop_buf_elem,
    shift_buf_elem,
};
use crate::value::{RuntimeError, Value, ValueView};

macro_rules! row {
    ($name:literal, $handler:ident) => {
        MethodRow {
            owner: "Buf",
            name: $name,
            arity: 0,
            handler: Handler::Mut($handler),
            flags: RowFlags::SLURPY,
            named: &[],
        }
    };
}

/// A `Blob` proto with no candidate for a `Blob:D` invocant.
macro_rules! blob_row {
    ($name:literal, $handler:ident) => {
        MethodRow {
            owner: "Blob",
            name: $name,
            arity: 0,
            handler: Handler::Mut($handler),
            flags: RowFlags::SLURPY,
            named: &[],
        }
    };
}

/// Every row is slurpy from zero arguments, as the `Array` mutators are.
pub(super) static ROWS: &[MethodRow] = &[
    row!("push", push_row),
    row!("append", append_row),
    row!("unshift", unshift_row),
    row!("prepend", prepend_row),
    row!("pop", pop_row),
    row!("shift", shift_row),
    row!("splice", splice_row),
    row!("reallocate", reallocate_row),
    row!("STORE", store_row),
    blob_row!("push", blob_push_row),
    blob_row!("append", blob_append_row),
    blob_row!("unshift", blob_unshift_row),
    blob_row!("prepend", blob_prepend_row),
    MethodRow {
        owner: "Blob",
        name: "STORE",
        arity: 0,
        handler: Handler::Mut(blob_store_row),
        flags: RowFlags::SLURPY,
        named: &["INITIALIZE"],
    },
];

macro_rules! blob_handler {
    ($fn:ident, $method:literal) => {
        // Cost: O(a), a = arguments (their type names, for the message).
        fn $fn(
            interp: &mut Interpreter,
            place: &mut ReceiverPlace<'_>,
            args: &[Value],
            _named: Named<'_>,
        ) -> Option<Result<Value, RuntimeError>> {
            let ValueView::Instance { class_name, .. } = place.value().descalarize().view() else {
                return None;
            };
            let profile = interp.format_call_arg_profile(args);
            Some(Err(
                crate::runtime::methods_signature_errors::make_multi_no_match_error_detailed(
                    $method,
                    class_name.as_str(),
                    true,
                    &profile,
                    &[],
                ),
            ))
        }
    };
}

blob_handler!(blob_push_row, "push");
blob_handler!(blob_append_row, "append");
blob_handler!(blob_unshift_row, "unshift");
blob_handler!(blob_prepend_row, "prepend");

/// Each row passes its own [`BufOp`], so nothing below reads the method name
/// (ADR-11276 §9.218).
macro_rules! handler {
    ($fn:ident, $op:ident) => {
        // Cost: see `run`.
        fn $fn(
            interp: &mut Interpreter,
            place: &mut ReceiverPlace<'_>,
            args: &[Value],
            _named: Named<'_>,
        ) -> Option<Result<Value, RuntimeError>> {
            run(interp, place, BufOp::$op, args)
        }
    };
}

handler!(push_row, Push);
handler!(append_row, Append);
handler!(unshift_row, Unshift);
handler!(prepend_row, Prepend);
handler!(pop_row, Pop);
handler!(shift_row, Shift);
handler!(splice_row, Splice);
handler!(reallocate_row, Reallocate);

/// `Buf.STORE`: the one argument's elements replace the buffer's.
// Cost: O(n), n = elements stored.
fn store_row(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let target = place.value().descalarize().clone();
    match (target.view(), args) {
        (ValueView::Instance { .. }, [value]) => {
            Some(interp.buf_store(&target, value).map(|()| target))
        }
        _ => store_no_match(interp, &target, args),
    }
}

/// `Blob.STORE`: only a declaration (`:INITIALIZE`) puts elements into a
/// `Blob`; any other store is refused, as the value is immutable.
// Cost: O(e + n), e = elements held, n = elements stored.
fn blob_store_row(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let target = place.value().descalarize().clone();
    let (
        ValueView::Instance {
            class_name,
            attributes,
            ..
        },
        [value],
    ) = (target.view(), args)
    else {
        return store_no_match(interp, &target, args);
    };
    if !named.get("INITIALIZE").is_some_and(Value::truthy) {
        return Some(Err(interp.assignment_ro_error_for(target.clone())));
    }
    let more = match interp.buf_new_elements(class_name.as_str(), std::slice::from_ref(value)) {
        Ok(more) => more,
        Err(err) => return Some(Err(err)),
    };
    let mut elems = buf_elems_or_empty(&attributes);
    elems.extend(more);
    Some(Ok(make_buf(class_name, elems)))
}

/// A `STORE` no candidate takes: a type object, or not exactly one argument.
// Cost: O(a), a = arguments (their type names, for the message).
fn store_no_match(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    let (class_name, concrete) = match target.view() {
        ValueView::Instance { class_name, .. } => (class_name, true),
        ValueView::Package(name) => (name, false),
        _ => return None,
    };
    let profile = interp.format_call_arg_profile(args);
    Some(Err(
        crate::runtime::methods_signature_errors::make_multi_no_match_error_detailed(
            "STORE",
            class_name.as_str(),
            concrete,
            &profile,
            &[],
        ),
    ))
}

/// Apply `op` to the `Buf` the place holds.
// Cost: O(k) amortized for a push, append, unshift or prepend of k elements,
// O(1) amortized for a pop or shift, O(t + r + k) for a splice (t = elements
// after the r removed ones, k = new ones), O(g) for a reallocate adding g.
fn run(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    op: BufOp,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    let target = place.value().descalarize().clone();
    if !matches!(target.view(), ValueView::Instance { .. }) {
        return None;
    }
    if let Err(refused) = check_arguments(&target, op, args) {
        return Some(Err(refused));
    }
    let Some(name) = place.name().map(str::to_string) else {
        return by_value(interp, &target, op, args).map(|done| fail_type_check(interp, op, done));
    };
    let done = match op {
        BufOp::Reallocate => interp.buf_reallocate(&name, target, args),
        BufOp::Pop | BufOp::Shift | BufOp::Splice => {
            interp.buf_pop_shift_splice(&name, target, op, args.to_vec())
        }
        BufOp::Push | BufOp::Append | BufOp::Unshift | BufOp::Prepend => {
            interp.buf_mutate_method(&name, target, op, args.to_vec())
        }
    };
    Some(fail_type_check(interp, op, done))
}

/// Refuse the arguments no candidate of `op` binds: `pop` and `shift` take
/// none, `reallocate` one defined `Int`.
// Cost: O(a), a = arguments.
fn check_arguments(target: &Value, op: BufOp, args: &[Value]) -> Result<(), RuntimeError> {
    use crate::runtime::methods_signature_errors::builtin_method_no_match;
    match op {
        BufOp::Pop | BufOp::Shift if !args.is_empty() => {
            Err(builtin_method_no_match(target, op.name(), args))
        }
        BufOp::Reallocate => match args {
            [size] => match size.view() {
                ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Bool(_) => Ok(()),
                ValueView::Package(name) if name == crate::sym!("Int") => {
                    Err(RuntimeError::numeric_uninitialized("Int"))
                }
                _ if size.is_numeric() => Err(RuntimeError::new(format!(
                    "Type check failed in binding to parameter '$elements'; expected Int but got {} ({})",
                    crate::value::what_type_name(size),
                    crate::runtime::utils::gist_value(size),
                ))),
                _ => Ok(()),
            },
            _ => Ok(()),
        },
        _ => Ok(()),
    }
}

/// An element of the wrong type makes `push` and its kin answer a Failure,
/// with nothing stored, when it is the only argument; every other error is
/// thrown, that of an element of a list (`element #0`) included.
// Cost: O(m), m = chars of the message.
fn fail_type_check(
    interp: &Interpreter,
    op: BufOp,
    done: Result<Value, RuntimeError>,
) -> Result<Value, RuntimeError> {
    match done {
        Err(error)
            if op.growing_end().is_some()
                && error.message.starts_with("Type check failed in ")
                && !error
                    .message
                    .split(';')
                    .next()
                    .is_some_and(|what| what.contains(" element #")) =>
        {
            Ok(interp.fail_error_to_failure_value(&error))
        }
        done => done,
    }
}

/// The mutation of a receiver with no binding: a `Buf` is edited through its
/// shared storage, so whatever holds it sees the edit; an immutable buffer
/// answers a copy.
// Cost: as `run` for a `Buf`; O(e + k) for a copy, e = elements, k =
// arguments' elements.
fn by_value(
    interp: &mut Interpreter,
    target: &Value,
    op: BufOp,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Instance {
        class_name,
        attributes,
        id,
        ..
    } = target.view()
    else {
        return None;
    };
    if let Some(end) = op.growing_end() {
        let new_items = match interp.buf_growth(&attributes, class_name, op, end, args) {
            Ok(items) => items,
            Err(error) => return Some(Err(error)),
        };
        // Only the new elements are encoded; the existing ones are carried
        // across without being decoded to boxed `Value`s (#7680).
        //
        // A receiver that is a stored object -- an accessor's result
        // (`$obj.buffer.append(..)`), a hash or array element -- is the very
        // `Buf` its container holds, and rakudo mutates that object. The
        // buffer's storage is shared by every alias of it (the named path above
        // extends the same cell), so grow it in place. A `Blob` is immutable and
        // keeps the copy.
        if !crate::runtime::utils::is_blob_like_class(class_name.as_str()) {
            crate::value::value_buf::extend_buf_elems(&attributes, class_name, &new_items, end);
            return Some(Ok(Value::instance_sharing_cell(
                &attributes,
                class_name,
                id,
            )));
        }
        let attrs = buf_attrs_extended(&attributes, class_name, &new_items, end);
        return Some(Ok(Value::make_instance(class_name, attrs)));
    }
    let blob = crate::runtime::utils::is_blob_like_class(class_name.as_str());
    Some(match op {
        // A stored buffer reached through an accessor or an element: rakudo
        // removes from that very object, as `append` above adds to it.
        BufOp::Pop | BufOp::Shift if !blob => {
            let element = if op == BufOp::Pop {
                pop_buf_elem(&attributes)
            } else {
                shift_buf_elem(&attributes)
            };
            Ok(element
                .flatten()
                .unwrap_or_else(|| Interpreter::buf_empty_failure(op.name())))
        }
        BufOp::Reallocate if !blob => {
            let elems = args.first().map_or(0, crate::runtime::to_int) as usize;
            Interpreter::resize_buf_storage(&attributes, class_name, elems)
                .map(|()| Value::instance_sharing_cell(&attributes, class_name, id))
        }
        BufOp::Pop | BufOp::Shift => {
            let last = buf_len_or_zero(&attributes).checked_sub(1);
            let at = if op == BufOp::Pop { last } else { Some(0) };
            match at.and_then(|at| buf_elem_at(&attributes, at)) {
                Some(element) => Ok(element),
                None => Ok(Interpreter::buf_empty_failure(op.name())),
            }
        }
        BufOp::Reallocate => {
            let new_size = args.first().map_or(0, crate::runtime::to_int) as usize;
            let mut bytes = buf_elems_or_empty(&attributes);
            if let Err(e) = Interpreter::autoviv_resize(&mut bytes, new_size, Value::int(0)) {
                return Some(Err(e));
            }
            bytes.truncate(new_size);
            Ok(make_buf(class_name, bytes))
        }
        // A `splice` of a receiver with no binding (`write-uint32(...).splice(1)`,
        // an accessor's `Buf`): the removed elements are the answer, and a mutable
        // `Buf` loses them through its shared storage, as `append` above does. A
        // `Blob` is immutable and has no `splice`.
        BufOp::Splice if !blob => {
            let removed = interp
                .splice_buf_storage(target, class_name, &attributes, args)
                .map(|removed| make_buf(class_name, removed));
            interp.removed_or_failure(removed)
        }
        BufOp::Splice | BufOp::Push | BufOp::Append | BufOp::Unshift | BufOp::Prepend => {
            return None;
        }
    })
}
