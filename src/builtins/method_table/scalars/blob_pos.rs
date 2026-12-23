//! `Blob`'s and `Buf`'s `AT-POS` and `EXISTS-POS` (ADR-11276 §9.107).
//!
//! Rakudo declares both on the `Blob` role for `int`/`Int:D` positions, so
//! every buffer class has them; any other index reaches `Any`'s candidates,
//! which [`RowFlags::INDEX_ARG`] binds (`method_table::index_arg`). A `Buf`
//! is resizable: a position past its end reads `0`, where a `Blob` fails with
//! `X::OutOfRange`. A negative position is out of range for both. The
//! subscript opcode reads a buffer element through [`subscript_at`], so
//! `$blob[$i]` and `$blob.AT-POS($i)` cannot drift apart (#13312).

use super::{Handler, MethodRow, Named, RowFlags};
use crate::runtime::Interpreter;
use crate::value::value_buf::{buf_elem_at, buf_len_or_zero};
use crate::value::{RuntimeError, Value, ValueView};

const fn row(
    owner: &'static str,
    name: &'static str,
    handler: crate::builtins::method_table::NarrowFn,
) -> MethodRow {
    MethodRow {
        owner,
        name,
        arity: 1,
        handler: Handler::Narrow(handler),
        flags: RowFlags::INDEX_ARG,
        named: &[],
    }
}

pub(super) static ROWS: &[MethodRow] = &[
    row("Blob", "AT-POS", blob_at_pos),
    row("Buf", "AT-POS", buf_at_pos),
    row("Blob", "EXISTS-POS", exists_pos),
    row("Buf", "EXISTS-POS", exists_pos),
    assign_row("Blob"),
    assign_row("Buf"),
];

const fn assign_row(owner: &'static str) -> MethodRow {
    MethodRow {
        owner,
        name: "ASSIGN-POS",
        arity: 2,
        handler: Handler::Interp(assign_pos),
        flags: RowFlags::ANY_ARGS,
        named: &[],
    }
}

/// `$buf.ASSIGN-POS($i, $value)`: the store `$buf[$i] = $value` does. A `Blob`
/// refuses it, naming the element.
// Cost: O(1) amortized; O(i - e) past the end, e = elements.
fn assign_pos(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return None;
    };
    let [index, value] = args else {
        return None;
    };
    let pos = match position(&index.deref_container()) {
        Ok(pos) => pos,
        Err(e) => return Some(Err(e)),
    };
    if crate::runtime::utils::is_blob_like_class(class_name.as_str()) {
        return Some(Err(crate::runtime::buf_elements::blob_store_refusal(
            &attributes,
            Some(pos),
        )));
    }
    if pos < 0 {
        return Some(Err(crate::runtime::buf_elements::blob_out_of_range(
            &attributes,
            pos,
        )));
    }
    let element = interp.element_reference(target, &Value::int(pos), true)?;
    let value = value.deref_container();
    Some(
        match interp.assign_lvalue_container(&element, value.clone())? {
            Ok(_) => Ok(value),
            Err(e) => Err(e),
        },
    )
}

/// The position an `Int` index stands for; a big integer does not fit the
/// native `int` Rakudo's candidates bind it to.
// Cost: O(1).
fn position(arg: &Value) -> Result<i64, RuntimeError> {
    match arg.view() {
        ValueView::BigInt(n) => Err(RuntimeError::cannot_unbox_bigint(n.bits())),
        _ => Ok(arg.as_int().unwrap_or(0)),
    }
}

/// The element at `pos`, `past_end` reading what a position after the last
/// one holds (`Some(0)` for a resizable `Buf`, `None` to raise).
// Cost: O(1).
fn at_pos(
    target: &Value,
    args: &[Value],
    past_end: Option<i64>,
) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    let pos = match position(args.first()?) {
        Ok(pos) => pos,
        Err(e) => return Some(Err(e)),
    };
    Some(Ok(element_at(&attributes, pos, past_end)))
}

/// The element at `pos` of the buffer storage `attributes`, `past_end`
/// reading what a position after the last one holds; any other position is
/// an `X::OutOfRange` failure, as Rakudo's `AT-POS` returns.
// Cost: O(1).
fn element_at(attributes: &crate::value::InstanceAttrs, pos: i64, past_end: Option<i64>) -> Value {
    if pos >= 0
        && let Some(item) = buf_elem_at(attributes, pos as usize)
    {
        return item;
    }
    match past_end {
        Some(fill) if pos >= 0 => Value::int(fill),
        _ => RuntimeError::out_of_range_failure(
            "Index",
            Value::int(pos),
            &format!("0..{}", buf_len_or_zero(attributes) as i64 - 1),
        ),
    }
}

/// `$buffer[$pos]`: the `AT-POS` row's answer for a receiver whose shape is
/// `Blob` or `Buf` (a built-in buffer, an alias class such as `blob8`, a user
/// class composing a buffer role), or `None` for any other receiver.
// Cost: O(1).
pub(crate) fn subscript_at(target: &Value, pos: i64) -> Option<Value> {
    use crate::value::DispatchShape;
    let receiver = crate::builtins::method_table::Receiver::of_settled(target)?;
    let past_end = match receiver.shape {
        _ if receiver.type_object => return None,
        DispatchShape::Buf => Some(0),
        DispatchShape::Blob => None,
        _ => return None,
    };
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    Some(element_at(&attributes, pos, past_end))
}

/// `Blob.AT-POS`: the element, and an `X::OutOfRange` failure outside the buffer.
// Cost: O(1).
fn blob_at_pos(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    at_pos(target, args, None)
}

/// `Buf.AT-POS`: the element, `0` past the end, and an `X::OutOfRange`
/// failure for a negative position.
// Cost: O(1).
fn buf_at_pos(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    at_pos(target, args, Some(0))
}

/// `EXISTS-POS`: whether the position holds an element.
// Cost: O(1).
fn exists_pos(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    let pos = match position(args.first()?) {
        Ok(pos) => pos,
        Err(e) => return Some(Err(e)),
    };
    let elems = buf_len_or_zero(&attributes) as i64;
    Some(Ok(Value::truth((0..elems).contains(&pos))))
}
