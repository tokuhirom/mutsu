//! `Blob`'s and `Buf`'s `allocate`, `encoding`, `chars` and `codes` (ADR-11276 §9.163),
//! which `call_method_with_values` answered by name for any buffer class.
//!
//! As in `blob.rs`, each row is registered once for `Blob` and once for `Buf`
//! (Rakudo composes the `Blob` role into both, and into the encoding buffers,
//! which share `Blob`'s shape).

use super::{Handler, MethodRow, Named, RowFlags};
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

macro_rules! both {
    ($name:literal, $arity:literal, $flags:expr, $handler:expr) => {
        [
            MethodRow {
                owner: "Blob",
                name: $name,
                arity: $arity,
                handler: $handler,
                flags: $flags,
                named: &[],
            },
            MethodRow {
                owner: "Buf",
                name: $name,
                arity: $arity,
                handler: $handler,
                flags: $flags,
                named: &[],
            },
        ]
    };
}

/// The fill may be any value, a buffer included (`Buf.allocate(3, $blob)`).
const ALLOCATE: RowFlags = RowFlags::TYPE_OBJECT_OK
    .or(RowFlags::ANY_ARGS)
    .or(RowFlags::OBJECT_ARGS);

pub(super) static ROWS: &[MethodRow] = &{
    let [a1, b1] = both!("allocate", 1, ALLOCATE, Handler::Interp(allocate));
    let [a2, b2] = both!("allocate", 2, ALLOCATE, Handler::Interp(allocate));
    let [e1, e2] = both!(
        "encoding",
        0,
        RowFlags::TYPE_OBJECT_OK,
        Handler::Narrow(encoding)
    );
    let [c1, c2] = both!("chars", 0, RowFlags::NONE, Handler::Narrow(chars));
    let [d1, d2] = both!("codes", 0, RowFlags::NONE, Handler::Narrow(codes));
    [a1, b1, a2, b2, e1, e2, c1, c2, d1, d2]
};

/// `Blob.allocate($elems, $fill?)`: a buffer of the type object's class with
/// `$elems` elements, zero or the fill (a value, or a list or buffer cycled
/// through). Every candidate is `Blob:U:`, so an instance matches none.
// Cost: O(n), n = the elements allocated.
fn allocate(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let defined_int = |v: &Value| {
        crate::runtime::buf_elements::is_int(v.descalarize())
            && !crate::runtime::buf_elements::is_type_object(v.descalarize())
    };
    let name = match target.view() {
        ValueView::Package(name) if args.first().is_some_and(defined_int) => name,
        _ => {
            return Some(Err(
                crate::runtime::methods_signature_errors::builtin_method_no_match(
                    target, "allocate", args,
                ),
            ));
        }
    };
    Some(interp.buf_allocate(name, args))
}

/// `Blob.encoding`: the encoding of an encoding buffer (`utf8` is `utf-8`),
/// `Any` for every other buffer, type object or instance.
// Cost: O(1).
fn encoding(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let class = match target.view() {
        ValueView::Package(name) => name,
        ValueView::Instance { class_name, .. } => class_name,
        _ => return None,
    };
    Some(Ok(match class.as_str() {
        "utf8" => Value::str("utf-8".to_string()),
        "utf16" => Value::str("utf-16".to_string()),
        _ => Value::package(crate::symbol::wk::any()),
    }))
}

/// `Blob.chars`: a buffer is not a string, so it throws `X::Buf::AsStr`.
// Cost: O(1).
fn chars(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    Some(Err(Interpreter::buf_as_str_error(target, "chars")))
}

/// `Blob.codes`: refused as [`chars`] is.
// Cost: O(1).
fn codes(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    Some(Err(Interpreter::buf_as_str_error(target, "codes")))
}
