//! `List.rotate` and `Array.rotate` (ADR-11276 §9.67): not a mutator, `rotate`
//! answers a new `Seq` and leaves the receiver alone, so the row is a plain
//! `Handler::Narrow` and needs no `ReceiverPlace`.

use super::{Handler, MethodRow, RowFlags};
use crate::value::{RuntimeError, Value, ValueView};

/// Slurpy from zero: a call with too many arguments gets Rakudo's arity error
/// from the handler instead of "No such method".
pub(super) static ROWS: &[MethodRow] = &[row("List"), row("Array")];

const fn row(owner: &'static str) -> MethodRow {
    MethodRow {
        owner,
        name: "rotate",
        arity: 0,
        handler: Handler::Narrow(rotate),
        flags: RowFlags::SLURPY,
        named: &[],
    }
}

// Cost: see [`rotate_value`].
fn rotate(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    Some(rotate_value(target, args))
}

/// How far `.rotate($by)` turns the list: `$by` as an `Int(Cool)`.
// Cost: O(1) for a number, O(c) to parse a string of c chars.
fn rotate_count(by: &Value) -> i64 {
    match by.view() {
        ValueView::Int(i) => i,
        ValueView::Num(n) => n as i64,
        ValueView::Rat(n, d) if d != 0 => n / d,
        ValueView::BigRat(n, d) if d != &num_bigint::BigInt::from(0) => {
            use num_traits::ToPrimitive;
            (n / d).to_i64().unwrap_or(1)
        }
        ValueView::Bool(b) => i64::from(b),
        _ => by.to_string_value().parse::<i64>().unwrap_or(1),
    }
}

/// Whether `method` with `args` is `Seq.rotate(0)`, which answers the `Seq`
/// itself without taking its iterator (rakudo 2026.12).
// Cost: O(1) for any other method; see [`rotate_count`].
pub(crate) fn is_seq_rotate_by_zero(target: &Value, method: &str, args: &[Value]) -> bool {
    method == "rotate"
        && matches!(target.view(), ValueView::Seq(_) | ValueView::LazyList(_))
        && matches!(args, [by] if rotate_count(&by.deref_container()) == 0)
}

/// The one implementation of `rotate`, shared by the row and the cascade's arm.
// Cost: O(e), e = elements of the invocant (copied, then placed at their
// rotated index).
pub(crate) fn rotate_value(target: &Value, args: &[Value]) -> Result<Value, RuntimeError> {
    let mut positional = args
        .iter()
        .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)));
    let by = positional.next();
    let extra = positional.count();
    if extra > 0 {
        return Err(RuntimeError::new(format!(
            "Too many positionals passed; expected 1 or 2 arguments but got {}",
            extra + 2
        )));
    }
    // Multi-dim shaped arrays cannot be rotated
    if let ValueView::Array(_, kind) = target.view()
        && kind.is_shaped()
        && let Some(shape) = crate::runtime::utils::shaped_array_shape(target)
        && shape.len() > 1
    {
        return Err(RuntimeError::illegal_on_fixed_dimension_array("rotate"));
    }
    if let Some(refusal) = crate::builtins::method_table::lazy_refusal::rotate(target) {
        return Err(refusal);
    }
    let items = if let Some(list_items) = target.as_list_items() {
        crate::value::quanthash_weights::unlinked_listing(target, list_items)
            .unwrap_or_else(|| list_items.to_vec())
    } else {
        match target.view() {
            ValueView::Capture { positional, .. } => positional.clone(),
            ValueView::LazyList(ll) => ll.cache.lock().unwrap().clone().unwrap_or_default(),
            // Unlike `.reverse`, `.rotate` is NOT defined on `Any` in Rakudo
            // (only on List/Array/Buf), so a non-Iterable invocant is a
            // method-not-found error, not a silent `Nil`.
            _ => {
                return Err(crate::runtime::did_you_mean::method_not_found(
                    "rotate",
                    &crate::value::types::what_type_name(target),
                ));
            }
        }
    };
    if items.is_empty() {
        return Ok(Value::seq(Vec::new()));
    }
    let len = items.len() as i64;
    let by = by.map_or(1, rotate_count);
    let shift = ((by % len) + len) % len;
    let mut out = vec![Value::NIL; items.len()];
    for (i, item) in items.into_iter().enumerate() {
        let dst = ((i as i64 + len - shift) % len) as usize;
        out[dst] = item;
    }
    Ok(Value::seq(out))
}
