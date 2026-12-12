//! The result of a hyper method call over a `Buf`/`Blob` (#21517).

use crate::symbol::Symbol;
use crate::value::{Value, ValueView};

/// A buffer of `class_name` holding `results`, when each result is one a
/// buffer stores: rakudo rebuilds a hyper over a buffer with the receiver's
/// type (`Buf.new(1,2)».succ` is `Buf.new(2,3)`), and answers a `List` when
/// that construction fails (`».Str`, `».Num`). A `Bool` stores as its `Int`;
/// an out-of-range `Int` wraps as any buffer store does.
// Cost: O(n), n = results.
pub(crate) fn buf_from_hyper_results(class_name: Symbol, results: &[Value]) -> Option<Value> {
    let elems = results
        .iter()
        .map(|v| match v.view() {
            ValueView::Int(_) | ValueView::BigInt(_) => Some(v.clone()),
            ValueView::Bool(b) => Some(Value::int(i64::from(b))),
            _ => None,
        })
        .collect::<Option<Vec<Value>>>()?;
    Some(super::make_buf(class_name, elems))
}
