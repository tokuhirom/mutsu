//! The result of a hyper over a `Buf`/`Blob`: a hyper method call (#21517),
//! a prefix or infix hyper operator, `deepmap` (#21538).

use crate::symbol::Symbol;
use crate::value::{Value, ValueView};

/// A buffer of `class_name` holding `results`, when each result is one a
/// buffer stores: rakudo rebuilds a hyper over a buffer with the receiver's
/// type (`Buf.new(1,2)».succ` is `Buf.new(2,3)`), and answers a `List` when
/// that construction fails (`».Str`, `».Num`). A `Bool` stores as its `Int`;
/// an out-of-range `Int` wraps as any buffer store does. A result held in a
/// container (a `deepmap` leaf) is read through it.
// Cost: O(n), n = results.
pub(crate) fn buf_from_hyper_results(class_name: Symbol, results: &[Value]) -> Option<Value> {
    let elems = results
        .iter()
        .map(|v| v.deref_container())
        .map(|v| match v.view() {
            ValueView::Int(_) | ValueView::BigInt(_) => Some(v.clone()),
            ValueView::Bool(b) => Some(Value::int(i64::from(b))),
            _ => None,
        })
        .collect::<Option<Vec<Value>>>()?;
    Some(super::make_buf(class_name, elems))
}

/// The class of `v` when it is a `Buf`/`Blob` a hyper rebuilds with its own
/// type, with its elements.
// Cost: O(n), n = elements copied out.
pub(crate) fn buf_hyper_operand(v: &Value) -> Option<(Symbol, Vec<Value>)> {
    let v = v.deref_container();
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = v.view()
    else {
        return None;
    };
    if !crate::value::buf_class_names::is_buf_or_blob_class(&class_name.resolve()) {
        return None;
    }
    Some((class_name, super::buf_elems_or_empty(&attributes)))
}

/// The result of a hyper over a buffer of `class_name`: that buffer when every
/// result is storable, else a plain `List` of the results (`Buf.new(1,2) »~»
/// "a"` is `("1a", "2a")`), as rakudo answers.
// Cost: O(n), n = results.
pub(crate) fn buf_hyper_result(class_name: Symbol, results: Vec<Value>) -> Value {
    buf_from_hyper_results(class_name, &results).unwrap_or_else(|| {
        Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(results)),
            crate::value::ArrayKind::List,
        )
    })
}
