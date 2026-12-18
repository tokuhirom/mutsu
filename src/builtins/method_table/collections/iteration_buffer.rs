//! `IterationBuffer`'s rows (ADR-11276 §9.121): `elems`, `AT-POS`, `BIND-POS`,
//! `push`, `unshift`, `append`, `prepend`, `clear`, `List`, `Slip`, `Seq` and
//! `iterator`, which Rakudo declares on `IterationBuffer`.
//!
//! An `IterationBuffer` is a view of a storage node (ADR-12700 §3.1); an
//! instance of a `VMArray`-REPR subclass keeps its elements in one attribute
//! ([`ITERATION_BUFFER_ITEMS`]). The class has no dispatch shape; the rows are
//! reached through their owner (`RowFlags::OWNER_ONLY`, `invoke_owner`) from the
//! instance dispatch, where the arms that answered them by name were, for a
//! buffer or an instance of a subclass whose class does not declare the method
//! itself (ValueList's throwing `BIND-POS`/`push`/... override them).

use super::super::{Handler, MethodRow, Named, RowFlags};
use crate::runtime::Interpreter;
use crate::runtime::nqp_ops_list::ITERATION_BUFFER_ITEMS;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

/// A row of `IterationBuffer` taking `$arity` positional arguments (and, with
/// `slurpy`, any number more).
macro_rules! row {
    ($name:literal, $arity:literal, $handler:expr) => {
        row!($name, $arity, $handler, RowFlags::OWNER_ONLY)
    };
    ($name:literal, $arity:literal, $handler:expr, slurpy) => {
        row!(
            $name,
            $arity,
            $handler,
            RowFlags::OWNER_ONLY.or(RowFlags::SLURPY)
        )
    };
    ($name:literal, $arity:literal, $handler:expr, $flags:expr) => {
        MethodRow {
            owner: "IterationBuffer",
            name: $name,
            arity: $arity,
            handler: $handler,
            flags: $flags,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    row!("elems", 0, Handler::Narrow(elems)),
    row!("AT-POS", 1, Handler::Narrow(at_pos)),
    row!("BIND-POS", 2, Handler::Narrow(bind_pos)),
    row!("push", 1, Handler::Narrow(push), slurpy),
    row!("unshift", 1, Handler::Narrow(unshift), slurpy),
    row!("append", 1, Handler::Narrow(append)),
    row!("prepend", 1, Handler::Narrow(prepend)),
    row!("clear", 0, Handler::Narrow(clear)),
    row!("List", 0, Handler::Narrow(list)),
    row!("Slip", 0, Handler::Narrow(slip)),
    row!("Seq", 0, Handler::Narrow(seq)),
    row!("iterator", 0, Handler::Interp(iterator)),
];

/// The elements of the list a buffer holds.
// Cost: O(n), n = elements (copied).
fn list_items(list: Option<&Value>) -> Vec<Value> {
    match list.map(Value::view) {
        Some(ValueView::Array(values, ..)) => values.to_vec(),
        Some(ValueView::Seq(values)) => values.to_vec(),
        Some(ValueView::Slip(values)) => values.to_vec(),
        _ => Vec::new(),
    }
}

/// A copy of the receiver's elements; `None` for a receiver that is no
/// instance.
// Cost: O(n), n = elements (copied).
fn items(target: &Value) -> Option<Vec<Value>> {
    if let Some(node) = view_node(target) {
        return Some(node.to_vec());
    }
    match target.view() {
        ValueView::Instance { attributes, .. } => {
            Some(list_items(attributes.as_map().get(ITERATION_BUFFER_ITEMS)))
        }
        _ => None,
    }
}

/// The storage node of an `IterationBuffer` (ADR-12700 §3.1: the type's own
/// values are views of a storage node); `None` for an instance of a
/// `VMArray`-REPR subclass, which keeps its elements in an attribute.
// Cost: O(1).
fn view_node(target: &Value) -> Option<crate::gc::Gc<crate::value::ArrayData>> {
    if !target.is_iteration_buffer_view() {
        return None;
    }
    match target.view() {
        ValueView::Array(data, _) => Some(data.clone()),
        _ => None,
    }
}

/// Whether the rows answer for `target`: an `IterationBuffer` (a storage
/// view) or an instance of a subclass of it.
// Cost: O(1).
fn is_buffer(target: &Value) -> bool {
    target.is_iteration_buffer_view() || matches!(target.view(), ValueView::Instance { .. })
}

/// Runs `f` over the receiver's element storage in place -- the same store,
/// and the same editor, as the `nqp::` list ops (`nqp::push`, `nqp::bindpos`,
/// ...) use on a buffer, so a `List` taken from the buffer earlier sees the
/// edit, as in Rakudo, where that `List`'s `$!reified` is the buffer itself.
/// `None` for a receiver that is no instance.
// Cost: O(1) plus f.
fn edit<R>(
    target: &Value,
    f: impl FnOnce(&mut Vec<Value>) -> R,
) -> Option<Result<R, RuntimeError>> {
    if !is_buffer(target) {
        return None;
    }
    Some(Interpreter::nqp_with_elems_mut("push", target, f))
}

/// Inserts `values` at the front of the receiver's element storage in place,
/// through `ArrayData`'s head-aware prepend (the same node [`edit`] edits).
/// `None` for a receiver that is no instance.
// Cost: O(a) amortized, a = values inserted.
fn edit_front(target: &Value, values: Vec<Value>) -> Option<Result<(), RuntimeError>> {
    if !is_buffer(target) {
        return None;
    }
    let mut values = Some(values);
    let done = crate::runtime::nqp_backing::with_nqp_backing_array(target, |array| {
        crate::runtime::nqp_backing::with_list_data_mut(array, |data| {
            data.prepend_values(values.take().unwrap_or_default());
        })
    })
    .flatten();
    if done.is_some() {
        return Some(Ok(()));
    }
    let values = values.unwrap_or_default();
    Some(Interpreter::nqp_with_elems_mut(
        "unshift",
        target,
        |items| {
            items.splice(0..0, values);
        },
    ))
}

/// The elements an `append`/`prepend` argument contributes: another buffer's
/// elements, or the argument as a list.
// Cost: O(n), n = elements.
// Cost: O(n), n = the argument buffer's elements (copied).
fn argument_items(value: &Value) -> Result<Vec<Value>, RuntimeError> {
    if let Some(node) = view_node(value) {
        return Ok(node.to_vec());
    }
    match value.view() {
        ValueView::Instance { attributes, .. }
            if attributes.as_map().contains_key(ITERATION_BUFFER_ITEMS) =>
        {
            Ok(list_items(attributes.as_map().get(ITERATION_BUFFER_ITEMS)))
        }
        // Rakudo's signature is `(IterationBuffer:D $buffer)`: any other
        // argument fails the parameter's type check.
        // TODO: an instance of a `P6opaque` subclass of `IterationBuffer`
        // passes rakudo's type check and fails on `nqp::elems` instead; this
        // narrow row has no class registry to tell it from any other object.
        _ => Err(
            crate::runtime::utils::typecheck_binding_parameter_with_hint(
                "$buffer",
                "IterationBuffer",
                value,
                &crate::runtime::utils::value_short_repr(value),
                None,
            ),
        ),
    }
}

fn mu() -> Value {
    Value::package(Symbol::intern("Mu"))
}

/// What a refused row reports, as MoarVM names the REPR op it hit first.
const ELEMS: &str = "elems";
const POSITIONAL: &str = "positional operations";

/// A class declared `is IterationBuffer` without `is repr('VMArray')` is
/// `P6opaque` (#17627): it inherits these methods, but each is an `nqp::` op
/// on `self` in Rakudo, which its REPR refuses (#17930). Such an instance is
/// the only receiver here without element storage that is not an
/// `IterationBuffer` itself (`create_instance` and the constructor seed the
/// storage for every `VMArray` class).
// Cost: O(1).
fn refuse_opaque(target: &Value, what: &str) -> Option<RuntimeError> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return None;
    };
    if attributes.as_map().contains_key(ITERATION_BUFFER_ITEMS) {
        return None;
    }
    if crate::value::value_buf::has_buf_elems(&attributes) {
        return None;
    }
    Some(RuntimeError::new(format!(
        "This type ({}) does not support {what}",
        crate::value::user_facing_type_name(&class_name.resolve())
    )))
}

/// `IterationBuffer.elems`.
// Cost: O(1).
fn elems(target: &Value, _args: &[Value]) -> Answer {
    if let Some(refused) = refuse_opaque(target, ELEMS) {
        return Some(Err(refused));
    }
    if !is_buffer(target) {
        return None;
    }
    let len = crate::runtime::nqp_ops_list::nqp_elems_len_of(target).unwrap_or(0);
    Some(Ok(Value::int(len as i64)))
}

/// `IterationBuffer.AT-POS($i)`: the element, `Mu` past the end. A negative
/// index counts from the end, as for every positional op on the VM array
/// (`nqp::atpos`).
// Cost: O(1).
fn at_pos(target: &Value, args: &[Value]) -> Answer {
    if let Some(refused) = refuse_opaque(target, POSITIONAL) {
        return Some(Err(refused));
    }
    if !is_buffer(target) {
        return None;
    }
    let len = crate::runtime::nqp_ops_list::nqp_elems_len_of(target).unwrap_or(0);
    let index =
        match crate::runtime::nqp_backing::resolve_index(crate::runtime::to_int(&args[0]), len) {
            Ok(index) => index,
            Err(e) => return Some(Err(e)),
        };
    // A null slot (a hole `setelems` or a bind past the end grew, #17662)
    // reads as `Mu`, as rakudo's `nqp::ifnull(nqp::atpos(...), Mu)` does.
    let hole =
        crate::runtime::nqp_backing::with_nqp_backing_array(target, |array| match array.view() {
            ValueView::Array(items, _) => {
                items.initialized.is_some() && index < items.len() && items.hole_at(index)
            }
            _ => false,
        })
        .unwrap_or(false);
    if hole {
        return Some(Ok(mu()));
    }
    Some(Ok(
        crate::runtime::nqp_ops_list::nqp_elem_at(target, index).unwrap_or_else(mu)
    ))
}

/// `IterationBuffer.BIND-POS($i, $value)`: binds the element, growing the
/// buffer with `Mu` up to it; a negative index counts from the end
/// (`nqp::bindpos`).
// Cost: O(1) amortized; O(i - n) when growing, i = index, n = elements.
fn bind_pos(target: &Value, args: &[Value]) -> Answer {
    if let Some(refused) = refuse_opaque(target, POSITIONAL) {
        return Some(Err(refused));
    }
    if !is_buffer(target) {
        return None;
    }
    Some(crate::runtime::nqp_backing::bind_elem(
        "BIND-POS",
        target,
        crate::runtime::to_int(&args[0]),
        args[1].clone(),
        mu(),
    ))
}

/// `IterationBuffer.push(*@values)`: answers the last value pushed.
// Cost: O(a) amortized, a = arguments.
fn push(target: &Value, args: &[Value]) -> Answer {
    if let Some(refused) = refuse_opaque(target, POSITIONAL) {
        return Some(Err(refused));
    }
    let pushed = edit(target, |items| items.extend(args.iter().cloned()))?;
    Some(pushed.map(|()| args.last().cloned().unwrap_or(Value::NIL)))
}

/// `IterationBuffer.unshift(*@values)`: answers the last value given. The
/// storage keeps front slack (`ArrayData`'s head offset), as MoarVM's VMArray
/// keeps a start offset.
// Cost: O(a) amortized, a = arguments.
fn unshift(target: &Value, args: &[Value]) -> Answer {
    if let Some(refused) = refuse_opaque(target, POSITIONAL) {
        return Some(Err(refused));
    }
    let unshifted = edit_front(target, args.to_vec())?;
    Some(unshifted.map(|()| args.last().cloned().unwrap_or(Value::NIL)))
}

/// `IterationBuffer.append(IterationBuffer:D $buffer)`: answers the buffer.
// Cost: O(a) amortized, a = elements appended.
fn append(target: &Value, args: &[Value]) -> Answer {
    if let Some(refused) = refuse_opaque(target, ELEMS) {
        return Some(Err(refused));
    }
    let appended = match argument_items(&args[0]) {
        Ok(items) => items,
        Err(err) => return Some(Err(err)),
    };
    let done = edit(target, |items| items.extend(appended))?;
    Some(done.map(|()| target.clone()))
}

/// `IterationBuffer.prepend(IterationBuffer:D $buffer)`: answers the buffer.
// Cost: O(a) amortized, a = elements prepended.
fn prepend(target: &Value, args: &[Value]) -> Answer {
    if let Some(refused) = refuse_opaque(target, POSITIONAL) {
        return Some(Err(refused));
    }
    let prepended = match argument_items(&args[0]) {
        Ok(items) => items,
        Err(err) => return Some(Err(err)),
    };
    let done = edit_front(target, prepended)?;
    Some(done.map(|()| target.clone()))
}

/// `IterationBuffer.clear`.
// Cost: O(n), n = elements (dropped).
fn clear(target: &Value, _args: &[Value]) -> Answer {
    if let Some(refused) = refuse_opaque(target, POSITIONAL) {
        return Some(Err(refused));
    }
    Some(edit(target, Vec::clear)?.map(|()| Value::NIL))
}

/// `IterationBuffer.List`.
// Cost: O(1) (shares the buffer's storage).
fn list(target: &Value, _args: &[Value]) -> Answer {
    if let Some(refused) = refuse_opaque(target, POSITIONAL) {
        return Some(Err(refused));
    }
    // The `List` views the buffer's own storage (Rakudo's `List` is built over
    // the `IterationBuffer` as its `$!reified`), so an in-place `nqp::push` /
    // `nqp::shift` on the buffer shows through a `List` taken earlier -- the
    // sliding window of `Sequence::Generator`'s `LambdaN`.
    if let Some(node) = view_node(target) {
        return Some(Ok(Value::array_with_kind(
            node,
            crate::value::ArrayKind::List,
        )));
    }
    if let ValueView::Instance { attributes, .. } = target.view()
        && let Some(ValueView::Array(data, _)) = attributes
            .as_map()
            .get(ITERATION_BUFFER_ITEMS)
            .map(Value::view)
    {
        return Some(Ok(Value::array_with_kind(
            data.clone(),
            crate::value::ArrayKind::List,
        )));
    }
    items(target).map(|items| Ok(Value::array(items)))
}

/// `IterationBuffer.Slip`: a Slip over the buffer's own storage (Rakudo
/// builds it with the buffer as its `$!reified`), so an element pushed later
/// shows through (ADR-17658).
// Cost: O(1) (shares the buffer's storage).
fn slip(target: &Value, _args: &[Value]) -> Answer {
    if let Some(refused) = refuse_opaque(target, POSITIONAL) {
        return Some(Err(refused));
    }
    if let Some(node) = view_node(target) {
        return Some(Ok(Value::slip_shared(node)));
    }
    if let ValueView::Instance { attributes, .. } = target.view()
        && let Some(ValueView::Array(data, _)) = attributes
            .as_map()
            .get(ITERATION_BUFFER_ITEMS)
            .map(Value::view)
    {
        return Some(Ok(Value::slip_shared(data.clone())));
    }
    items(target).map(|items| Ok(Value::slip(items)))
}

/// `IterationBuffer.Seq`: a lazy Seq over the buffer's own storage (Rakudo's
/// `Seq.new(Rakudo::Iterator.ReifiedList(self))`), so an element pushed
/// before the Seq is read shows through.
// Cost: O(1); O(1) per element pulled.
fn seq(target: &Value, args: &[Value]) -> Answer {
    if let Some(refused) = refuse_opaque(target, ELEMS) {
        return Some(Err(refused));
    }
    let list = list(target, args)?;
    Some(list.map(|list| {
        Value::seq_list_gen(
            crate::value::ListGen::positional(list, crate::value::PositionalMode::Values, false),
            false,
        )
    }))
}

/// `IterationBuffer.iterator`: an iterator over the elements.
// Cost: O(n), n = elements.
fn iterator(i: &mut Interpreter, target: &Value, _args: &[Value], _named: Named<'_>) -> Answer {
    let items = items(target)?;
    Some(i.call_method_with_values(Value::array(items), "iterator", vec![]))
}
