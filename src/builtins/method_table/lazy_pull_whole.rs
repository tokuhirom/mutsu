//! The pulls of the methods that iterate a receiver without asking whether it
//! is lazy: `(1..4).lazy.minpairs` answers from the four elements, where
//! `sort` refuses the lazy list.

use crate::runtime::Interpreter;
use crate::value::{LazyList, RuntimeError, Value, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

/// The answer of `method` on a `Seq` of every element of the lazy receiver
/// `target`. `None` for a list that has no end, and for a lazy `Array`.
// Cost: O(e) pulled elements, e = elements of the list, plus the method's own.
fn read_whole(interp: &mut Interpreter, method: &str, target: &Value, args: &[Value]) -> Answer {
    let ValueView::LazyList(list) = target.view() else {
        return None;
    };
    if list.is_lazy_infinite() {
        return None;
    }
    Some(
        crate::value::claim_lazy_seq_touch(&list)
            .and_then(|()| interp.force_lazy_list_bridge(&list))
            .and_then(|items| {
                interp.call_method_with_values(Value::seq(items), method, args.to_vec())
            }),
    )
}

/// `pairup`: a list without an end is paired up as it is read.
// Cost: as [`read_whole`]; O(1) for a list without an end.
pub(super) fn pairup(
    interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Answer {
    // The pairs of a lazy `Array` hold the containers of its elements.
    if args.is_empty()
        && let Some(cells) = crate::vm::vm_array_lazy_tail::lazy_array_cells(target)
    {
        return Some(match interp.reify_ending_lazy_array(target) {
            Ok(()) if crate::vm::has_lazy_tail(target) => Ok(Interpreter::pairup_stage(&cells)),
            Ok(()) => interp
                .try_element_container_producer(target, "pairup", &[])
                .map(|pairs| pairs.unwrap_or(Value::NIL)),
            Err(error) => Err(error),
        });
    }
    if args.is_empty() && list.is_lazy_infinite() {
        return Some(Ok(Interpreter::pairup_stage(target)));
    }
    read_whole(interp, "pairup", target, args)
}

// Cost: as [`read_whole`].
pub(super) fn minpairs(
    interp: &mut Interpreter,
    target: &Value,
    _list: &LazyList,
    args: &[Value],
) -> Answer {
    read_whole(interp, "minpairs", target, args)
}

// Cost: as [`read_whole`].
pub(super) fn maxpairs(
    interp: &mut Interpreter,
    target: &Value,
    _list: &LazyList,
    args: &[Value],
) -> Answer {
    read_whole(interp, "maxpairs", target, args)
}

/// `slice(*@indices)` pulls up to the highest index.
// Cost: O(i) pulled elements, i = the highest index, plus the row's.
pub(super) fn slice(
    interp: &mut Interpreter,
    _target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Answer {
    let highest = args
        .iter()
        .flat_map(crate::runtime::utils::value_to_list)
        .map(|index| index.to_f64().floor() as i64)
        .max()
        .unwrap_or(-1);
    if highest < 0 {
        return None;
    }
    Some(
        interp
            .force_lazy_list_for_index(list, &Value::int(highest))
            .and_then(|prefix| {
                interp.call_method_with_values(Value::seq(prefix), "slice", args.to_vec())
            }),
    )
}

/// `fmt` of a lazy list with a text format is the empty string, unread; a
/// `Format` object refuses it. One that is not lazy (a plain `gather`) is
/// reified.
// Cost: O(p), p = pipe stages of the list.
pub(super) fn fmt(
    _interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Answer {
    if !list.is_lazy_now() || matches!(target.view(), ValueView::Array(..)) {
        return None;
    }
    let takes_text = args
        .first()
        .is_none_or(|format| matches!(format.view(), ValueView::Str(_)));
    Some(if takes_text {
        Ok(Value::str_from(""))
    } else {
        Err(super::lazy_refusal::for_method("fmt", target))
    })
}

// Cost: as [`read_whole`].
pub(super) fn invert(
    interp: &mut Interpreter,
    target: &Value,
    _list: &LazyList,
    args: &[Value],
) -> Answer {
    read_whole(interp, "invert", target, args)
}

/// `rotate` refuses a lazy list. By zero it is the Seq itself, unread; any
/// other list that is not lazy is reified.
// Cost: O(p), p = pipe stages of the list.
pub(super) fn rotate(
    _interp: &mut Interpreter,
    target: &Value,
    _list: &LazyList,
    args: &[Value],
) -> Answer {
    if super::collection_rotate::is_seq_rotate_by_zero(target, "rotate", args) {
        return Some(Ok(target.clone()));
    }
    super::lazy_refusal::rotate(target).map(Err)
}

/// `collate` refuses a lazy list as `sort` does.
// Cost: O(p), p = pipe stages of the list.
pub(super) fn collate(
    _interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    _args: &[Value],
) -> Answer {
    list.is_lazy_now()
        .then(|| Err(super::lazy_refusal::for_method("collate", target)))
}
