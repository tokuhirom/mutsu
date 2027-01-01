//! The truth pulls of a lazy receiver (ADR-13891, ADR-21132 D3): `Seq.Bool`
//! and `List.Bool`, and `Mu.so`/`Mu.not`, which ask it, on a sequence that may
//! not end. Split out of `lazy_pull` so that file stays a table plus its list
//! pulls.
//!
//! Rakudo's `Seq.Bool` asks the iterator for one element, so the truth of an
//! infinite sequence is answered without reifying it. These were two by-name
//! intercepts in front of the VM's call-method ops (`try_gather_seq_bool_method`
//! and `lazy_pipe_truth_answer`); as pulls they are found through the
//! receiver's reported type, from every entry.

use crate::runtime::Interpreter;
use crate::value::{LazyList, RuntimeError, Value};

/// Whether the lazy `list` (the receiver `target`) yields an element, pulling
/// at most one: a `gather` runs its coroutine to its first `take`, a lazy
/// `.map`/`.grep` pipe runs its stage to its first result (not its source's
/// first element). `None` for any other lazy list, and for a call with
/// arguments: they take the ordinary dispatch.
// Cost: the list's work up to its first element.
fn truth(
    interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<bool, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    if list.coroutine.is_some() {
        return Some(interp.eval_truthy_result(target));
    }
    if list.is_true_by_first_element() {
        return Some(
            interp
                .force_lazy_list_vm_n(list, 1)
                .map(|prefix| !prefix.is_empty()),
        );
    }
    None
}

// Cost: as [`truth`].
pub(super) fn bool(
    interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    truth(interp, target, list, args).map(|t| t.map(Value::truth))
}

// Cost: as [`truth`].
pub(super) fn not(
    interp: &mut Interpreter,
    target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    truth(interp, target, list, args).map(|t| t.map(|t| Value::truth(!t)))
}
