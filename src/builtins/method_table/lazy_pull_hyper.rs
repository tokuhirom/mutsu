//! The `hyper`/`race` pulls of a lazy receiver (ADR-13891, #13918): split
//! out of `lazy_pull` so that file stays a table plus its list pulls.

use crate::runtime::Interpreter;
use crate::value::{LazyList, RuntimeError, Value};

/// `hyper`/`race` of a list that may be infinite (#13918): Rakudo's
/// `HyperSeq` wraps the source iterator and batches it on demand, so a
/// prefix pulls one batch. The list stays a lazy pull, marked as a
/// `HyperSeq`/`RaceSeq`; its stages then stream like any lazy `map`/`grep`
/// (nothing is batched across threads, as for a settled `HyperSeq`). A list
/// that will end declines and is reified into the settled `HyperSeq`.
// Cost: O(c + p), c = elements already cached (the list is cloned),
// p = pipe stages walked.
fn hyperize(
    list: &LazyList,
    kind: crate::value::HyperKind,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    if !list.renders_lazy_placeholder() || ends_without_mark(list) {
        return None;
    }
    let method = if kind == crate::value::HyperKind::Hyper {
        "hyper"
    } else {
        "race"
    };
    let config = match Interpreter::hyper_adverbs(method, args) {
        Ok(config) => config,
        Err(err) => return Some(Err(err)),
    };
    Some(Ok(Value::lazy_list(crate::gc::Gc::new(
        list.with_hyper_kind(kind, Some(config)),
    ))))
}

/// Whether only the `lazy` mark makes this list lazy, and its source ends:
/// a hyper sequence does not carry the mark on (`(lazy 1..4).hyper.elems` is
/// 4). A source that is not known to end keeps it.
// Cost: as `hyperize`, plus O(n) for a `.flat` over n elements.
fn ends_without_mark(list: &LazyList) -> bool {
    if !list.is_lazy_marked() || !list.surely_ends() {
        return false;
    }
    let mut plain = list.clone();
    plain.unmark_lazy();
    !plain.renders_lazy_placeholder()
}

// Cost: as `hyperize`.
pub(super) fn hyper(
    _interp: &mut Interpreter,
    _target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    hyperize(list, crate::value::HyperKind::Hyper, args)
}

// Cost: as `hyperize`.
pub(super) fn race(
    _interp: &mut Interpreter,
    _target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    hyperize(list, crate::value::HyperKind::Race, args)
}

/// `HyperSeq.configuration` of a lazy `.hyper` / `.race`: the `:batch` and
/// `:degree` the list was tagged with.
// Cost: O(1).
pub(super) fn hyper_configuration(
    _interp: &mut Interpreter,
    _target: &Value,
    list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    let (batch, degree) = list.hyper_config().unwrap_or((None, None));
    Some(Ok(Interpreter::make_hyper_configuration(batch, degree)))
}

/// `HyperSeq.is-lazy`: a hyper or race sequence is never lazy, though the
/// tagged list streams (the work is batched on demand).
// Cost: O(1).
pub(super) fn hyper_is_lazy(
    _interp: &mut Interpreter,
    _target: &Value,
    _list: &LazyList,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    args.is_empty().then_some(Ok(Value::FALSE))
}
