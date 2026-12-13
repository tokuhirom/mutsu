//! What a method does to an unreified `Seq` receiver before its row runs: its
//! *touch* (ADR-21132 D3, slice 3).
//!
//! A `Seq` is single-use and may not end. The guard in front of the rows
//! (`reify_or_consume_seq_target`) decides how much of the receiver a method
//! reifies, and whether it consumes it. Two row flags answer that for most
//! methods: [`super::RowFlags::CONSUMES`] (take the elements, mark the `Seq`
//! consumed) and [`super::RowFlags::LAZY_OK`] (hand the receiver over
//! untouched). A touch is the part of a method that needs more than a flag:
//! `Bool` pulls one element, `elems` asks an iterator for its `count-only`,
//! `map`/`grep`/`first`/`lazy` stream a gather instead of draining it,
//! `iterator` hands out the `Seq`'s own iterator, `raku` renders an
//! already-consumed `Seq` without throwing.
//!
//! A touch is registered by the owner a `Seq` receiver resolves the method to
//! (`seq_resolved_owner`, the first owner of `Seq`'s MRO with a row of that
//! name), so it is the row's, found from the same table; a touch on any other
//! owner would never run (`touches_belong_to_the_resolved_row` pins it).
//!
//! Each touch runs in one of two phases around the guard's generic checks
//! (the lazy streaming stages, then `LAZY_OK` and an already-reified body):
//! [`Phase::Early`] before them, [`Phase::Late`] after. A touch answers
//! `Some(receiver)`, the value the row receives, or declines with `None`, and
//! the guard goes on to its next step.

use crate::runtime::Interpreter;
use crate::value::{RuntimeError, SeqBody, SeqSource, SeqTaken, Value, ValueView};
use std::sync::Arc;

/// When a touch runs relative to the guard's generic checks.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Phase {
    /// Before the streaming stages and the `LAZY_OK` / already-reified
    /// early return.
    Early,
    /// After them: the receiver is a `Seq` that still needs reifying.
    Late,
}

/// The call a touch serves.
pub(crate) struct TouchCtx {
    /// Whether this is the one authoritative layer that may take `.iterator`
    /// (`reify_or_consume_seq_target_authoritative`).
    pub(crate) handle_iterator: bool,
}

/// A touch: the interpreter, the receiver, its body, the call. `None`
/// declines.
pub(crate) type TouchFn =
    fn(&mut Interpreter, &Value, &Arc<SeqBody>, &TouchCtx) -> Option<Result<Value, RuntimeError>>;

/// One method's touch in one phase on one owner.
pub(crate) struct SeqTouch {
    /// The owner a `Seq` resolves the method to.
    pub(crate) owner: &'static str,
    pub(crate) name: &'static str,
    pub(crate) phase: Phase,
    pub(crate) touch: TouchFn,
}

macro_rules! touches {
    ($($owner:literal . $name:literal @ $phase:ident => $touch:path),* $(,)?) => {
        &[$(SeqTouch { owner: $owner, name: $name, phase: Phase::$phase, touch: $touch }),*]
    };
}

/// Every touch.
pub(crate) static TOUCHES: &[SeqTouch] = touches![
    "Seq"."is-lazy" @ Early => resolve_laziness,
    "Seq"."gist" @ Early => resolve_laziness,
    "Seq"."gist" @ Late => gist,
    "Any"."map" @ Early => map_grep,
    "Any"."grep" @ Early => map_grep,
    "Any"."first" @ Early => first,
    "Seq"."lazy" @ Early => lazy,
    "Seq"."Bool" @ Early => bool_unpulled_iterator,
    "Seq"."Bool" @ Late => truth_gather,
    "Mu"."so" @ Late => truth_gather,
    "Mu"."not" @ Late => truth_gather,
    "Seq"."elems" @ Early => elems,
    "Any"."tail" @ Late => predictive_count_only,
    "Seq"."Numeric" @ Late => predictive_count_only,
    "Seq"."sink" @ Late => sink,
    "Any"."kv" @ Late => kv,
    "Seq"."raku" @ Late => raku,
    "Seq"."list" @ Late => list,
    "Seq"."iterator" @ Late => iterator,
    "Seq"."AT-POS" @ Late => pos_gather,
    "Seq"."EXISTS-POS" @ Late => pos_gather,
    "Seq"."List" @ Late => list_gather,
    "Any"."values" @ Late => list_gather,
];

/// The touch `method` has on a `Seq` receiver in `phase`, if any.
// Cost: O(1) after the first call (a hash lookup); the first is O(t), t =
// registered touches.
pub(crate) fn touch_of(method: &str, phase: Phase) -> Option<TouchFn> {
    type Resolved = rustc_hash::FxHashMap<&'static str, [Option<TouchFn>; 2]>;
    static RESOLVED: std::sync::OnceLock<Resolved> = std::sync::OnceLock::new();
    let resolved = RESOLVED.get_or_init(|| {
        let mut map = Resolved::default();
        for entry in TOUCHES {
            if super::seq_resolved_owner(entry.name) == Some(entry.owner) {
                map.entry(entry.name).or_default()[entry.phase as usize] = Some(entry.touch);
            }
        }
        map
    });
    resolved.get(method).and_then(|slots| slots[phase as usize])
}

/// `is-lazy` and `gist` ask a `Seq.new($iterator)` for its laziness first
/// (`gist` of a lazy one is `(...)`), then go on.
// Cost: one `is-lazy` call on the iterator, at most.
fn resolve_laziness(
    interp: &mut Interpreter,
    _: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    interp.resolve_seq_iterator_laziness(body).err().map(Err)
}

/// A lazy, not-yet-pulled iterator `Seq` gists as `(...)` without being
/// pulled (`gist_value`), as Rakudo's does.
// Cost: O(1).
fn gist(
    _: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    body.gists_as_lazy_placeholder().then(|| Ok(target.clone()))
}

/// A plain gather streamed by `.lazy`, `.map`, `.grep` or `.first`: they
/// consume the `Seq`, as Rakudo's do, and the `LazyList` paths drive a pipe
/// that pulls it one element at a time (ADR-11678 §2.3). On a cached `Seq`
/// they pipe over it, leaving it readable.
// Cost: O(1).
fn gather_stream(interp: &mut Interpreter, target: &Value, body: &SeqBody) -> Option<Value> {
    if !body.is_gather_source() {
        return None;
    }
    let stream = interp.gather_stream(target.clone());
    matches!(stream.view(), ValueView::LazyList(_)).then_some(stream)
}

/// `.map` / `.grep`.
///
/// - On a lazy, untouched iterator `Seq` they consume the `Seq` but must not
///   drain the (possibly infinite) iterator: the iterator goes to a fresh lazy
///   `Seq`, which `is_lazy_pipe_source` turns into a pull-on-demand stage
///   (#10891).
/// - A gather is streamed ([`gather_stream`]).
/// - On a not-yet-run `.map`/`.grep` (or `IO::Handle.lines`) `Seq` they chain
///   onto its source (`MapGrepItems::Chain`, #11176) instead of running the
///   upstream callback over everything first: `dispatch_map_method` /
///   `dispatch_grep` steal the source themselves.
// Cost: one `is-lazy` call on an iterator; otherwise O(1).
fn map_grep(
    interp: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    if let Err(err) = interp.resolve_seq_iterator_laziness(body) {
        return Some(Err(err));
    }
    if body.is_empty() {
        match body.take_iterator_source() {
            Err(err) => return Some(Err(err)),
            Ok(Some(iterator)) => {
                let fresh = SeqBody::deferred(SeqSource::Iterator(iterator));
                if body.is_lazy() {
                    fresh.mark_lazy();
                }
                return Some(Ok(Value::seq_body(fresh)));
            }
            Ok(None) => {}
        }
    }
    if let Some(stream) = gather_stream(interp, target, body) {
        return Some(Ok(stream));
    }
    (body.has_map_grep_stream_source() || body.has_io_lines_pipe_source())
        .then(|| Ok(target.clone()))
}

/// `.first` streams a gather ([`gather_stream`]).
// Cost: O(1).
fn first(
    interp: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    gather_stream(interp, target, body).map(Ok)
}

/// `.lazy` streams a gather nothing else shares ([`gather_stream`]), and on a
/// `Seq.new($iterator)` nothing has pulled hands the iterator to a `Seq` that
/// is lazy by definition (`collections::lazy::lazy`) instead of draining a
/// possibly unbounded one first.
// Cost: O(1).
fn lazy(
    interp: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    if body.shared_gather_source().is_none()
        && let Some(stream) = gather_stream(interp, target, body)
    {
        return Some(Ok(stream));
    }
    body.unpulled_iterator()
        .is_some()
        .then(|| Ok(target.clone()))
}

/// `.Bool` on a `Seq.new($iterator)` nothing has pulled asks the iterator for
/// one element only (as `so $seq` does) and leaves the rest for later reads,
/// instead of draining an unbounded iterator.
// Cost: one pulled element.
fn bool_unpulled_iterator(
    interp: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    body.unpulled_iterator()?;
    Some(
        interp
            .reify_map_grep_prefix(target, 1)
            .map(|()| target.clone()),
    )
}

/// `.Bool` / `.so` / `.not` on a gather run its body to the first `take`
/// only, as Rakudo's do (and as `?$g` does).
// Cost: the gather's work up to its first `take`.
fn truth_gather(
    interp: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    if !body.is_gather_source() {
        return None;
    }
    Some(
        body.extend_gather_prefix(1, |list, from, n| interp.pull_gather_window(list, from, n))
            .map(|_| target.clone()),
    )
}

/// `.elems` on a `Seq.new($iterator)` nothing has pulled asks the iterator for
/// its `count-only` (`seq_elems_late`) and leaves the `Seq` and the iterator
/// unpulled.
// Cost: one `count-only` call, at most.
fn elems(
    interp: &mut Interpreter,
    target: &Value,
    _: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    interp
        .seq_unpulled_count_only(target)
        .map(|_| Ok(target.clone()))
}

/// `.tail` / `.Numeric` on a `Seq.new($predictiveIterator)`.
///
/// `try_native_seq_construct` tracks a predictive iterator out of band, in
/// `predictive_seq_iters` keyed by the body's identity, so `.tail` and
/// `.Numeric` can use its `count-only` instead of draining it. Consuming the
/// body here would rebuild it under a new identity and orphan that entry, so
/// these two leave it untouched: `dispatch_tail` and `.Numeric` look the
/// iterator up against the unchanged body. Every other method consumes the
/// body as the ordinary deferred `Seq` it is.
// Cost: O(1).
fn predictive_count_only(
    interp: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    (body.is_empty() && interp.predictive_seq_iter_for(body.identity()).is_some())
        .then(|| Ok(target.clone()))
}

/// `.sink` runs the `Seq` for its effects.
// Cost: O(n), n = the elements the source produces.
fn sink(
    interp: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    Some(interp.sink_seq_body_explicit(body).map(|()| target.clone()))
}

/// `.kv` on a not-yet-touched `IO::Handle.lines`/`.words` `Seq`.
///
/// It consumes the original (measured against raku: `$s.kv; $s.List` throws
/// `X::Seq::Consumed`) but must not pull anything: the replacement is a new
/// deferred `Seq` over the same handle with the `IoLines` source's `kv` flag
/// on, so a following `for $fh.lines.kv -> \k, \v {}` still finds a claimable
/// source and streams one line at a time (`claim_io_lines_for_streaming`,
/// `roast/S16-filehandles/io_in_for_loops.t`). The claim marks the original
/// body `Taken`, so `$s.kv` outside a `for` still consumes `$s`
/// (`t/seq-consumption-matrix.t`). Every other shape declines.
// Cost: O(1).
fn kv(
    _: &mut Interpreter,
    _: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    match body.claim_io_lines_for_streaming() {
        Err(err) => Some(Err(err)),
        Ok(None) => None,
        Ok(Some((handle, words, _kv))) => Some(Ok(Value::seq_deferred(SeqSource::IoLines {
            handle,
            words,
            kv: true,
        }))),
    }
}

/// `.raku` pulls the source if it is still available (it renders the real
/// elements); an already-`Taken` source does not throw, the renderer shows
/// the `Seq.new()` placeholder instead (measured against raku: unlike
/// `.Str`/`.gist`, `.raku` on a consumed `Seq` does not throw). Only that
/// `Consumed` is swallowed: an exception the pull itself dies with is the
/// caller's, as it is for `.gist` (#12048).
// Cost: O(n), n = the elements the source produces.
fn raku(
    interp: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    match interp.reify_seq_body(body) {
        Err(err) if !crate::value::is_seq_consumed_error(&err) => Some(Err(err)),
        _ => Some(Ok(target.clone())),
    }
}

/// `.list`.
///
/// `@$s` and an explicit `.list` reach this touch under the same name. The
/// explicit call is consumed before dispatch by `OpCode::ConsumeReifiedSeq`
/// (#9930), so what arrives here is the re-readable contextualizer (or an
/// internal caller): it steals a genuinely deferred source (`IO::Handle.lines`,
/// pinned by `t/io-handle-lines-words-seq.t`) but never a body already
/// `Reified`, which `@$s` must keep re-reading
/// (`t/seq-array-context-reiterate.t`). A bare `@$s` on a deferred source is
/// thus over-strict relative to raku (unpinned).
///
/// A gather stays a lazily pulled list: `for $g.list` interleaves with its
/// body, and `(gather { loop {...} }).list[2]` answers. A not-yet-run
/// `.map`/`.grep` becomes a List view over the same pipeline (the handle
/// `.cache` returns), reified as it is read: `@.sources.head` runs the
/// callback up to the first result only, as rakudo's lazily reified List does
/// (#17773).
// Cost: O(1) for a gather or a map/grep view, otherwise O(n), n = elements.
fn list(
    interp: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    if body.is_gather_source() && body.is_cached() {
        return Some(Ok(target.clone()));
    }
    if body.is_map_grep_source() && body.is_empty() {
        body.mark_cache_requested();
        return Some(Ok(Value::seq_list_view(body)));
    }
    if body.has_deferred_source() {
        return Some(interp.take_seq_body(body).map(|(items, outcome)| {
            if matches!(outcome, SeqTaken::Taken) {
                Value::seq(items)
            } else {
                target.clone()
            }
        }));
    }
    Some(interp.reify_seq_body(body).map(|_| target.clone()))
}

/// `.iterator` builds its final result, an `Iterator`, here.
///
/// Only the authoritative layer (`call_method_with_values`) takes it: the VM's
/// outer pre-check layers may run the guard more than once for one call, so
/// they pass the receiver through untouched, not even peeking. Building the
/// final `Iterator` here makes a redundant later layer see a non-`Seq`
/// receiver and do nothing, and keeps the body's identity, which
/// `squish_iterator_meta` (a lazy `.squish(:as, :with)` replay) is keyed by
/// (`roast/S32-list/squish.t`).
///
/// - a `Seq.new($iterator)` hands out that iterator;
/// - a plain gather resumes its coroutine per `pull-one` (ADR-11678 §2.4);
/// - a not-yet-finished `.map`/`.grep` streams its source, running the
///   callback once per element it hands out (#10186);
/// - otherwise the body is taken, its elements stored back for
///   `dispatch_iterator_method` to read (`SeqBody::store_taken_elements`).
// Cost: O(1) for a streaming source, otherwise O(n), n = elements.
fn iterator(
    interp: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    ctx: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    if !ctx.handle_iterator {
        return Some(Ok(target.clone()));
    }
    match body.take_iterator_source() {
        Err(err) => return Some(Err(err)),
        Ok(Some(iterator)) => return Some(Ok(iterator)),
        Ok(None) => {}
    }
    if let Some(stream) = gather_stream(interp, target, body) {
        return Some(interp.dispatch_iterator_method(stream));
    }
    if !interp
        .types
        .squish_iterator_meta
        .contains_key(&body.identity())
        && let Some((prefix, source)) = body.take_map_grep_stream_source()
    {
        return Some(Ok(
            crate::runtime::iterator_map_grep_stream::map_grep_stream_iterator(
                prefix,
                source,
                body.is_lazy(),
            ),
        ));
    }
    Some(interp.take_seq_body(body).and_then(|(items, _)| {
        body.store_taken_elements(items);
        interp.dispatch_iterator_method(target.clone())
    }))
}

/// `.AT-POS` / `.EXISTS-POS` on a gather pull only the prefix the index needs,
/// as `[i]` does: `pull_pos_method_gather_prefix` already did that where the
/// index is known. Non-consuming.
// Cost: O(1).
fn pos_gather(
    _: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    body.is_gather_source().then(|| Ok(target.clone()))
}

/// `.List` (and Rakudo's `Seq.values`, which is `.list`) on a gather: a List
/// that keeps pulling its coroutine (ADR-11678 §2.4). A cached gather
/// (`.cache`, a subscript, `?`) stays readable: its List is a List view over
/// the same core, which keeps pulling as it is read. A List view is already
/// that List (an outer dispatch layer converted it).
// Cost: O(1).
fn list_gather(
    _: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    if let Some(view) = body.take_gather_as_list() {
        return Some(Ok(Value::seq_body(view)));
    }
    if body.is_gather_source() && body.is_cached() {
        return Some(Ok(match body.view() {
            crate::value::SeqView::List | crate::value::SeqView::ItemList => target.clone(),
            _ => Value::seq_body(body.as_list_view()),
        }));
    }
    None
}

#[cfg(test)]
mod tests {
    use super::{Phase, TOUCHES, touch_of};

    /// A touch is registered by the owner a `Seq` resolves its method to: on
    /// any other owner it would never run.
    #[test]
    fn touches_belong_to_the_resolved_row() {
        let stray: Vec<String> = TOUCHES
            .iter()
            .filter(|t| crate::builtins::method_table::seq_resolved_owner(t.name) != Some(t.owner))
            .map(|t| {
                format!(
                    "{}.{} (a Seq resolves it to {:?})",
                    t.owner,
                    t.name,
                    crate::builtins::method_table::seq_resolved_owner(t.name)
                )
            })
            .collect();
        assert!(stray.is_empty(), "touches no Seq reaches: {stray:?}");
    }

    /// One touch per `(owner, name, phase)`.
    #[test]
    fn touches_are_unique() {
        for (i, a) in TOUCHES.iter().enumerate() {
            assert!(
                !TOUCHES[i + 1..]
                    .iter()
                    .any(|b| a.owner == b.owner && a.name == b.name && a.phase == b.phase),
                "duplicate touch {}.{} {:?}",
                a.owner,
                a.name,
                a.phase
            );
        }
    }

    #[test]
    fn touch_of_finds_both_phases() {
        assert!(touch_of("Bool", Phase::Early).is_some());
        assert!(touch_of("Bool", Phase::Late).is_some());
        assert!(touch_of("so", Phase::Early).is_none());
        assert!(touch_of("no-such", Phase::Late).is_none());
    }
}
