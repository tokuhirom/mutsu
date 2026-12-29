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

use crate::core_ext::LazyListLazyPipeCtorsExt;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, SeqBody, SeqSource, Value, ValueView};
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
    "Seq"."is-lazy" @ Early => list_laziness,
    "Seq"."gist" @ Early => resolve_laziness,
    "Seq"."gist" @ Late => gist,
    "Any"."map" @ Early => map_grep,
    "Any"."grep" @ Early => map_grep,
    "Any"."rotor" @ Early => cut_array_values,
    "Any"."batch" @ Early => cut_array_values,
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
    "Any"."kv" @ Late => super::seq_touch_late::kv,
    "Seq"."raku" @ Late => super::seq_touch_late::raku,
    "Seq"."list" @ Late => super::seq_touch_late::list,
    "Seq"."iterator" @ Late => super::seq_touch_late::iterator,
    "Seq"."AT-POS" @ Late => super::seq_touch_late::pos_gather,
    "Seq"."EXISTS-POS" @ Late => super::seq_touch_late::pos_gather,
    "Seq"."List" @ Late => super::seq_touch_late::list_view,
    "Any"."values" @ Late => super::seq_touch_late::list_view,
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

/// The guard's refusal step (ADR-21132 D3): a `Seq.new($iterator)` nothing
/// has pulled whose iterator says it is lazy, reaching a row that is neither
/// `LAZY_OK` nor answered by a touch, becomes a lazy stream over the iterator
/// (the `LazyList` a `.map` over it would also be). The lazy lane then gives
/// Rakudo's answers: the coercions and renderers that stay lazy (`List`,
/// `Array`, `Str`, `join`, `raku`) answer, and the methods that need every
/// element (`elems`, `sort`, `sum`, `Set`, ...) raise `X::Cannot::Lazy`
/// instead of pulling forever. The `Seq` is consumed, as the call would
/// consume it. `None` for every other body.
// Cost: one `is-lazy` call on a user iterator, at most.
pub(crate) fn lazy_iterator_stream(
    interp: &mut Interpreter,
    body: &Arc<SeqBody>,
) -> Option<Result<Value, RuntimeError>> {
    match lazy_unpulled_iterator(interp, body) {
        Err(err) => return Some(Err(err)),
        Ok(false) => return None,
        Ok(true) => {}
    }
    let iterator = match body.take_iterator_source() {
        Err(err) => return Some(Err(err)),
        Ok(iterator) => iterator?,
    };
    let fresh = SeqBody::deferred(SeqSource::Iterator(iterator));
    fresh.mark_lazy();
    let stream = crate::value::LazyList::new_stream_pipe(Value::seq_body(fresh));
    // A `$`-held Seq (`my $s = Seq.new($lazy-iterator)`) keeps its
    // itemization in the stream, as a `$s = (1..*).map(...)` list carries it
    // from its assignment: `$s.raku` renders `$((0, 1, ...` (#21614).
    let stream = if body.view().is_item() {
        stream.with_itemized()
    } else {
        stream
    };
    Some(Ok(Value::lazy_list(crate::gc::Gc::new(stream))))
}

/// Whether `body` is a `Seq.new($iterator)` nothing has pulled whose
/// iterator is lazy. A touch that would read every element declines on it,
/// leaving the receiver to [`lazy_iterator_stream`].
// Cost: one `is-lazy` call on a user iterator, at most.
pub(crate) fn lazy_unpulled_iterator(
    interp: &mut Interpreter,
    body: &SeqBody,
) -> Result<bool, RuntimeError> {
    if body.unpulled_iterator().is_none() {
        return Ok(false);
    }
    interp.resolve_seq_iterator_laziness(body)?;
    Ok(body.is_lazy())
}

/// A List checks for a lazy tail by reading its finite stages. A Seq
/// instead asks its iterator, without running the map or grep (#24307).
// Cost: O(n) plus the callbacks for n elements of an unread finite List.
fn list_laziness(
    interp: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    ctx: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    use crate::value::SeqView;
    if matches!(body.view(), SeqView::List | SeqView::ItemList)
        && !body.is_lazy()
        && body.is_map_grep_or_stage()
    {
        return interp.pull_seq_body(body).err().map(Err);
    }
    resolve_laziness(interp, target, body, ctx)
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
pub(super) fn gather_stream(
    interp: &mut Interpreter,
    target: &Value,
    body: &SeqBody,
) -> Option<Value> {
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
/// - On a not-yet-run `.map`/`.grep` (or `IO::Handle.lines`, or `.values` of an
///   Array) `Seq` they chain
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
    // Asked before anything reads the body, which would pull it whole.
    if body.has_array_values_source() {
        return Some(Ok(target.clone()));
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

/// `.rotor` / `.batch` on an unread `.values` of an Array take the Array over
/// (`SeqBody::take_viewed_array`), so that they read it as they are pulled.
// Cost: O(1).
fn cut_array_values(
    _: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    body.has_array_values_source().then(|| Ok(target.clone()))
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
    // A `.map` / `.grep` nothing has read yet runs its callback as the lazy
    // Seq is read (#24307).
    if let Some(stream) = Interpreter::map_grep_pipe(body) {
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

/// `.Bool` / `.so` / `.not` on a gather or a `.map`/`.grep` run its body to
/// the first element only, as Rakudo's do (and as `?$g` does).
// Cost: the body's work up to its first element.
fn truth_gather(
    interp: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    if body.is_map_grep_source() && !body.is_hyper_stage() {
        return Some(
            interp
                .reify_map_grep_prefix(target, 1)
                .map(|()| target.clone()),
        );
    }
    if !body.is_gather_source() {
        return None;
    }
    Some(
        body.extend_gather_prefix(1, |list, from, n| interp.pull_gather_window(list, from, n))
            .map(|_| target.clone()),
    )
}

/// `.elems` on a `Seq.new($iterator)` nothing has pulled asks the iterator for
/// its `count-only` (`seq_unpulled_count_only`, a user `PredictiveIterator`'s
/// included) and leaves the `Seq` and the iterator
/// unpulled. The `List` that `.cache` answers counts its elements by reading
/// them.
// Cost: one `count-only` call, at most.
fn elems(
    interp: &mut Interpreter,
    target: &Value,
    _: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    (!target.is_unread_list() && interp.seq_predicts_count(target)).then(|| Ok(target.clone()))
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
    (body.unpulled_iterator().is_some()
        && interp
            .types
            .predictive_seq_iter_for(body.identity())
            .is_some())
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
