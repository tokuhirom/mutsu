//! The touches that take or render an unreified `Seq` (`kv`, `raku`, `list`,
//! `iterator`, `AT-POS`, `List`): split out of `seq_touch` so that file stays
//! the table plus its pulling and streaming touches (ADR-21132 D3).

use super::seq_touch::{TouchCtx, gather_stream};
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, SeqBody, SeqSource, Value};
use std::sync::Arc;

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
pub(super) fn kv(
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
/// caller's, as it is for `.gist` (#12048). A lazy iterator is left to the
/// guard's lazy stream (`lazy_iterator_stream`).
// Cost: O(n), n = the elements the source produces.
pub(super) fn raku(
    interp: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    match super::seq_touch::lazy_unpulled_iterator(interp, body) {
        Err(err) => return Some(Err(err)),
        Ok(true) => return None,
        Ok(false) => {}
    }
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
/// internal caller): it reads the elements and the `Seq` keeps them, as `@$s`
/// caches them in Rakudo.
///
/// A gather stays a lazily pulled list: `for $g.list` interleaves with its
/// body, and `(gather { loop {...} }).list[2]` answers. A not-yet-run
/// `.map`/`.grep` becomes a List view over the same pipeline (the handle
/// `.cache` returns), reified as it is read: `@.sources.head` runs the
/// callback up to the first result only, as rakudo's lazily reified List does
/// (#17773). A lazy iterator is left to the guard's lazy stream
/// (`lazy_iterator_stream`).
// Cost: O(1) for a gather or a map/grep view, otherwise O(n), n = elements.
pub(super) fn list(
    interp: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    if body.is_gather_source() && body.is_cached() {
        return Some(Ok(target.clone()));
    }
    match super::seq_touch::lazy_unpulled_iterator(interp, body) {
        Err(err) => return Some(Err(err)),
        Ok(true) => return None,
        Ok(false) => {}
    }
    if body.is_map_grep_source() && body.is_empty() {
        body.mark_cache_requested();
        return Some(Ok(Value::seq_list_view(body)));
    }
    Some(interp.pull_seq_body(body).map(|_| target.clone()))
}

/// `.iterator` builds its final result, an `Iterator`, here.
///
/// Only the authoritative layer (`call_method_with_values`) takes it: the VM's
/// outer pre-check layers may run the guard more than once for one call, so
/// they pass the receiver through untouched, not even peeking. Building the
/// final `Iterator` here makes a redundant later layer see a non-`Seq`
/// receiver and do nothing.
///
/// - a `Seq.new($iterator)` hands out that iterator;
/// - a plain gather resumes its coroutine per `pull-one` (ADR-11678 §2.4);
/// - a not-yet-finished `.map`/`.grep` streams its source, running the
///   callback once per element it hands out (#10186);
/// - the lines of a handle are read as they are pulled;
/// - otherwise the body is taken, its elements stored back for
///   `dispatch_iterator_method` to read (`SeqBody::store_taken_elements`).
// Cost: O(1) for a streaming source, otherwise O(n), n = elements.
pub(super) fn iterator(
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
    if let Some((prefix, source)) = body.take_map_grep_stream_source() {
        return Some(Ok(
            crate::runtime::iterator_map_grep_stream::map_grep_stream_iterator(
                prefix,
                source,
                body.is_lazy(),
            ),
        ));
    }
    // The private handle of `IO::Path.lines` is read whole: nothing would
    // close it for an iterator that is dropped half way.
    let own_handle = body
        .peek_io_lines_parts()
        .is_some_and(|(handle, _, _)| interp.is_seq_private_handle(&handle));
    if !own_handle && let Some(source) = body.take_io_lines_pipe_source() {
        return Some(Ok(
            crate::runtime::iterator_map_grep_stream::map_grep_stream_iterator(
                Vec::new(),
                source,
                false,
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
pub(super) fn pos_gather(
    _: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    body.is_gather_source().then(|| Ok(target.clone()))
}

/// `.List` (and Rakudo's `Seq.values`, which is `.list`) on a gather or a
/// not-yet-run `.map`/`.grep`: a List that keeps pulling its source
/// (ADR-11678 §2.4, #23156). A cached one
/// (`.cache`, a subscript, `?`) stays readable: its List is a List view over
/// the same core, which keeps pulling as it is read. A List view is already
/// that List (an outer dispatch layer converted it).
// Cost: O(1).
pub(super) fn list_view(
    interp: &mut Interpreter,
    target: &Value,
    body: &Arc<SeqBody>,
    _: &TouchCtx,
) -> Option<Result<Value, RuntimeError>> {
    // A `Seq.new($iterator)`; a lazy one is the guard's.
    match super::seq_touch::lazy_unpulled_iterator(interp, body) {
        Err(err) => return Some(Err(err)),
        Ok(true) => return None,
        Ok(false) if !body.is_cached() && body.is_empty() && body.unpulled_iterator().is_some() => {
            return match body.take_iterator_source() {
                Err(err) => Some(Err(err)),
                Ok(iterator) => iterator.map(|iterator| {
                    Ok(crate::vm::vm_user_iterator_lazy::deferred_list_over_iterator(iterator))
                }),
            };
        }
        Ok(false) => {}
    }
    if let Some(view) = body
        .take_gather_as_list()
        .or_else(|| body.take_map_grep_as_list())
    {
        return Some(Ok(Value::seq_body(view)));
    }
    if (body.is_gather_source() || body.is_map_grep_source()) && body.is_cached() {
        return Some(Ok(match body.view() {
            crate::value::SeqView::List | crate::value::SeqView::ItemList => target.clone(),
            _ => Value::seq_body(body.as_list_view()),
        }));
    }
    None
}
