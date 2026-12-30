//! The items a `for` loop iterates, one `(index, item)` at a time: a list
//! materialized up front, a live Array read in place (#9158), or a streamed
//! `.map`/`.grep` pulled one iteration's worth at a time (#9936).

use super::vm_control_ops::ForLoopSpec;
use super::vm_for_loop_map_grep::MapGrepStream;
use super::*;
use crate::opcode::FailedSource;

/// The items a `for` loop body iterates, as `(index, item)`.
pub(super) enum ForItemIter<'a> {
    /// A list materialized before the loop, skipping to the resume index.
    Owned(std::iter::Skip<std::iter::Enumerate<std::vec::IntoIter<Value>>>),
    /// The batches of a slot-bound multi-parameter loop over a materialized
    /// list: the driver reads iteration `next`'s elements out of the list
    /// itself, so the item is `NIL` and no chunk array is built.
    Batches { next: usize, total: usize },
    /// A plain Array read in place, one element per iteration, re-reading its
    /// live length each time (#9158): `for @a { last }` copies nothing, and
    /// an element pushed or stored by the body is seen when the loop gets
    /// there, as Rakudo's Array iterator does.
    Live { array: Value, next: usize },
    /// A not-yet-run `.map`/`.grep` Seq, pulled one iteration's worth of
    /// elements at a time (#9936). `next` counts iterations, `pos` the
    /// stream elements read; `pending` holds the rest of an autothreaded
    /// Junction's eigenstates, and `ended` is set once the stream ran out or
    /// reached the `IterationEnd` sentinel.
    Pulled {
        stream: &'a mut MapGrepStream,
        next: usize,
        pos: usize,
        pending: std::collections::VecDeque<Value>,
        ended: bool,
    },
}

impl ForItemIter<'_> {
    /// Go on at iteration `to`, from `from`, the next one. Only for a
    /// materialized list or a live source, the ones a loop kernel runs over.
    // Cost: O(to - from).
    #[cfg(feature = "jit")]
    pub(super) fn skip_ahead(&mut self, from: usize, to: usize) {
        match self {
            ForItemIter::Owned(items) => {
                if let Some(last) = to.checked_sub(from + 1) {
                    items.nth(last);
                }
            }
            ForItemIter::Batches { next, .. }
            | ForItemIter::Live { next, .. }
            | ForItemIter::Pulled { next, .. } => *next = to,
        }
    }

    /// The next item of a materialized or live source. Never called on
    /// [`ForItemIter::Pulled`], which needs the interpreter to pull.
    // Cost: O(1).
    #[inline]
    pub(super) fn next_ready(&mut self) -> Option<(usize, Value)> {
        match self {
            ForItemIter::Pulled { .. } => None,
            ForItemIter::Owned(items) => items.next(),
            ForItemIter::Batches { next, total } => {
                let idx = *next;
                *next += 1;
                (idx < *total).then_some((idx, Value::NIL))
            }
            ForItemIter::Live { array, next } => {
                let item = for_live_array_item(array, *next)?;
                let idx = *next;
                *next += 1;
                Some((idx, item))
            }
        }
    }
}

/// Element `idx` of a `List` / `Array` a `for` loop reads in place, or `None`
/// past its end or at an `IterationEnd` sentinel. Shared by the bytecode
/// loop's live iteration and TRIR's `ForNext`.
// Cost: O(1).
#[inline]
pub(crate) fn for_live_array_item(array: &Value, idx: usize) -> Option<Value> {
    let (items, kind) = array.as_array()?;
    // A live source can be restructured by another thread between two steps
    // (ADR-0068): read each item under the node's stripe, released before the
    // body runs. An Array's nqp null reads as its default (#20085).
    let item = {
        let _structure =
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, array);
        let slot = items.get(idx)?;
        items
            .array_null_read(kind, idx, slot)
            .unwrap_or_else(|| slot.clone())
    };
    (!item.is_iteration_end()).then_some(item)
}

/// Whether `v` is an `Array` with a lazy tail still to pull (ADR-19760).
// Cost: O(1).
#[inline]
pub(crate) fn has_lazy_tail(v: &Value) -> bool {
    v.with_array_inplace(|data, _| data.lazy_tail.as_deref().is_some_and(|t| !t.done))
        .unwrap_or(false)
}

impl Interpreter {
    /// The exception of a `Failure` standing where the loop's source should be.
    // Cost: O(1).
    pub(super) fn failed_loop_source(
        &self,
        source: &Value,
        when: FailedSource,
    ) -> Option<RuntimeError> {
        if !crate::builtins::method_table::failure::is_failure(source) {
            return None;
        }
        if when == FailedSource::ThrowsIfMissing {
            let ValueView::Instance { attributes, .. } = source.view() else {
                return None;
            };
            let exception = attributes.as_map().get(crate::sym!("exception")).cloned()?;
            let ValueView::Instance { class_name, .. } = exception.view() else {
                return None;
            };
            if class_name != crate::sym!("X::OutOfRange")
                && class_name != crate::sym!("X::NoSuchSymbol")
            {
                return None;
            }
        }
        self.element_failure_error(source)
    }

    /// The next `(index, item)` a `for` loop binds, pulling it first from a
    /// streamed `.map`/`.grep` (one element, or one `arity`-element chunk for
    /// a loop that chunks its items).
    // Cost: O(1) for a materialized or live source; for a stream, one
    // callback call per source element the item needs.
    pub(super) fn next_for_loop_item(
        &mut self,
        items: &mut ForItemIter<'_>,
        arity: usize,
        spec: &ForLoopSpec,
    ) -> Result<Option<(usize, Value)>, RuntimeError> {
        let next = self.pull_for_loop_item(items, arity, spec)?;
        if spec.fatal_items
            && let Some((_, item)) = &next
            && let Some(err) = self.element_failure_error(item)
        {
            return Err(err);
        }
        Ok(next)
    }

    /// Reify the lazy tail of `array` until element `idx` is there or the tail
    /// has run out. Another thread that reads the array can take the elements
    /// this one was about to append, so the array is asked again.
    // Cost: as `Self::reify_array_to`, once per concurrent reader in the way.
    fn reify_for_loop_item(&mut self, array: &Value, idx: usize) -> Result<(), RuntimeError> {
        loop {
            self.reify_array_to(array, idx + 1)?;
            let settled = array
                .with_array_inplace(|data, _| idx < data.len() || data.lazy_tail_done())
                .unwrap_or(true);
            if settled || !has_lazy_tail(array) {
                return Ok(());
            }
        }
    }

    /// [`Self::next_for_loop_item`] before a fatal scope's Failure check.
    // Cost: O(1) for a materialized or live source; for a stream, one
    // callback call per source element the item needs.
    fn pull_for_loop_item(
        &mut self,
        items: &mut ForItemIter<'_>,
        arity: usize,
        spec: &ForLoopSpec,
    ) -> Result<Option<(usize, Value)>, RuntimeError> {
        let ForItemIter::Pulled {
            stream,
            next,
            pos,
            pending,
            ended,
        } = items
        else {
            let ready = items.next_ready();
            if ready.is_none()
                && let ForItemIter::Live { array, next } = &*items
                && has_lazy_tail(array)
            {
                self.reify_for_loop_item(&array.clone(), *next)?;
                return Ok(items.next_ready());
            }
            return Ok(ready);
        };
        let item = if spec.chunks_items() {
            let mut chunk = Vec::with_capacity(arity);
            while chunk.len() < arity {
                match self.next_streamed_for_value(stream, pos, pending, ended, spec)? {
                    Some(v) => chunk.push(v),
                    None => break,
                }
            }
            if chunk.is_empty() {
                return Ok(None);
            }
            Value::array(chunk)
        } else {
            match self.next_streamed_for_value(stream, pos, pending, ended, spec)? {
                Some(v) => v,
                None => return Ok(None),
            }
        };
        let idx = *next;
        *next += 1;
        Ok(Some((idx, item)))
    }

    /// The next value a streamed `.map`/`.grep` hands a `for` loop: the rest
    /// of an autothreaded Junction first, then one element pulled from the
    /// stream. `None` once the stream ran out or reached `IterationEnd`.
    // Cost: O(1), plus one callback call per source element the value needs.
    fn next_streamed_for_value(
        &mut self,
        stream: &mut MapGrepStream,
        pos: &mut usize,
        pending: &mut std::collections::VecDeque<Value>,
        ended: &mut bool,
        spec: &ForLoopSpec,
    ) -> Result<Option<Value>, RuntimeError> {
        loop {
            if let Some(v) = pending.pop_front() {
                return Ok(Some(v));
            }
            if *ended {
                return Ok(None);
            }
            let Some(v) = self.for_map_grep_stream_item(stream, *pos)? else {
                *ended = true;
                return Ok(None);
            };
            *pos += 1;
            // The `IterationEnd` sentinel ends iteration wherever it sits
            // (#9809), after the partial chunk before it.
            if v.is_iteration_end() {
                *ended = true;
                return Ok(None);
            }
            // A parameter typed `Any` or narrower iterates a Junction's
            // eigenstates one by one, as the materialized path expands them.
            if spec.autothread_params != 0
                && let ValueView::Junction { values, .. } = v.view()
            {
                pending.extend(values.iter().cloned());
                continue;
            }
            return Ok(Some(v));
        }
    }
}
