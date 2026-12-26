//! `for` over a not-yet-run `.map`/`.grep` Seq, pulled one iteration at a
//! time (#9936, docs/adr/0058 §3.3).
//!
//! The loop claims the Seq's [`SeqSource::MapGrep`]
//! ([`crate::value::SeqBody::claim_map_grep_for_streaming`]) and pulls just
//! the elements each iteration binds through
//! [`Interpreter::pull_map_grep_prefix`], so the callback and the loop body
//! interleave as in Rakudo and a `last` leaves the rest of the source
//! unmapped. A callback `pull_map_grep_prefix` cannot run a chunk at a time
//! (a multi-parameter block, a `FIRST`/`LAST` phaser, a shaped source) is
//! pulled whole on the first iteration, which is what the loop did before.

use super::vm_for_source_detach::ForSourceRegistration;
use super::*;
use crate::value::{PureCursor, SeqSource, live_lists};

/// A `.map`/`.grep` source a `for` loop is streaming, with one slot per
/// element pulled so the loop can resume at its current position.
pub(super) struct MapGrepStream {
    /// One slot per element pulled. A consumed slot is cleared so an object
    /// produced only for this loop can die after its iteration.
    buf: Vec<Value>,
    /// What is left to pull; `Reified` once the source ran dry.
    source: SeqSource,
    /// A cached `.map`/`.grep` List (`$seq.list`, #21063): the source stays
    /// in this body, which a non-consuming prefix pull extends, so the List
    /// keeps every element the loop pulled. `source` is unused then.
    cached: Option<std::sync::Arc<crate::value::SeqBody>>,
    /// Notices a wholesale assignment to the Array `source` reads (#23201).
    live: Option<ForSourceRegistration>,
}

impl MapGrepStream {
    /// Claim `iterable`'s source when it is a not-yet-finished `.map`/`.grep`
    /// Seq (see `SeqBody::claim_map_grep_for_streaming`).
    // Cost: O(1), or O(p) for p elements an earlier prefix pull stored.
    pub(super) fn claim(iterable: &Value) -> Option<Self> {
        let ValueView::Seq(body) = iterable.view() else {
            return None;
        };
        if body.is_cached_map_grep_source() {
            return Some(Self {
                buf: Vec::new(),
                source: SeqSource::Taken,
                cached: Some(std::sync::Arc::clone(&body)),
                live: None,
            });
        }
        let (buf, mut source) = body.claim_map_grep_for_streaming()?;
        let live = live_lists::live_array(&mut source)
            .as_ref()
            .and_then(ForSourceRegistration::register);
        Some(Self {
            buf,
            source,
            cached: None,
            live,
        })
    }

    /// Go on with the elements the source Array held when the loop began,
    /// once the loop body assigned it wholesale.
    // Cost: O(1) unless the array was assigned since the last call; see
    // `ForSourceRegistration::take_detached`.
    fn follow_detached_source(&mut self) {
        if let Some(live) = &self.live {
            let node = live.node();
            if let Some(detached) = live.take_detached() {
                live_lists::redirect(&mut self.source, node, &detached);
            }
        }
    }

    fn exhausted(&self) -> bool {
        if let Some(body) = &self.cached {
            return !body.is_map_grep_source() && self.buf.len() >= body.len();
        }
        !matches!(
            self.source,
            SeqSource::MapGrep { .. } | SeqSource::Iterator(_) | SeqSource::Pure(_)
        )
    }
}

impl Interpreter {
    /// The element at `index`, pulling only as many source elements as that
    /// needs; `None` past the end of the source.
    // Cost: one callback call per source element up to the `index + 1`-th
    // element produced.
    pub(super) fn for_map_grep_stream_item(
        &mut self,
        stream: &mut MapGrepStream,
        index: usize,
    ) -> Result<Option<Value>, RuntimeError> {
        self.fill_map_grep_stream(stream, index.saturating_add(1))?;
        Ok(stream
            .buf
            .get_mut(index)
            .map(|slot| std::mem::replace(slot, Value::NIL)))
    }

    /// Pull until `stream` holds `want` elements or its source runs dry.
    // Cost: one callback call per source element up to the `want`-th element
    // produced.
    fn fill_map_grep_stream(
        &mut self,
        stream: &mut MapGrepStream,
        want: usize,
    ) -> Result<(), RuntimeError> {
        if let Some(body) = stream.cached.clone() {
            self.reify_seq_body_prefix(&body, want)?;
            let have = body.len().min(want);
            if stream.buf.len() < have {
                let from = stream.buf.len();
                stream
                    .buf
                    .extend(body.live_generation()[from..have].iter().cloned());
            }
            return Ok(());
        }
        stream.follow_detached_source();
        while stream.buf.len() < want && !stream.exhausted() {
            let needed = want - stream.buf.len();
            let pulled = match &mut stream.source {
                // `.batch`/`.rotor` of an Array: the sub-list is cut when the
                // loop gets there.
                SeqSource::Pure(PureCursor::List(list)) => {
                    let items: Vec<Value> = std::iter::from_fn(|| list.pull_one())
                        .take(needed)
                        .collect();
                    let ended = items.len() < needed;
                    Ok((items, ended))
                }
                // `Seq.new($iterator)`: exactly `needed` `pull-one` calls, so
                // the iterator's side effects interleave with the loop body.
                SeqSource::Iterator(iterator) => self
                    .pull_iterator_prefix_to_vec(&iterator.clone(), needed)
                    .map(|items| {
                        let ended = items.len() < needed;
                        (items, ended)
                    }),
                _ => self.pull_map_grep_prefix(&mut stream.source, needed),
            };
            match pulled {
                Ok((items, exhausted)) => {
                    stream.buf.extend(items);
                    if exhausted {
                        stream.source = SeqSource::Reified;
                    }
                }
                Err(e) => {
                    // A failed pull is not retried, as a failed full pull
                    // leaves the body `Taken`.
                    stream.source = SeqSource::Taken;
                    return Err(e);
                }
            }
        }
        Ok(())
    }

    /// Pull the rest of the source for a `gather` continuation. Earlier
    /// consumed positions are placeholders; the continuation resumes after
    /// them.
    // Cost: one callback call per source element not yet pulled, plus O(e)
    // to copy the elements out, e = elements produced.
    pub(super) fn for_map_grep_stream_drain(
        &mut self,
        stream: &mut MapGrepStream,
    ) -> Result<Vec<Value>, RuntimeError> {
        if let Some(body) = stream.cached.clone() {
            let items = self.reify_seq_body(&body)?;
            let from = stream.buf.len().min(items.len());
            stream.buf.extend(items[from..].iter().cloned());
            return Ok(stream.buf.clone());
        }
        stream.follow_detached_source();
        if !stream.exhausted() {
            let rest = match &stream.source {
                SeqSource::Iterator(iterator) => {
                    self.pull_iterator_prefix_to_vec(&iterator.clone(), usize::MAX)
                }
                _ => self.pull_map_grep_rest(&stream.source),
            };
            match rest {
                Ok(items) => {
                    stream.buf.extend(items);
                    stream.source = SeqSource::Reified;
                }
                Err(e) => {
                    stream.source = SeqSource::Taken;
                    return Err(e);
                }
            }
        }
        Ok(stream.buf.clone())
    }
}
