//! A deferred `.map`/`.grep` source handed to an `Iterator` instance as a
//! stream it advances in place (#10186).
//!
//! `.iterator` on a not-yet-run `.map`/`.grep` Seq used to take the whole
//! body — running the callback over every source element — and wrap the
//! materialized list. Rakudo's map iterator runs the callback once per
//! `pull-one`. [`SeqBody::take_map_grep_stream_source`] steals the
//! [`SeqSource::MapGrep`] out of the consumed body instead, and the iterator
//! keeps it in a private body of its own whose source
//! [`SeqBody::advance_map_grep_source`] advances a chunk at a time, returning
//! only the elements that chunk produced (never the prefix already handed
//! out), so draining the iterator one element at a time is O(n) overall.
//!
//! A `for` loop likewise borrows the source and pulls it one iteration at a
//! time (#9936, docs/adr/0058 §3.3). Rakudo's `for` pulls its iterable's iterator once per iteration, so a
//! `.map` callback and the loop body interleave (`m1 b1 m2 b2 ...`) and a
//! `last` stops the callback from running over the rest of the source. The
//! loop borrows the body's [`SeqSource::MapGrep`] for its whole run and hands
//! back what it pulled when it is done.

use super::{SeqBody, SeqSource};
use crate::value::{MapGrepMode, RuntimeError, Value, ValueView};

/// [`SeqBody::map_grep_callbacks_all`] from `source` up its chain.
// Cost: O(c), c = chained stages, plus `test` for each.
pub(crate) fn callbacks_all(source: &SeqSource, test: &dyn Fn(&Value) -> bool) -> bool {
    let SeqSource::MapGrep { items, func, .. } = source else {
        return false;
    };
    func.as_ref().is_some_and(test)
        && match items {
            crate::value::MapGrepItems::Chain(chain) => {
                chain.with_source(|upstream| callbacks_all(upstream, test))
            }
            _ => true,
        }
}

impl SeqBody {
    /// `.iterator`'s steal of a not-yet-finished `.map`/`.grep` source:
    /// returns the elements a prefix pull (boolification, a subscript)
    /// already produced plus the source itself, and leaves this body `Taken`
    /// exactly as [`SeqBody::take`] would. `None` (and nothing changes) for
    /// every other source, and once `.cache` was requested or an earlier
    /// reifying touch retained the body — those iterate the retained
    /// elements.
    // Cost: O(p), p = elements a prefix pull already produced.
    pub fn take_map_grep_stream_source(&self) -> Option<(Vec<Value>, SeqSource)> {
        let mut state = self.lock_state();
        if state.cache_requested
            || state.retained
            || !matches!(state.source, SeqSource::MapGrep { .. })
        {
            return None;
        }
        let source = std::mem::replace(&mut state.source, SeqSource::Taken);
        Some((self.live_generation().to_vec(), source))
    }

    /// `.list` on a not-yet-run `.map`/`.grep` Seq: Rakudo's `Seq.list`
    /// consumes the Seq and returns a List that reifies from its iterator as
    /// it is read, so a `for` over it still interleaves the callback with the
    /// loop body (#21063). Moves the source into a fresh cached body and
    /// returns that body's List view, leaving this one `Taken` as
    /// [`SeqBody::take_gather_as_list`] does for a gather. `None` once a
    /// prefix pull stored elements here, once `.cache` was requested or a
    /// touch retained the body, and for every other source.
    // Cost: O(1).
    pub fn take_map_grep_as_list(&self) -> Option<std::sync::Arc<SeqBody>> {
        self.take_map_grep_as_seq()
            .map(|fresh| fresh.as_list_view())
    }

    /// The same steal for a stage that pulls the source an element at a time
    /// (`$seq.unique`, `$seq.kv`; #24307): the fresh cached body itself.
    // Cost: O(1).
    pub fn take_map_grep_as_seq(&self) -> Option<std::sync::Arc<SeqBody>> {
        let source = {
            let mut state = self.lock_state();
            if state.cache_requested
                || state.retained
                || !matches!(state.source, SeqSource::MapGrep { .. })
                || !self.live_generation().is_empty()
            {
                return None;
            }
            std::mem::replace(&mut state.source, SeqSource::Taken)
        };
        let fresh = SeqBody::deferred_with_items(
            source,
            self.core.element_containers,
            self.core.bare_values,
        );
        fresh.mark_cache_requested();
        Some(fresh)
    }

    /// The array whose element containers this unread `.grep` of the type `Mu`,
    /// which lets every one of them through, hands out.
    // Cost: O(1).
    pub fn listed_array(&self) -> Option<Value> {
        match &self.lock_state().source {
            SeqSource::MapGrep {
                mode: MapGrepMode::GrepArray(array),
                func: Some(func),
                pos: 0,
                ..
            } if matches!(func.view(), ValueView::Package(name) if name == crate::sym!("Mu")) => {
                Some(array.clone())
            }
            _ => None,
        }
    }

    /// Whether `test` holds for the callback of this unread `.map`/`.grep` and
    /// of every `.map`/`.grep` it is chained onto. A stage without a callback
    /// (`.flat` of a List) fails. `test` runs under the body's lock, so it must
    /// not run user code.
    // Cost: O(c), c = chained stages, plus `test` for each.
    pub fn map_grep_callbacks_all(&self, test: &dyn Fn(&Value) -> bool) -> bool {
        callbacks_all(&self.lock_state().source, test)
    }

    /// Whether this is a cached, not-yet-finished `.map`/`.grep` List (see
    /// [`SeqBody::take_map_grep_as_list`]): a `for` loop pulls it a prefix at
    /// a time through the body itself, which keeps what it pulled.
    // Cost: O(1).
    pub fn is_cached_map_grep_source(&self) -> bool {
        let state = self.lock_state();
        state.cache_requested && matches!(state.source, SeqSource::MapGrep { .. })
    }

    /// Whether [`SeqBody::take_map_grep_stream_source`] would hand this
    /// body's source out — a `.map`/`.grep` called on this Seq chains onto
    /// it (`MapGrepItems::Chain`) instead of reifying it first (#11176).
    // Cost: O(1).
    pub fn has_map_grep_stream_source(&self) -> bool {
        let state = self.lock_state();
        !state.cache_requested
            && !state.retained
            && matches!(state.source, SeqSource::MapGrep { .. })
    }

    /// Whether this body is an untouched `IO::Handle.lines` / `.words` Seq
    /// that a `.map` / `.grep` / `.pairs` / `.antipairs` can pipe from on
    /// demand ([`SeqBody::take_io_lines_pipe_source`]) instead of reading the
    /// whole handle first (#16065). The `.kv` flavour counts elements itself
    /// and stays on the eager path.
    // Cost: O(1).
    pub fn has_io_lines_pipe_source(&self) -> bool {
        let state = self.lock_state();
        !state.cache_requested
            && !state.retained
            && matches!(state.source, SeqSource::IoLines { kv: false, .. })
    }

    /// Steal the handle source of [`SeqBody::has_io_lines_pipe_source`], leaving
    /// the body `Taken` (a `.map` consumes its receiver), as the
    /// [`SeqSource::IoLines`] a pipe stage then pulls one line at a time.
    // Cost: O(1).
    pub fn take_io_lines_pipe_source(&self) -> Option<SeqSource> {
        let mut state = self.lock_state();
        if state.cache_requested
            || state.retained
            || !matches!(state.source, SeqSource::IoLines { kv: false, .. })
        {
            return None;
        }
        Some(std::mem::replace(&mut state.source, SeqSource::Taken))
    }

    /// Steal the source of an unread `.values` view of an Array, leaving the
    /// body `Taken`, for a `.map` / `.grep` that reads it one element at a time:
    /// an element its callback pushes onto the Array is then reached, as with a
    /// `.map` on the Array itself. `None` for every other body.
    // Cost: O(1).
    pub fn take_array_values_source(&self) -> Option<SeqSource> {
        if !self.has_unread_pure_source() {
            return None;
        }
        let mut state = self.lock_state();
        if state.cache_requested
            || state.retained
            || !is_array_values(&state.source)
            || !self.live_generation().is_empty()
        {
            return None;
        }
        self.core
            .pure_pending
            .store(false, std::sync::atomic::Ordering::Release);
        Some(std::mem::replace(&mut state.source, SeqSource::Taken))
    }

    /// The Array whose unread `.values` view this body is, and whether the view
    /// hands out the elements' containers, leaving the body `Taken`: a `.rotor`
    /// or `.batch` of the view reads the Array itself as it is pulled. `None`
    /// for every other body.
    // Cost: O(1).
    pub fn take_viewed_array(&self) -> Option<(Value, bool)> {
        use crate::value::{ListGen, PureCursor};
        match self.take_array_values_source()? {
            SeqSource::Pure(PureCursor::List(ListGen::Positional { array, cells, .. })) => {
                Some((array.deitemize_element(), cells))
            }
            _ => None,
        }
    }

    /// A copy of the cursor of this unread list, when it hands out the elements
    /// of a live Array one by one (`.values`, `.pairs`, `.kv`, `.flat`): a loop
    /// reads on with it once its body added elements.
    // Cost: O(1).
    pub fn unread_array_list(&self) -> Option<crate::value::ListGen> {
        use crate::value::{ListGen, PositionalMode, PureCursor};
        if !self.has_unread_pure_source() {
            return None;
        }
        let state = self.lock_state();
        match &state.source {
            SeqSource::Pure(PureCursor::List(list)) if self.live_generation().is_empty() => {
                match list {
                    ListGen::Positional { mode, .. } if *mode != PositionalMode::Keys => {}
                    ListGen::Flat { .. } => {}
                    _ => return None,
                }
                Some(list.clone())
            }
            _ => None,
        }
    }

    /// Whether [`SeqBody::take_array_values_source`] would answer a source.
    // Cost: O(1).
    pub fn has_array_values_source(&self) -> bool {
        if !self.has_unread_pure_source() {
            return false;
        }
        let state = self.lock_state();
        !state.cache_requested
            && !state.retained
            && is_array_values(&state.source)
            && self.live_generation().is_empty()
    }

    /// Advance the [`SeqSource::MapGrep`] of a stream body built from
    /// [`SeqBody::take_map_grep_stream_source`], or the lines of a handle: hand it to `pull`, which
    /// advances its `pos` and returns the elements it produced plus whether
    /// the source is now exhausted, and return those elements. Nothing is
    /// stored in the body — the iterator owns what it pulled. `None` once the
    /// source is exhausted (or while a re-entrant pull holds it). After a
    /// failed pull the next one goes on past the element whose callback died,
    /// where `pull` left the source.
    // Cost: `pull`'s cost; no copy of anything pulled before.
    pub fn advance_map_grep_source(
        &self,
        pull: impl FnOnce(&mut SeqSource) -> Result<(Vec<Value>, bool), RuntimeError>,
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        let mut source = {
            let mut state = self.lock_state();
            if !matches!(
                state.source,
                SeqSource::MapGrep { .. } | SeqSource::IoLines { kv: false, .. }
            ) {
                return Ok(None);
            }
            std::mem::replace(&mut state.source, SeqSource::Taken)
        };
        let pulled = pull(&mut source);
        self.lock_state().source = if matches!(pulled, Ok((_, true))) {
            SeqSource::Reified
        } else {
            source
        };
        pulled.map(|(items, _)| Some(items))
    }

    /// Claim a not-yet-finished `.map`/`.grep` source, a `Seq.new($iterator)`
    /// one (#15820: the iterator's `pull-one` must interleave with the loop
    /// body), or a `.batch`/`.rotor` of a live Array, whose last sub-list takes
    /// in what the body pushed, for a `for` loop to stream. Returns the elements an earlier
    /// prefix pull already stored (the loop iterates those first) and the
    /// source itself. The body stays `Taken`: a loop consumes the Seq's
    /// iterator, as a second read does in Rakudo.
    ///
    /// `None` (and nothing changes) for every other source, and once `.cache`
    /// was requested — the ordinary reify then serves the loop.
    // Cost: O(1), or O(p) for p elements an earlier prefix pull stored.
    pub fn claim_map_grep_for_streaming(&self) -> Option<(Vec<Value>, SeqSource)> {
        let mut state = self.lock_state();
        if state.cache_requested
            || !matches!(
                state.source,
                SeqSource::MapGrep { .. } | SeqSource::Iterator(_)
            ) && !is_array_sublists(&state.source)
            || matches!(&state.source, SeqSource::Iterator(it) if is_regex_comb_iterator(it))
        {
            return None;
        }
        let source = std::mem::replace(&mut state.source, SeqSource::Taken);
        Some((self.live_generation().to_vec(), source))
    }
}

/// Whether `iterator` is a lazy `Str.comb(Regex)`'s (#9929). Its matches
/// have no side effects to interleave with a loop body, so a `for` or a
/// `.map` reads them in one scan rather than streaming them one pull at a
/// time.
// Cost: O(1).
pub fn is_regex_comb_iterator(iterator: &Value) -> bool {
    matches!(iterator.view(), crate::value::ValueView::Instance { class_name, .. }
        if class_name == crate::sym!("RegexCombIterator"))
}

/// Whether `source` is a `.batch` or a `.rotor` of a live Array.
// Cost: O(1).
fn is_array_sublists(source: &SeqSource) -> bool {
    use crate::value::{ListGen, MapGrepItems, PureCursor};
    matches!(
        source,
        SeqSource::Pure(PureCursor::List(
            ListGen::Batch { .. }
                | ListGen::Rotor {
                    items: MapGrepItems::Live(_),
                    ..
                }
        ))
    )
}

/// Whether `source` is the elements of a live Array, in order.
// Cost: O(1).
fn is_array_values(source: &SeqSource) -> bool {
    use crate::value::{ListGen, PositionalMode, PureCursor};
    matches!(
        source,
        SeqSource::Pure(PureCursor::List(ListGen::Positional {
            mode: PositionalMode::Values,
            pos: 0,
            end: None,
            ..
        }))
    )
}
