//! The source elements of a deferred `.map` / `.grep` Seq
//! ([`crate::value::SeqSource::MapGrep`]).

use crate::value::Value;
use std::sync::Arc;

/// The source elements a [`crate::value::SeqSource::MapGrep`] body maps or greps over.
#[derive(Clone, Debug)]
pub enum MapGrepItems {
    /// Materialized at the `.map`/`.grep` call (a Range, a Seq, a hash, a
    /// shaped array's leaves, the listop form's flattened arguments, ...).
    Snapshot(Arc<Vec<Value>>),
    /// A (non-shaped) Array read at pull time, as Rakudo's `.map` iterates
    /// the Array's own iterator: nothing is copied at the call, so
    /// `@a.map(&f).head(3)` is O(1) in `@a.elems`, and `my $m = @a.map(&f);
    /// @a.push(4)` maps the pushed element too.
    Live(Value),
    /// The not-yet-run `.map` / `.grep` Seq this one was called on
    /// (`@a.grep(&g).map(&f)`), pulled one element at a time as the
    /// downstream callback needs it, so the two callbacks interleave per
    /// element as Rakudo's pull pipeline does (#11176): a map block reading
    /// the `$/` the grep's `m//` set sees that element's match, not the last
    /// one. See [`MapGrepChain`].
    Chain(Arc<MapGrepChain>),
}

/// The upstream of a chained `.map` / `.grep` ([`MapGrepItems::Chain`]): the
/// upstream Seq's stolen [`crate::value::SeqSource::MapGrep`] plus every
/// element it has produced so far, indexed by the downstream's `pos` exactly
/// as a snapshot would be.
pub struct MapGrepChain {
    state: std::sync::Mutex<MapGrepChainState>,
}

struct MapGrepChainState {
    /// Every element the upstream has produced so far.
    produced: Vec<Value>,
    /// What is left to pull: the upstream `SeqSource::MapGrep`, `Reified`
    /// once it ran dry, `Taken` while a pull holds it (or after one failed).
    source: crate::value::SeqSource,
}

/// Whether a chain's upstream can still produce elements: a not-yet-run
/// `.map`/`.grep`, an `IO::Handle.lines`/`.words` read piped one line at a
/// time (#16065), or the elements of a live Array (#23332).
// Cost: O(1).
fn is_live_upstream(source: &crate::value::SeqSource) -> bool {
    matches!(
        source,
        crate::value::SeqSource::MapGrep { .. }
            | crate::value::SeqSource::IoLines { .. }
            | crate::value::SeqSource::Pure(_)
    )
}

/// Whether the list at the bottom of the `.map`/`.grep` stages from `source`
/// down holds a `Proxy`.
// Cost: O(c + n), c = chained stages, n = elements of that list.
fn source_holds_proxy(source: &crate::value::SeqSource) -> bool {
    let crate::value::SeqSource::MapGrep { items, .. } = source else {
        return false;
    };
    match items {
        MapGrepItems::Chain(chain) => chain.with_source(|upstream| source_holds_proxy(upstream)),
        items => items.with_items(|values| values.iter().any(Value::holds_proxy)),
    }
}

impl std::fmt::Debug for MapGrepChain {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("MapGrepChain").finish_non_exhaustive()
    }
}

impl MapGrepChain {
    /// A chain over `prefix`, the elements the upstream already produced
    /// (a boolification pulls one), and `source`, the rest.
    pub fn new(prefix: Vec<Value>, source: crate::value::SeqSource) -> Arc<Self> {
        Arc::new(Self {
            state: std::sync::Mutex::new(MapGrepChainState {
                produced: prefix,
                source,
            }),
        })
    }

    fn lock(&self) -> std::sync::MutexGuard<'_, MapGrepChainState> {
        self.state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    /// Whether the upstream has nothing left to produce.
    // Cost: O(1).
    pub fn exhausted(&self) -> bool {
        !is_live_upstream(&self.lock().source)
    }

    /// A fresh upstream source for a full, side-effect-free chain pull. A
    /// prefix that has already run must resume through the ordinary stream.
    // Cost: O(1), excluding reference-count updates in the cloned source.
    pub fn unstarted_source(&self) -> Option<crate::value::SeqSource> {
        let state = self.lock();
        if state.produced.is_empty()
            && matches!(
                state.source,
                crate::value::SeqSource::MapGrep { pos: 0, .. }
            )
        {
            Some(state.source.clone())
        } else {
            None
        }
    }

    /// Whether the upstream only reads elements that are there (those of a
    /// live Array, #23332): pulling it runs no user code.
    // Cost: O(1).
    pub fn upstream_only_reads(&self) -> bool {
        matches!(self.lock().source, crate::value::SeqSource::Pure(_))
    }

    /// Whether `test` holds for the callback of the upstream and of every
    /// `.map`/`.grep` it is chained onto, none of them over a list that holds
    /// a `Proxy` (reading one runs its `FETCH`). `test` runs under the lock,
    /// so it must not run user code.
    // Cost: O(c + n), c = chained stages, n = elements of the list below them,
    // plus `test` for each stage.
    pub fn upstream_callbacks_all(&self, test: &dyn Fn(&Value) -> bool) -> bool {
        let state = self.lock();
        crate::value::seq_body::callbacks_all(&state.source, test)
            && !source_holds_proxy(&state.source)
    }

    /// Run `f` over the upstream source, which must not run user code.
    // Cost: `f`'s cost.
    pub(crate) fn with_source<R>(&self, f: impl FnOnce(&mut crate::value::SeqSource) -> R) -> R {
        f(&mut self.lock().source)
    }

    /// Pull more upstream elements through `pull` (which advances the
    /// upstream source and reports whether it ran dry) and append them.
    /// Returns how many arrived. The source is out of the lock while `pull`
    /// runs the upstream callback, so nothing it does can deadlock here; a
    /// failed pull leaves it `Taken`.
    // Cost: `pull`'s cost.
    pub fn extend(
        &self,
        pull: impl FnOnce(
            &mut crate::value::SeqSource,
        ) -> Result<(Vec<Value>, bool), crate::value::RuntimeError>,
    ) -> Result<usize, crate::value::RuntimeError> {
        let mut source = {
            let mut state = self.lock();
            if !is_live_upstream(&state.source) {
                return Ok(0);
            }
            std::mem::replace(&mut state.source, crate::value::SeqSource::Taken)
        };
        let (items, exhausted) = pull(&mut source)?;
        let mut state = self.lock();
        let arrived = items.len();
        state.produced.extend(items);
        state.source = if exhausted {
            crate::value::SeqSource::Reified
        } else {
            source
        };
        Ok(arrived)
    }
}

/// The container stripe around a read of a [`MapGrepItems::Live`] Array: a
/// `.map`/`.grep` on a shared Array reads it live rather than on a snapshot
/// (#12484, ADR-0068 §16.1), so another thread's `push` must not reallocate the
/// item vector under the read. A no-op until a second mutator thread exists.
/// The guarded regions only copy or count elements; no user code runs in them.
// Cost: O(1).
fn live_read_guard(array: &Value) -> Option<crate::value::container_lock::ContainerStructGuard> {
    crate::value::container_lock::ContainerStructGuard::acquire_for(None, array)
}

impl MapGrepItems {
    /// A live view of `target` when it is a non-shaped, non-itemized Array
    /// (whose list-context elements are exactly its items), else the snapshot
    /// `snapshot` builds.
    // Cost: O(1) for an Array; `snapshot`'s cost otherwise.
    pub fn of(target: &Value, snapshot: impl FnOnce() -> Vec<Value>) -> Self {
        match target.view() {
            crate::value::ValueView::Array(_, kind)
                if !kind.is_itemized() && !super::shaped_array::is_shaped_array(target) =>
            {
                MapGrepItems::Live(target.clone())
            }
            _ => MapGrepItems::Snapshot(Arc::new(snapshot())),
        }
    }

    /// Whether there is no source element now.
    // Cost: O(1).
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// How many source elements there are now.
    // Cost: O(1).
    pub fn len(&self) -> usize {
        match self {
            MapGrepItems::Snapshot(items) => items.len(),
            MapGrepItems::Live(array) => match array.view() {
                crate::value::ValueView::Array(items, _) => {
                    let _guard = live_read_guard(array);
                    items.len()
                }
                _ => 0,
            },
            MapGrepItems::Chain(chain) => chain.lock().produced.len(),
        }
    }

    /// Whether a source read up to `pos` has nothing left: every element is
    /// read and, for a chain, the upstream has run dry too (its `len` counts
    /// only what the upstream produced so far).
    // Cost: O(1).
    pub fn drained_at(&self, pos: usize) -> bool {
        pos >= self.len()
            && match self {
                MapGrepItems::Chain(chain) => chain.exhausted(),
                _ => true,
            }
    }

    /// Run `f` over the source elements as they are now. A live Array is read
    /// under its container stripe, so `f` must not run user code.
    // Cost: O(1) plus `f`'s cost.
    pub fn with_items<R>(&self, f: impl FnOnce(&[Value]) -> R) -> R {
        match self {
            MapGrepItems::Snapshot(items) => f(items),
            MapGrepItems::Live(array) => match array.view() {
                crate::value::ValueView::Array(items, _) => {
                    let _guard = live_read_guard(array);
                    f(&items)
                }
                _ => f(&[]),
            },
            MapGrepItems::Chain(chain) => f(&chain.lock().produced),
        }
    }

    /// The source element at `index` as it is now, `None` past the end. A
    /// live Array's nqp null reads as its default, as its iterator yields it
    /// (#20085).
    // Cost: O(1).
    pub fn get(&self, index: usize) -> Option<Value> {
        match self {
            MapGrepItems::Live(array) => match array.view() {
                crate::value::ValueView::Array(items, kind) => {
                    let _guard = live_read_guard(array);
                    let slot = items.get(index)?;
                    Some(
                        items
                            .array_null_read(kind, index, slot)
                            .unwrap_or_else(|| slot.clone()),
                    )
                }
                _ => None,
            },
            _ => self.with_items(|items| items.get(index).cloned()),
        }
    }

    /// A copy of the source elements `start..end` (clamped to the length).
    // Cost: O(end - start).
    pub fn slice(&self, start: usize, end: usize) -> Vec<Value> {
        match self {
            MapGrepItems::Snapshot(items) => {
                let end = end.min(items.len());
                items
                    .get(start..end)
                    .map(<[Value]>::to_vec)
                    .unwrap_or_default()
            }
            MapGrepItems::Live(array) => match array.view() {
                crate::value::ValueView::Array(items, kind) => {
                    let _guard = live_read_guard(array);
                    let end = end.min(items.len());
                    let Some(slots) = items.get(start..end) else {
                        return Vec::new();
                    };
                    slots
                        .iter()
                        .enumerate()
                        .map(|(i, slot)| {
                            items
                                .array_null_read(kind, start + i, slot)
                                .unwrap_or_else(|| slot.clone())
                        })
                        .collect()
                }
                _ => Vec::new(),
            },
            MapGrepItems::Chain(chain) => {
                let state = chain.lock();
                let end = end.min(state.produced.len());
                state
                    .produced
                    .get(start..end)
                    .map(<[Value]>::to_vec)
                    .unwrap_or_default()
            }
        }
    }

    pub fn trace_edges(&self, visit: &mut dyn FnMut(&crate::gc::ErasedGc)) {
        match self {
            MapGrepItems::Snapshot(items) => {
                for v in items.iter() {
                    v.gc_trace(visit);
                }
            }
            MapGrepItems::Live(array) => array.gc_trace(visit),
            MapGrepItems::Chain(chain) => {
                let state = chain.lock();
                for v in state.produced.iter() {
                    v.gc_trace(visit);
                }
                state.source.trace_edges(visit);
            }
        }
    }
}
