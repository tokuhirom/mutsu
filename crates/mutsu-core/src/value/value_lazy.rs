use super::*;

impl std::fmt::Debug for LazyList {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("LazyList")
            .field("has_compiled_code", &self.compiled_code.is_some())
            .field("has_coroutine", &self.coroutine.is_some())
            .field("has_lazy_pipe", &self.lazy_pipe.is_some())
            .finish()
    }
}

impl Clone for LazyList {
    fn clone(&self) -> Self {
        Self {
            fixtures: None,
            origin: self.origin.clone(),
            env: self.env.clone(),
            cache: Mutex::new(self.cache.lock().unwrap().clone()),
            generation_state: Mutex::new(self.generation_state.lock().unwrap().clone()),
            compiled_code: self.compiled_code.clone(),
            compiled_fns: self.compiled_fns.clone(),
            elems_count: self.elems_count.clone(),
            scan_spec: self
                .scan_spec
                .as_ref()
                .map(|s| Mutex::new(s.lock().unwrap().clone())),
            sequence_spec: self.sequence_spec.clone(),
            coroutine: self
                .coroutine
                .as_ref()
                .map(|c| Mutex::new(c.lock().unwrap().clone())),
            lazy_pipe: self
                .lazy_pipe
                .as_ref()
                .map(|p| Mutex::new(p.lock().unwrap().clone())),
            closure_seq: self
                .closure_seq
                .as_ref()
                .map(|c| Mutex::new(c.lock().unwrap().clone())),
            walk_pending: self
                .walk_pending
                .as_ref()
                .map(|w| Mutex::new(w.lock().unwrap().clone())),
            cat_pull: self
                .cat_pull
                .as_ref()
                .map(|c| Mutex::new(c.lock().unwrap().clone())),
            list_context: self.list_context,
            hyper_kind: self.hyper_kind,
            hyper_config: self.hyper_config,
            cached_no_sink: self.cached_no_sink,
            generator_origin: self.generator_origin.clone(),
            exhausted: std::sync::atomic::AtomicBool::new(self.is_exhausted()),
            iterator_use: self.iterator_use.clone(),
            producer: Default::default(),
            itemized: self.itemized,
        }
    }
}

impl LazyList {
    /// A copy of the reified elements `from..to` (clamped to what the cache
    /// holds). Forcing code fills the cache first and then reads only the
    /// window its caller asked for, so a consumer that walks the list one
    /// element at a time copies each element once instead of the whole
    /// prefix on every step (#10780).
    // Cost: O(k), k = to - from (clamped to the cached length).
    pub fn cache_window(&self, from: usize, to: usize) -> Vec<Value> {
        let cache = self.cache.lock().unwrap_or_else(|e| e.into_inner());
        let Some(cached) = cache.as_ref() else {
            return Vec::new();
        };
        let to = to.min(cached.len());
        if from >= to {
            return Vec::new();
        }
        cached[from..to].to_vec()
    }

    /// Elements `from..to` when all of them are reified already.
    // Cost: O(k), k = to - from.
    pub fn cached_window(&self, from: usize, to: usize) -> Option<Vec<Value>> {
        let cache = self.cache.lock().unwrap_or_else(|e| e.into_inner());
        let cached = cache.as_ref().filter(|cached| cached.len() >= to)?;
        Some(
            cached
                .get(from..to)
                .map(<[Value]>::to_vec)
                .unwrap_or_default(),
        )
    }

    /// True when this list is genuinely lazy (`.is-lazy`), so gist/Str/raku
    /// render a placeholder instead of materializing it. CatHandle pullers
    /// are intentionally excluded: their backing iterator is lazy internally,
    /// but Rakudo exposes them as eager `Seq`s.
    ///
    /// An infinite sequence/closure/scan/map-grep generator is only ever stored
    /// as a *live* `LazyList` when actually infinite (finite ones materialize to
    /// a `Seq`), so those specs are unconditionally lazy. A gather coroutine (or
    /// unevaluated body), however, is lazy **only** when explicitly marked
    /// `lazy` — a plain `gather` is `.is-lazy` `False` in Rakudo and must
    /// materialize on gist/Str rather than render a placeholder.
    pub fn is_genuinely_lazy(&self) -> bool {
        // `LHS xx *` (and `xx <huge>`) is stored as a bounded cache plus a
        // logical `elems_count` of `Inf` rather than a spec, so the spec arms
        // cannot see it -- but it is genuinely infinite and `(42 xx *).is-lazy`
        // is `True` in Rakudo; `has_infinite_generator` covers it.
        self.has_infinite_generator() || self.has_lazy_source()
    }

    /// The infinite arms of [`Self::is_genuinely_lazy`]: a generator no pull
    /// can exhaust.
    // Cost: O(1).
    pub fn has_infinite_generator(&self) -> bool {
        self.sequence_spec.is_some()
            || self
                .closure_seq
                .as_ref()
                .is_some_and(|state| state.lock().unwrap().endpoint.is_none())
            || self.scan_spec.is_some()
            || self.elems_count.as_ref().is_some_and(|c| {
                let f = c.to_f64();
                f.is_infinite() && f.is_sign_positive()
            })
    }

    /// What `.is-lazy` answers now: [`Self::is_genuinely_lazy`], except that
    /// a list a pull has read to the end of its source is no longer lazy
    /// (#17908), as Rakudo's `List.is-lazy` drops `$!todo` once fully
    /// reified. `is_genuinely_lazy` stays the structural question (is this a
    /// lazy generator at all), which the dispatch paths that route a
    /// `LazyList` ask; this one is for what the program observes: `.is-lazy`,
    /// the `.lazy` suffix of `.raku`, and the coercions that keep a lazy
    /// list lazy.
    // Cost: O(p), p = pipe stages walked by `pipe_bottoms_out_finite`.
    pub fn is_lazy_now(&self) -> bool {
        self.has_infinite_generator() || (!self.is_exhausted() && self.has_lazy_source())
    }

    /// The arms of [`Self::is_genuinely_lazy`] a finite source can satisfy: a
    /// pipe whose source is not provably finite and the explicit `lazy`
    /// marker.
    // Cost: O(p), p = pipe stages walked by `pipe_bottoms_out_finite`.
    fn has_lazy_source(&self) -> bool {
        // A `.map`/`.grep`/index pipe is lazy exactly when its SOURCE is:
        // Rakudo's `.is-lazy` on a map/grep Seq delegates to the source
        // iterator, so `(1..3).map(*+1)` and `gather {...}.map(*+1)` are
        // both `False` while `(1..Inf).map(*+1)` is `True`. Treating every
        // non-`SkipFirst` pipe as lazy made a pipe over a `gather` render
        // the `(...)` placeholder and refuse `.elems`.
        // `pipe_bottoms_out_finite` is the conservative complement (it
        // answers `false` for any source it cannot prove finite), so an
        // unrecognized source keeps the old lazy answer and this can never
        // turn an infinite pipe into a hang.
        self
                .lazy_pipe
                .as_ref()
                .is_some_and(|_| !self.pipe_bottoms_out_finite())
            // The `__mutsu_preserve_lazy_on_array_assign` marker is set
            // exclusively by an explicit `lazy` prefix / `.lazy` method call
            // (see `dispatch_core_str.rs`), including on an already-finite
            // list (`lazy 3,4,5` caches its 3 items but stays `.is-lazy` True
            // in Rakudo) — so the marker alone is sufficient regardless of
            // whether the list also carries a coroutine/body/compiled_code.
            || self.is_lazy_marked()
    }

    /// [`Self::renders_lazy_placeholder`] as the program observes it now: a
    /// list a pull has read to its end renders its elements (#17908).
    // Cost: as `is_lazy_now`.
    pub fn renders_lazy_now(&self) -> bool {
        self.is_lazy_now() && !self.is_finite_cat_pull()
    }

    /// Whether a pull has read this list to the end of its source (see the
    /// `exhausted` field).
    // Cost: O(1).
    pub fn is_exhausted(&self) -> bool {
        self.exhausted.load(std::sync::atomic::Ordering::Relaxed)
    }

    /// Record that a pull reached the end of this list's source: every
    /// element is now in `cache`.
    // Cost: O(1).
    pub fn mark_exhausted(&self) {
        self.exhausted
            .store(true, std::sync::atomic::Ordering::Relaxed);
    }

    /// The elements `.gist` shows of this list as an element of another one:
    /// the first `limit` pulled ones. `None` for a list that shows a
    /// placeholder, and for one nothing was pulled of.
    // Cost: O(limit).
    pub fn pulled_for_gist(&self, limit: usize) -> Option<Vec<Value>> {
        if self.is_genuinely_lazy() {
            return None;
        }
        let cache = self
            .cache
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        cache
            .as_deref()
            .map(|items| items.iter().take(limit).cloned().collect())
    }

    /// Whether gist/Str/raku should render a `...` placeholder rather than
    /// materializing this list. True for genuinely-lazy lists EXCEPT a
    /// `cat_pull` (`IO::CatHandle.lines`/`.handles`), which is finite — it reads
    /// to the end of the cat's handles — so it must materialize and render its
    /// elements (and compare structurally under `is-deeply`).
    pub fn renders_lazy_placeholder(&self) -> bool {
        self.is_genuinely_lazy() && !self.is_finite_cat_pull()
    }

    /// A `cat_pull` list that reads to the end of a finite source (a
    /// `CatHandle`'s handles, a `Channel`'s close), unlike a user iterator.
    pub fn is_finite_cat_pull(&self) -> bool {
        self.cat_pull.as_ref().is_some_and(|spec| {
            spec.lock().unwrap_or_else(|e| e.into_inner()).mode
                != crate::value::CatPullMode::UserIterator
        })
    }

    /// A finite pull list (`Channel.list`, a supply's lazy `.list`) that has
    /// not been read to its end: its cache does not hold its elements yet,
    /// so a pure reader (`flat_val`) would see too few (#17435).
    // Cost: O(1).
    pub fn is_unfinished_pull(&self) -> bool {
        self.is_finite_cat_pull()
            && self
                .cat_pull
                .as_ref()
                .is_some_and(|spec| !spec.lock().unwrap_or_else(|e| e.into_inner()).done)
    }

    /// Whether the truth of this list is decided by pulling its first element:
    /// a `gather`, a `.map`/`.grep` pipe, and a list that reads a live source
    /// (`Channel.list`, a supply's `.list`, #26047). The other kinds always
    /// have one.
    // Cost: O(1).
    pub fn is_true_by_first_element(&self) -> bool {
        self.coroutine.is_some() || self.lazy_pipe.is_some() || self.cat_pull.is_some()
    }

    /// Whether this list is backed by a live `IO::CatHandle` iterator.
    /// CatHandle iterators pull lazily internally, but Rakudo exposes both
    /// `.lines` and `.handles` as eager `Seq` values (`.is-lazy` is `False`).
    pub fn is_cat_pull(&self) -> bool {
        self.cat_pull.is_some()
    }

    /// Whether this list was produced from a `gather` block (carries the
    /// `__mutsu_lazylist_from_gather` env marker).
    pub fn is_from_gather(&self) -> bool {
        matches!(
            self.env
                .get("__mutsu_lazylist_from_gather")
                .map(Value::view),
            Some(ValueView::Bool(true))
        )
    }

    /// Whether this list is an infinite arithmetic/geometric sequence
    /// (`1..*`, `1,2,3...*`) or an infinite closure sequence (`1,1,*+*...*`).
    /// These reify on demand via `force_lazy_list_vm_n` (`fill_sequence_cache`
    /// / `extend_closure_sequence`), so a method that needs the whole list must
    /// raise `X::Cannot::Lazy` rather than read the (tiny) seed cache (L2b).
    pub fn is_infinite_spec(&self) -> bool {
        self.sequence_spec.is_some()
            || self
                .closure_seq
                .as_ref()
                .is_some_and(|state| state.lock().unwrap().endpoint.is_none())
    }

    /// The Seq a stream pipe ([`LazyList::new_stream_pipe`]) hands through,
    /// as `Interpreter::gather_stream` builds one over a gather: a pipe with
    /// no callback, no adaptor and the `Identity` transform, over a `Seq`.
    /// `None` for every other list.
    // Cost: O(1), one lock read.
    pub fn seq_stream_source(&self) -> Option<Value> {
        let spec = self.lazy_pipe.as_ref()?;
        let spec = spec.lock().unwrap_or_else(|e| e.into_inner());
        (matches!(spec.index_transform, Some(IndexTransform::Identity))
            && spec.adaptor.is_none()
            && spec.source_idx == 0
            && spec.source.is_seq_value()
            && !self.is_lazy_marked())
        .then(|| spec.source.clone())
    }

    /// Whether this list's gather coroutine has run to completion.
    // Cost: O(1), one lock read.
    pub fn gather_finished(&self) -> bool {
        self.coroutine
            .as_ref()
            .is_some_and(|c| c.lock().unwrap_or_else(|e| e.into_inner()).finished)
    }

    /// A closure sequence can have a concrete endpoint while still requiring
    /// incremental evaluation to discover it. Unlike `... *`, such a sequence
    /// is safe for strict consumers to reify to completion.
    pub fn has_finite_closure_endpoint(&self) -> bool {
        self.closure_seq
            .as_ref()
            .is_some_and(|state| state.lock().unwrap().endpoint.is_some())
    }

    /// Whether this `.map`/`.grep` lazy pipe bottoms out in a *definitively
    /// finite* source, so a strict reification (`.List`/`for`/`.flat`/gist) can
    /// force it to completion instead of keeping it lazy. Conservative: returns
    /// `true` ONLY when every stage of the source chain is provably finite
    /// (a `gather` coroutine — gathers always terminate —, a finite `Array`/
    /// `Seq`/`Slip`, a finite `Range`, or a `CatHandle` pull); returns `false`
    /// for an infinite range, an infinite sequence/closure spec, or any unrecognized
    /// source. Worst case a genuinely-finite pipe stays lazy (status quo) — it
    /// never turns an infinite pipe into a hang.
    pub fn pipe_bottoms_out_finite(&self) -> bool {
        let spec = match self.lazy_pipe.as_ref() {
            Some(p) => p,
            None => return false,
        };
        let spec = spec.lock().unwrap_or_else(|e| e.into_inner());
        // A multi-operand adaptor's finiteness depends on all its operands:
        // a zip ends with its shortest operand, while a cross product and a
        // roundrobin run as long as their longest one.
        let operand_finite = |op: &crate::value::PullOperand| match op {
            // A scalar is one element (`(gather {...}) X* 10`).
            crate::value::PullOperand::Source(v) => {
                Self::value_source_is_finite(v) || v.is_scalar_leaf()
            }
            crate::value::PullOperand::Extended { .. } => false,
            crate::value::PullOperand::Segments(items) => {
                items.iter().all(Self::value_source_is_finite_item)
            }
        };
        match spec.adaptor.as_deref() {
            Some(crate::value::PipeAdaptor::Zip { operands, .. }) => {
                operands.iter().any(operand_finite)
            }
            Some(
                crate::value::PipeAdaptor::Cross { operands, .. }
                | crate::value::PipeAdaptor::Roundrobin { operands, .. },
            ) => operands.iter().all(operand_finite),
            // A toggle does not say that it is lazy, whatever its source is:
            // its conditions may end it.
            Some(crate::value::PipeAdaptor::Toggle { .. }) => true,
            Some(crate::value::PipeAdaptor::Concat { parts, .. }) => {
                parts.iter().all(Self::value_source_is_finite)
            }
            Some(crate::value::PipeAdaptor::ArrayCells) => {
                let array = spec.source.clone();
                drop(spec);
                let tail = array.read_lazy_tail(|_, tail| tail.source.clone());
                tail.is_none_or(|source| Self::value_source_is_finite(&source))
            }
            _ => {
                let source = spec.source.clone();
                drop(spec);
                Self::value_source_is_finite(&source)
            }
        }
    }

    /// Whether this is a closure sequence with an end value it has not met
    /// yet. A built-in generator (`1 ... 20000`) runs no code of the program
    /// and always ends, so it does not count.
    // Cost: O(1), one lock read.
    pub fn has_unmet_closure_endpoint(&self) -> bool {
        self.closure_seq.as_ref().is_some_and(|state| {
            let state = state.lock().unwrap_or_else(|e| e.into_inner());
            state.endpoint.is_some() && state.native.is_none() && !state.finished
        })
    }

    /// Whether this list draws its elements from a gather (or a
    /// `.map`/`.grep`) that has not run
    /// to its end, or from a closure sequence that has not met its end value:
    /// the source itself, or a single-source pipe stage above one. Such a
    /// list may never end (`gather { take $_ for 1..* }`,
    /// `1, { $_ + 2 } ... 8`), so a streaming method stages over it instead
    /// of forcing it (#22017, #24400).
    /// Multi-operand adaptors (zip, cross, concat, ...) answer `false`.
    // Cost: O(p), p = pipe stages walked, one lock read each.
    pub fn draws_on_open_source(&self) -> bool {
        let Some(spec) = self.lazy_pipe.as_ref() else {
            return ((self.coroutine.is_some() || self.is_from_gather())
                && !self.gather_finished())
                || self.has_unmet_closure_endpoint();
        };
        let spec = spec.lock().unwrap_or_else(|e| e.into_inner());
        if spec.adaptor.is_some() {
            return false;
        }
        let source = spec.source.clone();
        drop(spec);
        match source.view() {
            ValueView::LazyList(ll) => ll.draws_on_open_source(),
            ValueView::Seq(body) => body.is_gather_source() || body.is_map_grep_source(),
            _ => false,
        }
    }

    /// Whether reading this list to its end is known to end: its elements are
    /// all there, or it is a stage over such a source that adds none of its
    /// own. Anything that runs code of the program per element answers `false`
    /// (a `.map` callback may slip an endless list, an iterator, a gather and
    /// a closure sequence may go on forever), and so does an unknown source.
    // Cost: O(p), p = pipe stages walked, one lock read each; O(n) more for
    // a list without a stage and below a `.flat`, n = elements of the source.
    pub fn surely_ends(&self) -> bool {
        self.ends_below(false)
    }

    /// [`Self::surely_ends`]; `flattened` says that a stage above flattens the
    /// elements.
    // Cost: as `surely_ends`.
    fn ends_below(&self, flattened: bool) -> bool {
        use crate::value::PipeAdaptor;
        let Some(spec) = self.lazy_pipe.as_ref() else {
            let cache = self.cache.lock().unwrap_or_else(|e| e.into_inner());
            // `.flat` cuts an endless list inside a list: at this length, or
            // by keeping it as an element. The elements are not all there then.
            let whole = |items: &Vec<Value>| {
                items.len() < crate::value::to_list::MAX_RANGE_EXPAND as usize
                    && items.iter().all(|item| {
                        item.is_scalar_leaf()
                            || !flattened
                                && !matches!(item.view(), ValueView::LazyList(_))
                                && !crate::value::flat::is_infinite_range(item)
                    })
            };
            let items_end = cache.as_ref().is_some_and(whole);
            drop(cache);
            return items_end && self.is_cache_only();
        };
        let spec = spec.lock().unwrap_or_else(|e| e.into_inner());
        let flattens = match (spec.adaptor.as_deref(), spec.index_transform) {
            // The read elements of a lazy array and the source of the others.
            (Some(PipeAdaptor::Concat { parts, .. }), _) => {
                let parts = parts.clone();
                drop(spec);
                return parts.iter().all(|part| Self::source_ends(part, flattened));
            }
            (Some(PipeAdaptor::Take { .. }), _) if !flattened => return true,
            // These answer at most the elements of the source.
            (
                Some(
                    PipeAdaptor::ArrayCells
                    | PipeAdaptor::Skip { .. }
                    | PipeAdaptor::Take { .. }
                    | PipeAdaptor::Last { .. }
                    | PipeAdaptor::ButLast { .. }
                    | PipeAdaptor::Chunk { .. }
                    | PipeAdaptor::Distinct(_)
                    | PipeAdaptor::Pairup,
                ),
                _,
            ) => false,
            (Some(_), _) => return false,
            (None, Some(transform)) => matches!(transform, IndexTransform::Flat),
            (None, None) if spec.is_grep => false,
            (None, None) => return false,
        };
        let source = spec.source.clone();
        drop(spec);
        Self::source_ends(&source, flattened || flattens)
    }

    // Cost: as `surely_ends`.
    fn source_ends(source: &Value, flattened: bool) -> bool {
        match source.view() {
            ValueView::LazyList(ll) => ll.ends_below(flattened),
            ValueView::Seq(body) => body.holds_eager_elements() && !flattened,
            ValueView::Array(..) => source
                .with_array_inplace(|data, _| {
                    let items_end = !flattened || data.iter().all(Value::is_scalar_leaf);
                    let rest = data.lazy_tail.as_deref().filter(|tail| !tail.done);
                    (items_end, rest.map(|tail| tail.source.clone()))
                })
                .is_some_and(|(items_end, rest)| {
                    items_end && rest.is_none_or(|rest| Self::source_ends(&rest, flattened))
                }),
            _ if source.is_range() => !crate::value::flat::is_infinite_range(source),
            _ => source.is_scalar_leaf(),
        }
    }

    /// A `PullOperand::Segments` element: a plain element counts once, a
    /// slipped lazy child is finite only if its own source is.
    fn value_source_is_finite_item(item: &Value) -> bool {
        !matches!(item.view(), ValueView::LazyList(_)) || Self::value_source_is_finite(item)
    }

    fn value_source_is_finite(source: &Value) -> bool {
        match source.view() {
            ValueView::Array(..) | ValueView::Slip(_) => true,
            // A lazy Seq over a not-yet-pulled iterator (#10891) is as lazy as
            // its iterator said it is; any other Seq holds its elements.
            ValueView::Seq(body) => !(body.is_lazy() && body.unpulled_iterator().is_some()),
            // A range is finite unless it is unbounded upward (`..*`, `..Inf`).
            ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. } => !crate::value::flat::is_infinite_range(source),
            ValueView::LazyList(ll) => {
                if ll.lazy_pipe.is_some() {
                    ll.pipe_bottoms_out_finite()
                } else if ll.is_finite_cat_pull() {
                    // `IO::CatHandle.lines` / `.handles` pull incrementally but
                    // always terminate at the end of the cat's finite handle
                    // list. A map/grep pipe above one is therefore safe for
                    // strict consumers to reify.
                    true
                } else if ll.is_infinite_spec() {
                    false
                } else if ll.has_finite_closure_endpoint() {
                    true
                } else {
                    // A gather coroutine (or an already-materialized gather body)
                    // is finite; sequence/closure/cat specs were ruled out above.
                    ll.coroutine.is_some() || ll.is_from_gather() || ll.is_cache_only()
                }
            }
            ValueView::Junction { values, .. } => values.iter().all(Self::value_source_is_finite),
            _ => false,
        }
    }

    /// Gate for the VM force/incremental-pull dispatch block: a gather-sourced
    /// list (eager or `lazy`), an infinite sequence/closure spec, a lazy
    /// `WALK(method)()` candidate-invocation list, or a triangle reduce.
    ///
    /// A triangle reduce (`[\op] SOURCE`) belongs here because its elements
    /// come from an accumulator walk that only `force_scan_lazy_list` knows how
    /// to run: without it, `.head(n)` read the (empty) element cache directly
    /// and answered `()`. It used to be masked by an eager 1000-element
    /// pre-compute at construction, which a lazy-pipe source cannot afford —
    /// that would run the pipe's user closure a thousand times.
    pub fn needs_vm_lazy_dispatch(&self) -> bool {
        self.is_from_gather()
            || self.is_infinite_spec()
            || self.closure_seq.is_some()
            || self.walk_pending.is_some()
            || self.cat_pull.is_some()
            || self.scan_spec.is_some()
    }

    /// Whether `my @a = <this list>` keeps the list as a reify-on-demand lazy
    /// array (L2b step 6, docs/lazy-arrays.md) instead of eagerly
    /// materializing. An explicit `lazy` marker always preserves; otherwise
    /// only an unreifiable source does — an infinite arithmetic/geometric or
    /// closure sequence, or a map/grep pipe over an infinite source. A pipe
    /// bottoming out in a finite source (a plain gather) and a finite cat-pull
    /// materialize eagerly, matching raku.
    ///
    /// `closure_seq` is safe to preserve here: `LazyList` lives behind a shared
    /// `Gc`, so ordinary Value clones share the reifier and its generated
    /// cache. An Array assigned the list keeps it as its lazy tail; element
    /// writes land in the Array's own `ArrayData`, never in the list.
    pub fn preserve_lazy_on_array_assign(&self) -> bool {
        self.is_lazy_marked()
            || self.sequence_spec.is_some()
            || self
                .closure_seq
                .as_ref()
                .is_some_and(|state| state.lock().unwrap().endpoint.is_none())
            || (self.lazy_pipe.is_some() && !self.pipe_bottoms_out_finite())
            // A triangle reduce over a lazy source (`[\~] 1..*`). This needs no
            // finiteness test the way the pipe above does: a scan only becomes a
            // `LazyList` at all when its input is already lazy
            // (`exec_reduction_op`'s `scan && input_is_lazy` gate), so a finite
            // `[\+] 1..10` never reaches here. It is the same unconditional
            // `scan_spec` arm `is_genuinely_lazy` already carries -- without it
            // the two disagreed, and `my @n = [\+] 1..*` reified 200_000
            // elements and answered `.is-lazy` False. For `[\~]` the same
            // forcing is quadratic in bytes and never finished at all.
            || self.scan_spec.is_some()
    }

    /// Whether this list is genuinely *infinite / unreifiable* — an infinite
    /// `...` sequence spec, an endpoint-less closure sequence, or a lazy
    /// map/grep pipe over an infinite source — as opposed to a merely
    /// `lazy`-marked but *finite* list (`lazy 1, 2`).
    /// This is `preserve_lazy_on_array_assign` MINUS the `is_lazy_marked` case.
    ///
    /// A `[...]` bracket-array of one keeps it lazy (`.is-lazy` True, `.elems`
    /// throws `X::Cannot::Lazy`), whether or not it was read.
    pub fn is_lazy_infinite(&self) -> bool {
        self.sequence_spec.is_some()
            || self
                .closure_seq
                .as_ref()
                .is_some_and(|state| state.lock().unwrap().endpoint.is_none())
            || (self.lazy_pipe.is_some() && !self.pipe_bottoms_out_finite())
    }

    /// Whether a laziness-preserving coercion (`.List`/`.Array`/`.list`/
    /// `.values`/`.cache`) keeps this map/grep pipe lazy instead of reifying it.
    /// Rakudo keeps any `.is-lazy` Seq lazy whether or not it is finite, so an
    /// explicitly `lazy`-marked pipe (`(1..3).lazy.map(* + 1).List` is `(...)`)
    /// stays lazy; an unmarked pipe over a finite source (`gather { … }.grep(…)`,
    /// which is not `.is-lazy`) reifies.
    pub fn coercion_keeps_pipe_lazy(&self) -> bool {
        !self.pipe_bottoms_out_finite() || self.is_lazy_marked()
    }

    /// Whether this list carries the `lazy` prefix marker (set by the `lazy`
    /// statement prefix / `.lazy` method).
    pub fn is_lazy_marked(&self) -> bool {
        matches!(
            self.env
                .get("__mutsu_preserve_lazy_on_array_assign")
                .map(Value::view),
            Some(ValueView::Bool(true))
        )
    }

    /// Whether `.map`/`.grep` on this list appends a lazy pipe stage
    /// (`is_lazy_pipe_source`) rather than forcing the list first: a pipe, an
    /// infinite spec, a closure sequence that has not met its end, a gather, a
    /// cat pull, or an explicitly `.lazy` finite
    /// list, whose map is still a lazy Seq in Rakudo (#10918).
    pub fn map_grep_appends_stage(&self) -> bool {
        self.lazy_pipe.is_some()
            || self.is_infinite_spec()
            || self.has_unmet_closure_endpoint()
            || self.is_from_gather()
            || self.cat_pull.is_some()
            || (self.is_lazy_marked() && self.is_cache_only())
    }

    /// Whether this list has no generator at all -- its elements are exactly
    /// its cache (`lazy <b c d>`) -- and so is finite.
    pub fn is_cache_only(&self) -> bool {
        self.coroutine.is_none()
            && self.compiled_code.is_none()
            && self.scan_spec.is_none()
            && self.sequence_spec.is_none()
            && self.lazy_pipe.is_none()
            && self.closure_seq.is_none()
            && self.cat_pull.is_none()
            && self.walk_pending.is_none()
            && self.elems_count.is_none()
            && self
                .cache
                .lock()
                .unwrap_or_else(|e| e.into_inner())
                .is_some()
    }

    /// Set the `lazy` prefix marker (see [`Self::is_lazy_marked`]): the list is
    /// `.is-lazy` even when it is known to be finite.
    pub fn mark_lazy(&mut self) {
        self.env.insert(
            "__mutsu_preserve_lazy_on_array_assign".to_string(),
            Value::TRUE,
        );
    }

    /// Drop the marker [`Self::mark_lazy`] sets, which a stage takes over from
    /// its source.
    pub fn unmark_lazy(&mut self) {
        self.env.remove("__mutsu_preserve_lazy_on_array_assign");
    }

    /// Whether this lazy list was coerced via `.List` (so `.WHAT` is `List`,
    /// not the default `Seq`). Mutually exclusive with array context in practice.
    pub fn in_list_context(&self) -> bool {
        self.list_context
    }

    /// Return a clone of this list tagged as a `.List`-coerced list. Preserves
    /// laziness (the generator is untouched) while making `.WHAT` report `List`.
    /// The coercion's result is a fresh value, outside the source scalar's
    /// container; a later scalar assignment may itemize that result again.
    pub fn with_list_context(&self) -> Self {
        let mut cloned = self.clone();
        cloned.list_context = true;
        cloned.itemized = false;
        cloned
    }

    /// The hyperization this list carries (`.hyper` / `.race`).
    pub fn hyper_kind(&self) -> super::HyperKind {
        self.hyper_kind
    }

    /// The `:batch` / `:degree` the hyperization was given, if any.
    pub fn hyper_config(&self) -> Option<(Option<i64>, Option<i64>)> {
        self.hyper_config
    }

    /// A clone that reports `HyperSeq` / `RaceSeq` and stays lazy.
    pub fn with_hyper_kind(
        &self,
        kind: super::HyperKind,
        config: Option<(Option<i64>, Option<i64>)>,
    ) -> Self {
        let mut cloned = self.clone();
        cloned.hyper_kind = kind;
        cloned.hyper_config = config;
        cloned.itemized = false;
        cloned
    }

    /// Return a clone of this list tagged as a plain `Seq` again (the `.Seq`
    /// coercion of a lazy `.List`/`.Array` view). The generator is untouched,
    /// so laziness is preserved.
    pub fn with_seq_context(&self) -> Self {
        let mut cloned = self.clone();
        cloned.list_context = false;
        cloned.itemized = false;
        if self.list_context {
            // `$list.Seq` is a new Seq over the list.
            cloned.iterator_use = Default::default();
        }
        cloned
    }

    /// Whether this list is a `.cache`-returned view whose sink is a no-op
    /// (see the `cached_no_sink` field doc on `LazyList`).
    pub fn is_cached_no_sink(&self) -> bool {
        // Neither does a `List` over an endless sequence (`(1..*).list`).
        self.cached_no_sink || (self.list_context && self.sequence_spec.is_some())
    }

    /// Return a clone tagged as a `.cache`-returned view (no-op on sink).
    pub fn with_cached_no_sink(&self) -> Self {
        let mut cloned = self.clone();
        cloned.cached_no_sink = true;
        cloned
    }

    /// Whether a plain scalar assignment itemized this list (see the
    /// `itemized` field doc on `LazyList`).
    pub fn is_itemized(&self) -> bool {
        self.itemized
    }

    /// Return a clone tagged as itemized by a `$s = SEQ` scalar assignment
    /// (no-op on a later sink of this same value).
    pub fn with_itemized(&self) -> Self {
        let mut cloned = self.clone();
        cloned.itemized = true;
        cloned
    }

    /// Keep the List view and scalar container when a deferred list is reified.
    /// The pull itself is performed by the caller before constructing this value.
    pub fn reified_value(&self, items: Vec<Value>) -> Value {
        if self.in_list_context() {
            let list = Value::array(items);
            if self.is_itemized() {
                list.item()
            } else {
                list
            }
        } else if self.is_itemized() {
            Value::seq(items).item()
        } else {
            Value::seq(items)
        }
    }

    /// The shared `.cache` `LazyList` arm: a genuinely-lazy list (infinite
    /// sequence, lazy pipe, cat-handle pull, …) must stay lazy under
    /// `.cache` — Rakudo's `.cache` reifies and caches elements on demand,
    /// it does not force the whole list. Returns the cached, list-context
    /// view (tagged both "sink is a no-op" and "`.WHAT` reports `List`")
    /// when this list needs that treatment; `None` when `.cache` should fall
    /// through to the generic Positional/Seq caching path instead.
    ///
    /// This logic was copy-pasted at five call sites (builtins, the runtime
    /// slow-path dispatcher, and the three VM call-method paths) before
    /// being collapsed here — see
    /// `todo/tickets/collapse-lazylist-cache-copies.md`.
    pub fn cache_lazy_view(&self) -> Option<Value> {
        if self.is_genuinely_lazy() || self.is_cat_pull() {
            Some(Value::lazy_list(crate::gc::Gc::new(
                self.with_cached_no_sink().with_list_context(),
            )))
        } else {
            None
        }
    }
}

// Constructors (`new_cached`, `new_sequence`, ...) and the scan-reduction
// forcer live in `value_lazy_ctors.rs` (same `impl LazyList` split across
// files to keep both under the repo's 500-line-per-file convention).

impl Clone for LazyThunkData {
    fn clone(&self) -> Self {
        Self {
            thunk: self.thunk.clone(),
            cache: Mutex::new(self.cache.lock().unwrap().clone()),
        }
    }
}
