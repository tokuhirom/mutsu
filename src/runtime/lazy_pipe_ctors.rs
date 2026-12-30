//! `LazyList` pipe-stage constructors (`map`/`grep`, index transforms,
//! stateful adaptors). They live above `value` because every pipe source goes
//! through [`crate::runtime::unbounded_range::pipe_source`], which needs the
//! `.succ`/`+` builtins to step an unbounded range (#10779).

use crate::value::{IndexTransform, LazyList, MapGrepSpec, PipeAdaptor, Value, ValueView};
use std::sync::Mutex;

/// `LazyList` methods kept beside their callers: `LazyList` lives in `mutsu-core`,
/// and an inherent method has to live in its type's crate (ADR-22524 D2).
pub(crate) trait LazyListLazyPipeCtorsExt: Sized {
    fn new_pipe(source: Value, func: Value, is_grep: bool) -> Self;
    fn new_index_pipe(source: Value, transform: IndexTransform) -> Self;
    fn new_adaptor_pipe(source: Value, func: Value, adaptor: PipeAdaptor) -> Self;
    fn new_stream_pipe(source: Value) -> Self;
    fn new_skip_first_pipe(source: Value) -> Self;
}

impl LazyListLazyPipeCtorsExt for LazyList {
    /// Create a lazy `map`/`grep` pipeline stage over `source`.
    ///
    /// The result stays lazy: its elements are produced on demand by pulling
    /// from `source` and applying `func`. The `__mutsu_lazylist_from_gather`
    /// marker is set so the VM's `.head`/`.first`/index dispatch routes through
    /// the bounded incremental-pull path.
    fn new_pipe(source: Value, func: Value, is_grep: bool) -> Self {
        let mut env = crate::env::Env::new();
        env.insert("__mutsu_lazylist_from_gather".to_string(), Value::TRUE);
        // `.is-lazy` of a map/grep Seq delegates to its source, so a stage
        // over an explicitly `.lazy` list is lazy even when the list is
        // finite: `(1..5).lazy.map(* + 1).raku` is `(2, ...).lazy.Seq` (#10918).
        if let ValueView::LazyList(ll) = source.view()
            && ll.is_lazy_marked()
        {
            env.insert(
                "__mutsu_preserve_lazy_on_array_assign".to_string(),
                Value::TRUE,
            );
        }
        // A `map`/`grep` stage of a lazy `.hyper` / `.race` stays one, with
        // its configuration (Rakudo's `HyperSeq.map` answers a `HyperSeq`).
        let (hyper_kind, hyper_config) = match source.view() {
            ValueView::LazyList(ll) => (ll.hyper_kind(), ll.hyper_config()),
            _ => Default::default(),
        };
        Self {
            fixtures: None,
            origin: None,
            env,
            cache: Mutex::new(Some(Vec::new())),
            generation_state: Mutex::new(None),
            compiled_code: None,
            compiled_fns: None,
            elems_count: None,
            scan_spec: None,
            sequence_spec: None,
            coroutine: None,
            lazy_pipe: Some(Mutex::new(MapGrepSpec {
                source: crate::runtime::unbounded_range::pipe_source(source),
                func,
                is_grep,
                source_idx: 0,
                done: false,
                index_transform: None,
                adaptor: None,
                pending_slip: None,
                whole_call: None,
                over_map_grep: false,
            })),
            closure_seq: None,
            walk_pending: None,
            cat_pull: None,
            list_context: false,
            hyper_kind,
            hyper_config,
            cached_no_sink: false,
            generator_origin: None,
            exhausted: Default::default(),
            producer: Default::default(),
            iterator_use: Default::default(),
            itemized: false,
        }
    }

    /// Create a lazy `.pairs`/`.antipairs`/`.kv` stage over `source`.
    ///
    /// Stays lazy (carries the gather + preserve markers so array assignment
    /// keeps it lazy, matching Rakudo where these methods are `.is-lazy` over a
    /// lazy list). Elements are produced on demand by pulling from `source` and
    /// applying the index transform with the source position as the key.
    fn new_index_pipe(source: Value, transform: IndexTransform) -> Self {
        let mut env = crate::env::Env::new();
        env.insert("__mutsu_lazylist_from_gather".to_string(), Value::TRUE);
        // An `IO::Handle.lines` / `.words` source (#16065) is finite: the
        // stage over it is as lazy as that Seq, not `.lazy`-marked.
        // A `Seq.new($iterator)` whose iterator is not `is-lazy` (#16132) is too.
        // So is a gather, or a stage over one that does not report lazy: the
        // stage pulls it on demand, which an infinite gather needs, but it
        // is no lazier than its source (#22017).
        let not_lazy_source = match source.view() {
            ValueView::Seq(body) => {
                body.has_io_lines_pipe_source()
                    || body.is_gather_source()
                    || (body.unpulled_iterator().is_some() && !body.is_lazy())
            }
            // Nor is a stage over a closure sequence with an end.
            ValueView::LazyList(ll) => {
                (ll.draws_on_open_source() || ll.has_finite_closure_endpoint())
                    && !ll.is_genuinely_lazy()
            }
            _ => false,
        };
        if !not_lazy_source {
            env.insert(
                "__mutsu_preserve_lazy_on_array_assign".to_string(),
                Value::TRUE,
            );
        }
        Self {
            fixtures: None,
            origin: None,
            env,
            cache: Mutex::new(Some(Vec::new())),
            generation_state: Mutex::new(None),
            compiled_code: None,
            compiled_fns: None,
            elems_count: None,
            scan_spec: None,
            sequence_spec: None,
            coroutine: None,
            lazy_pipe: Some(Mutex::new(MapGrepSpec {
                source: crate::runtime::unbounded_range::pipe_source(source),
                func: Value::NIL,
                is_grep: false,
                source_idx: 0,
                done: false,
                index_transform: Some(transform),
                adaptor: None,
                pending_slip: None,
                whole_call: None,
                over_map_grep: false,
            })),
            closure_seq: None,
            walk_pending: None,
            cat_pull: None,
            list_context: false,
            hyper_kind: Default::default(),
            hyper_config: None,
            cached_no_sink: false,
            generator_origin: None,
            exhausted: Default::default(),
            producer: Default::default(),
            iterator_use: Default::default(),
            itemized: false,
        }
    }

    /// Create a lazy stage driven by a stateful [`PipeAdaptor`] over `source`
    /// (`.skip`/`.rotor`/`.unique`/.../`Z`/`X`/`roundrobin`, #9159). `func`
    /// is only read by [`PipeAdaptor::MultiMap`]. For the multi-operand
    /// adaptors `source` is the first operand; the adaptor pulls from its own
    /// operand list.
    fn new_adaptor_pipe(source: Value, func: Value, adaptor: PipeAdaptor) -> Self {
        let mut ll = Self::new_pipe(source, func, false);
        ll.hyper_kind = Default::default();
        ll.hyper_config = None;
        if let Some(spec) = ll.lazy_pipe.as_mut() {
            spec.get_mut().unwrap_or_else(|e| e.into_inner()).adaptor = Some(Box::new(adaptor));
        }
        ll
    }

    /// Create a stage that hands `source`'s elements through unchanged, as
    /// lazy as `source` is (unlike an `Identity` [`Self::new_index_pipe`],
    /// which is `.lazy` and so always lazy). A streamed gather is one over
    /// its Seq (`Interpreter::gather_stream`): `.is-lazy` stays `False` and a
    /// strict consumer may reify it, as for the gather itself.
    fn new_stream_pipe(source: Value) -> Self {
        let mut ll = Self::new_pipe(source, Value::NIL, false);
        if let Some(spec) = ll.lazy_pipe.as_mut() {
            spec.get_mut().unwrap_or_else(|e| e.into_inner()).index_transform =
                Some(IndexTransform::Identity);
        }
        ll
    }

    /// Create the lazy view used by the left-exclusive sequence operators.
    /// The view drops one item as it pulls, preserving any generator carried
    /// by the source instead of snapshotting its currently-realized cache.
    fn new_skip_first_pipe(source: Value) -> Self {
        Self::new_index_pipe(source, IndexTransform::SkipFirst)
    }
}
