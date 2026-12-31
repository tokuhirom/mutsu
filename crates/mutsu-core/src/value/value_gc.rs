//! GC Level 1a child visitor (ADR-0001/0002,
//! `docs/gc-level1-detailed-design.md` §3 / §7 / §11 step 2).
//!
//! Traces the direct `Value` children of a GC-candidate node. This is the
//! collector's "trace edges out of this node" primitive, distinct from
//! `Interpreter::visit_roots` (which enumerates ROOTS — where execution state
//! itself holds a `Value`).
//!
//! `gc_trace` yields the erased `Gc` node handle for every migrated `Gc<T>`
//! node variant (`Array`/`Hash`/`Set`/`Bag`/`Mix`/`ContainerRef`/`Sub`/
//! `Instance`/`LazyList`/`Promise`/`Channel`/`Pair`/`ValuePair`, plus the
//! `Gc<HashData>` inside a `HashEntryRef`), and recurses through every
//! *non-node* wrapper that owns or shares `Value`s (`Scalar`/`Capture`/`Seq`/`HyperSeq`/
//! `RaceSeq`/`Slip`/`Mixin`/`Junction`/`GenericRange`/`Proxy`/`Enum`/
//! `ParametricRole`/`CustomType`/`CustomTypeInstance`/`LazyThunk`/`LazyIoLines`)
//! so a `Gc` node nested inside one is still reached — otherwise the wrapper is
//! an invisible edge and a cycle through it is under-collected. Every remaining
//! variant (`Int`/`Str`/`Bool`/`Nil`/`Range`/`Version`/`Routine`/... and
//! `WeakSub`, a WEAK edge) cannot reach a live `Gc` node and is a no-op.

use super::AttrMap;
use super::ValueView;
use std::sync::{Arc, Condvar, Mutex};

use crate::gc::{ErasedGc, RootVisitor, Trace, visit_map_values};

use super::{
    ArrayData, BagData, BufData, ChannelState, EnumValue, HashData, InstanceAttrs, LazyList,
    MixData, MixinOverrides, PromiseState, SetData, SharedChannel, SharedPromise, SubData, Value,
};

impl Trace for super::PairData {
    fn trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        if let super::PairKey::Value(key) = &self.key {
            key.gc_trace(visit);
        }
        self.value.gc_trace(visit);
        if let Some(source) = &self.source {
            source.gc_trace(visit);
        }
    }

    fn drop_gc_edges(&mut self) {
        if let super::PairKey::Value(key) = &mut self.key {
            *key = Value::NIL;
        }
        self.value = Value::NIL;
        self.source = None;
    }
    /// A pair of edgeless values (`name => "Rex"`, a named argument) cannot
    /// be on a cycle.
    // Cost: O(1).
    fn currently_acyclic(&self) -> bool {
        let key_ok = match &self.key {
            super::PairKey::Value(key) => super::nanbox::word_has_no_gc_edge(key.nanbox_bits()),
            _ => true,
        };
        key_ok
            && super::nanbox::word_has_no_gc_edge(self.value.nanbox_bits())
            && self.source.is_none()
    }
}

/// Whether an `Arc`-shared wrapper is *uniquely owned* — its only holder is the
/// `Value` currently being traced.
///
/// The collector inlines a non-node wrapper into every holder's child list (it
/// has no node identity of its own). For a wrapper shared by N holders that is
/// correct only if N == 1: otherwise the wrapper's single `Arc`-held reference
/// to a `Gc` node is reported as N phantom edges, over-decrementing that node's
/// strong count during trial deletion (a single-threaded soundness bug —
/// `strong_after` underflow, seen as `MUTSU_GC_VERIFY` "survivor invariant
/// violation"; roles' `does` mixins share a `Mixin` this way). When shared we
/// therefore stop and treat the wrapper as an external root holder: its
/// contents stay conservatively alive. That can *under*-collect a cycle routed
/// solely through a shared immutable wrapper — a leak, never corruption or
/// use-after-free — which the proper (larger) fix of promoting these wrappers
/// to real `Gc` nodes would recover. A collect is stop-the-world (no mutator
/// runs), so `strong_count` is frozen and every phase reads the same value.
///
/// A shared wrapper is reported to the collector (`note_shared_edge`), which
/// offers its holder to a later collect once the wrapper is uniquely owned
/// again (#19779): without that, the other holder's later drop is a plain
/// `Arc` decrement that never offers the cycle again.
#[inline]
fn uniquely_owned<T: Send + Sync + 'static>(arc: &Arc<T>) -> bool {
    if Arc::strong_count(arc) == 1 {
        return true;
    }
    crate::gc::note_shared_edge(arc);
    false
}

/// Recurse into a shared `Arc<Vec<Value>>` sequence only when uniquely owned.
/// See [`uniquely_owned`].
#[inline]
fn trace_shared_slice(items: &Arc<Vec<Value>>, visit: &mut dyn FnMut(&ErasedGc)) {
    if uniquely_owned(items) {
        for v in items.iter() {
            v.gc_trace(visit);
        }
    }
}

impl Value {
    /// Hand each direct GC-managed (`Gc<T>`) child of this value to `visit`.
    ///
    /// Distinct from [`Value::visit_gc_children`], which visits `&Value` for
    /// root enumeration: `gc_trace` yields the erased `Gc` node handles the
    /// cycle collector walks between managed nodes. Migrated `Gc<T>` variants
    /// yield the node; non-node wrappers that own/share `Value`s recurse so a
    /// `Gc` node nested inside them is still reached (otherwise the wrapper is an
    /// invisible edge and a cycle through it is missed — an under-collect).
    #[inline]
    pub fn gc_trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        // Plain data (a string, a number) has no edge to yield: answered
        // inline, so a collect over a large array of strings makes no call
        // per element.
        if !self.0.is_gc_leaf() {
            self.gc_trace_edges(visit);
        }
    }

    /// Whether [`Self::gc_trace`] yields any node: the value is one, or an
    /// inline wrapper of this value alone holds one.
    // Cost: O(1) for a node or plain data; O(e), e = the elements of a wrapper.
    pub fn holds_gc_edge(&self) -> bool {
        let mut found = false;
        self.gc_trace(&mut |_| found = true);
        found
    }

    /// [`Self::gc_trace`] for a value that may hold edges.
    #[inline(never)]
    fn gc_trace_edges(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        // A lazy Match is a `Gc<MatchNode>` node: yield the handle WITHOUT
        // going through `view()`, which would materialize the match (allocate)
        // in the middle of a collect.
        if let Some(node) = self.0.match_node_erased() {
            visit(&node);
            return;
        }
        if let Some(node) = self.0.pair_node_erased() {
            visit(&node);
            return;
        }
        // A scalar leaf owns no `Gc` edge (the `_` arm below), and a plain
        // instance yields its attribute node (its arm): both from the tag,
        // without the general view (ADR-22594).
        if self.is_scalar_leaf() {
            return;
        }
        if self.0.is_instance()
            && let Some(instance) = self.as_instance()
        {
            visit(&instance.attributes.erased());
            return;
        }
        // Post-flip, the immutable multi-field payloads (Scalar, Capture, ...)
        // live behind one shared `Arc<...Box>`: when that box is shared by
        // N > 1 holders, tracing through every holder would over-count its
        // inner `Gc` edges (trial-deletion underflow). Treat a shared box as
        // an external root holder instead — same under-collect tradeoff as
        // `uniquely_owned` below. Node kinds and inline kinds pass through.
        if !self.0.value_bearing_arc_payload_uniquely_owned() {
            return;
        }
        // A code-bearing regex literal's captured scope owns arbitrary `Value`s
        // and would otherwise be an invisible edge: it VIEWS as a plain Regex
        // (deliberately — see `Value::RegexCaptured`), so the match arms below
        // cannot reach it. Probe the repr first. The captured `$_` (see
        // `RegexClosure::topic`) is the same kind of invisible edge.
        if let Some(topic) = self.0.regex_captured_topic() {
            topic.gc_trace(visit);
        }
        if let Some(scope) = self.0.regex_closure_scope() {
            if uniquely_owned(scope) {
                for v in scope.values() {
                    v.gc_trace(visit);
                }
            }
            return;
        }
        // The common node kinds yield their node through the typed peeks
        // (their arms below, ADR-22594).
        if let Some((data, _)) = self.as_array() {
            visit(&data.erased());
            return;
        }
        if let Some(data) = self.as_hash() {
            visit(&data.erased());
            return;
        }
        if let Some(cell) = self.as_container_ref() {
            visit(&cell.erased());
            return;
        }
        match self.view() {
            // Migrated `Gc<T>` node variants: yield the node itself. The
            // collector traces the node's own children via its `Trace` impl, so
            // we do NOT recurse into its contents here.
            ValueView::Hash(data) => visit(&data.erased()),
            ValueView::Array(data, _) => visit(&data.erased()),
            ValueView::Set(data, _) => visit(&data.erased()),
            ValueView::Bag(data, _) => visit(&data.erased()),
            ValueView::Mix(data, _) => visit(&data.erased()),
            ValueView::ContainerRef(cell) => visit(&cell.erased()),
            ValueView::Sub(data) => visit(&data.erased()),
            ValueView::Instance { attributes, .. } => visit(&attributes.erased()),
            ValueView::LazyList(ll) => visit(&ll.erased()),
            // A deferred entry lvalue reference holds a strong node for the
            // container it is anchored to (the hash it keys into, the array it
            // indexes into, or the shared cell); yield it so a cycle routed
            // through a stored entry-ref is still reached.
            ValueView::HashEntryRef { root, .. } => match root {
                crate::value::EntryRoot::Hash(hash) => visit(&hash.erased()),
                crate::value::EntryRoot::Array(arr) => visit(&arr.erased()),
                crate::value::EntryRoot::Cell(cell) => visit(&cell.erased()),
            },

            // Non-node wrappers that own/share `Value`s: recurse so a `Gc` node
            // nested inside is reached. `Box`-owned wrappers recurse
            // unconditionally (single holder); `Arc`-shared wrappers recurse
            // only when uniquely owned (see `uniquely_owned` for why a shared
            // wrapper would over-decrement). `WeakSub` is a WEAK edge — not
            // traced.
            ValueView::Scalar(v) => v.gc_trace(visit),
            ValueView::Capture { positional, named } => {
                for v in positional.iter() {
                    v.gc_trace(visit);
                }
                for v in named.values() {
                    v.gc_trace(visit);
                }
            }
            ValueView::VarRef { value, .. } => value.gc_trace(visit),
            ValueView::Slip(crate::value::SlipItems::Owned(items)) => {
                trace_shared_slice(&items, visit)
            }
            // A shared Slip's node is a `Gc` edge, as an Array view's is.
            ValueView::Slip(crate::value::SlipItems::Shared(data)) => visit(&data.erased()),
            // `SeqBody` holds its own `Value` edges (the retained decode
            // generations AND `SeqSource`'s `Iterator`/`IoLines` handle
            // value) — `trace_edges` walks both, never syncing/pulling
            // (ADR-0034 §2.5, mirroring `NativeBacking::trace_edges`).
            ValueView::Seq(body) | ValueView::HyperSeq(body) | ValueView::RaceSeq(body) => {
                if uniquely_owned(&body) {
                    body.trace_edges(visit);
                }
            }
            // The mixin's overrides map is a `Gc` node of its own, so yield the
            // node and let its `Trace` impl walk the override values — no
            // uniqueness gate needed (the shared-wrapper phantom-edge problem
            // only exists for `Arc` wrappers the collector has to inline).
            ValueView::Mixin(inner, overrides) => {
                if uniquely_owned(inner) {
                    inner.gc_trace(visit);
                }
                visit(&overrides.erased());
            }
            ValueView::Junction { values, .. } => trace_shared_slice(&values, visit),
            ValueView::GenericRange { start, end, .. } => {
                start.gc_trace(visit);
                end.gc_trace(visit);
            }
            ValueView::Proxy {
                fetcher,
                storer,
                subclass,
                ..
            } => {
                fetcher.gc_trace(visit);
                storer.gc_trace(visit);
                if let Some((_, attrs)) = subclass {
                    visit(&attrs.erased());
                }
            }
            // An enum value can carry an arbitrary `Value` payload.
            ValueView::Enum {
                value: EnumValue::Generic(v),
                ..
            } => v.gc_trace(visit),
            ValueView::ParametricRole { type_args, .. } => {
                for v in type_args.iter() {
                    v.gc_trace(visit);
                }
            }
            ValueView::CustomType(data) => data.how.gc_trace(visit),
            ValueView::CustomTypeInstance(data) => {
                data.how.gc_trace(visit);
                if uniquely_owned(&data.attributes) {
                    for v in data.attributes.values() {
                        v.gc_trace(visit);
                    }
                }
            }
            // A lazy thunk holds its (possibly closure-capturing) block and any
            // cached forced result — both can close a cycle.
            ValueView::LazyThunk(data) => {
                if uniquely_owned(&data) {
                    data.thunk.gc_trace(visit);
                    if let Ok(cache) = data.cache.lock()
                        && let Some(v) = cache.as_ref()
                    {
                        v.gc_trace(visit);
                    }
                }
            }
            // Migrated async `Gc<T>` node variants (§11 steps 6-7): yield the
            // node; its `Trace` impl walks the held result / queue / callbacks.
            ValueView::Promise(p) => visit(&p.erased()),
            ValueView::Channel(c) => visit(&c.erased()),
            _ => {}
        }
    }
}

/// A promise node's `Value` edges are its resolved `result`, its bound
/// user `scheduler` (ADR-0105 D1) and its `dynamic_scope`. Its queued
/// `waiters` are boxed `FnOnce` closures — opaque to a visitor (they may capture
/// `Value`s, but those are unreachable through this node until the callback runs
/// and are dropped when the promise resolves), so they are not traced.
/// Async node migration (§11 step 6).
impl Trace for (Mutex<PromiseState>, Condvar) {
    fn trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        if let Ok(state) = self.0.lock() {
            state.result.gc_trace(visit);
            if let Some(scheduler) = &state.scheduler {
                scheduler.gc_trace(visit);
            }
            if let Some(scope) = &state.dynamic_scope {
                scope.gc_trace(visit);
            }
            // A parked task's frame (#19819): a promise only that frame
            // references is a cycle through its subscriber list.
            for subscriber in &state.waiters {
                subscriber.gc_trace(visit);
            }
        }
    }
    fn drop_gc_edges(&mut self) {
        if let Ok(state) = self.0.get_mut() {
            state.result = Value::Nil;
            state.scheduler = None;
            state.dynamic_scope = None;
            // Dropped once the collect has released the world: a parked
            // task's drop takes its whole interpreter down.
            super::promise_wake::detach_subscribers(std::mem::take(&mut state.waiters));
        }
    }
}

/// A channel node's `Value` edges are its buffered `queue`, its `failure`, the
/// emitters and notifiers of its `Channel.Supply` taps, and its `closed_promise` node. Async node migration (§11 step 7).
impl Trace for (Mutex<ChannelState>, Condvar) {
    fn trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        if let Ok(state) = self.0.lock() {
            for v in &state.queue {
                v.gc_trace(visit);
            }
            if let Some(f) = &state.failure {
                f.gc_trace(visit);
            }
            for tap in &state.taps {
                tap.emitter.gc_trace(visit);
                if let Some(n) = &tap.notifier {
                    n.gc_trace(visit);
                }
            }
            visit(&state.closed_promise.erased());
        }
    }
    fn drop_gc_edges(&mut self) {
        if let Ok(state) = self.0.get_mut() {
            state.queue.clear();
            state.failure = None;
            state.taps.clear();
        }
    }
}

/// A lazy list captures an `env` and a materialization `cache` of `Value`s, both
/// of which can close a cycle (a gather/closure sequence that captures the very
/// list it produces). Third-wave migration (§11 step 10).
///
/// First cut traces the `env` + `cache` + `elems_count` — the dominant
/// env-capture cycle sources. The on-demand spec states (coroutine / lazy-pipe /
/// closure-seq / scan / walk / cat) also hold `Value`s; leaving them untraced is
/// *conservative* (a cycle routed only through them is not reclaimed, never
/// wrongly freed) and is the documented step-10 follow-up.
impl Trace for LazyList {
    fn trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        // Same shared-overlay rule as `SubData::trace`: claim the captured
        // env map's edges only as its sole holder.
        //
        // Only the overlay: a layered capture's shared system-name layers
        // (`Env::layered_capture`) are held by every closure of their scope
        // and by the tier that memoized them, so they are external holders
        // in exactly the same sense (#9170).
        if self.env.gc_overlay_uniquely_owned() {
            for v in self.env.overlay_values() {
                v.gc_trace(visit);
            }
        }
        if let Some(merged) = self.env.gc_capture_merged() {
            for v in merged.values() {
                v.gc_trace(visit);
            }
        }
        if let Ok(cache) = self.cache.lock()
            && let Some(items) = cache.as_ref()
        {
            for v in items {
                v.gc_trace(visit);
            }
        }
        if let Ok(gen_state) = self.generation_state.lock()
            && let Some(items) = gen_state.as_ref()
        {
            for v in items {
                v.gc_trace(visit);
            }
        }
        if let Some(n) = &self.elems_count {
            n.gc_trace(visit);
        }
    }
    fn drop_gc_edges(&mut self) {
        // Sever only a uniquely-owned overlay — see `SubData::drop_gc_edges`.
        if self.env.gc_overlay_uniquely_owned() {
            for v in self.env.overlay_values_mut() {
                *v = Value::Nil;
            }
        }
        if self.env.gc_capture_merged().is_some() {
            self.env.drop_capture_merged();
        }
        if let Ok(mut cache) = self.cache.lock() {
            *cache = None;
        }
        if let Ok(mut gen_state) = self.generation_state.lock() {
            *gen_state = None;
        }
        self.elems_count = None;
    }
}

/// A closure's captured `env`, upvalues and `.assume`d args hold `Value`s that
/// can close a cycle (a recursive closure captures itself; two closures
/// capture each other). Second-wave migration (§11 step 9).
impl Trace for SubData {
    fn trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        // The captured env's overlay map is `Arc`-shared across every closure
        // captured from the same frame (an env clone is an Arc bump). The map
        // owns its `Gc` handles ONCE, so trace them from this node only when
        // it is the map's sole holder — otherwise N sharers would each claim
        // the same edges and over-decrement live nodes during trial deletion
        // (false reclaim: `$*PROGRAM`'s attrs wiped in S11-modules/require.t).
        // A shared map acts as an external root holder instead: conservative —
        // a cycle routed solely through it defers (never corrupts). Flattened
        // captures (`clone_env` at Sub creation) build a fresh map, so the
        // common closure-capture cycles stay uniquely owned and collectable.
        //
        // Only the overlay: a layered capture's shared system-name layers
        // (`Env::layered_capture`) are held by every closure of their scope
        // and by the tier that memoized them, so they are external holders
        // in exactly the same sense (#9170).
        if self.env.gc_overlay_uniquely_owned() {
            for v in self.env.overlay_values() {
                v.gc_trace(visit);
            }
        }
        if let Some(merged) = self.env.gc_capture_merged() {
            for v in merged.values() {
                v.gc_trace(visit);
            }
        }
        // The creating method's invocant, held by the closure's record.
        if let Some(Some(invocant)) = self.fixtures.as_ref().map(|f| f.invocant.as_ref()) {
            invocant.gc_trace(visit);
        }
        for v in &self.assumed_positional {
            v.gc_trace(visit);
        }
        for v in self.assumed_named.values() {
            v.gc_trace(visit);
        }
        // A slot-addressed capture may live only here, not in `env`.
        for v in self.upvalues.iter().flatten() {
            v.gc_trace(visit);
        }
    }
    fn drop_gc_edges(&mut self) {
        // Sever only a uniquely-owned overlay, mirroring `trace`: a shared map
        // is still in use by its other holders — and `values_mut` on it would
        // COW-clone the whole map mid-reclaim, running `Gc::clone`s that
        // corrupt the collector's scratch counts.
        if self.env.gc_overlay_uniquely_owned() {
            for v in self.env.overlay_values_mut() {
                *v = Value::Nil;
            }
        }
        if self.env.gc_capture_merged().is_some() {
            self.env.drop_capture_merged();
        }
        if let Some(fixtures) = self.fixtures.as_mut() {
            fixtures.invocant = None;
        }
        self.assumed_positional.clear();
        self.assumed_named.clear();
        self.upvalues.clear();
    }
}

/// An object's per-attribute cell holds `Value`s that can close a cycle
/// (`$obj.parent = $obj`, mutually-referential objects). The attribute cell is
/// interior-mutable (`AttrCell = RwLock<..>`, inline in the node), so severing is a plain cell
/// write. Second-wave migration (§11 step 9).
impl Trace for InstanceAttrs {
    fn trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        // An alias node's one edge is its owner, which traces the attributes
        // (ADR-19510).
        if let Some(owner) = self.alias_owner() {
            visit(&owner.erased());
            return;
        }
        // Raw: tracing must not materialize (allocate) lazy attributes, and a
        // pending lazy source holds no edges (see `lazy_attrs.rs`).
        for v in self.as_map_raw().values() {
            v.gc_trace(visit);
        }
        if let Some(node) = self.rakuast_base() {
            node.gc_trace(visit);
        }
    }
    fn drop_gc_edges(&mut self) {
        // An alias severs only its own edge: its owner may still be live.
        if self.alias_owner().is_some() {
            self.sever_alias_edge();
            return;
        }
        self.clear_gc_edges();
    }
    /// Queue the Raku `DESTROY` at node death (last-live-handle drop or cycle
    /// reclaim) instead of waiting for the memory drop, which the candidate
    /// buffer can defer indefinitely (t/destroy.t under `MUTSU_GC=on`).
    fn finalize(&self) {
        self.finalize_destroy();
    }
    fn finalize_clones_edges(&self) -> bool {
        self.queue_destroy && !self.finalized.load(std::sync::atomic::Ordering::Relaxed)
    }
    /// An object whose attributes are all strings, numbers and other
    /// edgeless values cannot be on a cycle. A loop that builds such objects
    /// (`Dog.new(name => "Rex", legs => 4)`) survivor-drops each one at least
    /// once, and each collect then trial-deleted thousands of them for
    /// nothing (#19293). Asked at collect time only: a reused instance is
    /// survivor-dropped on every method call, where the already-buffered
    /// one-load fast path must stay (asking at every drop made those calls
    /// ~2k instructions dearer).
    // Cost: O(a), a = attributes.
    fn acyclic_at_collect(&self) -> bool {
        self.currently_edgeless()
    }
}

/// The QuantHash datas hold `Value`s only in their `original_keys` back-map
/// (the primary `elements`/`counts`/`weights` maps are keyed by string and hold
/// no `Value`s), so tracing that map covers every GC child.
impl Trace for SetData {
    fn trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        if let Some(keys) = &self.original_keys {
            for v in keys.values() {
                v.gc_trace(visit);
            }
        }
    }

    fn drop_gc_edges(&mut self) {
        // The `original_keys` back-map is the QuantHash's only Value-holding field.
        self.original_keys = None;
    }
}

impl Trace for BagData {
    fn trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        if let Some(keys) = &self.original_keys {
            for v in keys.values() {
                v.gc_trace(visit);
            }
        }
    }

    fn drop_gc_edges(&mut self) {
        self.original_keys = None;
    }
}

impl Trace for MixData {
    fn trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        if let Some(keys) = &self.original_keys {
            for v in keys.values() {
                v.gc_trace(visit);
            }
        }
    }

    fn drop_gc_edges(&mut self) {
        self.original_keys = None;
    }
}

/// A lazy Match node's only traced edge is its memoized materialization
/// (`Gc<InstanceAttrs>`). The `Arc<CapNode>` payload can hold `Value`s
/// (`ast`, `regex_vars`, code-block contexts), but the capture tree is shared
/// across sibling Matches and the reduce log, so per the shared-wrapper rule
/// its contents are treated as externally rooted (conservative — a cycle
/// routed solely through a capture node's `ast` defers, never corrupts; see
/// [`uniquely_owned`]).
impl Trace for super::MatchNode {
    fn trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        if let Some(attrs) = self.forced() {
            visit(&attrs.erased());
        }
        if let Some(list) = self.memoized_list() {
            list.gc_trace(visit);
        }
        if let Some(named) = self.memoized_named() {
            named.gc_trace(visit);
        }
    }
    fn drop_gc_edges(&mut self) {
        self.take_attrs_for_gc();
    }
    /// No edge until the Match is materialized. A `~~` hit hands its Match
    /// to `$/` and to the expression's result, so dropping the result was a
    /// survivor-drop on every successful match: a candidate-buffer push
    /// (~160 instructions, plus a `Weak` that kept the allocation until the
    /// next drain) for a node the program usually never materializes.
    // Cost: O(1).
    fn currently_acyclic(&self) -> bool {
        self.forced().is_none() && self.memoized_list().is_none() && self.memoized_named().is_none()
    }
}

impl Trace for super::ContainerCell {
    fn trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        // The bind cell's inner value is the single edge out of a `ContainerRef`
        // node — this is what makes self-binding cycles (`%h<k> := %h`,
        // `@a[0] := @a`) reachable through the Gc graph.
        if let Ok(inner) = self.lock() {
            inner.gc_trace(visit);
        }
        let Some(extras) = self.extras() else {
            return;
        };
        if let Ok(weight) = extras.quanthash_weight.lock()
            && let Some(weight) = weight.as_ref()
        {
            weight.key.gc_trace(visit);
            weight.source.gc_trace(visit);
        }
        if let Ok(d) = extras.default.lock()
            && let Some(d) = d.as_ref()
        {
            d.gc_trace(visit);
        }
        if let Ok(m) = extras.var_mixin.lock()
            && let Some(m) = m.as_ref()
        {
            m.gc_trace(visit);
        }
        // A custom descriptor bound onto the cell (ADR-20492); only a cell
        // with a noted side edge can carry one.
        if self.may_have_side_edges()
            && let Ok(c) = extras.constraint.lock()
            && let Some(hook) = c.as_ref().and_then(|c| c.hook.as_ref())
        {
            hook.gc_trace(visit);
        }
    }

    /// A cell holding an immediate (a small Int, a Num, a Bool, `Nil`, a
    /// type object) with no `is default` value and no QuantHash weight has no
    /// `Gc` edge. Such cells die by the million in a loop that rebinds a
    /// scalar (`$limit := @a[$i]` makes a fresh readonly binding cell per
    /// iteration, and the old one is dropped while the env still holds it);
    /// buffering each as a candidate filled the buffer every few thousand
    /// iterations and triggered a stop-the-world collect that reclaimed
    /// nothing (#17337). `try_lock`: a drop can run while this cell's own
    /// lock is held (a store replacing a value that references the cell), and
    /// a cell that is busy simply takes the conservative answer.
    // Cost: O(1).
    fn currently_acyclic(&self) -> bool {
        let Ok(inner) = self.slot.try_lock() else {
            return false;
        };
        if !super::nanbox::word_is_refcount_free(inner.nanbox_bits()) {
            return false;
        }
        drop(inner);
        // Neither side field has ever been given a value: both are `None`
        // without taking their locks (`ContainerCell::meta`'s `SIDE_EDGES`).
        if !self.may_have_side_edges() {
            return true;
        }
        let Some(extras) = self.extras() else {
            return true;
        };
        matches!(extras.quanthash_weight.try_lock(), Ok(w) if w.is_none())
            && matches!(extras.default.try_lock(), Ok(d) if d.is_none())
            && matches!(extras.var_mixin.try_lock(), Ok(m) if m.is_none())
            && matches!(extras.constraint.try_lock(), Ok(c) if c.as_ref().is_none_or(|c| c.hook.is_none()))
    }

    fn drop_gc_edges(&mut self) {
        // Break the cell's single edge (reclaim). `&mut self` => no lock needed.
        if let Ok(inner) = self.get_mut() {
            *inner = Value::Nil;
        }
        if let Some(extras) = self.meta_mut().extras_mut() {
            if let Ok(weight) = extras.quanthash_weight.get_mut() {
                *weight = None;
            }
            if let Ok(d) = extras.default.get_mut() {
                *d = None;
            }
            if let Ok(m) = extras.var_mixin.get_mut() {
                *m = None;
            }
            if let Ok(c) = extras.constraint.get_mut()
                && c.as_ref().is_some_and(|c| c.hook.is_some())
            {
                *c = None;
            }
        }
    }
}

impl Trace for ArrayData {
    /// ADR-18637 S1: a write is about to happen, so a snapshot of this node
    /// validated against `snapshot_version` must stop being served. Unset
    /// (no snapshot was ever published of this node) costs one load.
    // Cost: O(1).
    #[inline]
    fn note_mutable_access(&self) {
        if let Some(version) = self.snapshot_version.get() {
            version.fetch_add(1, std::sync::atomic::Ordering::AcqRel);
        }
    }

    fn trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        for v in &self.items {
            v.gc_trace(visit);
        }
        // A native-backed array's superseded decode generations (docs/adr/0030
        // §2.2) still hold `Value` edges the refcount accounting has counted —
        // visiting only the live one would under-report edges.
        if let Some(nb) = &self.native {
            nb.trace_edges(visit);
        }
        if let Some(d) = &self.default {
            d.gc_trace(visit);
        }
        if let Some(tail) = &self.lazy_tail {
            tail.source.gc_trace(visit);
        }
        for layer in self.composition.layers() {
            visit(&layer.erased());
        }
    }

    fn drop_gc_edges(&mut self) {
        // Clearing the elements drops every outgoing edge. `&mut self` is
        // supplied by the collector via the backing `Arc` (gc::gc_drop_edges).
        // Dropping `native` cascades through every retained generation.
        self.items.clear();
        self.head = 0;
        self.native = None;
        self.default = None;
        self.lazy_tail = None;
        self.composition.clear();
    }
}

/// A `Buf`/`Blob`'s bytes hold no `Value`s, so this node has no outgoing edges
/// at all: it can never be part of a cycle, and ADR-0001's container type filter
/// therefore pays nothing for it beyond the refcount every `Gc` has. Both
/// methods are deliberately empty rather than absent, so that adding a `Value`
/// field to `BufData` later would show up here as an obvious omission.
impl Trace for BufData {
    fn trace(&self, _visit: &mut dyn FnMut(&ErasedGc)) {}

    fn drop_gc_edges(&mut self) {}
}

/// A `Mixin`'s overrides map holds arbitrary `Value`s (a `but`-mixed method
/// closure, a role-punned instance, an allomorph's `Str` half), any of which
/// can close a cycle — `my $o = 1 but role { method self-ref { $o } }`. It is a
/// GC node because `^set_name` writes it in place through every alias
/// (ADR-0013); being a node also means its edges are traced exactly once,
/// however many mixin values share the map.
impl Trace for MixinOverrides {
    fn trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        for v in self.overrides().values() {
            v.gc_trace(visit);
        }
        self.for_each_added_method(|v| v.gc_trace(visit));
        visit(&self.attributes().erased());
    }

    fn drop_gc_edges(&mut self) {
        self.overrides_mut().clear();
        self.clear_added_methods();
        // Swap the role cell for a fresh empty one instead of clearing it in
        // place. A `DESTROY` snapshot (`finalize_white`) can keep this node
        // alive past the reclaim, and its `attributes` handle is then dropped
        // outside the collect window against a count trial deletion already
        // took to zero (the reclaimed cell is freed with the garbage), which
        // underflowed `Gc::drop` (#15441). The old handle drops inertly here.
        self.attributes = crate::gc::Gc::new(InstanceAttrs::role_storage(AttrMap::new()));
    }
}

impl Trace for HashData {
    /// ADR-18637 S1 for hashes (#19975): a write is about to happen, so a
    /// snapshot of this node must stop being served.
    // Cost: O(1).
    #[inline]
    fn note_mutable_access(&self) {
        self.snapshot_version.bump();
    }

    fn trace(&self, visit: &mut dyn FnMut(&ErasedGc)) {
        for v in self.map.values() {
            v.gc_trace(visit);
        }
        if let Some(keys) = &self.original_keys {
            for v in keys.values() {
                v.gc_trace(visit);
            }
        }
        if let Some(d) = &self.default {
            d.gc_trace(visit);
        }
        for layer in self.composition.layers() {
            visit(&layer.erased());
        }
    }

    fn drop_gc_edges(&mut self) {
        self.map.clear();
        self.original_keys = None;
        self.default = None;
        self.composition.clear();
    }
}

impl Value {
    #[allow(dead_code)]
    pub fn visit_gc_children(&self, visitor: &mut dyn RootVisitor) {
        match self.view() {
            ValueView::Array(data, _) => data.visit_gc_children(visitor),
            ValueView::Hash(data) => data.visit_gc_children(visitor),
            ValueView::Set(data, _) => {
                if let Some(keys) = &data.original_keys {
                    visit_map_values(visitor, keys);
                }
            }
            ValueView::Bag(data, _) => {
                if let Some(keys) = &data.original_keys {
                    visit_map_values(visitor, keys);
                }
            }
            ValueView::Mix(data, _) => {
                if let Some(keys) = &data.original_keys {
                    visit_map_values(visitor, keys);
                }
            }
            ValueView::Pair(_, v) => visitor.visit_value(v),
            ValueView::ValuePair(k, v) => {
                visitor.visit_value(k);
                visitor.visit_value(v);
            }
            ValueView::Sub(data) => data.visit_gc_children(visitor),
            ValueView::Instance { attributes, .. } => attributes.visit_gc_children(visitor),
            ValueView::ContainerRef(cell) => {
                if let Ok(guard) = cell.lock() {
                    visitor.visit_value(&guard);
                }
            }
            ValueView::Promise(p) => p.visit_gc_children(visitor),
            ValueView::Channel(c) => c.visit_gc_children(visitor),
            _ => {}
        }
    }
}

impl ArrayData {
    #[allow(dead_code)]
    pub fn visit_gc_children(&self, visitor: &mut dyn RootVisitor) {
        for v in &self.items {
            visitor.visit_value(v);
        }
        if let Some(d) = &self.default {
            visitor.visit_value(d);
        }
        if let Some(tail) = &self.lazy_tail {
            visitor.visit_value(&tail.source);
        }
    }
}

impl HashData {
    #[allow(dead_code)]
    pub fn visit_gc_children(&self, visitor: &mut dyn RootVisitor) {
        visit_map_values(visitor, &self.map);
        if let Some(keys) = &self.original_keys {
            visit_map_values(visitor, keys);
        }
        if let Some(d) = &self.default {
            visitor.visit_value(d);
        }
    }
}

impl SubData {
    #[allow(dead_code)]
    pub fn visit_gc_children(&self, visitor: &mut dyn RootVisitor) {
        self.env.visit_values(visitor);
        for v in &self.assumed_positional {
            visitor.visit_value(v);
        }
        visit_map_values(visitor, &self.assumed_named);
        for v in self.upvalues.iter().flatten() {
            visitor.visit_value(v);
        }
    }
}

impl InstanceAttrs {
    #[allow(dead_code)]
    pub fn visit_gc_children(&self, visitor: &mut dyn RootVisitor) {
        // Go through the existing read-guard accessor rather than reaching
        // into the private cell directly — respects the encapsulation
        // boundary and same-thread read/write-deferral discipline
        // `AttrReadGuard` already encodes (see the type's doc comment).
        for v in self.as_map().values() {
            visitor.visit_value(v);
        }
        if let Some(node) = self.rakuast_base() {
            visitor.visit_value(&node);
        }
    }
}

impl SharedPromise {
    /// The type-erased GC node handle for this promise (its `Gc` inner), for the
    /// collector's `Value::Promise` trace edge.
    pub fn erased(&self) -> ErasedGc {
        self.inner.erased()
    }

    #[allow(dead_code)]
    pub fn visit_gc_children(&self, visitor: &mut dyn RootVisitor) {
        if let Ok(state) = self.inner.0.lock() {
            visitor.visit_value(&state.result);
            if let Some(scheduler) = &state.scheduler {
                visitor.visit_value(scheduler);
            }
            if let Some(scope) = &state.dynamic_scope {
                visitor.visit_value(scope);
            }
        }
        // `waiters` are boxed `FnOnce` closures — opaque to a visitor (design
        // doc §2.2's PromiseState note). Any `Value` a callback captures is
        // unreachable through this node until the promise resolves and the
        // callback actually runs.
    }
}

impl SharedChannel {
    /// The type-erased GC node handle for this channel (its `Gc` inner), for the
    /// collector's `Value::Channel` trace edge.
    pub fn erased(&self) -> ErasedGc {
        self.inner.erased()
    }

    #[allow(dead_code)]
    pub fn visit_gc_children(&self, visitor: &mut dyn RootVisitor) {
        if let Ok(state) = self.inner.0.lock() {
            for v in &state.queue {
                visitor.visit_value(v);
            }
            if let Some(f) = &state.failure {
                visitor.visit_value(f);
            }
            state.closed_promise.visit_gc_children(visitor);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::super::SeqBody;
    use super::*;
    use crate::value::ValueMap;
    use std::sync::Arc;

    struct CountingVisitor {
        count: usize,
    }

    impl RootVisitor for CountingVisitor {
        fn visit_value(&mut self, _value: &Value) {
            self.count += 1;
        }
    }

    #[test]
    fn array_children_include_items_and_default() {
        let mut data = ArrayData {
            items: vec![Value::Int(1), Value::Int(2)],
            ..Default::default()
        };
        data.default = Some(Box::new(Value::Int(0)));
        let value = Value::Array(crate::gc::Gc::new(data), crate::value::ArrayKind::Array);

        let mut visitor = CountingVisitor { count: 0 };
        value.visit_gc_children(&mut visitor);
        assert_eq!(visitor.count, 3);
    }

    #[test]
    fn hash_children_include_map_values() {
        let mut map = ValueMap::default();
        map.insert("a".to_string(), Value::Int(1));
        map.insert("b".to_string(), Value::Int(2));
        let data = HashData {
            map,
            ..Default::default()
        };
        let value = Value::Hash(crate::gc::Gc::new(data), false);

        let mut visitor = CountingVisitor { count: 0 };
        value.visit_gc_children(&mut visitor);
        assert_eq!(visitor.count, 2);
    }

    #[test]
    fn scalar_values_have_no_gc_children() {
        let mut visitor = CountingVisitor { count: 0 };
        Value::Int(42).visit_gc_children(&mut visitor);
        Value::str("hi".to_string()).visit_gc_children(&mut visitor);
        Value::Nil.visit_gc_children(&mut visitor);
        assert_eq!(visitor.count, 0);
    }

    #[test]
    fn container_ref_visits_its_locked_value() {
        let cell = Value::ContainerRef(crate::gc::Gc::new(crate::value::ContainerCell::new(
            Value::Int(7),
        )));
        let mut visitor = CountingVisitor { count: 0 };
        cell.visit_gc_children(&mut visitor);
        assert_eq!(visitor.count, 1);
    }

    #[test]
    fn currently_acyclic_is_true_only_for_an_edgeless_cell() {
        use crate::gc::Trace;
        // An immediate value with no default and no weight: no Gc edge.
        let plain = crate::value::ContainerCell::new(Value::Int(7));
        assert!(plain.currently_acyclic());
        // A cell whose value is itself a Gc-bearing node has an edge, so it
        // may be on a cycle and must be buffered.
        let holds_node = crate::value::ContainerCell::new(Value::Array(
            crate::gc::Gc::new(ArrayData::default()),
            crate::value::ArrayKind::Array,
        ));
        assert!(!holds_node.currently_acyclic());
        // A `ContainerRef` value (a binding chain) is a node edge too.
        let holds_ref = crate::value::ContainerCell::new(Value::ContainerRef(crate::gc::Gc::new(
            crate::value::ContainerCell::new(Value::Int(1)),
        )));
        assert!(!holds_ref.currently_acyclic());
        // A default value is an extra edge even over an immediate.
        let with_default = crate::value::ContainerCell::new(Value::Int(7));
        with_default.set_default(Value::Array(
            crate::gc::Gc::new(ArrayData::default()),
            crate::value::ArrayKind::Array,
        ));
        assert!(!with_default.currently_acyclic());
    }

    #[test]
    fn promise_visits_its_result() {
        let promise = SharedPromise::new();
        promise.keep(Value::Int(9), String::new(), String::new());
        let mut visitor = CountingVisitor { count: 0 };
        Value::Promise(promise).visit_gc_children(&mut visitor);
        assert_eq!(visitor.count, 1);
    }

    /// Count the `Gc` node handles `gc_trace` yields for `value`.
    fn gc_trace_node_count(value: &Value) -> usize {
        let mut n = 0;
        value.gc_trace(&mut |_| n += 1);
        n
    }

    fn fresh_hash_node() -> Value {
        Value::Hash(crate::gc::Gc::new(HashData::default()), false)
    }

    /// Build a minimal `SubData` capturing `env`, for the shared-env trace tests.
    fn sub_capturing(env: crate::env::Env, id: u64) -> SubData {
        SubData {
            fixtures: None,
            package: crate::sym!("GLOBAL"),
            name: crate::sym!("__gc_test__"),
            params: crate::value::empty_params(),
            param_defs: crate::value::empty_param_defs(),
            body: std::sync::Arc::new(vec![]),
            is_rw: false,
            is_raw: false,
            env,
            assumed_positional: vec![],
            assumed_named: ValueMap::default(),
            id,
            is_direct_code: false,
            is_rebuilt: false,
            loop_label: None,
            empty_sig: false,
            is_bare_block: false,
            compiled_code: None,
            compiled_fns: None,
            compiled_routine: None,
            is_decl_expr_thunk: false,
            source_line: None,
            source_file: None,
            owned_captures: Vec::new(),
            authoritative_captures: Vec::new(),
            own_cell_captures: Vec::new(),
            upvalues: Vec::new(),
            captured_fatal_mode: false,
            param_name_syms_cache: std::sync::OnceLock::new(),
            _state_scope_guard: None,
            captured_readonly: None,
            routine_cell: Default::default(),
            routine_ctx: Default::default(),
        }
    }

    /// Pin for the shared-captured-env phantom-edge bug: closures cloned from
    /// the same frame share one `Arc<SymMap>` overlay, which owns each of its
    /// `Gc` handles ONCE — but `SubData::trace` used to inline the map's edges
    /// into EVERY sharer's child list. Two garbage closures sharing a map that
    /// held a live hash then claimed two phantom edges, drove the hash's
    /// GC-strong count (map +1, external local +1 = 2) to 0, and trial
    /// deletion falsely reclaimed it — wiping live data (observed as
    /// `$*PROGRAM`'s IO::Path attrs emptied in roast/S11-modules/require.t
    /// under `MUTSU_GC=on`, VERIFY silent because the counts were consistently
    /// wrong). With the uniqueness rule a shared map's edges belong to no
    /// single node: the hash keeps its external count and must survive, while
    /// the genuinely-garbage sub/cell cycle is still reclaimed.
    #[test]
    fn shared_captured_env_edges_are_not_claimed_per_sharer() {
        let _serial = crate::gc::test_support::serial_lock();
        drop(crate::gc::drain_candidates());

        // A live hash node: one handle held here (external), one inside the
        // shared env map below.
        let hash = crate::gc::Gc::new(HashData {
            map: {
                let mut m = ValueMap::default();
                m.insert("alive".to_string(), Value::Int(42));
                m
            },
            ..Default::default()
        });

        // One env map holding the hash, shared by TWO closures (and kept
        // shared through the collect by `env` itself — 3 Arc holders).
        let mut env = crate::env::Env::new();
        env.insert("%h".to_string(), Value::Hash(hash.clone(), false));

        // The closures form a genuine garbage cycle through `ContainerRef`
        // cells in their (owned, always-traced) assumed args:
        //   sub1 -> cellA -> sub2 -> cellB -> sub1
        let cell_a = crate::gc::Gc::new(crate::value::ContainerCell::new(Value::Nil));
        let cell_b = crate::gc::Gc::new(crate::value::ContainerCell::new(Value::Nil));
        let mut sd1 = sub_capturing(env.clone(), 1);
        sd1.assumed_positional
            .push(Value::ContainerRef(cell_a.clone()));
        let sub1 = crate::gc::Gc::new(sd1);
        let mut sd2 = sub_capturing(env.clone(), 2);
        sd2.assumed_positional
            .push(Value::ContainerRef(cell_b.clone()));
        let sub2 = crate::gc::Gc::new(sd2);
        *cell_a.lock().unwrap() = Value::Sub(sub2.clone());
        *cell_b.lock().unwrap() = Value::Sub(sub1.clone());

        // Make the closures cycle suspects and drop every local handle into
        // the cycle. Counts at the collect: sub1/sub2 = 1 (their cell),
        // cellA/cellB = 1 (their sub), hash = 2 (local + shared map).
        sub1.buffer_as_candidate();
        sub2.buffer_as_candidate();
        drop(sub1);
        drop(sub2);
        drop(cell_a);
        drop(cell_b);

        let stats = crate::gc::collect_cycles();

        // Pre-fix, BOTH subs traced the shared map: two phantom decrements
        // took the hash from 2 to 0 and the "cycle" swallowed it — the node
        // was reclaimed and drop_gc_edges emptied the live map. Post-fix the
        // hash is untouched while the 4-node sub/cell cycle is still garbage.
        assert_eq!(
            hash.strong_count(),
            2,
            "live hash GC-strong must stay (external local + shared env map)"
        );
        assert_eq!(
            hash.map.get("alive"),
            Some(&Value::Int(42)),
            "live hash contents must survive a collect over env-sharing closures"
        );
        assert!(
            stats.reclaimed_nodes >= 4,
            "the genuine sub/cell cycle must still be reclaimed, got {}",
            stats.reclaimed_nodes
        );
        drop(env);
    }

    #[test]
    fn shared_arc_wrapper_is_not_traced_only_unique_is() {
        // A uniquely-owned Seq yields its nested `Gc` node...
        let seq = Value::Seq(SeqBody::reified(vec![fresh_hash_node()]));
        assert_eq!(gc_trace_node_count(&seq), 1);

        // ...but once the backing `Arc<SeqBody>` is shared (strong_count > 1),
        // gc_trace must NOT recurse: inlining a shared wrapper into every
        // holder's child list would report phantom edges that over-decrement
        // the nested node's strong count during trial deletion.
        let shared = seq.clone();
        assert_eq!(gc_trace_node_count(&seq), 0);
        assert_eq!(gc_trace_node_count(&shared), 0);

        // Dropping the alias makes it uniquely owned again → traced again.
        drop(shared);
        assert_eq!(gc_trace_node_count(&seq), 1);
    }

    #[test]
    fn shared_lazy_thunk_is_not_traced() {
        use crate::value::LazyThunkData;
        let thunk = Value::LazyThunk(Arc::new(LazyThunkData {
            thunk: fresh_hash_node(),
            cache: std::sync::Mutex::new(None),
        }));
        assert_eq!(gc_trace_node_count(&thunk), 1);
        let shared = thunk.clone();
        assert_eq!(gc_trace_node_count(&thunk), 0);
        drop(shared);
        assert_eq!(gc_trace_node_count(&thunk), 1);
    }

    #[test]
    fn hash_entry_ref_traces_its_hash_node() {
        // A HashEntryRef holds a strong `Gc<HashData>`; gc_trace must yield it
        // so a cycle routed through a stored entry-ref is reachable.
        let hash = crate::gc::Gc::new(HashData::default());
        let value = Value::from_repr(crate::value::ValueRepr::HashEntryRef {
            root: crate::value::EntryRoot::Hash(hash),
            path: vec![crate::value::EntryStep::Key("k".to_string())],
            eager: false,
        });
        assert_eq!(gc_trace_node_count(&value), 1);
    }

    #[test]
    fn shared_hash_entry_ref_is_not_traced_only_unique_is() {
        // The root `Gc` lives in one `Arc` box shared by every clone of the
        // word, so only a sole holder may claim the edge — otherwise N holders
        // trial-decrement a node that holds one handle for all of them.
        let hash = crate::gc::Gc::new(HashData::default());
        let value = Value::from_repr(crate::value::ValueRepr::HashEntryRef {
            root: crate::value::EntryRoot::Hash(hash),
            path: vec![crate::value::EntryStep::Key("k".to_string())],
            eager: false,
        });
        assert_eq!(gc_trace_node_count(&value), 1);
        let shared = value.clone();
        assert_eq!(gc_trace_node_count(&value), 0);
        drop(shared);
        assert_eq!(gc_trace_node_count(&value), 1);
    }

    #[test]
    fn hash_entry_ref_traces_an_array_root() {
        // An out-of-range `:=` bind (`my @a = 1, 2; my $r := @a[5]`) anchors a
        // deferred token on the array itself. It holds a strong
        // `Gc<ArrayData>`, so gc_trace must yield that node or a cycle routed
        // through the deferred bind is under-collected.
        let arr = crate::gc::Gc::new(crate::value::ArrayData::default());
        let value = Value::from_repr(crate::value::ValueRepr::HashEntryRef {
            root: crate::value::EntryRoot::Array(arr),
            path: vec![crate::value::EntryStep::Index(5)],
            eager: false,
        });
        assert_eq!(gc_trace_node_count(&value), 1);
    }

    #[test]
    fn hash_entry_ref_traces_a_cell_root() {
        // The other `EntryRoot`: a token anchored on the shared cell an empty
        // array element was promoted to. It holds a strong `Gc<crate::value::ContainerCell>`,
        // so gc_trace must yield that node too, or a cycle routed through a
        // deferred element bind is under-collected.
        let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(Value::NIL));
        let value = Value::from_repr(crate::value::ValueRepr::HashEntryRef {
            root: crate::value::EntryRoot::Cell(cell),
            path: vec![crate::value::EntryStep::Index(0)],
            eager: false,
        });
        assert_eq!(gc_trace_node_count(&value), 1);
    }

    #[test]
    fn lazy_thunk_traces_thunk_and_cached_result() {
        use crate::value::LazyThunkData;
        // thunk holds one node, cache holds another once populated.
        let data = LazyThunkData {
            thunk: fresh_hash_node(),
            cache: std::sync::Mutex::new(Some(fresh_hash_node())),
        };
        let value = Value::LazyThunk(Arc::new(data));
        assert_eq!(gc_trace_node_count(&value), 2);
    }

    /// The `Mixin` overrides map is a `Gc` node so that `$type.^set_name(...)`
    /// can write it in place and have every alias of the mixed-in value observe
    /// the new name — the metamethod gets a *clone* of the invocant, and the
    /// clone shares the node. This is the exact shape of
    /// `dispatch_classhow_method`'s `set_name` arm, minus the interpreter, so
    /// the Miri gate (which runs `--lib gc::`, and this module matches) checks
    /// the aliased `&mut`'s provenance without needing `Interpreter::new`.
    ///
    /// Before the migration the map was an `Arc`, whose payload has no
    /// `UnsafeCell`, so the same write was a Stacked-Borrows violation
    /// (`todo/tickets/mixin-overrides-aliased-write-is-still-arc.md`).
    #[test]
    fn a_mixin_overrides_write_is_visible_through_every_alias() {
        let value = Value::mixin(Value::Int(42), ValueMap::default());
        let alias = value.clone();

        let ValueView::Mixin(_, overrides) = value.view() else {
            panic!("not a Mixin");
        };
        // SAFETY: the aliased in-place container write this variant exists for;
        // no borrow into the map is dereferenced across the insert.
        let map = unsafe { crate::gc::gc_contents_mut(overrides) };
        map.insert("__mutsu_type_name__".to_string(), Value::Int(7));

        let ValueView::Mixin(_, seen) = alias.view() else {
            panic!("alias is not a Mixin");
        };
        assert_eq!(
            seen.get("__mutsu_type_name__"),
            Some(&Value::Int(7)),
            "an in-place overrides write must be visible through every alias"
        );
    }

    /// The overrides map being a node (not an inlined `Arc` wrapper) means
    /// `gc_trace` yields it directly, so a cycle routed through a mixin's
    /// overrides is reachable — and yields it exactly once however many mixin
    /// values share the map, which is what the `uniquely_owned` gate the old
    /// `Arc` shape needed was working around.
    #[test]
    fn mixin_traces_its_overrides_node() {
        let value = Value::mixin(Value::Int(1), ValueMap::default());
        assert_eq!(gc_trace_node_count(&value), 1);

        // A nested `Gc` node inside the map is reached through the node's own
        // `Trace` impl, not by inlining it here — so the mixin still yields
        // exactly one edge.
        let mut overrides = ValueMap::default();
        overrides.insert("Bool".to_string(), fresh_hash_node());
        let with_child = Value::mixin(Value::Int(1), overrides);
        assert_eq!(gc_trace_node_count(&with_child), 1);
        let mut nested = 0;
        let ValueView::Mixin(_, map) = with_child.view() else {
            panic!("not a Mixin");
        };
        map.trace(&mut |_| nested += 1);
        assert_eq!(
            nested, 2,
            "the overrides node traces its own Value edges and role cell"
        );
    }

    #[test]
    fn mixin_role_cell_aliases_value_clones_but_deep_clone_detaches() {
        let mut overrides = ValueMap::default();
        overrides.insert("__mutsu_role__R".to_string(), Value::Bool(true));
        overrides.insert("__mutsu_attr__n".to_string(), Value::Int(1));
        let value = Value::mixin(Value::Int(0), overrides);
        let alias = value.clone();

        let ValueView::Mixin(_, state) = value.view() else {
            panic!("not a Mixin");
        };
        let key = state.role_attribute_key("R", "n");
        state
            .attributes()
            .store_through_container(key, Value::Int(2));

        let ValueView::Mixin(_, alias_state) = alias.view() else {
            panic!("alias is not a Mixin");
        };
        assert_eq!(alias_state.role_attribute("R", "n"), Some(Value::Int(2)));

        let detached = crate::gc::Gc::new((**state).clone());
        detached
            .attributes()
            .store_through_container(key, Value::Int(3));
        assert_eq!(state.role_attribute("R", "n"), Some(Value::Int(2)));
        assert_eq!(detached.role_attribute("R", "n"), Some(Value::Int(3)));
    }

    #[test]
    fn enum_generic_payload_is_traced() {
        let value = Value::from_repr(crate::value::ValueRepr::Enum {
            enum_type: crate::sym!("E"),
            key: crate::sym!("A"),
            value: crate::value::EnumValue::Generic(Box::new(fresh_hash_node())),
            index: 0,
        });
        assert_eq!(gc_trace_node_count(&value), 1);
    }
}
