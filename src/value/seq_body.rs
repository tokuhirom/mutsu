//! `Seq`'s reification/consumption body (docs/adr/0034).
//!
//! rakudo's `Seq` has **two** primitive operations mutsu used to conflate into
//! one: `.cache` reifies the iterator **into the Seq**, idempotently, and
//! leaves every alias of the value able to read it again; `.iterator`/`.list`
//! *steal* the source and hand it away once. `SeqBody` gives mutsu that same
//! split. See the ADR for the full design and the measured raku-vs-mutsu
//! consumption matrix this module implements ([`seq_method_consumes`]).
//!
//! # The generation graveyard
//!
//! Reifying a `SeqBody` under a shared `&self` (every alias of a `Value::Seq`
//! shares one `Arc<SeqBody>`, so there is never an exclusive `&mut` to reify
//! through) publishes each pull as a new, never-rewritten generation that
//! outlives every borrow of the body — the graveyard technique of
//! docs/adr/0030 §2.2. A full pull publishes once; every prefix pull
//! (`pull_prefix`, `extend_from_iterator`, `extend_map_grep_prefix`) appends
//! past the prefix readers can see, in place while the buffer has room and
//! into a doubled new generation when it does not (#13023). See [`generations`] for how a reader on one thread stays sound
//! while another thread publishes, and how concurrent pulls are serialized.

use super::{RuntimeError, Value};
use crate::value::{MapGrepItems, PureCursor};
use std::sync::{Arc, Mutex};

/// What one pull of a deferred source produced, owned by the caller and
/// filled as the pull goes: the elements produced so far, and the source
/// elements consumed from where the pull started, the one in flight included
/// (#12401). When the callback dies the caller still holds both, so a
/// non-consuming read keeps the elements and resumes the source after the
/// failing one, as rakudo's `.cache` does (#12048). An `Iterator` source keeps
/// its own position and leaves `consumed` alone.
#[derive(Debug, Default)]
pub(crate) struct PullOut {
    pub(crate) produced: Vec<Value>,
    pub(crate) consumed: usize,
}

mod count_only;
mod gather_source;
mod generations;
mod grep_values;
mod map_grep_stream;

/// Which deferred `.map`/`.grep` shape a [`SeqSource::MapGrep`] body carries.
#[derive(Clone)]
pub(crate) enum MapGrepMode {
    /// `.map` over already-materialized items.
    Map,
    /// A map over a real Array (`@a.map({ $_++ })`, or an Array reached through
    /// `@a.list`/a scalar) rw-binds `$_` to the source element, so the callback's
    /// writes have to reach the container. The pull runs
    /// `eval_map_over_items_rw_into` and publishes the write-back by mutating this
    /// container's `ArrayData` IN PLACE, which is frame-independent — the pull
    /// happens wherever the Seq is consumed, long after the frame whose `env`
    /// held the source's name is gone.
    MapRw(Value),
    /// `.grep` over already-materialized items (the listop form, and every
    /// receiver that is not a concrete array).
    Grep,
    /// `@a.grep({...})` on a concrete array: the pull promotes every MATCHED
    /// source slot to a shared element cell and builds the result out of the
    /// same cells, so a writeback loop (`for @a.grep(...) { $_++ }`) mutates
    /// through into the source. Machinery `.map` has no equivalent of; sound
    /// at pull time for the same reason `MapRw` is
    /// (`news/2026-09/grep-promotion-is-published-in-place.md`).
    GrepArray(Value),
    /// [`MapGrepMode::GrepArray`] whose result nobody can see as containers:
    /// an `@`/`%` assignment took the only reference to the Seq and copies
    /// the values (`my @e = @a.grep(...)`), so the pull skips promoting the
    /// matched slots. The callback's own writes still reach the source.
    GrepArrayValues(Value),
    /// `.flat` of a large `List` (#15962): no callback; each source element
    /// is flattened in turn as a pull reaches it, an `Iterable` instance
    /// among them read through its own `iterator` then. Deferring that check
    /// to the pull keeps `.flat` O(1) to create, as rakudo's lazy `flat` is.
    Flat,
}

impl MapGrepMode {
    /// Whether this is a `.grep` (which may skip source elements).
    // Cost: O(1).
    pub(crate) fn is_grep(&self) -> bool {
        matches!(
            self,
            MapGrepMode::Grep | MapGrepMode::GrepArray(_) | MapGrepMode::GrepArrayValues(_)
        )
    }
}

/// What a `Seq` still has to do to produce its elements.
#[derive(Clone)]
pub(crate) enum SeqSource {
    /// Already reified — the common case (`Value::seq(vec)` and every other
    /// eagerly-built `Seq`).
    Reified,
    /// `Seq.new($iterator)`: pull `pull-one` until `IterationEnd`.
    Iterator(Value),
    /// `IO::Handle.lines` / `.words` (formerly `ValueRepr::LazyIoLines`).
    IoLines {
        handle: Value,
        words: bool,
        kv: bool,
    },
    /// `.map`/`.grep` over an already-materialized source (docs/adr/0058):
    /// run `func` over `items` on first touch. This is rakudo's `Seq` from
    /// `map`/`grep` — the callback runs at first consumption, not at the
    /// `.map` call, so a `die`/`fail` inside it escapes a `try` that only
    /// lexically encloses the `.map`.
    MapGrep {
        items: MapGrepItems,
        /// How many source elements a prefix pull
        /// (`Interpreter::pull_map_grep_prefix`) already ran the callback
        /// over; their results sit in the body's live generation, and the
        /// next pull resumes here.
        pos: usize,
        func: Option<Value>,
        /// `use fatal` as it stood at the `.map` CALL, not at the pull.
        /// `use fatal` is lexical, so a callback written outside a `use fatal`
        /// scope must not become fatal merely because the Seq is consumed
        /// inside one (`my &c = { "a".map: *.Int }; try { c() }` keeps the
        /// Failure soft in rakudo — pinned by
        /// `t/try-fatal-does-not-retroactively-flag-closure-seq.t`).
        fatal: bool,
        /// Which of the four `.map`/`.grep` shapes this body defers, and the
        /// source container the two container-aware ones write through. One
        /// field rather than two `Option<Value>`s so the shapes stay mutually
        /// exclusive by construction — a body cannot be both an rw map and a
        /// promoting grep.
        mode: MapGrepMode,
        /// What the pulls computed about `func` once and reuse on every
        /// later pull: the inline loop's compiled body and capture
        /// classification (`runtime/map_grep_plan.rs`, #10187). Empty until
        /// the first pull. Holds no `Value`s, so it has nothing to trace.
        plan: crate::map_grep_plan_data::MapGrepPlanSlot,
    },
    /// `Str.comb` / `.lines` / `.words` (`crate::value::StrIterSpec`), and an
    /// Array's `.keys` / `.values` / `.kv` / `.pairs` / `.antipairs` or a
    /// list's `.combinations` / `.permutations` (`crate::value::ListGen`): a pure
    /// cursor over the invocant's string. Unlike every other deferred source
    /// it needs no interpreter, so the first *read* of the body settles it
    /// in place ([`SeqBody::settle_pure_source`], run by `Deref`), after
    /// which the body is indistinguishable from an eagerly built Seq. Only a
    /// *consuming* method that needs a prefix (`.head(n)`, `.first`) reaches
    /// it unread, and takes just that prefix ([`SeqBody::take_prefix_source`]),
    /// the way Rakudo's `.head` pulls `n` times from the Seq's iterator.
    Pure(PureCursor),
    /// A plain `gather` body not yet run to completion: the gather's
    /// `Gc<LazyList>` coroutine, held as one `Value` edge
    /// (docs/adr/11678-gather-is-a-deferred-seq-source.md). The coroutine, its
    /// GC tracing and its resume machinery stay in `LazyList`; the inner list
    /// is private to this body and never handed to user code except by a
    /// steal that consumes the Seq ([`SeqBody::take_gather_source`]).
    Gather(Value),
    /// The source was handed away by a consuming method (`.iterator`,
    /// `.list`, ...). A later attempt to reify or take again throws
    /// `X::Seq::Consumed`.
    Taken,
}

struct SeqState {
    source: SeqSource,
    /// `.cache` was called: the *next* pull (from whichever method needs it
    /// first) stores into `gens` instead of handing the source away, and
    /// every later touch — including a nominally-consuming one — is served
    /// from the stored elements instead of erroring. Deliberately does NOT
    /// pull eagerly (`.cache` itself is lazy in rakudo — see the ADR §1.4
    /// oracle and the module tests), so this is a flag, not an eager reify.
    cache_requested: bool,
    /// `Seq.from-loop` without a stopping condition: a genuinely infinite
    /// source, so a strict force (`.List`, `.elems`, ...) must throw
    /// `X::Cannot::Lazy` instead of hanging.
    lazy: bool,
    /// The elements are not reproducible (`.pick`): the Seq's iterator answers
    /// `False` to `is-deterministic`.
    nondeterministic: bool,
    /// The `:batch`/`:degree` a `HyperSeq`/`RaceSeq` was created with, read
    /// back by `.configuration`. `None` means unspecified (report defaults).
    hyper: Option<(Option<i64>, Option<i64>)>,
    /// `HyperSeq`/`RaceSeq` only: whether `.iterator` has already been
    /// claimed once (rakudo #4413 — a SECOND `.iterator` throws even though
    /// the body is fully reified from birth, unlike a plain `Seq` where a
    /// reified body always serves `.iterator` repeatably). Orthogonal to
    /// `source`/`cache_requested`, which is why it is its own flag rather
    /// than routed through `take`.
    hyper_iterator_claimed: bool,
    /// A `for`-loop's own single-use gate — see [`SeqBody::claim_single_use_once`]
    /// for why `for` needs its own flag rather than routing through `take`
    /// like every other `seq_method_consumes` entry (raku exempts `for` on a
    /// `$`-sigiled Scalar-contained Seq from consuming at all, which mutsu
    /// does not yet distinguish from a sigilless/argument-passed one — see
    /// that method's doc comment for the measured raku evidence).
    single_use_claimed: bool,
    /// Whether this body has already been served once by a "keeps" touch
    /// ([`SeqBody::reify`]) — either a genuine pull, or reading a body that
    /// was already `Reified` at birth ([`SeqBody::reified`], the common case:
    /// `Value::seq(vec)` and every other eager Seq constructor). Once
    /// `retained` (or `cache_requested`), `take` never steals: rakudo's
    /// model is that EVERY Seq — even one built from a fully-known literal
    /// list — wraps a single-use iterator by default (`my $s = (1,2,3).Seq;
    /// $s.List; $s.List` throws `X::Seq::Consumed` on the SECOND `.List`,
    /// measured against raku directly), and only a prior non-consuming touch
    /// (`.Str`, `.gist`, `.elems`, ...) or an explicit `.cache` earns a Seq
    /// its "durable" behavior. `SeqBody::reified` therefore does NOT itself
    /// set this — only an actual [`SeqBody::reify`] call does, so a body
    /// nobody has read yet still steals on its first `take`.
    retained: bool,
    /// A plain `$scalar = SEQ` (or `my $scalar = SEQ`) assignment itemized
    /// this body into a Scalar container (`SeqBody::mark_itemized`'s call
    /// site, `vm_var_assign_set_local.rs`). Raku's `sink` never forces an
    /// itemized value — sinking a bare `$s;` after `my $s = (gather die)[];`
    /// only warns "Useless use of $s in sink context" and does NOT run the
    /// `gather`'s body (measured against raku); only a genuinely un-itemized
    /// Seq (returned bare, with no assignment, e.g. `sub f { gather { ... }
    /// } }; f();`) is forced by `sink`. Once a body is itemized this way the
    /// exemption travels with it through any later read/return — including
    /// back out through a routine or closure call whose OWN result is then
    /// sunk by ITS caller (`sub call-it(&c) { c() }; call-it({ my $s = ... })
    /// ;` — `c()`'s discarded return must not force the `$s` the closure
    /// itemized), because it is the same shared `Arc<SeqBody>` throughout.
    itemized: bool,
    /// The thread running a non-consuming pull of this body right now, if
    /// any; other threads wait for it ([`generations::lock_state`], #11242).
    puller: Option<std::thread::ThreadId>,
}

/// A source [`SeqBody::take_prefix_source`] handed over for a prefix pull.
pub(crate) enum PrefixSource {
    /// A `Str.comb` / `.lines` / `.words` cursor, or a native list iterator.
    Pure(PureCursor),
    /// An `IO::Handle.lines` (`words: false`) / `.words` read.
    IoLines { handle: Value, words: bool },
    /// A `Seq.new($iterator)` source: a user/native `Iterator` driven one
    /// `pull-one` at a time.
    Iterator(Value),
    /// A deferred `.map`/`.grep` ([`SeqSource::MapGrep`]), whose callback
    /// runs over only as much of the source as the prefix needs.
    MapGrep(SeqSource),
    /// A plain `gather` ([`SeqSource::Gather`]): its inner coroutine list,
    /// run only until it has taken the prefix.
    Gather(Value),
}

/// Outcome of [`SeqBody::take`]: whether the caller may treat the Seq as
/// still usable afterward.
pub(crate) enum SeqTaken {
    /// The body is retained — the elements returned may be read again later
    /// through [`SeqBody::reify`] (already reified, or `.cache` flipped this
    /// touch from stealing to storing).
    Served,
    /// The source was handed away once; the body is now [`SeqSource::Taken`].
    Taken,
}

/// Which Raku type a `SeqBody` **handle** (a particular `Value`) presents as
/// (docs/adr/0038 S2). Deliberately NOT a field inside the shared,
/// mutex-guarded [`SeqState`]: `.cache` on a not-yet-reified `Seq` must
/// return a `List`-typed value while the ORIGINAL `Seq` value stays a `Seq`
/// (measured against `raku` — `my $s = Seq.new(...); my $c = $s.cache; say
/// $s.^name, " ", $c.^name` prints `Seq List`), so the two views must be able
/// to live at once over the SAME reification/consumption state. See
/// [`SeqBody::as_list_view`].
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub(crate) enum SeqView {
    #[default]
    Seq,
    List,
    /// A `List`-view handle stored in a `$` Scalar container. This stays on
    /// the handle (not the shared core), just like `ArrayKind::ItemList`, so
    /// itemizing the cached handle cannot change the original `Seq` handle.
    ItemList,
    /// A `Seq`-view handle stored in a `$` Scalar container (`my $s =
    /// (1, 2).Seq`). Raku still calls it a `Seq` — only `.raku` renders the
    /// container, as `$((1, 2).Seq)` — so every type-facing consumer treats
    /// this exactly like [`SeqView::Seq`]. It is a handle tag rather than a
    /// `Scalar` wrapper because rakudo's single-argument rule still flattens
    /// a `$`-held `Seq` into a `+@` slurpy, which a wrapper would hide.
    ItemSeq,
}

/// The shared reification/consumption machinery a `Seq`, `HyperSeq`, or
/// `RaceSeq` body owns. Behind its own `Arc` (inside [`SeqBody::core`]) so
/// that two [`SeqBody`] handles with different [`SeqView`]s — e.g. a `Seq`
/// and the `List` view its `.cache` returned — can share ONE copy of this
/// state: a `retained`/`Taken` transition made through either handle must be
/// visible through both (docs/adr/0038 S5).
/// See [`SeqBody::life`].
#[derive(Debug, Clone)]
pub(crate) struct SeqLife(std::sync::Weak<SeqCore>);

impl SeqLife {
    /// Whether some `Seq` still shares the core this was taken from.
    // Cost: O(1).
    pub(crate) fn is_alive(&self) -> bool {
        self.0.strong_count() > 0
    }
}

struct SeqCore {
    /// This Seq's `.WHICH` identity — a never-reused id rather than the
    /// allocation address, which two dead temporaries could share. See
    /// [`crate::value::which_id::WhichId`].
    which_id: crate::value::which_id::WhichId,
    gens: generations::Generations,
    state: Mutex<SeqState>,
    /// Signalled when a pull claimed through `SeqState::puller` ends.
    pulled: std::sync::Condvar,
    /// The elements are live containers handed out by a mutable Array/Hash
    /// producer, rather than ordinary Seq values. Positional indexing must
    /// preserve those cells instead of passing them through the normal array
    /// read chokepoint, which decontainerizes them.
    element_containers: bool,
    /// The elements are the values of a collection that has no element
    /// containers (a `Map`'s or a bare-valued hash's `.values`), so a callback
    /// over them gets a read-only topic, as in rakudo (#19839). Never set
    /// together with `element_containers`.
    bare_values: bool,
    /// Set while `state.source` may still be a [`SeqSource::Pure`], so
    /// `Deref` can settle it without taking the state lock on every read of
    /// every other Seq.
    pure_pending: std::sync::atomic::AtomicBool,
}

/// The reification/consumption state of a `Seq`, `HyperSeq`, or `RaceSeq`.
/// See the module docs for the generation graveyard `gens` relies on.
pub(crate) struct SeqBody {
    core: Arc<SeqCore>,
    view: SeqView,
}

impl std::fmt::Debug for SeqBody {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        // Show only the live generation (via `Deref`), not the graveyard.
        f.debug_struct("SeqBody")
            .field("elements", &&**self)
            .field("view", &self.view)
            .finish_non_exhaustive()
    }
}

impl std::ops::Deref for SeqBody {
    type Target = [Value];
    /// A read that arrives before reification sees the empty seed, exactly
    /// as mutsu's plain `Arc<Vec<Value>>` Seq did — reification is triggered
    /// by the dispatch sites (`reify`/`take`), never by a read, so this
    /// cannot re-enter the VM. The one exception is a [`SeqSource::Pure`],
    /// which needs no VM: it is cut into its elements here, on first read.
    // Cost: O(1), except the first read of a `Pure` body, which pulls it whole
    // (for a `Str` cursor, O(n), n = bytes of its string).
    fn deref(&self) -> &[Value] {
        self.settle_pure_source();
        self.live_generation()
    }
}

impl SeqBody {
    /// This Seq's never-reused `.WHICH` id. Shared by every `SeqBody` view over
    /// the same core, which is what makes it the Seq's identity rather than a
    /// per-view one.
    pub(crate) fn which_id(&self) -> u64 {
        self.core.which_id.get()
    }

    /// Build an already-reified body (the common case: `Value::seq(vec)` and
    /// every eager Seq/HyperSeq/RaceSeq constructor).
    pub(crate) fn reified(items: Vec<Value>) -> Arc<Self> {
        Self::reified_with_element_containers(items, false)
    }

    /// Build an already-reified Seq whose elements are live element containers
    /// from a mutable collection producer (ADR-0036 follow-up).
    pub(crate) fn reified_with_element_containers(
        items: Vec<Value>,
        element_containers: bool,
    ) -> Arc<Self> {
        Self::reified_with_items(items, element_containers, false)
    }

    /// [`Self::reified`] for the values of a collection with no element
    /// containers (see `SeqCore::bare_values`).
    // Cost: O(1).
    pub(crate) fn reified_bare_values(items: Vec<Value>) -> Arc<Self> {
        Self::reified_with_items(items, false, true)
    }

    fn reified_with_items(
        items: Vec<Value>,
        element_containers: bool,
        bare_values: bool,
    ) -> Arc<Self> {
        Arc::new(SeqBody {
            core: Arc::new(SeqCore {
                which_id: crate::value::which_id::WhichId::default(),
                gens: generations::Generations::with(items),
                state: Mutex::new(SeqState {
                    source: SeqSource::Reified,
                    cache_requested: false,
                    lazy: false,
                    nondeterministic: false,
                    hyper: None,
                    hyper_iterator_claimed: false,
                    single_use_claimed: false,
                    retained: false,
                    itemized: false,
                    puller: None,
                }),
                pulled: std::sync::Condvar::new(),
                element_containers,
                bare_values,
                pure_pending: std::sync::atomic::AtomicBool::new(false),
            }),
            view: SeqView::Seq,
        })
    }

    /// Build a body whose elements are not yet available (`Seq.new($iterator)`,
    /// `IO::Handle.lines`, or a pre-consumed `Seq.new()`).
    pub(crate) fn deferred(source: SeqSource) -> Arc<Self> {
        Self::deferred_with_element_containers(source, false)
    }

    /// [`Self::deferred`] for a source whose elements will be live element
    /// containers of a mutable Array (a lazy `.values` / `.pairs` / `.kv`
    /// element producer, [`crate::value::ListGen::Positional`] with `cells`).
    pub(crate) fn deferred_with_element_containers(
        source: SeqSource,
        element_containers: bool,
    ) -> Arc<Self> {
        Self::deferred_with_items(source, element_containers, false)
    }

    /// [`Self::deferred`] for a source whose elements are the values of a
    /// collection with no element containers (see `SeqCore::bare_values`).
    // Cost: O(1).
    pub(crate) fn deferred_bare_values(source: SeqSource) -> Arc<Self> {
        Self::deferred_with_items(source, false, true)
    }

    fn deferred_with_items(
        source: SeqSource,
        element_containers: bool,
        bare_values: bool,
    ) -> Arc<Self> {
        let pure = matches!(source, SeqSource::Pure(_));
        Arc::new(SeqBody {
            core: Arc::new(SeqCore {
                which_id: crate::value::which_id::WhichId::default(),
                gens: generations::Generations::empty(),
                state: Mutex::new(SeqState {
                    source,
                    cache_requested: false,
                    lazy: false,
                    nondeterministic: false,
                    hyper: None,
                    hyper_iterator_claimed: false,
                    single_use_claimed: false,
                    retained: false,
                    itemized: false,
                    puller: None,
                }),
                pulled: std::sync::Condvar::new(),
                element_containers,
                bare_values,
                pure_pending: std::sync::atomic::AtomicBool::new(pure),
            }),
            view: SeqView::Seq,
        })
    }

    /// A second handle over the SAME reification/consumption core, presenting
    /// as [`SeqView::List`] — what `.cache` (docs/adr/0038 phase 3) and
    /// `.List` return for a Seq whose source is not yet reified. Does NOT
    /// pull or clone any elements: `gens`/`state` (via `core`) stay the exact
    /// same shared object, so a `retained`/`cache_requested`/`Taken`
    /// transition made through either handle is visible through the other
    /// (docs/adr/0038 S5) — only the type-facing `view` tag differs.
    pub(crate) fn as_list_view(self: &Arc<Self>) -> Arc<Self> {
        Arc::new(SeqBody {
            core: Arc::clone(&self.core),
            view: SeqView::List,
        })
    }

    /// Itemize a List-view handle without touching its deferred source.
    pub(crate) fn as_item_list_view(self: &Arc<Self>) -> Arc<Self> {
        Arc::new(SeqBody {
            core: Arc::clone(&self.core),
            view: SeqView::ItemList,
        })
    }

    /// Itemize a `Seq`-view handle without touching its deferred source — the
    /// `SeqView::Seq` twin of [`Self::as_item_list_view`].
    pub(crate) fn as_item_seq_view(self: &Arc<Self>) -> Arc<Self> {
        Arc::new(SeqBody {
            core: Arc::clone(&self.core),
            view: SeqView::ItemSeq,
        })
    }

    /// The inverse of [`Self::as_item_seq_view`]: a plain `SeqView::Seq`
    /// handle over the same reification core, with no `$`-container tag.
    /// Used to render a real-array element's itemized Seq the way rakudo
    /// does — `@a.raku` shows a stored `Seq` bare (`[(7, 8).Seq,]`), never
    /// with the `$(...)` marker a `$`-scalar's own `.raku` would add — by
    /// rendering through the same de-itemized handle rather than duplicating
    /// `raku_value`'s Seq-formatting logic.
    pub(crate) fn as_bare_seq_view(self: &Arc<Self>) -> Arc<Self> {
        Arc::new(SeqBody {
            core: Arc::clone(&self.core),
            view: SeqView::Seq,
        })
    }

    /// A process-unique identity for the SEQUENCE this handle refers to — the
    /// address of the shared reification core, so every handle over one
    /// sequence answers the same id. Keyed on the core rather than on the
    /// handle `Arc` because a retag (`.cache`'s List view, a `$`-store's
    /// `ItemSeq`) mints a fresh handle over the same core, and the
    /// interpreter-side tables that hang off a `Seq` (the `PredictiveIterator`
    /// carrier, the squish/unique iterator metadata) describe the sequence,
    /// not the handle.
    pub(crate) fn identity(self: &Arc<Self>) -> usize {
        Arc::as_ptr(&self.core) as usize
    }

    /// A weak handle on the core [`Self::identity`] names. A side table keyed by
    /// `identity()` keeps one next to the entry: while it exists the core's
    /// allocation cannot be handed to a different `Seq`, so a stale entry never
    /// answers for a new sequence, and `is_alive` says when the entry can go.
    // Cost: O(1).
    pub(crate) fn life(self: &Arc<Self>) -> SeqLife {
        SeqLife(Arc::downgrade(&self.core))
    }

    /// Which Raku type this handle presents as — read by `value_type_name`
    /// (docs/adr/0038 S2), the single oracle for "what type is this value".
    pub(crate) fn view(&self) -> SeqView {
        self.view
    }

    /// Whether this Seq's elements are live containers belonging to a mutable
    /// collection. The bit belongs to the shared core so `.cache` and its List
    /// view retain the same element provenance.
    pub(crate) fn has_element_containers(&self) -> bool {
        self.core.element_containers
    }

    /// Whether the elements are the values of a collection with no element
    /// containers (see `SeqCore::bare_values`).
    // Cost: O(1).
    pub(crate) fn has_bare_values(&self) -> bool {
        self.core.bare_values
    }

    /// The current generation's elements — `pub(crate)` (rather than
    /// private) so `seq_body_shapes.rs`'s Miri probes can take a reference
    /// directly, without routing through `Deref` (which coerces through
    /// `Arc<SeqBody>` and trips rustc's `invalid_reference_casting` lint
    /// when the result is later cast to a raw pointer for the
    /// retired-generation probe — see that module for the full shape).
    // Cost: O(1).
    pub(crate) fn live_generation(&self) -> &[Value] {
        self.core.gens.live()
    }

    /// The state lock, taken once no other thread is pulling this body.
    // Cost: O(1), plus waiting out another thread's pull.
    fn lock_state(&self) -> std::sync::MutexGuard<'_, SeqState> {
        generations::lock_state(&self.core)
    }

    /// Pull `source` via `pull` and store the result as a fresh generation.
    /// Fails (leaving the body `Taken`) if `pull` errors — a failed pull is
    /// not retried. No-ops when `source` is already `Reified` — the elements
    /// are already in `gens`, nothing to pull.
    fn pull_and_store(
        &self,
        pull: impl FnOnce(&SeqSource, &mut PullOut) -> Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        self.settle_pure_source();
        let (source, _claim) = {
            let mut state = self.lock_state();
            if matches!(state.source, SeqSource::Reified) {
                return Ok(());
            }
            let claim = generations::claim_pull(&self.core, &mut state);
            let source = match &state.source {
                // A gather keeps its source while it runs (ADR-11678 §2.2
                // invariant 3): its body may re-enter this Seq.
                SeqSource::Gather(list) => SeqSource::Gather(list.clone()),
                _ => std::mem::replace(&mut state.source, SeqSource::Taken),
            };
            (source, claim)
        };
        let mut out = PullOut::default();
        let items = match pull_source(&source, &mut out, pull) {
            Ok(()) => self.after_pulled_prefix(&source, out.produced),
            Err(e) => {
                self.keep_progress_of_failed_pull(source, out);
                return Err(e);
            }
        };
        self.core.gens.publish(items);
        self.lock_state().source = SeqSource::Reified;
        Ok(())
    }

    /// A non-consuming pull of `source` died. Keep what it produced (`out`,
    /// filled as the pull went) as a generation and put the source back just
    /// past the failing element, so the next read resumes there the way
    /// rakudo's `.cache` does (#12048, #12401). A source that cannot resume
    /// (a gather, an IO read) stays `Taken`, as for any failed pull.
    // Cost: O(p) to join the progress onto the prefix already stored, p = elements kept.
    fn keep_progress_of_failed_pull(&self, source: SeqSource, progress: PullOut) {
        if !matches!(source, SeqSource::Iterator(_) | SeqSource::MapGrep { .. }) {
            return;
        }
        let kept = self.after_pulled_prefix(&source, progress.produced);
        self.core.gens.publish(kept);
        let restored = match source {
            SeqSource::MapGrep {
                items,
                pos,
                func,
                fatal,
                mode,
                plan,
            } => {
                let pos = pos + progress.consumed;
                if items.drained_at(pos) {
                    SeqSource::Reified
                } else {
                    SeqSource::MapGrep {
                        items,
                        pos,
                        func,
                        fatal,
                        mode,
                        plan,
                    }
                }
            }
            other => other,
        };
        self.lock_state().source = restored;
    }

    /// `rest`, the elements a full pull of `source` produced, behind the
    /// prefix an earlier [`SeqBody::extend_map_grep_prefix`] already stored:
    /// a `.map`/`.grep` source resumed at `pos > 0` produces only the rest.
    // Cost: O(1), or O(p + r) to join a prefix of p onto r pulled elements.
    fn after_pulled_prefix(&self, source: &SeqSource, rest: Vec<Value>) -> Vec<Value> {
        match source {
            SeqSource::MapGrep { pos, .. } if *pos > 0 => {
                let mut items = self.live_generation().to_vec();
                items.extend(rest);
                items
            }
            // An iterator already advanced by `extend_from_iterator` resumes
            // where that prefix ended.
            SeqSource::Iterator(_) if !self.live_generation().is_empty() => {
                let mut items = self.live_generation().to_vec();
                items.extend(rest);
                items
            }
            // A gather's driver answers everything the coroutine has taken,
            // the prefix a subscript stored included.
            _ => rest,
        }
    }

    /// A non-consuming prefix pull of a not-yet-finished `.map`/`.grep` body
    /// (`?@a.grep(...)` asks for one element): hand its source to `pull`,
    /// which advances the source's `pos` and returns the elements it
    /// produced plus whether the source is now exhausted; they are appended
    /// to the body's live generation, and the source stays in place for the
    /// next pull unless it ran out. A no-op for any other source, and once
    /// `.cache` was requested nothing changes about that: the elements are
    /// kept either way. A failed pull leaves the body `Taken`, as a failed
    /// full pull does.
    // Cost: `pull`'s cost, plus O(1) amortized per element appended.
    pub(crate) fn extend_map_grep_prefix(
        &self,
        pull: impl FnOnce(&mut SeqSource, &mut PullOut) -> Result<bool, RuntimeError>,
    ) -> Result<(), RuntimeError> {
        let (mut source, _claim) = {
            let mut state = self.lock_state();
            if !matches!(state.source, SeqSource::MapGrep { .. }) {
                return Ok(());
            }
            let claim = generations::claim_pull(&self.core, &mut state);
            (
                std::mem::replace(&mut state.source, SeqSource::Taken),
                claim,
            )
        };
        let mut out = PullOut::default();
        let pulled = pull(&mut source, &mut out);
        self.core.gens.append(out.produced);
        // A failed pull left `source` just past the failing element
        // (`pull_map_grep_prefix`), so the next read resumes there (#12401).
        let exhausted = match &pulled {
            Ok(exhausted) => *exhausted,
            Err(_) => {
                matches!(&source, SeqSource::MapGrep { items, pos, .. } if items.drained_at(*pos))
            }
        };
        self.lock_state().source = if exhausted {
            SeqSource::Reified
        } else {
            source
        };
        pulled.map(|_| ())
    }

    /// Cut a still-unread [`SeqSource::Pure`] body into its elements, in
    /// place, so every reader sees them. A no-op (one atomic load) for every
    /// other body. Must not be called with the state lock held.
    // Cost: O(1), or O(n) the first time, n = bytes of the string.
    fn settle_pure_source(&self) {
        use std::sync::atomic::Ordering;
        if !self.core.pure_pending.load(Ordering::Acquire) {
            return;
        }
        let mut state = self.lock_state();
        self.core.pure_pending.store(false, Ordering::Release);
        if let SeqSource::Pure(spec) = &mut state.source {
            // A subscript may already have cut a prefix
            // (`SeqBody::pull_prefix`); the rest goes after it.
            let mut rest = Vec::new();
            spec.push_up_to(&mut rest, usize::MAX);
            self.core.gens.append(rest);
            state.source = SeqSource::Reified;
        }
    }

    /// A consuming `.head(n)` / `.first` on a body nobody has read yet whose
    /// source can be pulled one element at a time: a [`SeqSource::Pure`],
    /// an `IO::Handle.lines` / `.words` read ([`SeqSource::IoLines`]
    /// without `kv`), a `Seq.new($iterator)` ([`SeqSource::Iterator`]), or a
    /// not-yet-run `.map`/`.grep` ([`SeqSource::MapGrep`]). Steals and returns that source, leaving the body
    /// `Taken` exactly as a full [`SeqBody::take`] would, so the caller can
    /// pull only the prefix it needs, the way Rakudo's `.head` pulls `n`
    /// times from the Seq's iterator. `None` (and nothing changes) for any
    /// other source, once `.cache` was requested, or once a subscript has
    /// already pulled a prefix into the body; the caller then goes through
    /// the ordinary `take`.
    // Cost: O(1).
    pub(crate) fn take_prefix_source(&self) -> Option<PrefixSource> {
        let mut state = self.lock_state();
        let granular = matches!(
            state.source,
            SeqSource::Pure(_)
                | SeqSource::IoLines { kv: false, .. }
                | SeqSource::Iterator(_)
                | SeqSource::MapGrep { .. }
                | SeqSource::Gather(_)
        );
        if !granular || state.cache_requested || !self.live_generation().is_empty() {
            return None;
        }
        self.core
            .pure_pending
            .store(false, std::sync::atomic::Ordering::Release);
        match std::mem::replace(&mut state.source, SeqSource::Taken) {
            SeqSource::Pure(spec) => Some(PrefixSource::Pure(spec)),
            SeqSource::IoLines { handle, words, .. } => {
                Some(PrefixSource::IoLines { handle, words })
            }
            SeqSource::Iterator(iterator) => Some(PrefixSource::Iterator(iterator)),
            source @ SeqSource::MapGrep { .. } => Some(PrefixSource::MapGrep(source)),
            SeqSource::Gather(list) => Some(PrefixSource::Gather(list)),
            // `granular` above admits only the shapes matched here.
            other => {
                state.source = other;
                None
            }
        }
    }

    /// rakudo's `.cache`, and every other non-consuming touch that needs the
    /// elements: pull the source exactly once (idempotent) and store the
    /// elements in THIS body, so every alias reads them back forever after.
    /// This is the ONLY thing that marks a body `retained` (see that field's
    /// doc comment) — a reifying touch, unlike a consuming one, earns the
    /// Seq its durable behavior. Fails with `X::Seq::Consumed` if the source
    /// was already handed away by a consuming method.
    pub(crate) fn reify(
        &self,
        pull: impl FnOnce(&SeqSource, &mut PullOut) -> Result<(), RuntimeError>,
    ) -> Result<&[Value], RuntimeError> {
        self.settle_pure_source();
        {
            let mut state = self.lock_state();
            match &state.source {
                SeqSource::Reified => {
                    state.retained = true;
                    return Ok(self.live_generation());
                }
                SeqSource::Taken => return Err(super::seq_consumed_error()),
                _ => {}
            }
        }
        self.pull_and_store(pull)?;
        self.lock_state().retained = true;
        Ok(self.live_generation())
    }

    /// rakudo's `.List`/`.list`/`.sort`/`.map`/`.iterator`/`.skip`/... (the
    /// whole of [`seq_method_consumes`]): produce the element vector,
    /// stealing the body's single read UNLESS it is exempt — `.cache` was
    /// requested, or an earlier NON-consuming touch already [`reify`]d it
    /// ([`SeqState::retained`]). Fails with `X::Seq::Consumed` if the body
    /// was already taken (by this or an earlier steal).
    ///
    /// **A body built already-`Reified`** (`Value::seq(vec)`, the common
    /// case) is NOT automatically exempt: rakudo's `Seq` always wraps a
    /// single-use iterator by default, even over a fully-known literal list
    /// — `my $s = (1,2,3).Seq; $s.List; $s.List` throws `X::Seq::Consumed`
    /// on the SECOND `.List`, measured directly against raku. So the first
    /// `take` on a fresh, never-`reify`d `Reified` body steals too (moving
    /// the elements already sitting in `gens` out, rather than pulling —
    /// there is no separate source to pull from).
    ///
    /// [`reify`]: SeqBody::reify
    pub(crate) fn take(
        &self,
        pull: impl FnOnce(&SeqSource, &mut PullOut) -> Result<(), RuntimeError>,
    ) -> Result<(Vec<Value>, SeqTaken), RuntimeError> {
        self.settle_pure_source();
        let (reified, servable) = {
            let state = self.lock_state();
            match &state.source {
                SeqSource::Reified => (true, state.cache_requested || state.retained),
                SeqSource::Taken => return Err(super::seq_consumed_error()),
                _ => (false, state.cache_requested),
            }
        };
        if servable {
            self.pull_and_store(pull)?;
            return Ok((self.live_generation().to_vec(), SeqTaken::Served));
        }
        if reified {
            let mut state = self.lock_state();
            state.source = SeqSource::Taken;
            drop(state);
            return Ok((self.live_generation().to_vec(), SeqTaken::Taken));
        }
        let source = {
            let mut state = self.lock_state();
            std::mem::replace(&mut state.source, SeqSource::Taken)
        };
        // A consuming read leaves the body `Taken` even when it fails
        // (rakudo: "consumed"), so a partial `out` is dropped.
        let mut out = PullOut::default();
        pull_source(&source, &mut out, pull)?;
        let items = self.after_pulled_prefix(&source, out.produced);
        Ok((items, SeqTaken::Taken))
    }

    /// Hand the original deferred iterator to `.iterator` without pulling it.
    /// Rakudo's `Seq.new($iterator).iterator` returns the stored iterator
    /// object itself, so an unbounded user iterator must remain lazy. Other
    /// deferred sources still use the materialized iterator path, and a
    /// cached/retained body must iterate its retained elements instead.
    pub(crate) fn take_iterator_source(&self) -> Result<Option<Value>, RuntimeError> {
        let mut state = self.lock_state();
        if state.cache_requested || state.retained {
            return Ok(None);
        }
        if matches!(state.source, SeqSource::Taken) {
            return Err(super::seq_consumed_error());
        }
        if !matches!(state.source, SeqSource::Iterator(_)) {
            return Ok(None);
        }
        let SeqSource::Iterator(iterator) = std::mem::replace(&mut state.source, SeqSource::Taken)
        else {
            unreachable!("matched Iterator above")
        };
        Ok(Some(iterator))
    }

    /// Put back the iterator a [`SeqBody::take_iterator_source`] just took,
    /// when the stage it was taken for declined its arguments before pulling
    /// anything: the receiver is then exactly as it was (#17037).
    // Cost: O(1).
    pub(crate) fn restore_iterator_source(&self, iterator: Value) {
        let mut state = self.lock_state();
        if matches!(state.source, SeqSource::Taken) {
            state.source = SeqSource::Iterator(iterator);
        }
    }

    /// Store elements a [`SeqBody::take`] just pulled back into this body's
    /// generation graveyard WITHOUT reviving its (now `Taken`) source.
    ///
    /// `take` deliberately hands the pulled elements to the caller instead of
    /// storing them — a consuming touch steals the single read. But
    /// `.iterator` is the one consumer that must keep operating on the SAME
    /// `Arc<SeqBody>` afterwards (`reify_or_consume_seq_target_inner`'s
    /// `.iterator` arm explains why: `dispatch_iterator_method` looks up
    /// `squish_iterator_meta` by this body's address), and it reads the
    /// elements back through `Deref`. Without this the elements a genuinely
    /// deferred source produced were pulled and then dropped, and the iterator
    /// was built over the still-empty seed — invisible while only
    /// `IO::Handle.lines` produced deferred bodies, and exposed the moment
    /// ADR-0058 made every `.map` deferred (`self.pairs.iterator` in a
    /// `does Iterable` role iterated nothing).
    pub(crate) fn store_taken_elements(&self, items: Vec<Value>) {
        if self.live_generation().len() == items.len() {
            return;
        }
        self.core.gens.publish(items);
    }

    /// A `for`-loop's own single-use gate (`vm_for_loop_dispatch.rs`):
    /// unlike every other consumer, `for` does NOT go through `take` at all
    /// (it is not a `seq_method_consumes` entry — reading a bare `for $s {}`
    /// leaves `$s` fully reusable afterward, including for a further
    /// `.List`/`.sort`/..., measured directly against raku), but a SECOND
    /// `for`-loop over the exact same Seq value still throws
    /// `X::Seq::Consumed` (also measured). This one-shot gate is what
    /// enforces that second half without disturbing `take`/`reify`'s own
    /// bookkeeping — `for`'s own data read still goes through the ordinary
    /// non-consuming `reify` path (via `reify_or_consume_seq_target`, method
    /// `"for"`, which is not in `seq_method_consumes`) and marks the body
    /// `retained` like any other reifying touch.
    pub(crate) fn claim_single_use_once(&self) -> Result<(), RuntimeError> {
        let mut state = self.lock_state();
        if state.single_use_claimed && !state.cache_requested {
            return Err(super::seq_consumed_error());
        }
        state.single_use_claimed = true;
        Ok(())
    }

    /// rakudo's `sink`: run the source to completion for side effects and
    /// discard the result, UNLESS the body is exempt — `.cache` was
    /// requested (`.cache` is itself lazy, so sinking a cache-requested Seq
    /// stays lazy too: measured, `$s.cache; $s.sink` does not run the
    /// source, only a later real read does), or an earlier reifying touch
    /// already `retained` it (`$s.gist; $s.sink` does not consume either).
    /// **A fresh, never-`reify`d `Reified` body IS consumed** — same as
    /// every other `seq_method_consumes` entry (measured: `(1,2,3).Seq.sink`
    /// then `.List` throws `X::Seq::Consumed`) — even though there is
    /// nothing to pull, since the elements were already sitting in `gens`.
    /// Re-sinking an ALREADY-taken body is a harmless no-op (unlike every
    /// other method, which throws on an already-consumed Seq): measured,
    /// `.sink`ing an uncached Seq twice does not throw the second time.
    pub(crate) fn sink(
        &self,
        pull: impl FnOnce(&SeqSource, &mut PullOut) -> Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        self.sink_inner(pull, true)
    }

    /// The `.sink` METHOD, as opposed to a statement's implicit sink. The
    /// only difference is that it consumes an `itemized` body too: measured
    /// against raku, `my $s = (1,2,3).Seq; $s.sink; $s.List` throws
    /// `X::Seq::Consumed`, while the bare mention `$s;` on the next line only
    /// warns "Useless use of $s in sink context" and leaves it readable. The
    /// `itemized` exemption is about *sink context*, not about `.sink`.
    pub(crate) fn sink_explicit(
        &self,
        pull: impl FnOnce(&SeqSource, &mut PullOut) -> Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        self.sink_inner(pull, false)
    }

    fn sink_inner(
        &self,
        pull: impl FnOnce(&SeqSource, &mut PullOut) -> Result<(), RuntimeError>,
        honor_itemized: bool,
    ) -> Result<(), RuntimeError> {
        self.settle_pure_source();
        let source = {
            let mut state = self.lock_state();
            match &state.source {
                SeqSource::Taken => return Ok(()),
                _ if honor_itemized && state.itemized => return Ok(()),
                SeqSource::Reified if state.cache_requested || state.retained => {
                    return Ok(());
                }
                _ if state.cache_requested => return Ok(()),
                _ => std::mem::replace(&mut state.source, SeqSource::Taken),
            }
        };
        if matches!(
            source,
            SeqSource::Iterator(_)
                | SeqSource::IoLines { .. }
                | SeqSource::MapGrep { .. }
                | SeqSource::Gather(_)
        ) {
            pull(&source, &mut PullOut::default())?;
        }
        Ok(())
    }

    /// `.cache`: flip this body from "consume once" to "reify and keep" for
    /// every future touch. Deliberately does not pull now (see
    /// `cache_requested`'s doc comment).
    pub(crate) fn mark_cache_requested(&self) {
        self.lock_state().cache_requested = true;
    }

    /// A plain scalar assignment (`$s = SEQ` / `my $s = SEQ`) itemized this
    /// body — see `itemized`'s doc comment for why that permanently exempts
    /// it from `sink`'s forcing.
    pub(crate) fn mark_itemized(&self) {
        self.lock_state().itemized = true;
    }

    /// Whether `.cache` was requested, or the body is already reified — the
    /// two conditions under which a later touch is non-destructive.
    pub(crate) fn is_cached(&self) -> bool {
        let state = self.lock_state();
        state.cache_requested || matches!(state.source, SeqSource::Reified)
    }

    pub(crate) fn mark_lazy(&self) {
        self.lock_state().lazy = true;
    }

    pub(crate) fn is_lazy(&self) -> bool {
        self.lock_state().lazy
    }

    /// Mark this Seq's elements as not reproducible (`.pick`).
    // Cost: O(1).
    pub(crate) fn mark_nondeterministic(&self) {
        self.lock_state().nondeterministic = true;
    }

    /// Whether [`Self::mark_nondeterministic`] was called.
    // Cost: O(1).
    pub(crate) fn is_nondeterministic(&self) -> bool {
        self.lock_state().nondeterministic
    }

    /// Whether `.gist` renders this body as Rakudo's `(...)` placeholder: a
    /// lazy body whose iterator (`Seq.new($lazy-iterator)`, `Seq.from-loop`)
    /// has not been pulled yet, so reifying it to render could run forever.
    // Cost: O(1).
    pub(crate) fn gists_as_lazy_placeholder(&self) -> bool {
        let state = self.lock_state();
        state.lazy && matches!(state.source, SeqSource::Iterator(_))
    }

    /// The iterator a `Seq.new($iterator)` body will pull from, while it has
    /// not been pulled yet; `None` once it is reified, taken, or for any other
    /// source. Read to ask the iterator its `is-lazy`.
    // Cost: O(1).
    pub(crate) fn unpulled_iterator(&self) -> Option<Value> {
        match &self.lock_state().source {
            SeqSource::Iterator(iterator) => Some(iterator.clone()),
            _ => None,
        }
    }

    /// Whether the source has already been handed away (and never reified in
    /// between) — a later `reify`/`take` on this body will throw.
    pub(crate) fn is_consumed(&self) -> bool {
        matches!(self.lock_state().source, SeqSource::Taken)
    }

    /// Whether this body still has a source to pull from (an unreified
    /// `Seq.new($iterator)` or `IO::Handle.lines`) rather than being already
    /// reified or already taken.
    ///
    /// **`SeqSource::MapGrep` is deliberately NOT included** (docs/adr/0058
    /// §step 2): every call site of this predicate treats "deferred" as
    /// "single-use, steal it" — most visibly `reify_or_consume_seq_target`'s
    /// `"list"` arm, whose whole compromise is that a `.map`/`.grep` result
    /// must stay re-readable through `@$s` (`t/seq-array-context-reiterate.t`)
    /// while an `IO::Handle.lines` Seq consumes. A `MapGrep` body is deferred
    /// in *when the callback runs*, not in whether the result is re-readable,
    /// so it keeps the eager map's behaviour at those sites. Use
    /// [`SeqBody::needs_touch`] for "does this need reifying at all".
    pub(crate) fn has_deferred_source(&self) -> bool {
        matches!(
            self.lock_state().source,
            SeqSource::Iterator(_) | SeqSource::IoLines { .. }
        )
    }

    /// Whether this body is a not-yet-run `.map`/`.grep` (docs/adr/0058).
    /// Read by the handful of pure-value read paths that cannot re-enter the
    /// VM to pull (`Value::truthy`, `.gist`), which must not mistake an
    /// un-pulled body's empty seed for a genuinely empty sequence.
    pub(crate) fn is_map_grep_source(&self) -> bool {
        matches!(self.lock_state().source, SeqSource::MapGrep { .. })
    }

    /// Non-destructive peek at a not-yet-touched `IoLines` source's parts
    /// (`None` for every other shape, including an already-taken/reified
    /// one). Used ONLY as a read-only self-check — by
    /// `builtins/methods_0arg/mod.rs`'s native `"kv"` dispatch, to recognize
    /// "this Seq IS ALREADY the `kv`-transformed marker
    /// `reify_or_consume_seq_target`'s `"kv"` special case built" and pass it
    /// through unchanged instead of re-running `.kv`'s positional-index
    /// transform on its (still-empty) elements. The actual `.kv` TRANSFORM
    /// uses the destructive `claim_io_lines_for_streaming` instead (it must
    /// also mark the ORIGINAL body `Taken`, matching `.kv`'s normal consuming
    /// contract) — this accessor exists so that self-check can happen from a
    /// context (`native_method_0arg`) with no `&mut Interpreter` to justify
    /// a state-mutating call, and where mutating would be wrong anyway (the
    /// native fast path may be probed more than once for the same call).
    pub(crate) fn peek_io_lines_parts(&self) -> Option<(Value, bool, bool)> {
        match &self.lock_state().source {
            SeqSource::IoLines { handle, words, kv } => Some((handle.clone(), *words, *kv)),
            _ => None,
        }
    }

    /// Whether this body's (not-yet-pulled) source is specifically an
    /// `IO::Handle.lines`/`.words` read — narrower than `has_deferred_source`,
    /// for the handful of call sites that historically special-cased only
    /// that flavour (formerly `ValueView::LazyIoLines`) and left a plain
    /// `Seq.new($iterator)` alone.
    pub(crate) fn is_io_lines_source(&self) -> bool {
        matches!(self.lock_state().source, SeqSource::IoLines { .. })
    }

    /// Whether a dispatch site needs to call `reify`/`take` at all before
    /// reading/consuming this body — `false` only once the body is BOTH
    /// `Reified` (the data is actually sitting in `gens`) AND permanently
    /// durable (`retained` by an earlier reifying touch, or `.cache` was
    /// requested), so THAT path stays a cheap state check with no further
    /// work. `true` covers "needs a pull" (`Iterator`/`IoLines` — even with
    /// `cache_requested` already set: that flag only changes what a FUTURE
    /// pull does, it is not itself a pull), "already taken" (so the caller's
    /// `reify`/`take` throws `X::Seq::Consumed`), AND a fresh, never-touched
    /// `Reified` body — that last one still needs routing through `take` on
    /// a `seq_method_consumes` method, since rakudo's `Seq` is single-use by
    /// default even when its data was fully known at birth (see
    /// `SeqBody::take`'s doc comment).
    /// Whether reading this body now would see the empty seed because its
    /// elements still need the VM to produce them: a deferred `.map`/`.grep`,
    /// a `Seq.new($iterator)` or an `IO::Handle.lines` source. A `Pure`
    /// source is cut on first read and needs no VM.
    // Cost: O(1).
    pub(crate) fn awaits_vm_reify(&self) -> bool {
        matches!(
            self.lock_state().source,
            SeqSource::MapGrep { .. }
                | SeqSource::Iterator(_)
                | SeqSource::IoLines { .. }
                | SeqSource::Gather(_)
        )
    }

    /// Whether a built-in method row may answer a call on this body: the Seq
    /// presents as a `Seq` (not the `List` a `.cache` returns), holds its
    /// elements already (no source left to pull, nothing handed away), is not
    /// lazy and does not hold live element containers. The consumption step
    /// (`reify_or_consume_seq_target`) has decided what the call does to the
    /// body before a row is asked.
    // Cost: O(1), one lock read.
    pub(crate) fn is_settled_for_rows(&self) -> bool {
        if !matches!(self.view, SeqView::Seq | SeqView::ItemSeq) || self.core.element_containers {
            return false;
        }
        let state = self.lock_state();
        matches!(state.source, SeqSource::Reified) && !state.lazy
    }

    /// Whether this body already holds all its elements and is not lazy,
    /// whether or not they are live element containers (an element producer's
    /// `Seq` over an array's cells): a copy of the values needs no pulling.
    // Cost: O(1), one lock read.
    pub(crate) fn holds_eager_elements(&self) -> bool {
        let state = self.lock_state();
        matches!(state.source, SeqSource::Reified) && !state.lazy
    }

    pub(crate) fn needs_touch(&self) -> bool {
        let state = self.lock_state();
        !(matches!(state.source, SeqSource::Reified) && (state.retained || state.cache_requested))
    }

    /// Bounded partial read for a source that can be pulled one element at
    /// a time (`vm_var_index_ops.rs`'s subscript special case): pull only
    /// enough additional elements to reach `needed` total, leaving the
    /// source in place for later reads unless it runs out. A
    /// [`SeqSource::Pure`] is cut here; an [`SeqSource::IoLines`] read is
    /// pulled through `pull_n`, which leaves the handle open unless it
    /// reports EOF. A body that is already `Reified`/`Taken`, or whose
    /// deferred source is anything else (a plain `Seq.new($iterator)`), is
    /// left completely untouched — the caller falls back to a full
    /// [`SeqBody::reify`] for those. This is what lets `words($fh,
    /// :close)[1, 2]` read only the first two words and leave `:close`'s
    /// auto-close from firing (it only fires when a read actually hits EOF —
    /// see `read_word_from_handle_value`), and `$str.comb[0]` cut only the
    /// first grapheme.
    // Cost: O(k), k = the elements still to pull (for a `Str` cursor, the bytes
    // they span), plus O(1) amortized per element appended.
    pub(crate) fn pull_prefix(
        &self,
        needed: usize,
        pull_n: impl FnOnce(&Value, bool, usize) -> Result<(Vec<Value>, bool), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        if self.live_generation().len() >= needed {
            return Ok(());
        }
        let mut state = self.lock_state();
        // Re-read under the lock: a pull this thread waited for may have
        // produced enough already.
        let have = self.live_generation().len();
        if have >= needed {
            return Ok(());
        }
        let (handle, words) = match &mut state.source {
            SeqSource::Pure(spec) => {
                // Cut and publish under the lock, so two threads' prefixes
                // cannot be published out of order.
                let mut new_items = Vec::new();
                spec.push_up_to(&mut new_items, needed - have);
                let exhausted = have + new_items.len() < needed;
                self.core.gens.append(new_items);
                if exhausted {
                    state.source = SeqSource::Reified;
                }
                return Ok(());
            }
            // kv-mode IoLines never occurs at any construction site today
            // (`Value::lazy_io_lines` is always called with `kv: false`);
            // skip the bounded path for it rather than getting the
            // interleaved indices wrong, and let the caller fully reify.
            SeqSource::IoLines {
                handle,
                words,
                kv: false,
            } => (handle.clone(), *words),
            _ => return Ok(()),
        };
        let _claim = generations::claim_pull(&self.core, &mut state);
        drop(state);
        let (new_items, exhausted) = pull_n(&handle, words, needed - have)?;
        self.core.gens.append(new_items);
        if exhausted {
            self.lock_state().source = SeqSource::Reified;
        }
        Ok(())
    }

    /// Bounded pull from a `Seq.new($iterator)` source: pull up to `needed`
    /// elements in total through `pull` (which drives the iterator's
    /// `pull-one` at most the count it is given) and append them to the live
    /// generation, keeping the iterator in place for the next pull unless it
    /// ran out. What a lazy `.map`/`.grep` stage over such a Seq reads its
    /// source with, so an infinite iterator is never drained (#10891). A no-op
    /// for any other source.
    // Cost: `pull`'s cost, plus O(1) amortized per element appended.
    pub(crate) fn extend_from_iterator(
        &self,
        needed: usize,
        pull: impl FnOnce(&Value, usize, &mut PullOut) -> Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        if self.live_generation().len() >= needed {
            return Ok(());
        }
        let mut state = self.lock_state();
        let have = self.live_generation().len();
        if have >= needed {
            return Ok(());
        }
        let SeqSource::Iterator(iterator) = &state.source else {
            return Ok(());
        };
        let iterator = iterator.clone();
        // The iterator stays in `source` while it is pulled, so the claim is
        // what keeps a second thread from pulling it at the same time.
        let _claim = generations::claim_pull(&self.core, &mut state);
        drop(state);
        // The iterator keeps its own position: what it produced before a
        // failure is kept, and the next read resumes after it (#12401).
        let mut out = PullOut::default();
        let pulled = pull(&iterator, needed - have, &mut out);
        let exhausted = out.produced.len() < needed - have;
        self.core.gens.append(out.produced);
        pulled?;
        if exhausted {
            self.lock_state().source = SeqSource::Reified;
        }
        Ok(())
    }

    /// Whether this body still holds an unread pure cursor
    /// ([`SeqSource::Pure`]) whose elements are all defined — a `Str` cursor,
    /// or a list iterator yielding indices, pairs or sub-lists. Lets a reader
    /// that only needs to know no element is a Nil skip reading them, which
    /// would cut the whole string or run the whole iterator.
    // Cost: O(1).
    pub(crate) fn has_unread_defined_source(&self) -> bool {
        if !self
            .core
            .pure_pending
            .load(std::sync::atomic::Ordering::Acquire)
        {
            return false;
        }
        match &self.lock_state().source {
            SeqSource::Pure(cursor) => cursor.never_nilish(),
            _ => false,
        }
    }

    /// Whether nothing has read this body's [`SeqSource::Pure`] cursor yet:
    /// its elements are still the source's live ones (a `List.values` /
    /// `IterationBuffer.Seq` cursor re-reads the live length on every pull,
    /// so an element pushed before the first consuming read is seen, #17938).
    // Cost: O(1).
    pub(crate) fn has_unread_pure_source(&self) -> bool {
        self.core
            .pure_pending
            .load(std::sync::atomic::Ordering::Acquire)
            && matches!(self.lock_state().source, SeqSource::Pure(_))
    }

    /// Whether [`SeqBody::pull_prefix`] can serve this body a prefix at a
    /// time (a still-unread pure cursor or non-`kv` `IoLines` source).
    // Cost: O(1).
    pub(crate) fn has_prefix_source(&self) -> bool {
        matches!(
            self.lock_state().source,
            SeqSource::Pure(_) | SeqSource::IoLines { kv: false, .. }
        )
    }

    pub(crate) fn set_hyper_config(&self, batch: Option<i64>, degree: Option<i64>) {
        self.lock_state().hyper = Some((batch, degree));
    }

    pub(crate) fn hyper_config(&self) -> Option<(Option<i64>, Option<i64>)> {
        self.lock_state().hyper
    }

    /// `for`-loop streaming special case (`vm_for_loop_dispatch.rs`): iterate
    /// an `IO::Handle.lines`/`.words` source one line at a time (so
    /// `$fh.tell` reflects the current read position inside the loop body)
    /// instead of batch-reifying through `reify`/`take`. Claims the source
    /// (transitions to `Taken`) and returns its parts ONLY for a genuine,
    /// not-yet-cached `IoLines` source; `Ok(None)` for every other shape
    /// (already reified, an `Iterator` source, or `.cache` requested — those
    /// fall back to ordinary batch reification). `Err` if the body was
    /// already taken by an earlier consuming touch.
    #[allow(clippy::type_complexity)]
    pub(crate) fn claim_io_lines_for_streaming(
        &self,
    ) -> Result<Option<(Value, bool, bool)>, RuntimeError> {
        let mut state = self.lock_state();
        match &state.source {
            SeqSource::Taken => Err(super::seq_consumed_error()),
            SeqSource::IoLines { .. } if !state.cache_requested => {
                let SeqSource::IoLines { handle, words, kv } =
                    std::mem::replace(&mut state.source, SeqSource::Taken)
                else {
                    unreachable!("matched IoLines above")
                };
                Ok(Some((handle, words, kv)))
            }
            _ => Ok(None),
        }
    }

    /// `HyperSeq`/`RaceSeq.iterator` (rakudo #4413): claim the single
    /// allowed iterator, atomically. `Err` if already claimed.
    pub(crate) fn claim_hyper_iterator_once(&self) -> Result<(), RuntimeError> {
        let mut state = self.lock_state();
        if state.hyper_iterator_claimed {
            return Err(super::seq_consumed_error());
        }
        state.hyper_iterator_claimed = true;
        Ok(())
    }

    /// Every `Value` edge this body retains — used only by `Trace`, which
    /// must never pull (a pull mid-collect would re-enter allocation/the VM
    /// from inside the collector; same reasoning as `NativeBacking::trace_edges`).
    ///
    /// The edges live in the shared `core`, which several handles can own at
    /// once (`.cache`/`.List` views, `$`-store retags, each repetition of
    /// `$seq xx 2`). Every handle tracing them would report each edge once per
    /// handle — a phantom edge that underflows trial deletion (#21006) — so
    /// they are traced only while one handle owns the core, exactly as a
    /// shared `Arc` wrapper is gated in `Value::gc_trace`, and the shared core
    /// is noted so the holder is re-traced once it becomes unique.
    pub(crate) fn trace_edges(&self, visit: &mut dyn FnMut(&crate::gc::ErasedGc)) {
        if Arc::strong_count(&self.core) != 1 {
            crate::gc::note_shared_edge(&self.core);
            return;
        }
        self.core.gens.for_each_value(&mut |v| v.gc_trace(visit));
        // Never `lock_state`: a collect must not wait for a pull, whose thread
        // is itself stopped at a safepoint. The moved-out source of an
        // in-flight pull is rooted by the pulling frame.
        let state = self
            .core
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        state.source.trace_edges(visit);
    }
}

impl SeqSource {
    /// Every `Value` edge this not-yet-pulled source retains (see
    /// [`SeqBody::trace_edges`]; a chained `.map`/`.grep` traces its
    /// upstream source through this too).
    pub(crate) fn trace_edges(&self, visit: &mut dyn FnMut(&crate::gc::ErasedGc)) {
        match self {
            SeqSource::Iterator(v) | SeqSource::Gather(v) => v.gc_trace(visit),
            SeqSource::IoLines { handle, .. } => handle.gc_trace(visit),
            SeqSource::MapGrep {
                items, func, mode, ..
            } => {
                items.trace_edges(visit);
                if let Some(f) = func {
                    f.gc_trace(visit);
                }
                match mode {
                    MapGrepMode::MapRw(src)
                    | MapGrepMode::GrepArray(src)
                    | MapGrepMode::GrepArrayValues(src) => src.gc_trace(visit),
                    MapGrepMode::Map | MapGrepMode::Grep | MapGrepMode::Flat => {}
                }
            }
            SeqSource::Pure(PureCursor::List(list_gen)) => list_gen.trace_edges(visit),
            SeqSource::Pure(PureCursor::Str(_)) | SeqSource::Reified | SeqSource::Taken => {}
        }
    }
}

/// Run `pull` over a deferred `source`, except a [`SeqSource::Pure`],
/// which is cut here: it needs no interpreter.
// Cost: a full pull of a `Pure` cursor (for a `Str` cursor O(n), n = bytes of
// its string); otherwise `pull`'s cost.
fn pull_source(
    source: &SeqSource,
    out: &mut PullOut,
    pull: impl FnOnce(&SeqSource, &mut PullOut) -> Result<(), RuntimeError>,
) -> Result<(), RuntimeError> {
    match source {
        SeqSource::Pure(spec) => {
            spec.clone().push_up_to(&mut out.produced, usize::MAX);
            Ok(())
        }
        _ => pull(source, out),
    }
}

/// True iff this method answers purely from type/identity information and
/// must NEVER pull the source — not even to serve-and-retain. Measured
/// against `raku` with a side-effecting `Iterator` (docs/adr/0034 §1.4's
/// oracle, extended): calling any of these on a still-untouched deferred Seq
/// leaves the side effect log empty, unlike `.Str`/`.elems`/... which DO
/// pull (and belong in the "reify" default, not here). `.cache` is also
/// never-touch (it only sets a flag — see `SeqBody::mark_cache_requested`'s
/// doc comment) but is handled by its own dispatch arm, not this table.
pub(crate) fn seq_method_never_touches(method: &str) -> bool {
    matches!(
        method,
        "WHAT"
            | "WHICH"
            | "WHERE"
            | "HOW"
            | "VAR"
            | "defined"
            | "DEFINITE"
            | "isa"
            | "does"
            | "^name"
            | "is-lazy"
    )
}

/// True iff this method steals the Seq's iterator (rakudo: routes through
/// `.iterator`/`.list` rather than `.cache`). **The default is `false`** — a
/// method that merely needs the elements reifies and leaves the Seq usable.
/// Measured against `raku` (docs/adr/0034 §1.4); pinned by
/// `t/seq-consumption-matrix.t`.
///
/// **`"list"` (lowercase) is deliberately absent — it gets its own
/// compromise policy in `reify_or_consume_seq_target`, not this table.**
/// mutsu's parser desugars the sigil array-context deref `@$s` to the SAME
/// method-name string `"list"` an explicit `.list()` call uses
/// (`src/parser/primary/var/sigil_vars.rs`), but raku treats them
/// differently: `@$s` never consumes (measured, even over a genuinely
/// deferred source) while explicit `.list` does (measured: `$s.list;
/// $s.list` throws `X::Seq::Consumed` the second time, matching `.List`
/// below). See that call site's comment for the compromise and the two
/// local tests (`t/seq-array-context-reiterate.t`,
/// `t/io-handle-lines-words-seq.t`) it reconciles.
/// Whether rakudo's `Seq.<method>` walks the Seq's iterator with `pull-one`
/// rather than reifying it as a List (`List.from-iterator`, which calls a
/// user iterator's own `push-all`). Both produce the same values from an
/// iterator that honours the protocol; only the methods called differ
/// (#17628). Measured against rakudo 2026.09 with a counting iterator.
// Cost: O(1).
pub(crate) fn seq_method_pulls_one(method: &str) -> bool {
    matches!(
        method,
        "sum"
            | "join"
            | "min"
            | "max"
            | "minmax"
            | "gist"
            | "reduce"
            | "classify"
            | "Set"
            | "SetHash"
            | "Bag"
            | "BagHash"
            | "Mix"
            | "MixHash"
            | "Map"
            | "Hash"
            | "hash"
    )
}

pub(crate) fn seq_method_consumes(method: &str) -> bool {
    matches!(
        method,
        "iterator"
            | "List"
            | "Array"
            | "eager"
            | "flat"
            | "sort"
            | "reverse"
            | "join"
            | "head"
            | "tail"
            | "first"
            | "sum"
            | "min"
            | "max"
            | "minmax"
            | "map"
            | "grep"
            | "pick"
            | "roll"
            | "unique"
            | "repeated"
            | "squish"
            | "kv"
            | "pairs"
            | "antipairs"
            | "values"
            | "keys"
            | "Slip"
            | "Set"
            | "SetHash"
            | "Bag"
            | "BagHash"
            | "Mix"
            | "MixHash"
            | "hyper"
            | "race"
            | "lazy"
            | "sink"
            | "classify"
            | "categorize"
            | "produce"
            | "rotor"
            | "batch"
            | "reduce"
            | "combinations"
            | "permutations"
            | "skip"
    )
}
