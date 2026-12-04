//! The per-Seq plan slot of an inline `.map`/`.grep` loop, as data (#10187).
//!
//! A deferred `.map`/`.grep` Seq (`value::seq_body`) carries its
//! [`MapGrepPlanSlot`], so the type is defined here, below `Value`. The code
//! that builds and runs a plan stays in `runtime::map_grep_plan`, which
//! re-exports these types (#10779, ADR-10779 D6).

use crate::opcode::{CompiledCode, CompiledFns};
use crate::symbol::Symbol;
use crate::value::Value;
use std::sync::Arc;

/// Which inline loop a plan was built for: the three differ in the
/// temporaries they bind.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum InlineLoopKind {
    Map,
    MapRw,
    Grep,
    First,
}

/// One name in the callback's captured env.
#[derive(Clone, Copy)]
pub(crate) struct CaptureKey {
    pub(crate) name: Symbol,
    /// The capture overwrites the consuming frame's binding of the same name
    /// (`capture_wins_over_caller`, or `self`); otherwise it is installed only
    /// where the consuming frame has no such binding.
    pub(crate) overwrites: bool,
    /// The name is also in [`InlineLoopPlan::temporaries`], which already
    /// saved it.
    pub(crate) is_temporary: bool,
}

/// The loop-invariant setup of an inline map/grep loop.
pub(crate) struct InlineLoopPlan {
    pub(crate) kind: InlineLoopKind,
    /// Address of the callback's `SubData`. The Seq that owns the slot keeps
    /// the callback alive, so the address cannot be reused while the plan is.
    pub(crate) origin: usize,
    pub(crate) lexically_in_routine: bool,
    /// The tail-normalized body, compiled (see `compile_loop_block_cached`).
    pub(crate) code: Arc<CompiledCode>,
    pub(crate) fns: Arc<CompiledFns>,
    /// `data.params`, interned, for the per-element bind.
    pub(crate) param_syms: Vec<Symbol>,
    /// See `block_keeps_outer_topic`.
    pub(crate) keeps_outer_topic: bool,
    /// See `CompiledCode::immutable_topic` / `set_loop_topic_readonly`.
    pub(crate) immutable_topic: bool,
    /// The topic's writability is decided per ELEMENT
    /// (`runtime::resolution_map_grep::set_loop_topic_readonly`): the source
    /// is a `List` value and no call site spoke for the callback, so an
    /// element that is a container (`($x, $y).map(&f)`) keeps `$_` writable
    /// while a bare one (`(1, 2)` reaching `.map` through a parameter, #16949)
    /// makes it immutable.
    pub(crate) topic_per_element: bool,
    /// The body cannot tell whether its implicit `$_` is the source element's
    /// container or a copy of its value
    /// ([`crate::compiler::for_topic_alias::topic_alias_unobservable`]: it
    /// cannot write, bind or capture `$_`, call user code, or reach the source
    /// by another name). The loop then binds the element's plain value as the
    /// topic: no container cell is cloned into the env and dropped again per
    /// element, there is no write-back key to bind or read back, and no
    /// readonly marking to set, since nothing can assign the topic (#19323).
    pub(crate) topic_unobservable: bool,
    /// The body's local slot for `$_`, which the loop seeds with each element:
    /// a `topic_unobservable` implicit-topic block is compiled with one
    /// (`Compiler::seed_topic_local`).
    pub(crate) topic_slot: Option<usize>,
    /// The body reads its topic only through `topic_slot`
    /// (`code_reads_topic_only_from_slot`), so the loop binds no `_` / `$_` in
    /// the env at all while no user infix operator exists.
    pub(crate) topic_env_free: bool,
    /// See `frame_authoritative_set`.
    pub(crate) block_authoritative: Vec<Symbol>,
    /// Names the loop binds per iteration or the body declares: the params,
    /// `_`/`$_`, grep's topic-source key, the body's own `my` names. Saved
    /// before the capture merge, restored afterwards.
    pub(crate) temporaries: Vec<Symbol>,
    pub(crate) captures: Vec<CaptureKey>,
}

/// Where a deferred `.map`/`.grep` keeps what it computed about its callback
/// across pulls (`SeqSource::MapGrep::plan`). Empty until the first pull; a
/// bulk loop uses a fresh one.
#[derive(Clone, Default)]
pub(crate) struct MapGrepPlanSlot {
    pub(crate) inline: Option<Arc<InlineLoopPlan>>,
    /// Whether the callback can take the native rw map loop at all
    /// (`native_rw_map_block_shape`), keyed by the callback's address.
    pub(crate) native_rw_candidate: Option<(usize, bool)>,
    /// Whether the Seq can be pulled a chunk at a time
    /// (`map_grep_pullable_by_prefix`) — a function of the Seq's callback and
    /// mode, which never change.
    pub(crate) prefix_pullable: Option<bool>,
    /// The package the callback runs under when a pull happens elsewhere
    /// (`run_map_grep_chunk`), likewise fixed for the Seq.
    pub(crate) callback_package: Option<Option<Symbol>>,
    /// A lazy list a `.map` callback slipped that cannot be seen to end
    /// (#14295), with the index of its next element: the next prefix pull
    /// reads it before it calls the callback again. A Seq's own slot only.
    pub(crate) pending_slip: Option<(Value, usize)>,
    /// Whether the chunk being run is a prefix pull, which keeps a slipped
    /// lazy list in `pending_slip`; any other loop reads it to its end.
    pub(crate) stream_slips: bool,
    /// Whether the callback's `FIRST` phaser has run for this Seq, and its
    /// `LAST` (#14196): a prefix pull runs the loop once per pull, but the
    /// phasers belong to the whole iteration.
    pub(crate) first_fired: bool,
    pub(crate) last_fired: bool,
    /// Set by a chained pull around a chunk that does not reach the end of
    /// its upstream: running out of the chunk's elements is not the end, so
    /// `LAST` must wait (#14196).
    pub(crate) chunk_open: bool,
    /// The arguments of the last call of a signature-bearing map block, which
    /// its `LAST` phaser runs with. A pull that finds the source already read
    /// to its end has no call of its own to take them from (#14196).
    pub(crate) last_call_args: Option<Vec<Value>>,
    /// The Seq's source is a `List` value (not an `Array`), so a plain
    /// callback's implicit `$_` is writable only where the element itself is
    /// a container, even when the callback arrived as a value
    /// (`$list.map(&f)`); set where the receiver is known
    /// (`dispatch_map_method`) and turned into
    /// `InlineLoopPlan::topic_per_element`.
    pub(crate) immutable_source: bool,
}
