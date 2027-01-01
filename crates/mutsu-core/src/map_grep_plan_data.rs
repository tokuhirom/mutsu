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
pub enum InlineLoopKind {
    Map,
    MapRw,
    Grep,
    First,
}

/// One name in the callback's captured env.
#[derive(Clone, Copy)]
pub struct CaptureKey {
    pub name: Symbol,
    /// The capture overwrites the consuming frame's binding of the same name
    /// (`capture_wins_over_caller`, or `self`); otherwise it is installed only
    /// where the consuming frame has no such binding.
    pub overwrites: bool,
    /// The name is also in [`InlineLoopPlan::temporaries`], which already
    /// saved it.
    pub is_temporary: bool,
}

/// The loop-invariant setup of an inline map/grep loop.
pub struct InlineLoopPlan {
    pub kind: InlineLoopKind,
    /// Address of the callback's `SubData`. The Seq that owns the slot keeps
    /// the callback alive, so the address cannot be reused while the plan is.
    /// `0` for a plan shared by every closure of a capture-free body, which
    /// [`Self::shared_code`] names instead.
    pub origin: usize,
    /// Address of the callback's `CompiledCode` for a shared plan, `0`
    /// otherwise. The chunk holds the plan, so it outlives it.
    pub shared_code: usize,
    pub lexically_in_routine: bool,
    /// `MapGrepPlanSlot::pair_values_copied` of the slot the plan was built for.
    pub pair_values_copied: bool,
    /// The tail-normalized body, compiled (see `compile_loop_block_cached`).
    pub code: Arc<CompiledCode>,
    pub fns: Arc<CompiledFns>,
    /// `data.params`, interned, for the per-element bind.
    pub param_syms: Vec<Symbol>,
    /// See `block_keeps_outer_topic`.
    pub keeps_outer_topic: bool,
    /// Whether the callback has a block, which is a frame in a backtrace; the
    /// expression of a `WhateverCode` has none.
    pub has_block_frame: bool,
    /// See `CompiledCode::immutable_topic` / `set_loop_topic_readonly`.
    pub immutable_topic: bool,
    /// The topic's writability is decided per ELEMENT
    /// (`runtime::resolution_map_grep::set_loop_topic_readonly`): the source
    /// is a `List` value and no call site spoke for the callback, so an
    /// element that is a container (`($x, $y).map(&f)`) keeps `$_` writable
    /// while a bare one (`(1, 2)` reaching `.map` through a parameter, #16949)
    /// makes it immutable.
    pub topic_per_element: bool,
    /// The body cannot tell whether its implicit `$_` is the source element's
    /// container or a copy of its value
    /// (`crate::compiler::for_topic_alias::topic_alias_unobservable`: it
    /// cannot write, bind or capture `$_`, call user code, or reach the source
    /// by another name). The loop then binds the element's plain value as the
    /// topic: no container cell is cloned into the env and dropped again per
    /// element, there is no write-back key to bind or read back, and no
    /// readonly marking to set, since nothing can assign the topic (#19323).
    pub topic_unobservable: bool,
    /// The body's local slot for `$_`, which the loop seeds with each element:
    /// a `topic_unobservable` implicit-topic block is compiled with one
    /// (`Compiler::seed_topic_local`).
    pub topic_slot: Option<usize>,
    /// The body reads its topic only through `topic_slot`
    /// (`code_reads_topic_only_from_slot`), so the loop binds no `_` / `$_` in
    /// the env at all while no user infix operator exists.
    pub topic_env_free: bool,
    /// The body was compiled for a reader that copies the value of the Pair it
    /// ends with (`resolution_map_grep::copied_pair_topic_block`). With
    /// [`Self::topic_env_free`] it names nothing at all, so its captures need
    /// not be installed.
    pub copied_pair_topic: bool,
    /// See `frame_authoritative_set`.
    pub block_authoritative: Vec<Symbol>,
    /// Names the loop binds per iteration or the body declares: the params,
    /// `_`/`$_`, grep's topic-source key, the body's own `my` names. Saved
    /// before the capture merge, restored afterwards.
    pub temporaries: Vec<Symbol>,
    pub captures: Vec<CaptureKey>,
    /// The body's local slot for each of the callback's parameters, when the
    /// loop seeds them there instead of binding them in the env by name
    /// (#22907, ADR-22833 D4): see `slot_bound_param_slots`. The names stay
    /// in `temporaries`, so a by-name write a call makes for one of them (a
    /// mutating method rebinding its receiver) lands in the consuming frame's
    /// overlay and is put back when the loop ends.
    pub param_slots: Option<Box<[usize]>>,
}

/// The body a light call of a `.map` callback runs. The callback itself is not
/// held here: the Seq has it, and the cycle collector counts its owners.
#[derive(Clone)]
pub struct LightPull {
    pub cc: Arc<CompiledCode>,
    pub fns: Arc<CompiledFns>,
    /// The body is a twin that reads `$_` from a slot.
    pub topic: bool,
    /// The twin ends in a subscript of the topic.
    pub topic_element: bool,
    /// The twin hands out the container of its topic.
    pub lists_topic: bool,
    /// Only a call without a frame is cheaper than the loop's own run.
    pub leaf_only: bool,
}

/// Where a deferred `.map`/`.grep` keeps what it computed about its callback
/// across pulls (`SeqSource::MapGrep::plan`). Empty until the first pull; a
/// bulk loop uses a fresh one.
#[derive(Clone, Default)]
pub struct MapGrepPlanSlot {
    pub inline: Option<Arc<InlineLoopPlan>>,
    /// Whether the callback can take the native rw map loop at all
    /// (`native_rw_map_block_shape`), keyed by the callback's address.
    pub native_rw_candidate: Option<(usize, bool)>,
    /// Whether the callback at that origin needs the containers of an Array's
    /// elements (`runtime/callback_containers.rs`), once asked.
    pub element_cells: Option<(usize, bool)>,
    /// Whether the callback, keyed by its address, runs through the light map
    /// front (`vm/vm_light_map_front`), as far as this Seq has seen.
    pub light_front: Option<(usize, bool)>,
    /// The callback as the light map front runs it, once that front took an
    /// element: a one-element pull calls it at once (`vm/vm_light_map_pull`).
    pub light_pull: Option<LightPull>,
    /// Whether the Seq can be pulled a chunk at a time
    /// (`map_grep_pullable_by_prefix`) — a function of the Seq's callback and
    /// mode, which never change.
    pub prefix_pullable: Option<bool>,
    /// The package the callback runs under when a pull happens elsewhere
    /// (`run_map_grep_chunk`), likewise fixed for the Seq.
    pub callback_package: Option<Option<Symbol>>,
    /// A lazy list a `.map` callback slipped that cannot be seen to end
    /// (#14295), with the index of its next element: the next prefix pull
    /// reads it before it calls the callback again. A Seq's own slot only.
    pub pending_slip: Option<(Value, usize)>,
    /// Whether the chunk being run is a prefix pull, which keeps a slipped
    /// lazy list in `pending_slip`; any other loop reads it to its end.
    pub stream_slips: bool,
    /// Whether the callback's `FIRST` phaser has run for this Seq, and its
    /// `LAST` (#14196): a prefix pull runs the loop once per pull, but the
    /// phasers belong to the whole iteration.
    pub first_fired: bool,
    pub last_fired: bool,
    /// Set by a chained pull around a chunk that does not reach the end of
    /// its upstream: running out of the chunk's elements is not the end, so
    /// `LAST` must wait (#14196).
    pub chunk_open: bool,
    /// The arguments of the last call of a signature-bearing map block, which
    /// its `LAST` phaser runs with. A pull that finds the source already read
    /// to its end has no call of its own to take them from (#14196).
    pub last_call_args: Option<Vec<Value>>,
    /// The Seq's source is a `List` value (not an `Array`), so a plain
    /// callback's implicit `$_` is writable only where the element itself is
    /// a container, even when the callback arrived as a value
    /// (`$list.map(&f)`); set where the receiver is known
    /// (`dispatch_map_method`) and turned into
    /// `InlineLoopPlan::topic_per_element`.
    pub immutable_source: bool,
    /// The source is an `Array`: each of its elements is a container, also
    /// where the spelling of the receiver promises a new list (`@a>>.Int`, a
    /// method of the program's own named `kv`).
    pub array_source: bool,
    /// The source is one plain value (`$x.map({ $_++ })` with an `Int` in
    /// `$x`): a method gets the value, not its container, so `$_` is
    /// read-only however the call spells the receiver.
    pub one_value_source: bool,
    /// The Seq was made from a `Range`, whose items are fresh values, or from a
    /// Seq of values (`SeqBody::has_bare_values`).
    pub range_source: bool,
    /// The name of the array the elements come from (`@a`), which a warning
    /// about an uninitialized topic spells.
    pub topic_owner: Option<std::sync::Arc<str>>,
    /// Whoever reads the map copies the value out of each Pair it gets and
    /// drops the Pair (`SeqBody::copy_pair_values_if_unshared`): a Pair the
    /// callback ends with needs no container of its own for its value.
    pub pair_values_copied: bool,
}

/// The shared plans of one capture-free closure body: one per
/// [`shared_plan_index`].
#[derive(Default)]
pub struct SharedInlinePlans(
    std::sync::OnceLock<Box<[std::sync::OnceLock<Arc<InlineLoopPlan>>; 32]>>,
);

impl Clone for SharedInlinePlans {
    // A copied chunk starts without plans: they name the original's address.
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl std::fmt::Debug for SharedInlinePlans {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("SharedInlinePlans")
    }
}

/// The index of a shared plan: its kind, compile context, topic mode and
/// whether the reader copies the Pairs.
// Cost: O(1).
pub fn shared_plan_index(
    kind: InlineLoopKind,
    in_routine: bool,
    topic_per_element: bool,
    pair_values_copied: bool,
) -> usize {
    let k = match kind {
        InlineLoopKind::Map => 0,
        InlineLoopKind::MapRw => 1,
        InlineLoopKind::Grep => 2,
        InlineLoopKind::First => 3,
    };
    k * 8
        + usize::from(pair_values_copied) * 4
        + usize::from(in_routine) * 2
        + usize::from(topic_per_element)
}

impl SharedInlinePlans {
    /// The plan at `index`, or `build`'s, kept.
    // Cost: O(1) on a hit; `build` otherwise.
    pub fn get_or_build(
        &self,
        index: usize,
        build: impl FnOnce() -> Arc<InlineLoopPlan>,
    ) -> Arc<InlineLoopPlan> {
        let slots = self.0.get_or_init(Default::default);
        slots[index].get_or_init(build).clone()
    }
}

/// What, beside the block itself, a plan keyed on its capture's shape was
/// built from (ADR-22833 Amendment 1, A1).
pub struct ShapePlanKey {
    /// [`shared_plan_index`]: the loop kind, compile context and topic mode.
    pub index: usize,
    pub shape: crate::env::CaptureShape,
    pub authoritative: Vec<Symbol>,
    pub own_cells: Vec<Symbol>,
}

/// How many shapes a block keeps plans for.
const SHAPE_PLANS: usize = 4;

/// The inline map/grep plans of a capturing block, keyed on the shape of the
/// closure's capture (ADR-22833 Amendment 1, A1): two closures created by two
/// calls of one routine capture the same shape, so they share a plan. At most
/// [`SHAPE_PLANS`] entries, most recently used first.
#[derive(Default)]
pub struct ShapeInlinePlans(std::sync::Mutex<Vec<(ShapePlanKey, Arc<InlineLoopPlan>)>>);

impl Clone for ShapeInlinePlans {
    // A copied chunk starts without plans, as `SharedInlinePlans` does.
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl std::fmt::Debug for ShapeInlinePlans {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("ShapeInlinePlans")
    }
}

impl ShapeInlinePlans {
    /// The plan of the first entry whose key `matches`, moved to the front.
    // Cost: O(SHAPE_PLANS) calls of `matches`.
    pub fn find(&self, matches: impl Fn(&ShapePlanKey) -> bool) -> Option<Arc<InlineLoopPlan>> {
        let mut entries = self.0.lock().unwrap_or_else(|e| e.into_inner());
        let pos = entries.iter().position(|(k, _)| matches(k))?;
        let entry = entries.remove(pos);
        let plan = entry.1.clone();
        entries.insert(0, entry);
        Some(plan)
    }

    /// Keep `plan` for `key`, dropping the least recently used entry when full.
    // Cost: O(SHAPE_PLANS).
    pub fn insert(&self, key: ShapePlanKey, plan: Arc<InlineLoopPlan>) {
        let mut entries = self.0.lock().unwrap_or_else(|e| e.into_inner());
        entries.truncate(SHAPE_PLANS - 1);
        entries.insert(0, (key, plan));
    }
}
