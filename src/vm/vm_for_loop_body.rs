use super::vm_control_ops::ForLoopSpec;
use super::vm_for_loop_items::ForItemIter;
#[cfg(feature = "jit")]
use super::vm_for_loop_list_kernel::{ListKernelRun, ListKernelStep};
use super::vm_for_loop_map_grep::MapGrepStream;
use super::*;

/// Where a `for` loop puts each iteration's item (see
/// [`Interpreter::set_loop_topic`]).
#[derive(Clone, Copy)]
pub(super) enum LoopItemSink {
    /// The topic `$_` (and the frame's topic slot): a one-parameter loop.
    Topic,
    /// Only the loop's own topic slot (`ForLoopSpec::topic_slot_only`): the
    /// body reads `$_` through it alone, so the env's `_` keeps the
    /// enclosing topic.
    TopicSlot(usize),
    /// A multi-parameter loop's batch, by name in `env`.
    ChunkEnv,
    /// A multi-parameter loop's batch, in this local slot.
    ChunkLocal(usize),
    /// A multi-parameter loop's batch, bound element by element into the
    /// parameters' own slots (`ForLoopSpec::multi_param_slot_base`).
    ChunkSlots { base: usize, count: usize },
}

impl LoopItemSink {
    // Cost: O(1).
    pub(super) fn of(spec: &ForLoopSpec) -> Self {
        if spec.multi_param_names.is_empty() {
            match spec.topic_local {
                Some(slot) if spec.topic_slot_only => LoopItemSink::TopicSlot(slot as usize),
                // A slot-closed body (ADR-19613 D1) mirrors its topic into the
                // env only while a run-time name could reach it (`CALLERS::`,
                // `EVAL`, `::('$_')`). Both latches are monotonic and
                // program-wide, so an ordinary program never pays for this.
                Some(slot)
                    if spec.topic_slot_alias
                        && !(crate::opcode::reflective_name_access_possible()
                            || crate::opcode::caller_frame_read_possible()) =>
                {
                    LoopItemSink::TopicSlot(slot as usize)
                }
                _ => LoopItemSink::Topic,
            }
        } else if let Some(base) = spec.multi_param_slot_base {
            LoopItemSink::ChunkSlots {
                base: base as usize,
                count: spec.multi_param_names.len(),
            }
        } else if let Some(slot) = spec.chunk_local {
            LoopItemSink::ChunkLocal(slot as usize)
        } else {
            LoopItemSink::ChunkEnv
        }
    }
}

/// The `$_` of the frame around a `for` loop that binds its own in the same
/// slot (see [`Interpreter::save_loop_topic_local`]).
pub(super) struct SavedLoopTopic {
    pub(super) slot: usize,
    pub(super) value: Value,
    /// The type constraint the outer `$_` was declared with.
    pub(super) declared_type: Option<String>,
}

impl Interpreter {
    /// Put the enclosing `$_` back after a `for` loop. A `for` block owns its
    /// topic — raku binds `$_` as the block's own implicit parameter — so the
    /// loop's topic must never survive into the enclosing scope. mutsu keeps the
    /// topic in env, so every exit path (normal, `last`/`next`, error) restores
    /// the value captured before the loop, or removes the key when there was
    /// none. `saved_local` additionally restores the topic's *local slot* when
    /// the frame has one — see [`Interpreter::save_loop_topic_local`].
    ///
    /// A loop whose block has a written parameter (`for @a -> $x`) has no `$_`
    /// of its own: what its body assigned to `$_` is the outer one's value, so
    /// nothing is put back (#24094).
    pub(super) fn restore_loop_topic(
        &mut self,
        spec: &ForLoopSpec,
        saved: Option<Value>,
        saved_local: Option<SavedLoopTopic>,
        sink: LoopItemSink,
    ) {
        if !spec.owns_topic {
            return;
        }
        if let Some(saved) = saved_local {
            self.locals[saved.slot] = saved.value;
            if saved.declared_type.is_some() {
                self.set_var_type_constraint("_", saved.declared_type);
            }
        }
        // A loop that bound its topic only in its own slot never touched the
        // env's `_`: restoring it would be a write, which in a light call
        // frame allocates the env overlay.
        if matches!(sink, LoopItemSink::TopicSlot(_)) {
            return;
        }
        // Symbol-keyed: this runs on every `for` body execution, and the
        // `String`-keyed `insert`/`remove` would allocate the key and re-intern
        // `"_"` each time (the thread-local intern cache is a string-keyed hash
        // lookup). `wk::topic()` resolves once per process. Neither key latches
        // an env metadata flag (`note_env_key` only fires for `__mutsu_*`), so
        // the symbol form is equivalent here.
        match saved {
            Some(v) => {
                self.env_mut().insert_sym(crate::symbol::wk::topic(), v);
            }
            None => {
                self.env_mut().remove_sym(crate::symbol::wk::topic());
            }
        }
    }

    /// The frame's local slot for `$_` (compiler-baked in
    /// [`ForLoopSpec::topic_local`]), together with its value on loop entry —
    /// `None` when the topic has no slot in this frame, which is the common case.
    ///
    /// `code.locals` positions never move within a frame, so the slot index
    /// stays valid across the body.
    ///
    /// The type a parameter `Int $_` declares is not the loop topic's, which is
    /// another variable of the same name: it is lifted until
    /// [`Interpreter::restore_loop_topic`].
    pub(super) fn save_loop_topic_local(&mut self, spec: &ForLoopSpec) -> Option<SavedLoopTopic> {
        let slot = spec.topic_local? as usize;
        let value = self.locals.get(slot)?.clone();
        let declared_type = self
            .own_var_type_constraint_record(crate::symbol::wk::topic())
            .and_then(|stored| stored.as_str().map(str::to_owned));
        if spec.owns_topic && declared_type.is_some() {
            self.set_var_type_constraint("_", None);
        }
        Some(SavedLoopTopic {
            slot,
            value,
            declared_type,
        })
    }

    /// Put the topic's read-only marking back to what it was before a `for`
    /// loop that decides the marking per item (see the `take-rw` case in
    /// `vm_for_loop_lazy.rs`). `saved` is a full `ReadonlyKind` (or `None`),
    /// so an outer loop's `ReadonlyKind::ImmutableDeep` is restored right
    /// along with `Immutable`/`ImmutableValue`/`Alias` — there is no second,
    /// independent "deep" flag to remember to clear or restore separately.
    /// The value a `for` loop's tagged source variable holds, read through a
    /// capture cell: a variable an escaping closure captured is a shared
    /// `ContainerRef`, and classifying the cell itself (instead of the
    /// QuantHash inside it) made an immutable `Bag`'s weights writable
    /// (#9488).
    // Cost: O(d), one env probe.
    fn for_source_binding_value(&self, name: &str) -> Option<Value> {
        self.get_env_with_main_alias(name)
            .map(|v| v.deref_container())
    }

    /// Bind the loop's implicit topic: `env["_"]` plus the frame's topic slot
    /// when it has one (see [`Interpreter::save_loop_topic_local`]).
    ///
    /// A multi-parameter loop (`chunk_mode`) leaves `$_` alone and hands the
    /// batch to its parameter binds through the hidden `__mutsu_for_chunk`
    /// variable: its local slot when the compiler gave it one
    /// (`ForLoopSpec::chunk_local`), else the `wk::for_chunk()` env key.
    // Cost: O(1) (one slot store, or one env insert).
    pub(super) fn set_loop_topic(
        &mut self,
        topic_local: Option<usize>,
        chunk_mode: LoopItemSink,
        val: Value,
    ) {
        match chunk_mode {
            LoopItemSink::Topic => {}
            // Bound by `set_loop_item`, which can fail; a `leave` value
            // reaching here binds nothing.
            LoopItemSink::ChunkSlots { .. } => return,
            LoopItemSink::TopicSlot(slot) | LoopItemSink::ChunkLocal(slot) => {
                self.locals[slot] = val;
                return;
            }
            LoopItemSink::ChunkEnv => {
                self.env_mut()
                    .insert_sym_noting(crate::symbol::wk::for_chunk(), val);
                return;
            }
        }
        if let Some(slot) = topic_local {
            self.locals[slot] = val.clone();
        }
        // Symbol-keyed for the same reason as `restore_loop_topic`: this is the
        // per-item topic bind, the hottest `"_"` write in the VM.
        self.env_mut().insert_sym(crate::symbol::wk::topic(), val);
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_for_loop_body(
        &mut self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        items: &[Value],
        live: Option<&Value>,
        body_start: usize,
        loop_end: usize,
        compiled_fns: &CompiledFns,
        resume_index: usize,
    ) -> Result<bool, RuntimeError> {
        // Its iterations resume exactly from `ForLoopResumeState::List`, so a
        // parked `await` in its body may unwind through it (ADR-19820 §2).
        self.as_resumable_construct(|vm| {
            vm.exec_for_loop_body_from(
                code,
                spec,
                items,
                live,
                None,
                body_start,
                loop_end,
                compiled_fns,
                resume_index,
            )
        })
    }

    /// [`Self::exec_for_loop_body`] over one of three item sources: `items`
    /// materialized before the loop, a `live` Array read in place, or a
    /// `.map`/`.grep` `stream` pulled one iteration at a time (#9936). Only
    /// one of `live` and `stream` is ever set, and `items` is empty then.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_for_loop_body_from(
        &mut self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        items: &[Value],
        live: Option<&Value>,
        stream: Option<&mut MapGrepStream>,
        body_start: usize,
        loop_end: usize,
        compiled_fns: &CompiledFns,
        resume_index: usize,
    ) -> Result<bool, RuntimeError> {
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler =
            crate::runtime::loop_handler_depth::LoopHandlerGuard::labeled(&spec.label);
        let source_is_values = std::mem::take(&mut self.topic_state.loop_source_is_values);
        // A collecting loop resumed after a lazy `take` continues onto what
        // its earlier iterations gathered (#21727); dropping it kept only the
        // values collected after the last suspension. Taken first, so no
        // early return leaves it for an unrelated loop.
        let resumed_collected = self.async_state.gather_resume_collected.take();
        // The `IterationEnd` sentinel ends iteration wherever it sits in the
        // source, as rakudo's `pull-one`-driven `for` does (#9809): only the
        // items before it are iterated, and the loop reports an early exit so
        // a live-array continuation does not resume past it.
        let iteration_end_at = items.iter().position(Value::is_iteration_end);
        let items: &[Value] = match iteration_end_at {
            Some(end) => &items[..end],
            None => items,
        };
        // A plain loop over plain `Int`s with its own topic slot runs as a
        // loop kernel before anything is bound; a bail resumes here at the
        // iteration it could not finish (`vm_for_loop_list_kernel`).
        // A DESTROY exists: the body's scalars die at each iteration end
        // (`vm_loop_body_release`), which a native kernel would skip.
        let release =
            crate::vm::vm_loop_body_release::loop_body_release_slots(code, body_start, loop_end);
        #[cfg(feature = "jit")]
        let mut kernel_retry = None;
        #[cfg(feature = "jit")]
        let resume_index = if resume_index == 0 && stream.is_none() && release.is_none() {
            let ran = match live {
                Some(array) => self.try_live_list_loop_kernel(
                    code,
                    spec,
                    array,
                    body_start,
                    loop_end,
                    compiled_fns,
                )?,
                None => self.try_list_loop_kernel(
                    code,
                    spec,
                    items,
                    body_start,
                    loop_end,
                    compiled_fns,
                )?,
            };
            match ran {
                ListKernelRun::Done { left } if left || iteration_end_at.is_none() => {
                    // A named parameter's prior binding is restored by the
                    // `RestoreForParam` after the loop, from the entry the
                    // driver pushes on completion: push it here too. The
                    // kernel wrote neither the slot nor the env.
                    if let Some(idx) = spec.param_idx
                        && let ValueView::Str(name) = code.constants[idx as usize].view()
                    {
                        let saved = self.save_for_param(name.as_str(), spec.param_local);
                        self.topic_state.for_param_restore_stack.push(saved);
                    }
                    return Ok(!left);
                }
                // The items end at a sentinel: the driver reports the early exit.
                ListKernelRun::Done { .. } => items.len(),
                ListKernelRun::Bailed { at, retry } => {
                    kernel_retry = Some(retry);
                    at
                }
                ListKernelRun::Declined { retry } => {
                    kernel_retry = retry;
                    0
                }
            }
        } else {
            resume_index
        };
        // `true`  = the loop ran every item to completion;
        // `false` = it exited early via `last` or `return` (the live-array
        // continuation in `exec_for_loop_op` must NOT pick up newly-pushed tail
        // elements after an early exit).
        let mut completed_all = iteration_end_at.is_none();
        // Nested-resume entry: when the slot holds a state for a loop nested
        // INSIDE this body (its loop_ip lies in the body range), the resumed
        // iteration's first body run starts AT that loop op — re-running the
        // ops before it would replay completed sibling loops / side effects.
        let this_code_id = code.ops.as_ptr() as usize;
        let mut nested_entry: Option<usize> =
            self.async_state.gather_resume_body_ip.take().or_else(|| {
                self.async_state
                    .gather_for_loop_resume
                    .as_ref()
                    .and_then(|s| s.nested_loop_site(this_code_id))
                    .filter(|lip| *lip > body_start && *lip < loop_end)
            });
        let param_name = spec
            .param_idx
            .map(|idx| match code.constants[idx as usize].view() {
                ValueView::Str(s) => s.to_string(),
                _ => unreachable!("ForLoop param must be a string constant"),
            });
        let saved_param_readonly = param_name
            .as_deref()
            .and_then(|name| self.lexicals.readonly_kind(name));

        // The loop parameter's env key and readonly-set name: the chunk's
        // pre-interned constant, so no iteration interns the name (the
        // thread-local intern table cost ~150 Ir per lookup).
        let param_sym: Option<Symbol> = spec.param_idx.map(|idx| code.const_sym(idx));
        // The `%`-sigil parameters whose bind keeps a QuantHash value, settled
        // by the signature alone: each iteration republishes this list rather
        // than collecting a fresh `Vec<String>` from the spec.
        let quanthash_bind_params: Vec<String> = spec
            .multi_param_names
            .iter()
            .chain(param_name.iter())
            .filter(|n| n.starts_with('%'))
            .cloned()
            .collect();
        let arity = spec.arity.max(1) as usize;
        // The implicit-topic loop (`for @a { $_ = ... }`). A multi-param
        // signature binds named parameters out of the chunk instead, so `$_`
        // holds the chunk, not a source element — writing it back would
        // overwrite the element with the chunk. (Reachable at `arity == 1` only
        // since a trailing slurpy started forcing one element per iteration.)
        let writes_back_topic = spec.param_idx.is_none()
            && spec.param_local.is_none()
            && spec.arity <= 1
            && spec.multi_param_names.is_empty();
        // `.pairs`/`.antipairs` hand each rw parameter (`\p`, `<-> $p`,
        // `$p is rw`) a `Pair` that WRAPS the element, exactly as for the topic
        // below: writing the parameter back would replace every source element
        // with its own Pair (`for @a.pairs -> \p { }` left `@a` as
        // `[0 => 1, 1 => 2]`, #19485). A write through `p.value` already reaches
        // the element through the Pair's rw value alias.
        let mut rw_writeback = spec.do_writeback && !spec.loop_var_wraps_element;
        // ADR-0045 slice 3: a plain (non-rw, non-copy) named loop variable used
        // to get a writeback of its own, on the theory that `for @m -> @row
        // { @row.push(9) }` and `for @m -> $row { $row.push(9) }` need one to
        // mutate `@m`. **They do not, and the writeback was actively harmful.**
        //
        // A `-> $v` parameter binds the element's *value*, not its container
        // (§1.1, measured: `for @a -> $v { @a[0] = 9; say $v }` prints `1` in
        // raku, and the deferred-read form prints `1 2` — rows 45/46), so there
        // is nothing for it to write back. In-place *container* mutation
        // through such a parameter already propagates on its own, because the
        // bound value shares the source element's `Gc` (rows 10/32/33), and the
        // parameter cannot be assigned at all (row 31). Meanwhile the writeback
        // was a whole-container rebuild from a snapshot taken before the body
        // ran, so an ordinary `for @a -> $v { @a[1] = 99 }` — no `rw`, no
        // closure, no advanced feature — silently lost the write (row 22).
        //
        // So the named-parameter half is a **pure deletion**: nothing replaces
        // it. Only the implicit topic keeps a writeback here, and only until it
        // is promoted below.
        //
        // `.pairs`/`.antipairs` loop variables are `Pair`s wrapping the element,
        // not the element itself — writing one back would overwrite the source
        // element with the Pair (S32-array/pairs.t 14). The Pair's rw `.value`
        // alias handles propagation (and immutability for Mix), so suppress the
        // plain writeback here while keeping the source tag.
        //
        // A body that cannot write, bind or capture `$_` (`topic_alias_unobservable`,
        // #14495) never changes the topic, so its writeback would compare
        // every element with itself; skip it, and the up-front copy of a
        // `%h.values` source's key order it needs.
        let writes_back_loop_var = writes_back_topic
            && !spec.loop_var_wraps_element
            && !(spec.topic_alias_unobservable && !spec.do_writeback);
        // ADR-0052 Slice 1: a construct that runs a body owns a stack base and
        // truncates to it at the end of EVERY iteration, not only when it is
        // collecting. A sink-position loop used to establish no base at all, so
        // anything an iteration left behind (a body that exits mid-statement via
        // `succeed`, and — once the clause starts pushing — a non-matching
        // `when`) piled up one value per pass.
        let stack_base = self.stack.len();
        let mut collected = if spec.collect {
            Some(resumed_collected.unwrap_or_default())
        } else {
            None
        };
        // A parked `await` resuming in this body gets the body's operand stack
        // back before its first iteration re-enters (ADR-19820 §2).
        if nested_entry.is_some() {
            self.resume_body_stack();
        }
        // Collected slots whose value is a CONTAINER, not a snapshot. The
        // emitting site's baked local slot is used to promote the source to a
        // real ContainerRef while the iteration is still being collected.
        // A `for` block owns its topic (raku binds `$_` as the block's own
        // implicit parameter), so the enclosing `$_` is restored on every exit —
        // normal, `last`/`next`, and error.
        let mut saved_topic = self.env().get("_").cloned();
        // The topic's local slot, when this frame has one (see
        // `save_loop_topic_local`): the loop must mirror each item into it.
        let mut saved_topic_local = self.save_loop_topic_local(spec);
        let topic_local = saved_topic_local.as_ref().map(|saved| saved.slot);
        let saved_topic_source = self.topic_state.take_topic_source();
        let saved_quanthash_bind = std::mem::take(&mut self.topic_state.quanthash_bind_params);
        // The tagged source name plus its compile-time-baked local slot (§1.5):
        // the slot lets the topic writeback target the exact `locals` slot when
        // shadow slots are active (a shadowed name occupies several slots and
        // the by-name `position` search resolves to the outer one).
        let container_binding_full = self.take_container_ref_for(code);
        let container_source_slot = container_binding_full.as_ref().and_then(|(_, s)| *s);
        let container_binding = container_binding_full.map(|(n, _)| n);
        // `for $_ { $_ = 7 }`: the topic is the enclosing one's container.
        let outer_topic_readonly =
            self.outer_topic_readonly(container_binding.as_deref(), items, saved_topic.as_ref());
        let outer_topic_item = self
            .outer_topic_cell(
                code,
                spec,
                container_binding.as_deref(),
                items,
                &mut saved_topic,
                &mut saved_topic_local,
            )
            .map(|cell| [cell]);
        let items: &[Value] = outer_topic_item.as_ref().map_or(items, |item| item);
        let mut chunk_mode = LoopItemSink::of(spec);
        // A slot-closed topic (ADR-19613 D1) over a tagged source or a
        // `($a, $b)` list keeps the env `_` too: an item the loop could not
        // promote to its own cell is written back to the source by name, and
        // those writebacks read the env's `_` (synced from the slot after each
        // body run, below).
        if spec.topic_slot_alias
            && matches!(chunk_mode, LoopItemSink::TopicSlot(_))
            && (container_binding.is_some() || !spec.source_var_names.is_empty())
        {
            chunk_mode = LoopItemSink::Topic;
        }
        // A sigilless/`is rw` for-param aliases the source element, but an
        // *immutable* Mix/Set/Bag yields immutable weights — assigning to the
        // alias must throw X::Assignment::RO, and no writeback may run (it would
        // corrupt the immutable collection). Mutable MixHash/BagHash/SetHash and
        // arrays/hashes are unaffected. Detect the immutable-QuantHash source at
        // runtime (the compiler cannot know mutability) and force the params
        // read-only with writeback suppressed.
        // The tagged source's value, read once: no body has run yet, so the
        // binding cannot change before the checks below (and the topic's
        // deep-readonly test further down) have all read it. Each read is a
        // by-name env walk.
        let (
            source_immutable_quant,
            source_immutable_map,
            source_mutable_quant,
            source_hands_pairs,
        ) = {
            let source_binding_value = container_binding
                .as_ref()
                .and_then(|name| self.for_source_binding_value(name));
            let source_binding_view = source_binding_value.as_ref().map(Value::view);
            let immutable_quant = matches!(
                source_binding_view,
                Some(ValueView::Mix(_, false))
                    | Some(ValueView::Set(_, false))
                    | Some(ValueView::Bag(_, false))
            );
            // An immutable `Map` yields bare values too: its elements are not
            // containers, so an `is rw` multi-parameter bind must fail (like an
            // immutable QuantHash's), not alias. So does a hash that stores bare
            // values (a slurpy `*%_`), whose `.values` are what rakudo's
            // `nqp::iterval` yields: the values themselves (#19816).
            let immutable_map = matches!(
                &source_binding_view,
                Some(ValueView::Hash(d))
                    if (d.bare_values || d.declared_type.as_deref() == Some("Map"))
                        && !d.holds_container()
            );
            // A *mutable* QuantHash (MixHash/BagHash/SetHash) source iterated via
            // `.values`/`.kv`/`.pairs` aliases its weights: `$_ = X for $b.values`,
            // `for $b.kv -> \k,\v { v = X }` and `.value = X for $b.pairs` all mutate
            // the QuantHash. Detect it so the topic stays writable (not readonly) and
            // the writeback paths can update the weight by key order, coercing the
            // assigned value (X::Str::Numeric on a bad string; weight 0 removes the key).
            let mutable_quant = matches!(
                source_binding_view,
                Some(ValueView::Mix(_, true))
                    | Some(ValueView::Set(_, true))
                    | Some(ValueView::Bag(_, true))
            );
            // `for %h -> \p { p.value = 5 }`: the item is a Pair that holds the
            // value's container. Written back, it would become the value.
            let hands_pairs = !spec.values_mode
                && !spec.kv_mode
                && matches!(
                    &source_binding_view,
                    Some(
                        ValueView::Hash(_)
                            | ValueView::Mix(..)
                            | ValueView::Set(..)
                            | ValueView::Bag(..)
                    )
                );
            (immutable_quant, immutable_map, mutable_quant, hands_pairs)
        };
        // The `.values` of an immutable `Map` are values, not containers.
        let source_map_values = spec.values_mode && source_immutable_map;
        if source_immutable_quant || source_hands_pairs || source_map_values {
            rw_writeback = false;
        }
        let container_reversed = self.topic_state.container_ref_reversed;
        self.topic_state.container_ref_reversed = false;
        // ADR-0045 slice 6: a multi-parameter rw loop binds through the
        // bound declarations, which read out of the CHUNK. So
        // the source's elements must be promoted before the chunk is built —
        // promoting the chunk itself would alias the temporary. Doing it here
        // is what retires the last surviving arm of the writeback family; see
        // `promote_multi_param_elements` for what the old arm got wrong.
        let promoted_items = self.promote_multi_param_elements(
            code,
            spec,
            container_binding.as_deref(),
            container_reversed,
            items,
        );
        let items: &[Value] = promoted_items.as_deref().unwrap_or(items);
        // A live Array source (`live`, see `ForItemIter::Live`) is read one
        // element per iteration instead of being copied here.
        //
        // A slot-bound multi-parameter loop over a materialized list binds each
        // batch straight out of `items` (`ForItemIter::Batches`), so no chunk
        // array is built for it.
        let multi_slots = matches!(chunk_mode, LoopItemSink::ChunkSlots { .. });
        let batched = multi_slots && live.is_none() && stream.is_none();
        let chunked_items: Vec<Value> = if live.is_some() || stream.is_some() || batched {
            Vec::new()
        } else if spec.chunks_items() {
            items
                .chunks(arity)
                .map(|chunk| {
                    let mut chunk = chunk.to_vec();
                    // The weight of a mutable QuantHash is written back from
                    // the parameter, which needs a container for it.
                    if source_mutable_quant && spec.kv_mode {
                        for weight in chunk.iter_mut().skip(1).step_by(2) {
                            if !weight.is_container_ref() {
                                *weight =
                                    std::mem::replace(weight, Value::NIL).into_container_ref();
                            }
                        }
                    }
                    Value::array(chunk)
                })
                .collect()
        } else {
            items.to_vec()
        };
        // Capture hash key order before the loop so writeback uses the
        // original key order even after the hash is mutated during iteration.
        // Needed for the rw-param `%h.values -> $v is rw` writeback and for the
        // plain topic `$_ = X for %h.values` writeback (values_mode).
        let hash_keys_for_writeback: Option<Vec<String>> =
            if rw_writeback || (writes_back_loop_var && spec.values_mode) {
                container_binding.as_ref().and_then(|source| {
                    // Deref a `ContainerRef` cell (a `:=`-bound hash) so the key
                    // order is captured from the inner Hash (Stage 1).
                    match self
                        .loop_source_aggregate(code, source)
                        .as_ref()
                        .map(|v| v.deref_container())
                        .as_ref()
                        .map(Value::view)
                    {
                        // When every item already IS an element cell, the
                        // container-aware `.values` producer has done the
                        // aliasing (`hash_element_producer`): each iteration
                        // binds the cell and retires its writeback, so neither
                        // the keys nor the per-iteration `HashValue` re-lookup
                        // they enable would ever be used. This is the `%` twin
                        // of `plan_for_element_alias` declining `@a.values`.
                        Some(ValueView::Hash(_))
                            if source.starts_with('%')
                                && !chunked_items.is_empty()
                                && chunked_items.iter().all(Value::is_container_ref) =>
                        {
                            None
                        }
                        Some(ValueView::Hash(hash_items)) if source.starts_with('%') => {
                            Some(hash_items.keys().cloned().collect())
                        }
                        // A mutable QuantHash bound to a scalar: capture the weight
                        // map's key order so `.values`/`.kv` writeback lands on the
                        // same key `.values()`/`.kv` yielded (same unmodified map →
                        // identical iteration order).
                        Some(ValueView::Bag(b, true)) => Some(b.keys().cloned().collect()),
                        Some(ValueView::Mix(m, true)) => Some(m.keys().cloned().collect()),
                        Some(ValueView::Set(s, true)) => Some(s.elements.iter().cloned().collect()),
                        _ => None,
                    }
                })
            } else {
                None
            };
        // Save multi-param values and readonly state so they can be restored
        // after the loop (inner loops must not clobber outer scope bindings).
        // Also snapshot each name's compile-time-baked local slot (§1.5,
        // `ForLoopSpec::multi_param_locals`) directly — `build_for_bind_stmts`
        // binds a multi-param via plain `Stmt::Assign`, not a `my`-style
        // declaration, so it never gets a fresh shadow slot: it overwrites
        // whatever slot the name already occupied. That outer local is not
        // necessarily mirrored into `env` (single-store default), so relying
        // on the `env` snapshot alone silently drops the local-slot restore
        // whenever the outer binding is a pure local
        // (`todo/tickets/for-multi-param-shadow-clobbers-outer-lexical.md`).
        // (name, saved env value, saved readonly kind, saved sigilless-readonly flag, saved (slot, value))
        type SavedMultiParam = (
            String,
            Option<Value>,
            Option<crate::ast::ReadonlyKind>,
            Option<Value>,
            Option<(usize, Value)>,
        );
        let saved_multi_params: Vec<SavedMultiParam> = spec
            .multi_param_names
            .iter()
            .enumerate()
            .map(|(i, name)| {
                let val = self.env().get(name).cloned();
                let was_readonly = self.lexicals.readonly_kind(name);
                let sigilless_key = crate::runtime::sigilless_readonly_key(name);
                let sigilless_ro = self.env().get_sym(sigilless_key).cloned();
                let saved_local = spec
                    .multi_param_locals
                    .get(i)
                    .copied()
                    .flatten()
                    .map(|slot| (slot as usize, self.locals[slot as usize].clone()));
                (name.clone(), val, was_readonly, sigilless_ro, saved_local)
            })
            .collect();
        // A multi-param loop variable is a FRESH per-iteration binding
        // (ADR-0023 provenance), but `build_for_bind_stmts` binds it via a
        // plain `Stmt::Assign`, whose exec writes THROUGH a `ContainerRef`
        // when the shadowed outer name is a boxed cell — corrupting the outer
        // binding for every alias of the cell. roast
        // integration/advent2013-day14.t's `config_combiner`: the captured
        // vow `$v` is a cell (Instance boxing, ADR-0025 slice 1), and
        // `for %kvs.kv -> $k, $v` wrote each config Str into that cell, so
        // `$v.keep(%result)` after the loop called .keep on a Str and the
        // returned promise never resolved.
        //
        // The names worth severing are fixed for the loop, so decide them once
        // (`@`/`%`/`&` keep their container-cell aliasing — see the slot-restore
        // comment below) and re-sever before every iteration, not just at entry:
        // a cell can be minted DURING the loop as well as before it. See
        // `sever_multi_param_cells`.
        let severable_multi_params: Vec<(usize, &String)> = spec
            .multi_param_names
            .iter()
            .enumerate()
            .filter(|(_, name)| !name.is_empty() && !name.starts_with(['@', '%', '&']))
            .collect();
        self.sever_multi_param_cells(spec, &severable_multi_params);
        // A multi-parameter loop (`-> $k, $v`) binds its parameters with plain
        // assignments emitted into the body prefix (`build_for_bind_stmts`), and
        // `SetLocal` type-checks an assignment against the name-keyed
        // constraint, so an ENCLOSING `my Int $v` made `-> $k, $v` reject every
        // non-Int value ("Type check failed in assignment to $v; expected Int").
        // A parameter is a fresh binding that shadows whatever the name meant
        // outside, so clear the constraint for the duration of the loop and
        // restore it after — the same contract `bind_param_type_constraint`
        // gives an untyped routine parameter, minus the permanent loss of the
        // enclosing lexical's type. (The single-param form binds natively and
        // never had this problem.)
        //
        // ADR-0042 slice 3 shrank this, and its ledger entry listed it for
        // deletion — but only the *unscoped* half went. The name-keyed lane is
        // now the block-scoped `__mutsu_type::<name>` env entry alone, so an
        // unrelated `my Int $v` in another frame can no longer reach here (that
        // was the process-global map, now gone) and the save/restore no longer
        // promotes an env-only constraint into a global one. What remains is
        // genuine Raku semantics that this mechanism still has to implement:
        // shadowing a *lexically enclosing* typed `$v` for the loop's extent.
        //
        // Loop parameter types themselves are still unenforced: `ForLoopSpec`
        // carries no per-parameter constraint. See
        // `todo/tickets/for-loop-multi-param-types-unenforced.md`.
        let saved_multi_param_types: Vec<(String, Option<String>)> = spec
            .multi_param_names
            .iter()
            .map(|name| {
                let tc = loan_env!(self, var_type_constraint(name));
                (name.clone(), tc)
            })
            .collect();
        for (name, tc) in &saved_multi_param_types {
            // An `is copy` parameter has a type of its own by now.
            if tc.is_some() && !spec.copy_param_types.iter().any(|(copy, _)| copy == name) {
                self.vm_set_var_type_constraint(name, None);
            }
        }
        // Save the single named loop param (`for ... -> $x`) too, so a loop in a
        // called sub that reuses the same variable name does not clobber an outer
        // loop's binding of that name (the env keys these by bare name).
        //
        // `@`/`%` parameters are saved too. They used to be skipped on the theory
        // that they "bind a shared mutable container the body may legitimately
        // reassign" — but a pointy parameter's scope ends with the loop either
        // way, and restoring the NAME does not undo a mutation of the container
        // the name pointed at (that is the same Gc node before and after). What
        // the exemption actually cost was the recursion case: a method whose body
        // is `for @vars -> %v { ... self.render(...) ... }` re-enters the same
        // loop in the nested frame, and with no save/restore the inner frame's
        // last `%v` stayed bound when control returned, so the OUTER iteration
        // finished with the inner element (`Template::Nest::Fast`'s render spliced
        // the nested component's offsets into the parent template).
        let saved_param = param_name
            .as_ref()
            .map(|name| self.save_for_param(name, spec.param_local));
        // Track loop-body declarations for per-iteration closure capture
        // (owned_captures). Balanced by pop on every exit.
        let (loop_param_names, loop_rw_param_names) =
            super::vm_loop_scope_suspend::loop_param_name_sets(spec, param_name.as_deref());
        self.topic_state
            .push_loop_local_scope(loop_param_names.clone(), loop_rw_param_names);
        self.resume_loop_scope_dynamics(code, body_start - 1);
        // ADR-0027: the for-loop's own pointy parameter(s) are a genuine
        // per-iteration fresh binding but, unlike an ordinary loop-body `my`
        // declaration, are bound via a direct env/slot store (below) that
        // never runs through the generic declaration path
        // (`exec_set_var_dynamic_op`) which populates `loop_local_vars` for
        // `my` locals. Without this, `compute_owned_captures` never marks a
        // closure over the pointy param itself as loop-owned — invisible for
        // a closure invoked standalone (its captured value simply has no
        // competing binding to lose to), but wrong the moment such a closure
        // is invoked NESTED inside a call frame that has a DIFFERENT
        // iteration's value of the same name live (the IIFE-factory shape;
        // see `todo/deep/for-loop-var-shared-across-nested-closure-captures.md`).
        // Reuses the exact name set just pushed for `active_loop_param_names`
        // (ADR-0023), so this is additive bookkeeping, not a new computation.
        if let Some(set) = self.topic_state.loop_local_vars.last_mut() {
            set.extend(loop_param_names.iter().copied());
        }
        // Determine if the implicit topic ($_) should be read-only.
        // Only mark $_ readonly when iterating over an *immutable* collection
        // (Mix/Set/Bag, the `(_, false)` variants). This blocks `.value = ...`
        // and `$_ = ...` mutations on values/pairs from immutable collections
        // while keeping $_ writable for a *mutable* QuantHash (MixHash/BagHash —
        // `for $b.values { $_ = X }` / `.value = X for $b.pairs` must write back),
        // expression results, multi-param loops, and Scalar containers.
        //
        // A source whose items are provably bare values (`for 1, 2`,
        // `for <a b>`, `for %h.keys` — see
        // `ForLoopSpec::source_items_are_bare`) gets the same treatment: the
        // topic aliases the item itself, with no container behind it, so raku
        // rejects `$_ = ...` and reports the item's own type from `.VAR`.
        // Whether this loop binds the implicit topic at all (as opposed to a
        // named/multi parameter, which leaves `$_` alone).
        let binds_implicit_topic = param_name.is_none() && spec.multi_param_names.is_empty();
        // `readonly_vars` is keyed by bare name, so an enclosing construct that
        // marked ITS topic immutable (an outer `for 1, 2`, a `.map` over a
        // literal) is still in force here. A loop whose own topic IS writable
        // must therefore clear that mark, not merely refrain from setting one:
        // `for 1, 2 { for @b { $_ = 1 } }` wrongly threw "Cannot assign to an
        // immutable value". Saved and restored on every exit path below.
        let saved_topic_readonly = binds_implicit_topic.then(|| self.lexicals.readonly_kind("_"));
        // An IMMUTABLE QuantHash source is readonly all the way down: nothing
        // reachable through the topic may be written.
        let topic_deep_readonly = !spec.is_rw && binds_implicit_topic && source_immutable_quant;
        // A provably-bare source is only SHALLOWLY readonly: the topic has no
        // container of its own, so `$_ = ...` is refused, but the item OBJECT
        // may still be mutable. `for %h { .value = 5 }` and `for %h.pairs {
        // .value = 5 }` write the hash in raku even though `for %h { $_ = 5 }`
        // throws, so the deep flag must NOT follow `source_items_are_bare`.
        // The `.values` of a Map or of a bare-valued hash are such items too:
        // `for %map.values { $_ = 5 }` dies in raku, and `.VAR` is the value's
        // own type (#19816).
        let total_items = match live {
            Some(array) => live_array_len(array),
            None if batched => items.len().div_ceil(arity),
            None => chunked_items.len(),
        };
        let items_are_bare = spec.source_items_are_bare
            || self.is_bare_variable_item(code, spec, container_binding.as_deref(), items);
        let topic_readonly = topic_deep_readonly
            || (!spec.is_rw
                && binds_implicit_topic
                && (items_are_bare
                    || source_map_values
                    || outer_topic_readonly
                    // `for $!y` over an attribute that is bound to a value.
                    || container_binding
                        .as_deref()
                        .is_some_and(|source| self.attr_bound_decision(source).is_some())));
        // `for $x` over a read-only parameter: the topic is that variable.
        let readonly_scalar_source = topic_readonly
            && container_binding.as_deref().is_some_and(|source| {
                !source.starts_with(['@', '%'])
                    && self.source_readonly_kind(source) == Some(crate::ast::ReadonlyKind::Alias)
            });
        // Per item, not per loop: an immutable List's or VM-array object's slot
        // may still hold a container (see `for_source_is_value_sequence`).
        let items_are_values = source_is_values
            && container_binding
                .iter()
                .chain(&spec.source_var_names)
                .all(|name| crate::term_names::term_spelling(name).is_some())
            && !spec.values_mode
            && !spec.kv_mode
            && (spec.param_sigilless || spec.param_raw);
        let source_value_buffer = self.for_source_is_value_sequence(
            code,
            container_binding.as_deref(),
            container_source_slot,
        );
        // `is copy` loop param (is_rw set, do_writeback suppressed): the param
        // owns a DISTINCT container per iteration. Mutations write through the
        // shared backing node (container identity §3), so binding the element
        // value as-is would let `@row[0] = v` reach the source element.
        let param_is_copy = spec.is_rw && !spec.do_writeback && !spec.param_raw;
        // ADR-0045 slices 1-3: an aliasing binding — `is rw` / `<->` /
        // sigilless `\v`, or the implicit topic — over a real mutable
        // `Array`/`Hash` source binds the element's own `ContainerRef` instead
        // of a value clone, and the per-iteration writeback for that shape is
        // retired. The alias then has the lifetime of the binding, not of the
        // body: a closure or `start` block that outlives the iteration still
        // writes through, a read through the alias sees a later write to the
        // element, and a direct `@a[i] = v` in the body is no longer reverted
        // by an end-of-iteration whole-container rebuild. It also removes that
        // rebuild's O(n^2) (§1.5) — promotion is O(1) and idempotent.
        //
        // `plan_for_element_alias` owns the whole discriminator (which
        // parameters alias, which sources do, and the shaped/native/`Map`
        // carve-outs); see `vm_for_loop_alias.rs`.
        // The plan checks that the loop iterates its source one-for-one; a
        // live source IS that array, so it is shown the array's own items.
        // Once another thread can restructure that array, the plan reads a
        // copy taken under its stripe instead (ADR-0068 §16, #13016): its
        // probes walk the items with no lock held.
        let live_items = live.and_then(|array| {
            let array = crate::value::container_read::shared_snapshot(array)
                .unwrap_or_else(|| array.clone());
            match array.view() {
                ValueView::Array(items, _) => Some(items.clone()),
                _ => None,
            }
        });
        let alias_items: &[Value] = match &live_items {
            Some(items) => items,
            None => &chunked_items,
        };
        let mut element_alias = self.plan_for_element_alias(
            code,
            spec,
            container_binding.as_deref(),
            container_source_slot,
            container_reversed,
            arity,
            param_name.as_deref(),
            writes_back_topic,
            topic_readonly,
            hash_keys_for_writeback.as_deref(),
            alias_items,
            live,
        );
        // The base decisions; each iteration retires them for itself only when
        // the element really was promoted (see the bind site below).
        // `spec.do_writeback` itself is left alone: ADR-0040's bind-side
        // itemization carve-out keys off it, and ADR-0045 §5 Q3 keeps that
        // carve-out unchanged here.
        let rw_writeback_base = rw_writeback;
        let topic_writeback_base = writes_back_loop_var;
        // Set per iteration at the bind site below; the initial value is never
        // read.
        let mut writes_back_loop_var;
        // The iteration's item, kept for the source variables' writeback.
        let mut array_topic = super::vm_element_operand_name::ArrayTopic::default();
        let mut source_item: Option<Value> = None;
        let mut loop_items = match (live, stream) {
            (Some(array), _) => ForItemIter::Live {
                array: array.clone(),
                next: resume_index,
            },
            (None, Some(stream)) => ForItemIter::Pulled {
                stream,
                next: resume_index,
                pos: 0,
                pending: std::collections::VecDeque::new(),
                ended: false,
            },
            (None, None) if batched => ForItemIter::Batches {
                next: resume_index,
                total: total_items,
            },
            (None, None) => {
                ForItemIter::Owned(chunked_items.into_iter().enumerate().skip(resume_index))
            }
        };
        // A pull of a streamed `.map`/`.grep` that throws (the callback
        // died) ends the loop between iterations, like its natural end, and
        // is raised once the loop has restored what it bound.
        let mut pull_error: Option<RuntimeError> = None;
        // One slot-only named parameter with nothing else to do per item
        // binds through `bind_slot_only_param` (#19625).
        let slot_only_bind = super::vm_for_loop_slot_bind::SlotOnlyBind::for_loop(
            spec,
            param_name.as_deref(),
            element_alias.is_active(),
            rw_writeback_base || topic_writeback_base || writes_back_topic,
            container_binding.as_deref(),
            topic_readonly,
            &quanthash_bind_params,
        );
        // So does a topic that is each element's own cell.
        let topic_bind = super::vm_for_loop_topic_bind::TopicElementBind::for_loop(
            spec,
            &element_alias,
            container_binding.as_deref(),
            !(topic_readonly || items_are_bare || source_value_buffer || items_are_values),
        );
        // A slot-bound multi-parameter batch binds through `set_loop_item`;
        // its arity error is raised as the body's, as the bind prefix's was.
        let mp_syms = super::vm_for_loop_slot_bind::multi_param_syms(spec, code);
        let mut bind_error: Option<RuntimeError> = None;
        // The body's native entry, looked up once rather than per iteration.
        let mut body_entry = super::vm_loop_body_entry::LoopBodyEntry::new(
            body_start,
            loop_end,
            self.in_task_root_frame(code),
        );
        // A wholesale assignment to the live source hands this loop the
        // elements it started with (#22125). So does one to a shaped source,
        // whose leaves are listed up front but aliased by index (#23222).
        let source_registration = live
            .or(element_alias.indexed_array())
            .and_then(super::vm_for_source_detach::ForSourceRegistration::register);
        // The source's variables are known by their position in the list the
        // program wrote. A Slip in it gives any number of items, so the index of
        // an item says which variable it is only when the counts agree
        // (`for |@l, $p { @r.push($_) }` stored `@l[1]` in `$p`).
        let source_count = match live {
            Some(_) => total_items,
            None => items.len(),
        };
        let has_source_vars =
            !spec.source_var_names.is_empty() && source_count == spec.source_var_names.len();
        #[cfg(feature = "jit")]
        let mut next_index = resume_index;
        'for_loop: loop {
            if let Some(reg) = &source_registration
                && let Some(detached) = reg.take_detached()
            {
                element_alias.retarget_array(&detached);
                if let ForItemIter::Live { array, .. } = &mut loop_items {
                    *array = detached;
                }
            }
            // Go back into the kernel after a bail. What it runs needs nothing
            // bound, and an error is raised after the loop's restores.
            #[cfg(feature = "jit")]
            if let Some(retry) = kernel_retry.as_mut().filter(|r| r.at == next_index) {
                let live = match &loop_items {
                    ForItemIter::Live { array, .. } => Some(array),
                    _ => None,
                };
                match self.retry_list_loop_kernel(
                    code,
                    spec,
                    (items, live),
                    retry,
                    (body_start, loop_end),
                    compiled_fns,
                ) {
                    Ok(ListKernelStep::At(done)) => {
                        loop_items.skip_ahead(next_index, done);
                        next_index = done;
                        continue 'for_loop;
                    }
                    Ok(ListKernelStep::Left) => {
                        completed_all = false;
                        break;
                    }
                    Ok(ListKernelStep::Declined) => kernel_retry = None,
                    Err(e) => {
                        pull_error = Some(e);
                        break;
                    }
                }
            }
            let bound = topic_bind
                .as_ref()
                .and_then(|bind| self.bind_topic_element(bind, &mut loop_items, &mut array_topic));
            let topic_bound = bound.is_some();
            let (idx, item) = match bound {
                Some(bound) => bound,
                None => match self.next_for_loop_item(&mut loop_items, arity, spec) {
                    Ok(Some(next)) => next,
                    Ok(None) => break,
                    Err(e) => {
                        pull_error = Some(e);
                        break;
                    }
                },
            };
            #[cfg(feature = "jit")]
            {
                next_index = idx + 1;
            }
            if has_source_vars {
                source_item = Some(item.clone());
            }
            let item = if topic_bound {
                rw_writeback = false;
                writes_back_loop_var = false;
                item
            } else if let Some(bind) = &slot_only_bind {
                rw_writeback = false;
                writes_back_loop_var = false;
                kept_bind(self.bind_slot_only_param(bind, item), &mut bind_error)
            } else if multi_slots {
                rw_writeback = false;
                writes_back_loop_var = false;
                self.topic_state.topic_source_var = None;
                crate::vm::vm_for_loop_slot_bind::set_quanthash_bind_params(
                    &mut self.topic_state,
                    &quanthash_bind_params,
                );
                bind_error = match batched {
                    true => self
                        .bind_loop_slots(&mp_syms, chunk_mode, batch_of(items, idx, arity))
                        .err(),
                    false => self
                        .set_loop_item(&mp_syms, topic_local, chunk_mode, item.clone())
                        .err(),
                };
                item
            } else {
                // Only an `@`/`%` copy parameter owns a fresh aggregate; `-> $t is
                // copy` copies the Scalar and keeps the same Array/Hash object
                // (`$t === $outer`, `$t.push` reaching the caller), as in rakudo.
                let copies_aggregate = param_name
                    .as_deref()
                    .is_none_or(|name| name.starts_with(['@', '%']));
                // An `@`/`%` one owns the container a routine's `is copy`
                // parameter would (`for (1..2, 3..4) -> @p is copy`).
                // A copy holds what a `Proxy` reads, and does not write through it.
                let item = match param_is_copy {
                    true => self.read_copy(item)?,
                    false => item,
                };
                let mut item = match param_name.as_deref() {
                    Some(name) if param_is_copy && copies_aggregate => {
                        self.param_container_copy(name, item.deref_container())?
                    }
                    None if param_is_copy => item.deref_container().detach_shared_container(),
                    // `Nil` assigned to the copy's Scalar leaves the default of
                    // a block parameter.
                    _ if param_is_copy => copied_loop_item(
                        item.deref_container(),
                        spec.param_type_constraint.as_deref(),
                    ),
                    _ => item,
                };
                if spec.multi_param_is_copy.contains(&true)
                    && let ValueView::Array(gc, kind) = item.view()
                {
                    let mut data = (**gc).clone();
                    let mut changed = false;
                    for (index, is_copy) in spec.multi_param_is_copy.iter().enumerate() {
                        if !*is_copy {
                            continue;
                        }
                        let Some(value) = data.as_slice().get(index).cloned() else {
                            continue;
                        };
                        // The copy leaves the caller's container.
                        let value = if value.is_container_ref() {
                            let value = value.deref_container();
                            let value = self.auto_fetch_proxy(&value)?.into_deref();
                            data.replace_elem_raw(index, value.clone());
                            changed = true;
                            value
                        } else if value.is_proxy_value() {
                            let value = self.auto_fetch_proxy(&value)?.into_deref();
                            data.replace_elem_raw(index, value.clone());
                            changed = true;
                            value
                        } else if value.is_nil() {
                            let constraint = spec
                                .multi_param_type_constraints
                                .get(index)
                                .and_then(Option::as_deref);
                            let default = copied_loop_item(value, constraint);
                            data.replace_elem_raw(index, default.clone());
                            changed = true;
                            default
                        } else {
                            value
                        };
                        if let ValueView::Array(
                            inner,
                            crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList,
                        ) = value.view()
                        {
                            data.replace_elem_raw(
                                index,
                                Value::array_with_kind(
                                    crate::gc::Gc::new((**inner).clone()),
                                    crate::value::ArrayKind::Array,
                                ),
                            );
                            changed = true;
                        }
                    }
                    if changed {
                        item = Value::array_with_kind(crate::gc::Gc::new(data), kind);
                    }
                }
                // A Proxy element FETCHes on iteration in value context (raku:
                // `for $proxy-list.list { }` yields the values). An rw loop
                // (`<->`) keeps the Proxy so writes go through STORE, and so does
                // the implicit topic: `$_` is an rw alias of the element
                // (`$_ = "x" for @proxies` calls each STORE).
                // (The element of an array holds it in a cell.)
                let item = if spec.is_rw || spec.param_raw || binds_implicit_topic {
                    item
                } else {
                    self.fetched_copy(item)?
                };
                // Enforce declared loop-parameter types at BIND time, not via the
                // bind-prefix `Stmt::Assign`'s plain, untyped `SetLocal` (which
                // would check nothing at all for a multi-param loop, and would
                // raise an "assignment" error with the wrong exception class for
                // a single-param one). Raku raises
                // `X::TypeCheck::Binding::Parameter` here, so build that directly
                // from the per-iteration `item` before it's ever bound.
                // (todo/tickets/for-loop-multi-param-types-unenforced.md)
                // A missing element (`for (%h<x>,)`) is a container the first
                // write creates.
                let mut item = if item.is_hash_entry_ref_value() {
                    item.into_container_ref()
                } else {
                    item
                };
                // An `@` parameter binds as a signature's `@` does: the
                // itemization of an element the loop yields belongs to the
                // source, not to the binding, and a Seq binds through
                // `PositionalBindFailover` (`.cache`), so `for @it` in the
                // body iterates its elements, not the Seq as one item.
                if param_name
                    .as_deref()
                    .is_some_and(|name| name.starts_with('@'))
                    && !spec.is_rw
                {
                    let deref = item.deref_container();
                    let bare = deref.descalarize();
                    if let ValueView::Seq(body) = bare.view() {
                        let body = std::sync::Arc::clone(&body);
                        body.mark_cache_requested();
                        item = Value::seq_list_view(&body);
                    }
                }
                // An item that a coercion converts is bound as the new value,
                // immutable, and the element keeps what it held (#25995).
                let mut coerced_item = false;
                if let Some(ref name) = param_name {
                    if let Some(tc) = spec.param_type_constraint.as_deref() {
                        coerced_item = (spec.is_rw || spec.param_raw)
                            && !param_is_copy
                            && self.coercion_converts(tc, &item);
                        let bound = self.bind_typed_loop_item(name, tc, item);
                        item = kept_bind(bound, &mut bind_error);
                    }
                } else if !spec.multi_param_type_constraints.is_empty()
                    && let Some(unboxed) =
                        self.loop_chunk_unboxed(&spec.multi_param_type_constraints, &item)
                {
                    item = unboxed;
                }
                if param_name.is_none() {
                    let fits = self.check_loop_chunk_types(spec, &item);
                    kept_bind(fits, &mut bind_error);
                }
                // ADR-0045 slice 5: an `is rw` / `<->` parameter binds the item the
                // iterator YIELDS. When the source can only ever yield bare values
                // -- a literal list (`for 1, 2`, `for <a b>`), a `Range`, `%h.keys`
                // -- there is no container to alias and raku fails the BIND, before
                // the body runs and independently of whether the body ever assigns
                // (rows 19/30). mutsu used to bind a value clone and silently drop
                // the write instead.
                //
                // Gated on the compiler's conservative `source_items_are_bare`, not
                // on "promotion did not happen": a producer this ADR has not routed
                // yet (`flat(@a)`, `@a[0,1]`) also fails to promote, but raku
                // aliases through it -- dying there would trade a lost write for a
                // spurious death. A sigilless `\v` parameter is excluded: raku
                // binds it and dies later, at the assignment ("Cannot modify an
                // immutable Int"), not here. An `is raw` one is the same.
                if spec.do_writeback
                    && (items_are_bare || source_map_values)
                    && !(spec.param_sigilless || spec.param_raw)
                    && let Some(ref name) = param_name
                    && !name.starts_with(['@', '%', '&'])
                {
                    let display = for_param_display_name(name);
                    bind_error.get_or_insert_with(|| {
                        crate::runtime::utils::parameter_rw_not_container(&display, &item)
                    });
                }
                // The multi-parameter form of the same rejection, decided per chunk
                // slot: a slot holding a container (`($a, $b)`, a producer's cell)
                // binds fine, a bare one fails the bind of the `is rw` / `<->`
                // parameter that would have to alias it. Gated on the source being
                // known to hold values, for the reason the compile-time rejection
                // above is (an unrouted producer also yields no cell, and raku
                // aliases through it).
                if !spec.multi_param_names.is_empty()
                    && (items_are_bare
                        || spec.source_has_bare_items
                        || source_value_buffer
                        || source_immutable_quant
                        || source_immutable_map
                        || container_binding.is_none())
                    && let ValueView::Array(chunk, ..) = item.view()
                    // A chunk too short fails the call before any parameter binds.
                    && chunk.items().len() >= spec.arity as usize
                {
                    for (i, declared) in spec.multi_param_declared_rw.iter().enumerate() {
                        let name = &spec.multi_param_names[i];
                        if !*declared || name.starts_with(['@', '%', '&']) {
                            continue;
                        }
                        let Some(slot) = chunk.items().get(i) else {
                            continue;
                        };
                        if !super::vm_for_loop_slot_bind::is_bare_item(slot) {
                            continue;
                        }
                        let display = for_param_display_name(name);
                        bind_error.get_or_insert_with(|| {
                            crate::runtime::utils::parameter_rw_not_container(&display, slot)
                        });
                        break;
                    }
                }
                // ADR-0045 slices 1-3: promote this element to its own container
                // and bind THAT, so the binding is a real alias for the lifetime of
                // the binding.
                //
                // A `Proxy` element is left alone (ADR-0045 §5 Q6): it mediates its
                // own STORE, and a cell bound *around* one would take a plain write
                // instead of calling it (`t/proxy-list-transparency.t`).
                let promoted =
                    if element_alias.is_active() && !item.is_proxy_value() && !coerced_item {
                        self.for_element_alias(code, &element_alias, idx)
                    } else {
                        None
                    };
                // ADR-0036 slice 3 / ADR-0045 slice 4: the item may ALREADY be an
                // element container, because a container-aware producer handed it
                // out (`for @a.reverse`, `for @a.sort`, `for @a.values`, and the
                // `.kv` chunk's value slot). That is the whole point of routing at
                // the producer: the item carries its own identity, so the loop needs
                // no index reconstruction — and there is nothing to write back,
                // whatever order the producer chose. This is what makes
                // `container_reversed` correct-by-construction for `.reverse`
                // instead of a mirror-image index to compute, and what gives `.sort`
                // an alias at all when it has no index to reconstruct.
                let item_carries_cell = binding_carries_element_cell(&item);
                // Both writebacks are retired for exactly the iterations whose
                // element was promoted (here or at the producer). An iteration that
                // fell back to a plain value bind — a `Proxy` element, or a body
                // that removed the index/key out from under the loop — keeps the
                // writeback that bind depends on. Retiring per LOOP instead of per
                // ITERATION silently drops such an iteration's write.
                // A mutable QuantHash `.values` cell is a *weight* carrier, not an
                // ordinary element cell: its store has zero-removal semantics and
                // the dedicated QuantHash writeback still owns the operation.
                // Keep that writeback active while generic consumers can retain
                // the cell as an lvalue.
                // Tag probes here and above, not `view()`: viewing a lazy
                // Match item (`for @$0` in an action) would build the
                // attribute map it defers.
                // The batch of a `.kv` loop holds the weight in a cell of its own.
                let item_is_quanthash_weight = source_mutable_quant && spec.kv_mode
                    || item.is_container_ref()
                        && match item.view() {
                            ValueView::ContainerRef(cell) => {
                                crate::value::quanthash_weight_ref(&cell).is_some()
                            }
                            _ => false,
                        };
                let aliased =
                    promoted.is_some() || (item_carries_cell && !item_is_quanthash_weight);
                // An element bound to a bare value (`@a[0] := 5`, a `*@x` filled
                // from literals) has a read-only cell, which is no container to
                // the program: the item is the value itself.
                let immutable_element = crate::value::readonly_cells_possible()
                    && promoted.as_ref().unwrap_or(&item).is_immutable_element();
                let bare_buffer_item = immutable_element
                    || ((source_value_buffer
                        || items_are_values
                        || source_map_values
                        || spec.source_has_bare_items
                        || self.loop_source_var_is_value(spec, idx))
                        && !aliased
                        && !item.is_proxy_value()
                        // An itemized list stands for the `Scalar` around it.
                        && !((spec.param_sigilless || spec.param_raw)
                            && is_itemized_aggregate(&item)));
                // An item of a list no variable holds is a container only when
                // it is one itself: the Lists of `@a.rotor(2)` hold containers
                // and are values.
                let bare_item = (container_binding.is_none()
                    || source_hands_pairs
                        && matches!(item.view(), ValueView::Pair(..) | ValueView::ValuePair(..)))
                    && promoted.is_none()
                    && super::vm_for_loop_slot_bind::is_bare_item(&item);
                // The per-item sibling of the compile-time `source_items_are_bare`
                // rejection above: an `is rw` parameter cannot bind an item that
                // has no container behind it, and raku fails the bind rather than
                // the later assignment (`for $l.list -> $x is rw { }`, #10349).
                if spec.do_writeback
                    && (bare_buffer_item || bare_item)
                    && !coerced_item
                    && !(spec.param_sigilless || spec.param_raw)
                    && let Some(ref name) = param_name
                    && !name.starts_with(['@', '%', '&'])
                {
                    let display = for_param_display_name(name);
                    bind_error.get_or_insert_with(|| {
                        crate::runtime::utils::parameter_rw_not_container(
                            &display,
                            &item.clone().without_readonly_cell(),
                        )
                    });
                }
                // A cell handed out by a container-aware producer (`.values`,
                // `.reverse`, `.sort`) carries its container's element constraint
                // but not the container's NAME -- `vm_element_producers.rs` sees a
                // receiver value, not a variable. The loop resolved that name for
                // its own routing, so tell the cell, and an element type-check
                // failure blames `@a` the way a direct store does instead of the
                // bare `@` the promotion primitive seeds.
                if item_carries_cell
                    && let Some(ref source) = container_binding
                    && let ValueView::ContainerRef(cell) = item.view()
                {
                    crate::value::retag_element_owner(&cell, source);
                }
                rw_writeback = rw_writeback_base && !aliased && !coerced_item;
                writes_back_loop_var = topic_writeback_base && !aliased && !coerced_item;
                let item = promoted.unwrap_or(item);
                let item = if immutable_element {
                    item.without_readonly_cell()
                } else {
                    item
                };
                // `topic_source_var` drives the whole-topic writeback for a scalar
                // source (`for $x { $_[1] = ... }` writes the mutated `$_` back to
                // `$x`). For a `.values` loop over a mutable QuantHash the topic is a
                // *weight*, not the container — wholesale-overwriting `$b` with the
                // weight would clobber the MixHash/BagHash. The per-element
                // `write_back_quanthash_value_item` handles that source, so suppress
                // the whole-topic writeback here.
                //
                // A bare (scalar) source names the topic's container only while it
                // holds this item: when it holds a list the loop flattens, a `$_`
                // captured as an argument there (`f($p, $_) = v`) must stay the
                // element, not box the list (TOML::Thumb, #19609).
                self.topic_state.topic_source_var =
                    if writes_back_topic && !(spec.values_mode && source_mutable_quant) {
                        container_binding
                            .clone()
                            .filter(|src| self.scalar_loop_source_holds_item(code, src, &item))
                    } else {
                        None
                    };
                // Only set $_ when no named parameter is given (for @list { ... })
                // When -> $k is used, $_ should remain from the enclosing scope
                if param_name.is_none() {
                    let array = match &loop_items {
                        ForItemIter::Live { array, .. } => Some(array),
                        _ => element_alias.indexed_array(),
                    };
                    array_topic.bind(self, array.map(|a| (a, idx)), &item);
                    self.set_loop_topic(topic_local, chunk_mode, item.clone());
                }
                // A plain `$`-sigiled loop parameter is an item binding: the bound
                // element behaves as ONE value in list context (a row Array fed to
                // a sprintf slurpy stays one argument; `.raku` shows `$[...]`),
                // matching Raku's `-> $v` signature binding. Sigilless (`\v`) and
                // `<->` rw params bind raw; `@`/`%`/`&` params bind the container
                // itself; the implicit topic (param_name None) also stays raw.
                // Itemizing keeps the SAME backing Gc (only the kind flips), so
                // `loop_var_unchanged`'s ptr_eq still sees in-place mutations and
                // the source-element writeback stays a no-op for read-only loops.
                let item = match param_name.as_deref() {
                    Some(name)
                        if !name.starts_with(['@', '%', '&', '\\'])
                            && !spec.do_writeback
                            && !spec.param_sigilless
                            && !spec.param_raw =>
                    {
                        Self::itemize_loop_param(name, item)
                    }
                    // An `@`/`%`-sigil parameter binds a Positional/Associative, so
                    // when the element it binds is a shared `ContainerRef` cell —
                    // the rw-alias cell `.grep` leaves in its source array, or a
                    // `:=`-bound element — it must bind the container INSIDE the
                    // cell, not the cell itself. Otherwise `@row.push(8)` pushes
                    // onto a cell rather than the row (`t/for-loop-cell-elements.t`).
                    // A shared `Gc` is what makes the mutation propagate, and the
                    // deref keeps it: the cell holds the very same `Gc`.
                    //
                    // This used to be masked by the plain named parameter's
                    // writeback, which ADR-0045 slice 3 deletes — the writeback
                    // re-stored the mutated binding over the element, hiding the
                    // fact that the binding was never the container to begin with.
                    // The bind additionally drops the ELEMENT's own itemization —
                    // a stored `@`/`%` element reads back as `$[…]`/`${…}`, and a
                    // container-sigil parameter binds the aggregate itself.
                    // Without it `for @hash_list -> %v { for %v { $_.key } }`
                    // treats the whole hash as one item and dies on `.key`
                    // (#9006). Identity-preserving, so the deref's whole point —
                    // mutation through the binding reaching the source — survives
                    // it.
                    Some(name) if name.starts_with(['@', '%']) => {
                        let bound = item.deref_container().deitemize_for_sigil_bind();
                        let fits = self.check_loop_sigil_param(name, &bound);
                        kept_bind(fits, &mut bind_error);
                        bound
                    }
                    _ => item,
                };
                if let Some(ref name) = param_name
                    && !spec.param_slot_only
                {
                    // Interned once per loop, not a `String` key per iteration:
                    // `Env::insert` only interns its key (#19201).
                    let sym = param_sym.unwrap_or_else(|| Symbol::intern(name));
                    self.env_mut().insert_sym_noting(sym, item.clone());
                    // Create non-twigil alias for placeholder params: $^a → $a
                    if let Some(bare) = name.strip_prefix("&^") {
                        self.env_mut().insert(format!("&{}", bare), item.clone());
                    } else if let Some(bare) = name.strip_prefix('^') {
                        self.env_mut().insert(bare.to_string(), item.clone());
                    }
                }
                if let Some(slot) = spec.param_local {
                    self.locals[slot as usize] = item.clone();
                }
                // Mark implicit $_ readonly when source is immutable. An
                // IMMUTABLE QuantHash source (`topic_deep_readonly`) additionally
                // blocks method-based mutation (`.value = ...`) — carried as
                // `ReadonlyKind::ImmutableDeep` rather than a second, independent
                // marker, so the two facts can never drift out of sync (see
                // `restore_topic_readonly`, which now restores this mark in full).
                // A `Proxy` item is a container of its own (it mediates its STORE), so
                // it is never a bare value whatever the source's static shape says
                // (`for %tied.keys` over a tie whose `keys` yields Proxies).
                let topic_is_proxy_item = item.is_proxy_value();
                if (topic_readonly || (binds_implicit_topic && (bare_buffer_item || bare_item)))
                    && !topic_is_proxy_item
                {
                    // The topic aliases an immutable item directly, with no
                    // container of its own: rakudo throws X::AdHoc "Cannot assign
                    // to an immutable value" (not the readonly-*variable* wording
                    // a named `-> $v` alias gets).
                    let kind = if topic_deep_readonly {
                        crate::ast::ReadonlyKind::ImmutableDeep
                    } else if readonly_scalar_source {
                        crate::ast::ReadonlyKind::Alias
                    } else {
                        crate::ast::ReadonlyKind::Immutable
                    };
                    self.lexicals.mark_readonly_with("_", kind);
                } else if binds_implicit_topic {
                    // See `saved_topic_readonly`: this loop's topic is writable, so
                    // an enclosing construct's mark must not carry into the body.
                    self.lexicals.unmark_readonly("_");
                }
                // Mark named params readonly when not in rw mode.
                // Skip @-sigil and %-sigil params: they bind to a mutable
                // Array/Hash container, so assignments like `@a = values` must
                // be allowed (matching Raku semantics).
                // So is an `is rw` / sigilless one bound to a bare slot value of a
                // List or VM-array object: there is no container behind it to
                // write. An `is copy` one owns a fresh container of its own. A
                // sigilless `\v` names the bare value itself, so assigning to it is
                // the value-level `X::Assignment::RO` rather than a readonly
                // variable.
                let binds_any = spec.param_sigilless || spec.param_raw;
                let bare_sigilless_source = binds_any
                    && ((items_are_bare && !is_itemized_aggregate(&item))
                        || (spec.do_writeback && bare_item));
                // This iteration's binding shadows any same-named readonly
                // binding outside the loop, including an `is copy` loop param.
                if let Some(ref name) = param_name {
                    self.lexicals.unmark_readonly(name);
                }
                if (!spec.is_rw
                    || coerced_item
                    || ((bare_buffer_item || bare_sigilless_source) && !param_is_copy))
                    && !spec.param_slot_only
                    && let Some(ref name) = param_name
                    && !name.starts_with('@')
                    && !name.starts_with('%')
                {
                    let sym = param_sym.unwrap_or_else(|| Symbol::intern(name));
                    if coerced_item || (bare_buffer_item || bare_sigilless_source) && binds_any {
                        // `-> \v` names the value; `-> $v is raw` is a variable
                        // without a container.
                        let kind = if !spec.param_sigilless {
                            crate::ast::ReadonlyKind::Immutable
                        } else {
                            crate::ast::ReadonlyKind::ImmutableValue
                        };
                        self.lexicals.mark_readonly_sym_with(sym, kind);
                    } else {
                        self.lexicals.mark_readonly_sym(sym);
                    }
                }
                // `%`-sigil for-loop bindings preserve a QuantHash value (and keep
                // its type across a `%a = ...pairs` reset) instead of coercing it to
                // a plain Hash — Raku binds params, it does not assign-coerce them.
                if self.topic_state.quanthash_bind_params != quanthash_bind_params {
                    self.topic_state
                        .quanthash_bind_params
                        .clone_from(&quanthash_bind_params);
                }
                // Re-sever before THIS iteration binds (see the loop-entry call).
                // A closure created in the body captures the parameter's local by
                // boxing that slot into a shared cell, so iteration 1's closure
                // leaves a cell behind that iteration 2's bind would write through
                // — and every closure would then observe the last iteration's
                // value. Severing per iteration is what makes each iteration's
                // binding actually fresh.
                if !severable_multi_params.is_empty() {
                    self.sever_multi_param_cells(spec, &severable_multi_params);
                }
                // Temporarily clear readonly flags for multi-param names
                // so the bind stmts (Stmt::Assign) at the start of the body can
                // re-bind variables that may be readonly from an outer scope.
                self.open_multi_params(spec);
                item
            };
            'body_redo: loop {
                let run_start = nested_entry.take().unwrap_or(body_start);
                // An immutable Mix/Set/Bag yields immutable weights, and the
                // multi-parameter bind is a RAW bind now (ADR-0045 row 16), so
                // the parameter may be a `ContainerRef` promoted out of the
                // chunk rather than a plain value in `env`. Snapshot what the
                // chunk holds before the body runs; comparing against it after
                // is the only way left to see that the body assigned through
                // such an alias.
                // A VM-array object's bare slot values are just as immutable
                // (`for @tuple.kv -> \k, \v { v = 42 }`); a chunk carrying a
                // container is left alone, since that slot is writable.
                // A source the compiler only knows is PARTLY bare
                // (`source_items_are_bare`, e.g. `for $%h, Any -> \h, \T`)
                // qualifies only when every slot is a plain scalar value, the
                // one shape whose unchanged binding compares equal to its slot.
                let buffer_chunk_bare = !multi_slots
                    && !spec.multi_param_names.is_empty()
                    && matches!(item.view(), ValueView::Array(chunk, ..)
                    if !chunk.items().iter().any(binding_carries_element_cell)
                        && (source_value_buffer
                            || (items_are_bare
                                && chunk.items().iter().all(|v| {
                                    matches!(
                                        v.view(),
                                        ValueView::Int(_)
                                            | ValueView::Num(_)
                                            | ValueView::Str(_)
                                            | ValueView::Bool(_)
                                    )
                                }))));
                let quant_chunk_before: Option<Vec<Value>> = ((source_immutable_quant
                    || buffer_chunk_bare)
                    && !multi_slots
                    && !spec.multi_param_names.is_empty())
                .then(|| match item.view() {
                    ValueView::Array(chunk, ..) => chunk
                        .items()
                        .iter()
                        .map(Value::deref_container)
                        .collect::<Vec<_>>(),
                    _ => Vec::new(),
                });
                if let Some(slot) = spec.block_callable_local {
                    self.push_block(self.locals[slot as usize].clone());
                }
                let mut body_result = match bind_error.take() {
                    Some(e) => Err(e),
                    None => self.run_for_body(code, &mut body_entry, run_start, compiled_fns),
                };
                if spec.block_callable_local.is_some() {
                    self.pop_block();
                }
                // A slot-closed topic mirrored into the env (above): a callee's
                // write through a sigilless parameter lands in the slot, and the
                // by-name writebacks below read the env's `_`.
                if spec.topic_slot_alias
                    && !topic_bound
                    && matches!(chunk_mode, LoopItemSink::Topic)
                    && let Some(slot) = topic_local
                {
                    let now = self.locals[slot].clone();
                    self.env_mut().insert_sym(crate::symbol::wk::topic(), now);
                }
                // An immutable Mix/Set/Bag source yields immutable weights: if the
                // body modified a sigilless/rw alias, Raku throws X::Assignment::RO.
                // Detect it here (writeback is already suppressed above) and convert
                // a successful body into the same error, so the shared Err arm runs
                // its readonly/topic cleanup before propagating.
                if body_result.is_ok()
                    && (source_immutable_quant || buffer_chunk_bare)
                    && !multi_slots
                    && let Some(err) = self.immutable_quant_param_mutation(
                        param_name.as_deref(),
                        &spec.multi_param_names,
                        &item,
                        quant_chunk_before.as_deref(),
                    )
                {
                    body_result = Err(err);
                }
                // `$_ = X for $b.values` / `for $b.values -> $v { $v = X }` where
                // `$b` is a mutable QuantHash: write the aliased weight back here,
                // before the match, so a coercion failure (X::Str::Numeric on a
                // non-numeric string) flows through the shared Err-arm cleanup. The
                // Ok arm's `write_back_for_topic_item` skips scalar quant sources.
                if body_result.is_ok()
                    && writes_back_loop_var
                    && spec.values_mode
                    && source_mutable_quant
                    && let Some(ref source) = container_binding
                    && let Err(err) = self.write_back_quanthash_value_item(
                        source,
                        param_name.as_deref(),
                        idx,
                        &hash_keys_for_writeback,
                    )
                {
                    body_result = Err(err);
                }
                // The rw-param sibling of the above: `for $b.kv -> \k, \v { v = X }`
                // and `for $b.values -> $v is rw { $v = X }` over a mutable QuantHash.
                // Handled pre-match (coercion may raise X::Str::Numeric) so the
                // Ok-arm `write_back_for_rw_param` (which no-ops on scalar quant
                // sources) need not change.
                if body_result.is_ok()
                    && rw_writeback
                    && source_mutable_quant
                    && (spec.kv_mode || spec.values_mode)
                    && let Some(ref source) = container_binding
                    && let Err(err) = self.write_back_quanthash_rw(
                        source,
                        &spec.rw_param_names,
                        param_name.as_deref(),
                        idx,
                        spec.kv_mode.then_some(&item),
                        &hash_keys_for_writeback,
                    )
                {
                    body_result = Err(err);
                }
                // Sync state variables modified in this iteration so that
                // StateVarInit in the next iteration sees the updated values.
                // State mutations persist on every exit path (`next`/`redo`/
                // `last`/exception), not just normal completion.
                if !code.state_locals.is_empty() {
                    self.sync_state_locals_in_range(code, body_start, loop_end);
                }
                'iter_outcome: loop {
                    match body_result {
                        Ok(()) => {
                            if writes_back_loop_var {
                                self.write_back_for_topic_item(
                                    code,
                                    &container_binding,
                                    container_source_slot,
                                    param_name.as_deref(),
                                    idx,
                                    container_reversed,
                                    total_items,
                                    spec.values_mode,
                                    &hash_keys_for_writeback,
                                );
                            }
                            if rw_writeback {
                                self.write_back_for_rw_param(
                                    code,
                                    &container_binding,
                                    param_name.as_deref(),
                                    &spec.rw_param_names,
                                    idx,
                                    arity,
                                    spec.kv_mode,
                                    &hash_keys_for_writeback,
                                );
                            }
                            self.write_back_to_source_vars(
                                code,
                                spec,
                                param_name.as_deref(),
                                idx,
                                arity,
                                source_item.as_ref(),
                            );
                            if let Some(ref mut coll) = collected
                                && self.stack.len() > stack_base
                            {
                                let val = self.stack.pop().unwrap();
                                let deferred_ref = self.take_container_ref_for(code);
                                let coll_start_len = coll.len();
                                crate::vm::vm_control_ops::collect_loop_value(coll, val);
                                // The topic is another item on the next pass:
                                // what the body left is that item already.
                                if let Some((name, slot)) = deferred_ref
                                    && name != "_"
                                    && coll.len() == coll_start_len + 1
                                    && let Some(container) =
                                        self.collect_container_ref(code, &name, slot)
                                {
                                    coll[coll_start_len] = container;
                                }
                            }
                            // Drain anything else this iteration left behind
                            // (usually nothing: skip the out-of-line truncate).
                            if self.stack.len() > stack_base {
                                self.stack.truncate(stack_base);
                            }
                            // A take in a called routine parked a suspension: the end
                            // of this iteration is where it is sound (#20844).
                            if let Some(signal) = self.for_iteration_take_suspend() {
                                body_result = Err(signal);
                                continue 'iter_outcome;
                            }
                            break 'body_redo;
                        }
                        Err(e) if e.is_succeed() => {
                            // A matched `when` abandons the body mid-range, so drop
                            // whatever it had already pushed (ADR-0052 Slice 1); the
                            // clause's value travels in the signal, and it IS this
                            // iteration's value — `do for 1..3 { when 2 { "hit" };
                            // "plain" }` is ("plain", "hit", "plain") in raku.
                            self.stack.truncate(stack_base);
                            if let Some(ref mut coll) = collected
                                && let Some(v) = e.return_value.clone()
                            {
                                crate::vm::vm_control_ops::collect_loop_value(coll, v);
                            }
                            if writes_back_loop_var {
                                self.write_back_for_topic_item(
                                    code,
                                    &container_binding,
                                    container_source_slot,
                                    param_name.as_deref(),
                                    idx,
                                    container_reversed,
                                    total_items,
                                    spec.values_mode,
                                    &hash_keys_for_writeback,
                                );
                            }
                            if rw_writeback {
                                self.write_back_for_rw_param(
                                    code,
                                    &container_binding,
                                    param_name.as_deref(),
                                    &spec.rw_param_names,
                                    idx,
                                    arity,
                                    spec.kv_mode,
                                    &hash_keys_for_writeback,
                                );
                            }
                            self.write_back_to_source_vars(
                                code,
                                spec,
                                param_name.as_deref(),
                                idx,
                                arity,
                                source_item.as_ref(),
                            );
                            break 'body_redo;
                        }
                        Err(e)
                            if e.is_redo()
                                && crate::vm::vm_helpers_lazy::label_matches(
                                    &e.label,
                                    &spec.label,
                                ) =>
                        {
                            // The iteration restarts from the top; anything the
                            // abandoned pass pushed is not part of the retry.
                            self.stack.truncate(stack_base);
                            self.open_multi_params(spec);
                            if batched {
                                self.bind_loop_slots(
                                    &mp_syms,
                                    chunk_mode,
                                    batch_of(items, idx, arity),
                                )?;
                            } else if param_name.is_none() {
                                self.set_loop_item(
                                    &mp_syms,
                                    topic_local,
                                    chunk_mode,
                                    item.clone(),
                                )?;
                            }
                            if let Some(ref name) = param_name
                                && !spec.param_slot_only
                            {
                                self.env_mut().insert(name.clone(), item.clone());
                            }
                            if let Some(slot) = spec.param_local {
                                self.locals[slot as usize] = item.clone();
                            }
                            continue 'body_redo;
                        }
                        Err(e)
                            if e.is_leave
                                && e.leave_callable_id().is_none()
                                && e.leave_routine().is_none()
                                && crate::vm::vm_helpers_lazy::label_matches(
                                    &e.label,
                                    &spec.label,
                                ) =>
                        {
                            // `leave` ends the loop; its value comes from the signal
                            // (pushed below), not from the abandoned body's stack.
                            self.stack.truncate(stack_base);
                            if writes_back_loop_var {
                                self.write_back_for_topic_item(
                                    code,
                                    &container_binding,
                                    container_source_slot,
                                    param_name.as_deref(),
                                    idx,
                                    container_reversed,
                                    total_items,
                                    spec.values_mode,
                                    &hash_keys_for_writeback,
                                );
                            }
                            if rw_writeback {
                                self.write_back_for_rw_param(
                                    code,
                                    &container_binding,
                                    param_name.as_deref(),
                                    &spec.rw_param_names,
                                    idx,
                                    arity,
                                    spec.kv_mode,
                                    &hash_keys_for_writeback,
                                );
                            }
                            self.write_back_to_source_vars(
                                code,
                                spec,
                                param_name.as_deref(),
                                idx,
                                arity,
                                source_item.as_ref(),
                            );
                            if let Some(v) = e.return_value {
                                if let Some(ref mut coll) = collected {
                                    crate::vm::vm_control_ops::collect_loop_value(coll, v);
                                } else {
                                    self.set_loop_topic(topic_local, chunk_mode, v.clone());
                                    // Push return value on stack so enclosing compiled
                                    // closures can see it as the block result.
                                    self.stack.push(v);
                                }
                            }
                            completed_all = false;
                            break 'for_loop;
                        }
                        Err(e)
                            if e.is_last()
                                && crate::vm::vm_helpers_lazy::label_matches(
                                    &e.label,
                                    &spec.label,
                                ) =>
                        {
                            self.stack.truncate(stack_base);
                            crate::vm::vm_control_ops::collect_loop_control_value(
                                &mut collected,
                                e.return_value,
                            );
                            if writes_back_loop_var {
                                self.write_back_for_topic_item(
                                    code,
                                    &container_binding,
                                    container_source_slot,
                                    param_name.as_deref(),
                                    idx,
                                    container_reversed,
                                    total_items,
                                    spec.values_mode,
                                    &hash_keys_for_writeback,
                                );
                            }
                            if rw_writeback {
                                self.write_back_for_rw_param(
                                    code,
                                    &container_binding,
                                    param_name.as_deref(),
                                    &spec.rw_param_names,
                                    idx,
                                    arity,
                                    spec.kv_mode,
                                    &hash_keys_for_writeback,
                                );
                            }
                            self.write_back_to_source_vars(
                                code,
                                spec,
                                param_name.as_deref(),
                                idx,
                                arity,
                                source_item.as_ref(),
                            );
                            completed_all = false;
                            break 'for_loop;
                        }
                        Err(e)
                            if e.is_next()
                                && crate::vm::vm_helpers_lazy::label_matches(
                                    &e.label,
                                    &spec.label,
                                ) =>
                        {
                            self.stack.truncate(stack_base);
                            crate::vm::vm_control_ops::collect_loop_control_value(
                                &mut collected,
                                e.return_value,
                            );
                            if writes_back_loop_var {
                                self.write_back_for_topic_item(
                                    code,
                                    &container_binding,
                                    container_source_slot,
                                    param_name.as_deref(),
                                    idx,
                                    container_reversed,
                                    total_items,
                                    spec.values_mode,
                                    &hash_keys_for_writeback,
                                );
                            }
                            if rw_writeback {
                                self.write_back_for_rw_param(
                                    code,
                                    &container_binding,
                                    param_name.as_deref(),
                                    &spec.rw_param_names,
                                    idx,
                                    arity,
                                    spec.kv_mode,
                                    &hash_keys_for_writeback,
                                );
                            }
                            self.write_back_to_source_vars(
                                code,
                                spec,
                                param_name.as_deref(),
                                idx,
                                arity,
                                source_item.as_ref(),
                            );
                            break 'body_redo;
                        }
                        Err(e)
                            if e.message
                                == crate::runtime::Interpreter::LAZY_GATHER_TAKE_LIMIT_SIGNAL
                                || Self::is_await_park(&e) =>
                        {
                            // A parked `await` (ADR-19820) re-runs its own op on
                            // resume, with this body's operand stack handed back;
                            // a `take` continues right after itself.
                            let parked_await = Self::is_await_park(&e);
                            let body_stack = self.suspended_body_stack(&e, code, stack_base);
                            // Save for-loop state for gather coroutine resumption.
                            // A state already in the slot belongs to a loop nested
                            // inside this body: chain it (and re-enter the CURRENT
                            // iteration so that loop can continue) instead of
                            // overwriting it. A take-suspend site directly in this
                            // body likewise re-enters the CURRENT iteration, right
                            // after the take.
                            let mut e = e;
                            let code_id = code.ops.as_ptr() as usize;
                            let nested = if self
                                .async_state
                                .gather_for_loop_resume
                                .as_ref()
                                .is_some_and(|st| {
                                    st.is_lexically_nested_in(code_id, body_start, loop_end)
                                }) {
                                self.async_state.gather_for_loop_resume.take()
                            } else {
                                None
                            };
                            let take_site = e.take_suspend_site().filter(|(cid, t)| {
                                *cid == code_id && *t >= body_start && *t < loop_end
                            });
                            if take_site.is_some() {
                                e.set_take_suspend_site(None);
                            }
                            let resume_body_ip =
                                take_site.map(|(_, t)| if parked_await { t } else { t + 1 });
                            // Keep promoted items in the continuation snapshot.  A
                            // resumed gather may have let its consumer mutate an
                            // earlier element before the producer re-enters; the
                            // source-entry guard must compare the same cell, not
                            // the old by-value snapshot that preceded promotion.
                            if let Some(reg) = &source_registration
                                && let Some(detached) = reg.take_detached()
                                && let ForItemIter::Live { array, .. } = &mut loop_items
                            {
                                // Assigned by this very iteration (#23222).
                                *array = detached;
                            }
                            let mut lazy_rest = None;
                            let mut resume_items = match (live, &mut loop_items) {
                                (Some(live_array), current) => {
                                    // A detached source (#22125) is what the
                                    // loop reads now.
                                    let array = match current {
                                        ForItemIter::Live { array, .. } => &*array,
                                        _ => live_array,
                                    };
                                    // The rest of a lazy tail is still to be
                                    // pulled: the loop goes on in the Array.
                                    let lazy = has_lazy_tail(array);
                                    lazy_rest = lazy.then(|| array.clone());
                                    match array.view() {
                                        ValueView::Array(current, _) if lazy => {
                                            current.iter().take(idx + 1).cloned().collect()
                                        }
                                        ValueView::Array(current, _) => current.to_vec(),
                                        _ => Vec::new(),
                                    }
                                }
                                // A streamed `.map`/`.grep` has to be pulled
                                // whole for the list continuation to hold it.
                                (None, ForItemIter::Pulled { stream, .. }) => {
                                    match self.for_map_grep_stream_drain(stream) {
                                        Ok(all) => all,
                                        Err(pull_err) => {
                                            e = pull_err;
                                            Vec::new()
                                        }
                                    }
                                }
                                (None, _) => items.to_vec(),
                            };
                            // A batch was read out of `items`, which the list
                            // continuation holds unchanged.
                            if !batched && let Some(slot) = resume_items.get_mut(idx) {
                                *slot = item;
                            }
                            self.async_state.gather_for_loop_resume =
                                Some(crate::value::ForLoopResumeState::List {
                                    items: resume_items,
                                    live: lazy_rest,
                                    next_index: if nested.is_some() || resume_body_ip.is_some() {
                                        idx
                                    } else {
                                        idx + 1
                                    },
                                    container_binding: container_binding
                                        .clone()
                                        .map(|name| (name, container_source_slot)),
                                    code_id,
                                    loop_ip: body_start - 1,
                                    resume_body_ip,
                                    body_stack,
                                    collected: collected.take().unwrap_or_default(),
                                    inner: nested.map(Box::new),
                                });
                            if let Some(saved) = saved_topic_readonly {
                                self.lexicals.restore_topic_readonly(saved);
                            }
                            if let Some(ref name) = param_name {
                                self.lexicals.restore_readonly(name, saved_param_readonly);
                            }
                            self.topic_state.restore_topic_source(saved_topic_source);
                            self.topic_state.quanthash_bind_params = saved_quanthash_bind;
                            self.restore_loop_topic(
                                spec,
                                saved_topic,
                                saved_topic_local,
                                chunk_mode,
                            );
                            self.suspend_loop_local_scope(code, body_start - 1);
                            return Err(e);
                        }
                        Err(e) => {
                            // Restore the topic marking before propagating error
                            if let Some(saved) = saved_topic_readonly {
                                self.lexicals.restore_topic_readonly(saved);
                            }
                            if let Some(ref name) = param_name {
                                self.lexicals.restore_readonly(name, saved_param_readonly);
                            }
                            // Restore the loop param's prior binding on abnormal exit
                            // (`return`, an exception, an outer loop's `last`/`next`):
                            // the normal path defers this to `RestoreForParam`, which
                            // never runs when the frame unwinds past it. Leaving the
                            // final iteration value bound leaked it out of the routine
                            // via merge_method_env when the CALLER had a same-named
                            // binding (`for @!ranges -> $r { ... and return True }`
                            // inside a method clobbered the caller's `-> $r` param —
                            // Text::CSV RangeSet.in vs method CSV's gather loop).
                            if let Some(entry) = saved_param {
                                self.restore_saved_for_param(entry);
                            }
                            self.restore_loop_topic(
                                spec,
                                saved_topic,
                                saved_topic_local,
                                chunk_mode,
                            );
                            self.pop_loop_local_scope(code);
                            return Err(e);
                        }
                    }
                }
            }
            self.release_loop_body_slots(release.as_deref());
            if self.control.is_halted() {
                break;
            }
        }
        // Restore the topic marking after loop completion
        if let Some(saved) = saved_topic_readonly {
            self.lexicals.restore_topic_readonly(saved);
        }
        // Restore the shadowed binding's readonly state after loop completion.
        if let Some(ref name) = param_name {
            self.lexicals.restore_readonly(name, saved_param_readonly);
        }
        // Restore saved multi-param values and readonly state
        for (name, saved_val, was_readonly, sigilless_ro, saved_local) in saved_multi_params {
            let had_outer_binding = saved_val.is_some();
            match saved_val {
                Some(v) => {
                    self.env_mut().insert(name.clone(), v);
                }
                None => {
                    self.env_mut().remove(&name);
                }
            }
            // env<->locals coherence (§1.5): a multi-param loop variable
            // (scalar or sigilless `\value`) shares its bare name — and
            // therefore its local slot — with an enclosing binding of the
            // same name whenever one exists (`build_for_bind_stmts` binds via
            // plain `Stmt::Assign`, which reuses the existing slot rather than
            // declaring a fresh one). Restoring only the `env` entry leaves
            // that local slot clobbered with the last iteration's value, so a
            // later read of the outer name (with the reverse env->locals pull
            // disabled) sees stale data — write the pre-loop LOCAL value
            // (captured directly, not derived from the possibly-absent `env`
            // snapshot) straight back into the slot.
            // `@`/`%`/`&`-sigil params are excluded: unlike a plain scalar
            // lexical (a bare value in its slot, replaced wholesale on every
            // `SetLocal`), an Array/Hash/Sub variable is a container whose
            // CONTENTS get mutated in place through the same identity —
            // reusing the shadowed outer slot means the loop body's per-
            // iteration bind mutates the very container this snapshot
            // aliases, so `saved_local`'s cloned `Value` (same Arc, already
            // mutated) would not actually restore the outer contents. Fixing
            // that needs a deep-copy/rebind strategy, tracked separately —
            // see `todo/tickets/for-multi-param-shadow-clobbers-outer-lexical.md`.
            if !name.starts_with(['@', '%', '&'])
                && let Some((slot, v)) = saved_local
            {
                self.locals[slot] = v;
            } else if !name.starts_with(['@', '%', '&'])
                && !had_outer_binding
                && let Some(slot) = self.find_local_slot(code, &name)
            {
                // The name had no binding before the loop, so its slot is the
                // loop's own. Left holding the last iteration's value, a later
                // env sync (a class body's, at its end) re-published it as a
                // variable of the enclosing scope.
                self.locals[slot] = Value::NIL;
            }
            self.lexicals.restore_readonly(&name, was_readonly);
            let sigilless_key = crate::runtime::sigilless_readonly_key(&name);
            if let Some(ro_val) = sigilless_ro {
                self.env_mut().insert_sym_noting(sigilless_key, ro_val);
            } else {
                self.env_mut().remove_sym(sigilless_key);
            }
        }
        // Restore the enclosing type constraint each multi-param name shadowed.
        for (name, tc) in saved_multi_param_types {
            if tc.is_some() {
                self.vm_set_var_type_constraint(&name, tc);
            }
        }
        // Defer restoring the single named loop param's prior binding until
        // after the loop's LAST/post phasers have run — they must still observe
        // the param at its final iteration value (e.g.
        // `for 1,2 -> $x { LAST { say $x } }` must see 2). The paired
        // `RestoreForParam` opcode (emitted right after the post phasers) pops
        // this and applies it. Only pushed here on normal completion, which
        // keeps it balanced with that opcode; an early return/exception from the
        // body exits before this point, so no entry is pushed and the matching
        // opcode is likewise skipped as the frame unwinds.
        if let Some(entry) = saved_param {
            if pull_error.is_some() {
                // No `RestoreForParam` will run for a loop that raises, so
                // restore the binding now, as the body-error path does.
                self.restore_saved_for_param(entry);
            } else {
                self.topic_state.for_param_restore_stack.push(entry);
            }
        }
        self.pop_loop_local_scope(code);
        // Slice F (env<->locals coherence, docs/env-locals-coherence.md): a
        // `.value = X` / `.value--` in the body of `for $b.pairs` over a mutable
        // QuantHash writes the new weight back to the source `$b` *by name*
        // (`quanthash_set_weight`, reached via `topic_source_var` from the lvalue
        // builtin, called with an empty `CompiledCode` because that path lacks
        // the bytecode — see methods_mut.rs). With the real loop `code` in hand,
        // write the final env value of the source straight through to its local
        // slot so the post-loop read sees the mutation without the reverse pull
        // (skipping a live `HashEntryRef` binding slot, as the reverse pull does).
        if source_mutable_quant
            && let Some(ref source) = container_binding
            && let Some(slot) = self.find_local_slot(code, source)
            && !matches!(self.locals[slot].view(), ValueView::HashEntryRef { .. })
            && let Some(val) = self.env().get(source).cloned()
        {
            self.locals[slot] = val;
        }
        self.topic_state.restore_topic_source(saved_topic_source);
        self.topic_state.quanthash_bind_params = saved_quanthash_bind;
        self.restore_loop_topic(spec, saved_topic, saved_topic_local, chunk_mode);
        if let Some(e) = pull_error {
            return Err(e);
        }
        if let Some(coll) = collected {
            self.stack.push(Value::array(coll));
        }
        Ok(completed_all)
    }

    /// Return the live container for a tagged collected value, promoting a
    /// plain scalar binding to a shared cell when this is the first iteration.
    ///
    /// A value-collecting `for` preserves the block's lvalue container. The
    /// old implementation remembered the name and read its value once after
    /// the loop, which got the nine in-loop shapes right but lost the cell as
    /// soon as the resulting List escaped the loop. Installing the cell while
    /// collecting makes both occurrences in the List point at the same
    /// storage, while `coerce_to_array` still decontainerizes those cells for
    /// an ordinary `@` assignment.
    fn collect_container_ref(
        &mut self,
        code: &CompiledCode,
        name: &str,
        slot: Option<u32>,
    ) -> Option<Value> {
        let local_slot = self.resolve_local_slot(code, slot, name);
        let current = local_slot
            .and_then(|idx| self.locals.get(idx).cloned())
            .filter(|v| !v.is_nil())
            .or_else(|| self.get_env_with_main_alias(name))?;

        if let ValueView::ContainerRef(cell) = current.view() {
            return Some(Value::container_ref(cell.clone()));
        }

        let container = Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
            current,
        )));
        if let Some(idx) = local_slot {
            self.locals[idx] = container.clone();
            self.flush_local_to_env(code, idx);
        } else {
            self.set_env_with_main_alias(name, container.clone());
        }
        Some(container)
    }

    /// Break a multi-parameter loop variable's binding away from any shared
    /// `ContainerRef` cell, so the bind that follows installs a FRESH value
    /// instead of writing through the cell.
    ///
    /// A multi-param binds via a plain `Stmt::Assign` (`build_for_bind_stmts`),
    /// and `SetLocal` writes THROUGH a cell when the slot holds one. Two things
    /// put a cell there: an outer lexical of the same name that was boxed
    /// before the loop, and — the reason this runs per iteration rather than
    /// once — a closure created in the body, which boxes the parameter's own
    /// slot at capture time. Without the per-iteration sever every closure the
    /// loop makes ends up sharing one cell and reading the last iteration's
    /// value (`for @a -> $x, $y { @c.push(-> { $x }) }` gave `[30 30]` where
    /// raku gives `[10 30]`).
    ///
    /// The cell itself is not destroyed — the caller's `saved_multi_params`
    /// snapshot holds it for the post-loop restore, and any closure that
    /// captured it keeps reading it. Only this name's *binding* to it is cut.
    /// `@`/`%`/`&` parameters are excluded by the caller: they bind the
    /// container itself, and that aliasing is the point. Inline so a loop with
    /// nothing to sever pays the empty-slice test, not a call, per iteration.
    #[inline]
    fn sever_multi_param_cells(
        &mut self,
        spec: &crate::opcode::ForLoopSpec,
        severable: &[(usize, &String)],
    ) {
        for (i, name) in severable {
            if matches!(
                self.env().get(name).map(Value::view),
                Some(ValueView::ContainerRef(_))
            ) {
                self.env_mut().remove(name);
            }
            if let Some(slot) = spec.multi_param_locals.get(*i).copied().flatten() {
                let slot = slot as usize;
                if self.locals[slot].is_container_ref() {
                    self.locals[slot] = Value::NIL;
                }
            }
        }
    }
}

/// The `'$name'`-quoted form a loop parameter's bare env-key name
/// (sigil-stripped for scalars, sigil-kept for `@`/`%`/`&`) appears as in
/// a `X::TypeCheck::Binding::Parameter` message, matching how routine
/// parameter binding errors display a parameter name elsewhere.
pub(super) fn for_param_display_name(name: &str) -> String {
    if name.starts_with(mutsu_syntax::parser::FOR_UNPACK) {
        // `<-> ($a, $b)`: the parameter that is taken apart has no name.
        "<anon>".to_string()
    } else if name.starts_with(['@', '%', '&']) {
        name.to_string()
    } else {
        format!("${}", name)
    }
}

/// Whether the value a loop iteration is about to bind already **is** (or
/// contains) an element container handed out by a container-aware producer.
///
/// A single-parameter loop binds the item itself, so the item is the cell.
/// A multi-parameter loop binds out of a chunk — `for @a.kv -> $i, $v is rw`
/// gets `[index, cell]` — and the bind-prefix `Stmt::Assign`s hand `$v` the
/// cell, so the chunk carrying one anywhere is equally a reason to retire
/// the writeback: writing a cell back over the source element would replace
/// the element with a container instead of assigning into it. An element of a
/// native array comes as a reference, which stores into the array itself.
pub(super) fn binding_carries_element_cell(item: &Value) -> bool {
    let carries = |held: &Value| {
        held.is_container_ref() || crate::runtime::native_pos_ref::is_native_pos_ref(held)
    };
    if carries(item) {
        return true;
    }
    // A tag probe, not `view()`: viewing a lazy Match item (`for @$0`)
    // would build the attribute map it defers.
    item.as_array_data()
        .is_some_and(|chunk| chunk.items().iter().any(carries))
}

/// The current length of a live Array loop source.
// Cost: O(1).
fn live_array_len(array: &Value) -> usize {
    match array.view() {
        // Under the node's stripe, as each item read is (`ForItemIter::Live`).
        ValueView::Array(items, _) => {
            let _structure =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, array);
            items.len()
        }
        _ => 0,
    }
}

impl crate::runtime::lexical_state::LexicalState {
    pub(super) fn restore_topic_readonly(&mut self, saved: Option<crate::ast::ReadonlyKind>) {
        match saved {
            Some(kind) => self.mark_readonly_sym_with(crate::symbol::wk::topic(), kind),
            None => self.unmark_readonly_sym(crate::symbol::wk::topic()),
        }
    }
}

/// What a bind of a loop parameter gave. An iteration whose parameter does
/// not bind ends the loop where its body would run, so that the loop's topic
/// and parameter are put back as after a body that dies.
// Cost: O(1).
fn kept_bind<T: BindRefused>(
    bound: Result<T, RuntimeError>,
    error: &mut Option<RuntimeError>,
) -> T {
    bound.unwrap_or_else(|refusal| {
        error.get_or_insert(refusal);
        T::refused()
    })
}

/// What stands for a parameter that did not bind.
trait BindRefused {
    fn refused() -> Self;
}

impl BindRefused for () {
    fn refused() -> Self {}
}

impl BindRefused for Value {
    fn refused() -> Self {
        Value::NIL
    }
}

/// The elements iteration `idx` of a loop taking `arity` items at a time binds.
// Cost: O(1).
#[inline]
fn batch_of(items: &[Value], idx: usize, arity: usize) -> &[Value] {
    let start = (idx * arity).min(items.len());
    &items[start..(start + arity).min(items.len())]
}

/// What an `is copy` loop parameter of type `constraint` holds for `value`:
/// `Nil` assigned to its Scalar leaves the default, which is `Mu` for an
/// untyped block parameter. Another type refuses `Nil` when it is checked.
// Cost: O(1).
fn copied_loop_item(value: Value, constraint: Option<&str>) -> Value {
    if !value.is_nil() {
        return value;
    }
    match constraint {
        None | Some("Mu") => Value::package(crate::symbol::wk::mu()),
        Some("Any") => Value::package(crate::symbol::wk::any()),
        Some(_) => value,
    }
}

/// Whether `item` is a list or hash in a `$` container (`$[1, 2]`).
// Cost: O(1).
fn is_itemized_aggregate(item: &Value) -> bool {
    item.hash_is_itemized()
        || matches!(item.view(), ValueView::Array(_, kind) if kind.is_itemized())
}
