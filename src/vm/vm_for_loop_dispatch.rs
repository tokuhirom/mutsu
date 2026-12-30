use super::vm_control_ops::ForLoopSpec;
use super::vm_for_loop_growth::GrowingSource;
use super::vm_for_loop_map_grep::MapGrepStream;
use super::*;
use crate::opcode::FailedSource;

/// How close to `i64::MAX` an endless count may start and still use the machine
/// counter: no loop runs this many iterations.
const NEAR_INT_MAX: i64 = 1 << 40;

impl Interpreter {
    /// Let the statements that bind the parameters of a multi-parameter loop,
    /// at the start of its body, write names that are read-only outside of the
    /// loop or, after a `redo`, from the pass that was given up.
    // Cost: O(p), p = parameters.
    pub(super) fn open_multi_params(&mut self, spec: &ForLoopSpec) {
        for name in &spec.multi_param_names {
            self.lexicals.unmark_readonly(name);
            let key = crate::runtime::sigilless_readonly_key(name);
            self.env_mut().insert_sym_noting(key, Value::FALSE);
        }
    }

    // Cost: O(1) per iteration on a Range, lazy source or plain Array; O(e) at
    // entry otherwise, e = elements copied from the iterable.
    pub(super) fn exec_for_loop_op(
        &mut self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        // Routine declarations inside a loop body are lexically scoped to that
        // body (Raku): snapshot the routine registry before the loop and restore
        // it after so those `sub`s do not leak past the loop (or into a later
        // sibling loop). Gated on the compile-time flag so the overwhelmingly
        // common no-`sub` loop body pays zero cost. Snapshot happens once per
        // loop entry, not per iteration.
        // A `for` loop keeps the immediate at-take lazy suspension (its
        // positional resume state makes that exact) — see
        // `lazy_take_boundary_defer`.
        let saved_defer = std::mem::replace(&mut self.async_state.lazy_take_boundary_defer, false);
        let saved_readonly: Vec<_> = spec
            .readonly_marked_names
            .iter()
            .map(|name| (name, self.lexicals.readonly_kind(name)))
            .collect();
        let saved_types: Vec<_> = spec
            .copy_param_types
            .iter()
            .filter_map(|(name, of)| {
                let outer = loan_env!(self, enter_copy_param_type(name, of.as_deref()))?;
                Some((name, outer))
            })
            .collect();
        // A `for` whose values are wanted is a `.map` in rakudo, so its body
        // runs inside a method call (`innermost_dispatch_stack`).
        let hidden = spec.collect.then(|| self.dispatch.enter_method_call());
        let result = if !spec.body_declares_routines {
            self.exec_for_loop_op_inner(code, spec, ip, compiled_fns)
        } else {
            let loop_ip = *ip;
            let site = (code.ops.as_ptr() as usize, loop_ip);
            let parked_here = |vm: &Self| {
                let state = vm.async_state.gather_for_loop_resume.as_ref();
                state.is_some_and(|state| state.resume_op_site() == site)
            };
            let snapshot = self.open_routine_region(code, loop_ip, parked_here(self));
            let result = self.exec_for_loop_op_inner(code, spec, ip, compiled_fns);
            let suspended = result.is_err() && parked_here(self);
            self.close_routine_region(code, loop_ip, snapshot, suspended);
            result
        };
        if let Some(hidden) = hidden {
            self.dispatch.leave_method_call(hidden);
        }
        for (name, kind) in saved_readonly {
            self.lexicals.restore_readonly(name, kind);
        }
        for (name, outer) in saved_types {
            loan_env!(self, restore_type_record(name, outer));
        }
        self.async_state.lazy_take_boundary_defer = saved_defer;
        result
    }

    /// Cost: O(1) at entry and per iteration on an integer Range, a lazy
    /// pipe/gather/sequence (pulled one element at a time) or a plain Array bound
    /// one element per iteration (read in place, `for_iterates_array_in_place`);
    /// otherwise O(e) at loop entry, e = elements of the iterable (copied into a
    /// Vec by `value_to_list` before the first iteration), then O(1) per
    /// iteration. A live-array continuation re-copies the grown array once per
    /// pass.
    fn exec_for_loop_op_inner(
        &mut self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        // Check for gather coroutine resume state. A state is consumed only by
        // the loop op it belongs to (`loop_ip`): a `CStyleLoop` marker belongs
        // to a `loop`/`while` opcode and a positional state carrying another
        // ip belongs to a sibling loop — both are left in place. Each resume
        // restores its chained `inner` state (a loop nested in this body) into
        // the slot so the nested loop op reached during the replay resumes too.
        let this_code_id = code.ops.as_ptr() as usize;
        if self
            .async_state
            .gather_for_loop_resume
            .as_ref()
            .is_some_and(|s| s.code_id() == Some(this_code_id) && s.loop_ip() == Some(*ip))
            && let Some(resume) = self.async_state.gather_for_loop_resume.take()
        {
            let body_start = *ip + 1;
            let loop_end = spec.body_end as usize;
            match resume {
                crate::value::ForLoopResumeState::IntRange {
                    current,
                    end_val,
                    inclusive,
                    resume_body_ip,
                    body_stack,
                    inner,
                    ..
                } => {
                    self.async_state.gather_for_loop_resume = inner.map(|b| *b);
                    self.async_state.gather_resume_body_ip = resume_body_ip;
                    self.async_state.gather_resume_body_stack = body_stack;
                    // Its iterations resume exactly from `ForLoopResumeState::IntRange`, so a
                    // parked `await` in its body may unwind through it (ADR-19820 §2).
                    self.as_resumable_construct(|vm| {
                        vm.exec_for_loop_int_range(
                            code,
                            spec,
                            current,
                            end_val,
                            inclusive,
                            body_start,
                            loop_end,
                            compiled_fns,
                        )
                    })?;
                    *ip = loop_end;
                    return Ok(());
                }
                crate::value::ForLoopResumeState::List {
                    items,
                    live,
                    next_index,
                    container_binding,
                    resume_body_ip,
                    body_stack,
                    collected,
                    inner,
                    ..
                } => {
                    self.async_state.gather_for_loop_resume = inner.map(|b| *b);
                    self.async_state.gather_resume_body_ip = resume_body_ip;
                    self.async_state.gather_resume_body_stack = body_stack;
                    self.async_state.gather_resume_collected = Some(collected);
                    self.topic_state.container_ref_var = container_binding.map(|(name, slot)| {
                        (
                            Symbol::intern(&name),
                            slot,
                            crate::vm::vm_run_loop::resume_code_fp(code),
                        )
                    });
                    self.exec_resumed_list_loop(
                        code,
                        spec,
                        (&items, live, next_index),
                        (body_start, loop_end),
                        compiled_fns,
                    )?;
                    *ip = loop_end;
                    return Ok(());
                }
                crate::value::ForLoopResumeState::LazyGather {
                    lazy_list,
                    next_index,
                    resume_body_ip,
                    inner,
                    ..
                } => {
                    self.async_state.gather_for_loop_resume = inner.map(|b| *b);
                    self.async_state.gather_resume_body_ip = resume_body_ip;
                    self.in_lazy_loop_scope(code, spec, body_start - 1, |vm| {
                        vm.exec_for_loop_lazy_gather_from(
                            code,
                            spec,
                            &lazy_list,
                            next_index,
                            body_start,
                            loop_end,
                            compiled_fns,
                        )
                    })?;
                    *ip = loop_end;
                    return Ok(());
                }
                // Guarded out above: a CStyleLoop marker is never taken here,
                // and a TryCatch state carries its own (non-loop) op's ip.
                crate::value::ForLoopResumeState::CStyleLoop { .. }
                | crate::value::ForLoopResumeState::TryCatch { .. }
                | crate::value::ForLoopResumeState::SunkPipe { .. } => unreachable!(),
            }
        }

        // Fresh (non-resume) entry to the loop statement: state variables
        // declared inside the body re-initialize (fresh block clone per
        // statement execution — see `reset_state_locals_in_range`). The
        // resume paths above returned early, so this never fires on a
        // gather-coroutine re-entry.
        if spec.fresh_state && code.has_block_state() {
            self.reset_state_locals_in_range(code, *ip + 1, spec.body_end as usize);
        }

        let mut iterable = self.stack.pop().unwrap();
        // A body that writes through its elements puts them in cells again.
        if spec.topic_slot_only || spec.param_slot_only {
            super::vm_element_cell::settle_array_cells(&iterable);
        }
        // `for ^$n` of a command-line `$n`: its elements are plain integers.
        if let Some(range) = iterable.int_range_of_written() {
            iterable = range;
        }
        if spec.failed_source != FailedSource::IsItem
            && let Some(err) = self.failed_loop_source(&iterable, spec.failed_source)
        {
            return Err(err);
        }
        // A bare `Supply` is walked through its iterator, the values it emits.
        if crate::builtins::method_table::receiver_step::is_supply(&iterable) {
            iterable = self.try_compiled_method_or_interpret(iterable, "list", vec![])?;
        }
        // A `$`-held `Seq` (an `ItemSeq`/`ItemList` handle: `$s.item`, a
        // routine handing back its `$s`, an element) is one item, as an
        // itemized `List` is (ADR-21448 D4).
        if let ValueView::Seq(body) = iterable.view()
            && matches!(
                body.view(),
                crate::value::SeqView::ItemSeq | crate::value::SeqView::ItemList
            )
        {
            iterable = Value::array(vec![iterable]);
        }
        // A Range with an endpoint object doing `Real` iterates through the
        // object's `.Bridge` (#20783).
        if Self::is_object_endpoint_range(&iterable)
            && let Some(items) = self.object_endpoint_range_list(&iterable)?
        {
            iterable = items;
        }

        // `for $raw { }` asks the BOOT collection for `.iterator`, which it
        // lacks (#12689).
        if iterable.is_vm_collection()
            && let Some(name) = iterable.vm_boot_type_name()
        {
            return Err(crate::runtime::did_you_mean::method_not_found(
                "iterator", name,
            ));
        }

        // Handle lazy IO lines (ADR-0034: a Seq whose `SeqSource` is
        // `IoLines`): iterate by pulling one line at a time so that
        // `$fh.tell` reflects the current read position.
        if let ValueView::Seq(body) = iterable.view()
            && let Some((handle, words, kv)) = body.claim_io_lines_for_streaming()?
        {
            let body_start = *ip + 1;
            let loop_end = spec.body_end as usize;
            let result = self.in_lazy_loop_scope(code, spec, body_start - 1, |vm| {
                vm.exec_for_loop_lazy_io_lines(
                    code,
                    spec,
                    &handle,
                    kv,
                    words,
                    body_start,
                    loop_end,
                    compiled_fns,
                )
            });
            // The loop claimed the Seq, so once it is left (`last`, an
            // exception, or EOF) nothing can read the handle again: close it
            // if it is the private one `IO::Path.lines` opened (#9257).
            self.close_if_seq_private_handle(&handle);
            result?;
            *ip = loop_end;
            return Ok(());
        }

        // Fast path for integer range iteration: avoid materializing the entire range.
        // Applies when the range is simple (arity 1, not threaded, no writeback, no collect).
        if !spec.threaded
            && !spec.collect
            && !spec.do_writeback
            && spec.arity <= 1
            && !spec.kv_mode
            // `-> *@a` takes its elements from the chunk.
            && spec.chunk_local.is_none()
        {
            let int_range = match iterable.view() {
                ValueView::Range(a, b) => Some((a, b, true)), // a..b (inclusive)
                ValueView::RangeExcl(a, b) => Some((a, b, false)), // a..^b (exclusive end)
                ValueView::RangeExclStart(a, b) => Some((a + 1, b, true)),
                ValueView::RangeExclBoth(a, b) => Some((a + 1, b, false)),
                // An unbounded range with an Int first element (`^Inf`,
                // `0^..Inf`) counts up like `a..*`.
                ValueView::GenericRange { .. } => {
                    match crate::runtime::unbounded_range::first(&iterable)
                        .as_ref()
                        .map(Value::view)
                    {
                        Some(ValueView::Int(a)) => Some((a, i64::MAX, true)),
                        _ => None,
                    }
                }
                _ => None,
            };
            // An endless count that starts next to `i64::MAX` leaves it soon: the
            // lazy path below goes on with big integers.
            let int_range = int_range
                .filter(|&(start, end, _)| end != i64::MAX || start < i64::MAX - NEAR_INT_MAX);
            if let Some((start, end_val, inclusive)) = int_range {
                let body_start = *ip + 1;
                let loop_end = spec.body_end as usize;
                // Its iterations resume exactly from `ForLoopResumeState::IntRange`, so a
                // parked `await` in its body may unwind through it (ADR-19820 §2).
                self.as_resumable_construct(|vm| {
                    vm.exec_for_loop_int_range(
                        code,
                        spec,
                        start,
                        end_val,
                        inclusive,
                        body_start,
                        loop_end,
                        compiled_fns,
                    )
                })?;
                *ip = loop_end;
                return Ok(());
            }
        }

        // Any other unbounded range (`1.5..*`, `"a"..*`) iterates as its
        // `.succ` sequence through the lazy path below.
        iterable = match crate::runtime::unbounded_range::lazy_list(&iterable) {
            Some(ll) => Value::lazy_list(crate::gc::Gc::new(ll)),
            None => iterable,
        };
        // `for |(lazy gather ...)`: `|` leaves a lazy list riding a one-item Slip
        // (`exec_make_slip_op`); iterating the Slip would hand the loop that list
        // as ONE item, so iterate the list itself.
        if let ValueView::Slip(items) = iterable.view()
            && let [only] = &items[..]
            && matches!(only.view(), ValueView::LazyList(_))
        {
            iterable = only.clone();
        }
        // A role mixed into a lazy Seq (`(1 ... *).map(...) but R`, Seq::Bounded's
        // `for self`) iterates the Seq it wraps, lazily like the bare Seq,
        // unless the mixin brings its own `iterator`.
        if let ValueView::Mixin(inner, _) = iterable.view()
            && matches!(inner.view(), ValueView::LazyList(_) | ValueView::Seq(_))
            && !self.types.mixin_composes_method(&iterable, "iterator")
        {
            iterable = Value::clone(inner);
        }
        // A plain gather (a `Seq` over `SeqSource::Gather`, ADR-11678 §2.4):
        // pull one iteration's `take`s at a time through its coroutine, so the
        // body and the loop interleave and `last` stops the gather. The loop
        // consumes the Seq, unless it is cached: then, once the coroutine has
        // finished, its elements are stored in the body.
        if let ValueView::Seq(body) = iterable.view()
            && let Some(list) = body.gather_source()
            && let ValueView::LazyList(ll) = list.view()
        {
            body.claim_single_use_once()?;
            let body = std::sync::Arc::clone(&body);
            let body_start = *ip + 1;
            let loop_end = spec.body_end as usize;
            self.exec_for_loop_lazy_gather(code, spec, &ll, body_start, loop_end, compiled_fns)?;
            if !body.is_cached() {
                body.consume();
            } else if ll.gather_finished() {
                self.pull_seq_body(&body)?;
            }
            *ip = loop_end;
            return Ok(());
        }
        // An `Array` with a lazy tail is read in place too, each element taken
        // from the tail when the loop gets there (`ForItemIter::Live`). A loop
        // that cannot read in place iterates its lazy view (ADR-19760).
        let mut tailed_array = None;
        if for_iterates_array_in_place(spec, &iterable) {
            if crate::vm::has_lazy_tail(&iterable) {
                self.reify_array_to(&iterable, 1)?;
            }
        } else if let Some(view) = crate::vm::vm_array_lazy_tail::lazy_array_cells(&iterable) {
            tailed_array = Some(std::mem::replace(&mut iterable, view));
        }
        // A bare instance with its own lazy `iterator` is pulled per iteration.
        // One held in a `$` (what a routine returned out of its variable) is
        // one item.
        if !iterable.instance_is_itemized()
            && let Some(lazy) = self.lazy_for_source_of_instance(&iterable)?
        {
            iterable = lazy;
        }
        // For gather-based, sequence-spec, or lazy map/grep pipeline LazyList
        // iterables, iterate lazily by pulling items one at a time. This avoids
        // materializing infinite sequences.
        if let ValueView::LazyList(ll) = iterable.view()
            && (ll.coroutine.is_some()
                || ll.sequence_spec.is_some()
                // An endpoint-less closure sequence (`for 2, 3, *+2 ... * { }`) must be
                // pulled on demand too. Without this it fell through to the eager path,
                // which sees only the 32-element prefix `eval_sequence` generated up
                // front and ends the loop there.
                || ll.closure_seq.is_some()
                || ll.lazy_pipe.is_some()
                || ll.walk_pending.is_some()
                // A triangle reduce (`for [\+] (1..*).map(...) { }`): its
                // strict force throws X::Cannot::Lazy, so it is pulled too.
                || ll.scan_spec.is_some()
                // `for $cat.lines` / `for $cat.handles`: pull one element per
                // iteration so `on-switch` fires and `.path` tracks the current
                // handle inside the loop body (Rakudo's lazy semantics).
                || ll.cat_pull.is_some())
        {
            let body_start = *ip + 1;
            let loop_end = spec.body_end as usize;
            self.exec_for_loop_lazy_gather(code, spec, &ll, body_start, loop_end, compiled_fns)?;
            // A loop that read a lazy-tailed array's view to its end has
            // reified every element, as rakudo's Array iterator does: the
            // array takes them in and turns eager (ADR-19760).
            if let Some(array) = tailed_array
                && ll.is_exhausted()
            {
                self.reify_array_all(&array.deref_container())?;
            }
            *ip = loop_end;
            return Ok(());
        }

        // The loop takes the one iterator of the Seq: a second `for` over it
        // and every other read throw `X::Seq::Consumed`, unless the Seq is
        // cached. The streamed `.map`/`.grep` path below claims the iterator;
        // the eager path takes the elements of a Seq that somebody else can
        // still read (`own_seq_for_loop`). A `Seq.new($iterator)`
        // (including user-defined `Iterator` classes) stores its iterator
        // deferred; reify pulls it first, else `for Seq.new($iter)` iterates
        // nothing.
        if let ValueView::Seq(body) = iterable.view() {
            body.claim_single_use_once()?;
        }
        // A not-yet-run `.map`/`.grep` is pulled one iteration at a time
        // rather than reified up front, so the callback and the body
        // interleave and a `last` leaves the rest unmapped (#9936).
        if (self.for_streams_map_grep(code, spec)
            || (for_streams_cached_map_grep(spec) && is_cached_map_grep_list(&iterable)))
            && let Some(mut stream) = MapGrepStream::claim(&iterable)
        {
            let loop_end = spec.body_end as usize;
            let result = self.as_resumable_construct(|vm| {
                vm.exec_for_loop_body_from(
                    code,
                    spec,
                    &[],
                    None,
                    Some(&mut stream),
                    *ip + 1,
                    loop_end,
                    compiled_fns,
                    0,
                )
            });
            result?;
            *ip = loop_end;
            return Ok(());
        }
        self.read_hyper_seq(&iterable, crate::value::HyperRead::Iterator)?;
        // A loop over `@a.hyper` binds the elements of `@a` themselves.
        if let ValueView::HyperSeq(body) | ValueView::RaceSeq(body) = iterable.view()
            && let Some(source) = body.hyper_source()
            && matches!(source.view(), ValueView::Array(_, kind) if kind.is_real_array())
        {
            iterable = source;
        }
        // `for @a.kv`, `for @a.values` and the like (the loops
        // `ForItemIter::Live` does not read) go on with what the body pushed.
        let mut growth = if spec.threaded {
            None
        } else {
            GrowingSource::watch(&iterable)
        };
        iterable = self.own_seq_for_loop(iterable)?;
        iterable = self.reify_or_consume_seq_target(iterable, "for")?;
        // A plain Array bound one element per iteration is iterated in place,
        // reading the live array by index (`ForItemIter::Live`): no copy at
        // entry, so `for @a { last }` is O(1), and an element the body pushes
        // or stores is seen when the loop gets there, as Rakudo's Array
        // iterator does. This subsumes the live-array continuation below for
        // these loops.
        if for_iterates_array_in_place(spec, &iterable) {
            let body_start = *ip + 1;
            let loop_end = spec.body_end as usize;
            self.topic_state.loop_source_is_values = holds_values_only(&iterable);
            self.exec_for_loop_body(
                code,
                spec,
                &[],
                Some(&iterable),
                body_start,
                loop_end,
                compiled_fns,
                0,
            )?;
            *ip = loop_end;
            return Ok(());
        }
        // Match's Iterable value is its positional captures. This applies to
        // every source expression that produces a Match; a scalar item
        // container was wrapped by normalize_for_iterable and stays one item.
        let raw_items = if iterable.is_match_instance() {
            iterable
                .match_list()
                .as_ref()
                .map(runtime::value_to_list)
                .unwrap_or_default()
        } else if let ValueView::LazyList(ll) = iterable.view() {
            // A single-pass `.lazy` Seq that reaches this raw-items force
            // must claim its one touch here too, same as `.eager`/the
            // generic force-and-redispatch bridge (#9789, see
            // `claim_lazy_seq_touch`'s doc comment); genuinely infinite/lazy
            // and array-bound lists are exempt.
            crate::value::claim_lazy_seq_touch(&ll)?;
            self.force_lazy_list_vm(&ll)?
        } else if let ValueView::Channel(ch) = iterable.view() {
            // Drain the channel synchronously, blocking on receive until the
            // channel is closed. Propagate any failure as an exception so the
            // surrounding `start { }` / `try` can observe it.
            let mut items = Vec::new();
            loop {
                match ch.receive_result() {
                    Ok(None) => break,
                    Ok(Some(v)) => items.push(v),
                    Err(cause) => {
                        let ex = crate::runtime::promise_errors::promise_cause_value(cause);
                        let mut err = RuntimeError::new(ex.to_string_value());
                        err.exception = Some(Box::new(ex));
                        return Err(err);
                    }
                }
            }
            items
        } else if let Some(bytes) = crate::vm::vm_control_ops::for_blob_byte_items(&iterable) {
            // A non-itemized Blob/Buf iterates its bytes (matches raku: a `Blob`
            // value or `Blob:D`-typed param yields its bytes — e.g. the
            // `for $data -> $b1, $b2?, $b3?` encoder loop in MIME::Base64).
            // mutsu has no itemization marker for Blobs, so `for $itemized_blob`
            // also expands here — a corner not exercised by any roast Buf/Blob
            // test.
            bytes
        } else if let ValueView::Hash(gc) = iterable.view() {
            // `for %h` / `for %h -> $p`: bind each pair's value to a live
            // `HashEntryRef` so an in-loop `%h{$p.key} = X` is observable through
            // a later `$p.value` read (raku's live hash-iteration pairs).
            // The keys are walked under the container stripe: another thread
            // inserting into a shared `%h` may rehash it mid-walk (#12483).
            // Building the pairs runs no user code, so holding it is safe.
            let _stripe =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, &iterable);
            crate::vm::vm_control_ops::hash_live_pairs(&gc, iterable.hash_is_itemized())
        } else if let Some((class, _)) = crate::value::value_buf::buf_target(&iterable)
            && self.types.is_carray_repr_class(class.as_str())
        {
            // A non-itemized `CArray[T]` (`for $obj.edges`, `for f()`) iterates
            // its elements; `for $carray` stays one item like any `$` source.
            // Cost: O(n), n = elements.
            let list = self.try_compiled_method_or_interpret(iterable.clone(), "list", vec![])?;
            crate::runtime::utils::value_to_list(&list)
        } else if iterable.instance_is_itemized() {
            // What a routine returned out of a `$` is one item.
            vec![iterable.clone()]
        } else if let Some(items) = self.try_iterable_instance_items(&iterable)? {
            items
        } else if let Some(items) = self.try_user_iterator_items(&iterable)? {
            // Rakudo compiles `for EXPR` to `EXPR.map(&body, :item(iscont(EXPR)))`,
            // and `Any.map` iterates `SELF.iterator` unless `:item` is set. So a
            // bare instance — a method-call result, not a `$` container — is
            // iterated through its class's own `iterator` override even without
            // `does Iterable` (Game::Entities' `View`). A `$var` source never
            // reaches here as a bare instance: `normalize_for_iterable` wraps it
            // into a one-element list, which keeps `for $obj` a single item.
            items
        } else if let Some(cells) = array_subclass_element_cells(&iterable) {
            cells
        } else if spec.single_array_source.is_none()
            && !spec.chunks_items()
            && (spec.do_writeback || !spec.topic_alias_unobservable)
            && let Some(cells) = shaped_array_cells(&iterable)
        {
            cells
        } else {
            self.reify_hyper_stage(&iterable)?;
            runtime::value_to_list(&iterable)
        };
        // A turn that hands a Junction to a parameter that takes none runs once
        // for each eigenstate.
        let (items, turns) = if spec.autothread_params != 0 {
            super::vm_for_loop_autothread::thread_turns(raw_items, spec)
        } else {
            (raw_items, None)
        };
        // An Array holds its elements in containers, which a slurpy keeps
        // whole; a List's elements are flattened into it.
        let items = match iterable.view() {
            ValueView::Array(_, kind) if spec.lone_slurpy && kind.is_real_array() => {
                items.into_iter().map(Self::itemize_value).collect()
            }
            _ => items,
        };
        // A zero-positional-parameter signature (`-> { }`, `-> *%h { }`) still
        // receives one chunk per iteration, so the FIRST invocation already
        // fails and the loop body never runs. Report the size of that first
        // chunk -- which is what rakudo passes and reports -- not the whole
        // source length.
        if spec.zero_positional_params && !items.is_empty() {
            let first_chunk = (spec.arity.max(1) as usize).min(items.len());
            return Err(RuntimeError::new(format!(
                "Too many positionals passed; expected 0 arguments but got {first_chunk}"
            )));
        }
        let body_start = *ip + 1;
        let loop_end = spec.body_end as usize;

        if spec.threaded {
            // race for / hyper for: batch iterations across workers (order
            // preserved so `hyper` stays ordered). A writeback loop stays on
            // the historical one-thread path so concurrent element stores
            // cannot race.
            let lent = if spec.do_writeback || spec.autothread_params != 0 || spec.lone_slurpy {
                None
            } else {
                crate::runtime::element_loans::ElementLoans::lend(&iterable)
            };
            let result = if let Some((lent, loans)) = lent {
                let ran = self.exec_threaded_for_loop(
                    code,
                    spec,
                    &lent,
                    body_start,
                    loop_end,
                    compiled_fns,
                );
                self.settle_element_loans(loans)?;
                ran
            } else if spec.do_writeback {
                std::thread::scope(|s| {
                    s.spawn(|| {
                        self.exec_for_loop_body(
                            code,
                            spec,
                            &items,
                            None,
                            body_start,
                            loop_end,
                            compiled_fns,
                            0,
                        )
                    })
                    .join()
                    .unwrap_or_else(|_| Err(RuntimeError::new("thread panicked in race/hyper for")))
                })
                .map(|_| ())
            } else {
                self.exec_threaded_for_loop(code, spec, &items, body_start, loop_end, compiled_fns)
            };
            *ip = loop_end;
            return result;
        }

        // Live-array iteration (RT113026): `for @a -> $n { @a.push: ... }` must
        // iterate the *live* array — raku keeps yielding elements pushed during the
        // loop. mutsu materialized `items` once via `value_to_list`, so it stopped
        // at the original length. After each pass, if the single plain source array
        // grew AND the loop ran to completion (no `last`/`return`), pick up the new
        // tail (`resume_index = old_len`) and continue. Gated narrowly so only a
        // bare `for @array` (no multi-arity / kv / values / pairs / non-array
        // source) takes this path; everything else runs exactly as before.
        let live_src: Option<&String> = spec.single_array_source.as_ref().filter(|_| {
            spec.arity <= 1
                && !spec.kv_mode
                && !spec.values_mode
                && !spec.loop_var_wraps_element
                // A collecting loop (`my @r = (for @a {...})`) pushes its result
                // array at the END of each `exec_for_loop_body` pass, so a
                // continuation would emit one collected array per pass — keep
                // those on the single-pass path (live-array growth in a collect
                // context is not exercised by roast and needs cross-pass accum.).
                && !spec.collect
                && matches!(iterable.view(), ValueView::Array(..))
        });
        let mut all_items = items;
        // `for my @a = 1, 2 -> \a, \b`, `for (@a) <-> $p, $q`: the elements of an
        // Array are containers, which the parameters that can write bind.
        if spec.chunks_items()
            && spec.do_writeback
            && !spec.kv_mode
            && !spec.values_mode
            && spec.rw_param_names.len() == spec.arity.max(1) as usize
            && matches!(iterable.view(), ValueView::Array(_, kind) if kind.is_real_array())
            && let Some(cells) = Self::array_element_cells(&iterable)
            && cells.len() == all_items.len()
        {
            let binds_container = |at: usize| {
                !spec.rw_param_names[at].is_empty()
                    && !spec
                        .multi_param_names
                        .get(at)
                        .is_some_and(|name| name.starts_with(['@', '%', '&']))
            };
            let arity = spec.rw_param_names.len();
            for (i, (item, cell)) in all_items.iter_mut().zip(cells).enumerate() {
                if binds_container(i % arity) {
                    *item = cell;
                }
            }
        }
        let mut resume = 0usize;
        loop {
            self.topic_state.loop_source_is_values = holds_values_only(&iterable);
            let completed = self.exec_for_loop_body(
                code,
                spec,
                &all_items,
                None,
                body_start,
                loop_end,
                compiled_fns,
                resume,
            )?;
            if !completed {
                break;
            }
            if let Some(growth) = &mut growth {
                // The next iteration: a loop over several items at a time counts
                // the groups.
                let arity = if spec.chunks_items() {
                    spec.arity.max(1) as usize
                } else {
                    1
                };
                resume = all_items.len().div_ceil(arity);
                if !growth.extend(&mut all_items) {
                    break;
                }
                // A collecting loop left the list it gathered on the stack: the
                // next pass adds to it.
                if spec.collect
                    && let Some(gathered) = self.stack.pop()
                {
                    self.async_state.gather_resume_collected =
                        Some(crate::runtime::value_to_list(&gathered));
                }
                continue;
            }
            let Some(name) = live_src else { break };
            // Re-read the live source array. In the single-store model `@a` is
            // authoritative in its local slot (the env copy can be stale), so try
            // the local slot first (the compiler-baked slot §1.5, else by name),
            // then env. The source is an `@`-variable, so the `@`-sigiled key is
            // tried before the bare name at every tier — a bare-first lookup
            // resolves to a same-named scalar (`$in` vs `@in`; scalar locals and
            // env entries are stored sigil-less) and misreads its length as
            // live-array growth.
            let slot = match spec.single_array_source_local {
                Some(s) if (s as usize) < self.locals.len() => Some(s as usize),
                Some(_) => None,
                None => self
                    .find_local_slot(code, &format!("@{name}"))
                    .or_else(|| self.find_local_slot(code, name)),
            };
            let live = slot
                .map(|s| self.locals[s].clone())
                .or_else(|| self.env().get(&format!("@{name}")).cloned())
                .or_else(|| self.env().get(name).cloned())
                // An array that a closure or a named routine shares sits
                // behind a cell.
                .map(|array| array.deref_container());
            let grown = match live.as_ref().map(Value::view) {
                Some(ValueView::Array(arc, _)) if arc.len() > all_items.len() => {
                    arc.as_slice().to_vec()
                }
                _ => break,
            };
            resume = all_items.len();
            all_items = grown;
        }
        // A threaded turn answers one Junction of what its runs answered.
        if spec.collect
            && let Some(turns) = turns
            && let Some(gathered) = self.stack.pop()
        {
            let answers = crate::runtime::value_to_list(&gathered);
            let answers = super::vm_for_loop_autothread::gather_answers(answers, &turns);
            self.stack.push(Value::array(answers));
        }
        *ip = loop_end;
        Ok(())
    }

    /// Whether this loop can stream a `.map`/`.grep` Seq (see
    /// `vm_for_loop_map_grep.rs`): a sequential loop whose items are bound as
    /// they come. A threaded loop batches its items, a writeback or
    /// source-variable loop writes into a materialized source, and a
    /// zero-parameter signature reports the first chunk's size before
    /// running — those keep the reified path.
    // Cost: O(1).
    fn for_streams_map_grep(&self, code: &CompiledCode, spec: &ForLoopSpec) -> bool {
        !spec.threaded
            && !spec.do_writeback
            && !spec.kv_mode
            && !spec.zero_positional_params
            && spec.source_var_names.is_empty()
            && self
                .topic_state
                .container_ref_var
                .as_ref()
                .is_none_or(|(_, _, fp)| *fp != crate::vm::vm_run_loop::resume_code_fp(code))
    }

    /// The source half of [`crate::vm::vm_for_loop_dispatch::for_iterates_array_in_place`]: a plain,
    /// non-itemized `List` / `Array` with ordinary storage and no Blob to
    /// decode. Shared with TRIR's `ForInit`, which binds one element per
    /// iteration and so needs only this half. An Array with a lazy tail counts:
    /// the reader reifies it one element ahead (`has_lazy_tail`).
    // Cost: O(1).
    pub(crate) fn for_source_reads_in_place(iterable: &Value) -> bool {
        matches!(
            iterable.view(),
            ValueView::Array(data, crate::value::ArrayKind::Array | crate::value::ArrayKind::List | crate::value::ArrayKind::Lazy)
                if data.native_storage_node().is_none()
        )
            // A one-element List holding a Blob (a `Blob:D` parameter's
            // argument list) iterates the Blob's bytes.
            && crate::vm::vm_control_ops::for_blob_byte_items(iterable).is_none()
    }

    /// `for $obj` where `$obj` is an instance of a class that `does Iterable`
    /// with its own `iterator` method (a "tied" hash/list like Hash::Agnostic):
    /// iterate via that method's `Iterator` (`pull-one` until `IterationEnd`)
    /// rather than treating the instance as a single opaque value. Returns
    /// `None` for any other value so the caller falls through to `value_to_list`.
    /// An `is Array` subclass (backed by `__mutsu_array_storage`) is left to that
    /// path — its elements are the storage, not a user iterator.
    /// Whether an `@`-assignment would DECOMPOSE this instance into elements
    /// rather than store it as one — a `does Iterable` class with its own
    /// `iterator`, or an `is Array`/`is List` subclass (whose backing storage
    /// is the answer when it has no override).
    ///
    /// Structural only: unlike [`Self::try_iterable_instance_items`] it does not
    /// drive the iterator, so it is safe to ask before deciding whether to
    /// itemize. `OpCode::ItemizeVar` needs exactly this question — a scalar
    /// holding such an instance must NOT decompose (`my $c = SA.new(3,2,1,4);
    /// my @w = $c` is one element in rakudo), the same rule Set/Bag/Mix and
    /// Range already get there.
    pub(crate) fn instance_decomposes_on_array_assign(&mut self, value: &Value) -> bool {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = value.view()
        else {
            return false;
        };
        let cn = class_name.as_str().to_string();
        if attributes.contains_key(crate::symbol::wk::array_storage())
            || attributes.contains_key(crate::symbol::wk::baggy_data())
            || cn == "IO::Path::Parts"
        {
            return true;
        }
        if self.class_does_role(&cn, "Iterable")
            && (self.has_user_method(&cn, "iterator") || self.has_user_method(&cn, "list"))
        {
            return true;
        }
        false
    }

    /// [`Self::array_assign_decomposed_instance`] for a store into `name`: the
    /// staging array of a destructuring takes an object apart that comes out
    /// of a `$` too (`my ($a, $b) = $list-object`).
    // Cost: as `array_assign_decomposed_instance`.
    pub(crate) fn decomposed_instance_for(
        &mut self,
        name: &str,
        raw: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        if crate::vm::vm_var_assign_nil_decay::is_destructure_staging_temp(name) {
            let bare = raw
                .clone()
                .into_descalarized()
                .with_instance_itemized(false);
            return self.array_assign_decomposed_instance(&bare);
        }
        self.array_assign_decomposed_instance(raw)
    }

    /// The array an `@`-assignment of `raw` produces when `raw` is an instance
    /// that DECOMPOSES, or `None` when it is not one.
    ///
    /// The single rule behind three stores — `SetLocal` (statement position),
    /// `SetGlobal` (a declaration whose result is consumed, `say (my @b = @a)`)
    /// and `AssignExprLocal` (an assignment to an already-declared local in the
    /// same position). They diverged: only the first had it, so the same
    /// assignment stored the instance whole when written where its value is
    /// used.
    ///
    /// A class's own `iterator` override wins over the backing storage, exactly
    /// as a user method wins anywhere else. A SCALAR-held instance never
    /// reaches here — `OpCode::ItemizeVar` wraps it first, which is what keeps
    /// `my $c = SA.new(3,2,1,4); my @w = $c` a single element.
    pub(crate) fn array_assign_decomposed_instance(
        &mut self,
        raw: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        // What a routine returned out of a `$` is still one item.
        if raw.instance_is_itemized() {
            return Ok(None);
        }
        // A Range with an endpoint object doing `Real` lists through the
        // object's `.Bridge` (`my @a = ^$obj`, #20925).
        if Self::is_object_endpoint_range(raw)
            && let Some(items) = self.object_endpoint_range_list(raw)?
        {
            return Ok(Some(crate::runtime::coerce_to_array(items)));
        }
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = raw.view()
        {
            let cn = class_name.resolve();
            // An unbounded `Range` subclass instance stays a reify-on-demand
            // array like a bare `1..*` (`my @a = R.new(0, Inf)`, #15480),
            // unless the class overrides how it iterates.
            if let Some(range) = attributes
                .as_map()
                .get(crate::builtins::native_base::RANGE_PAYLOAD)
                && !self.has_user_method(&cn, "iterator")
                && !self.has_user_method(&cn, "list")
                && let Some(lazy) = crate::runtime::utils::infinite_range_to_lazy_array(range)
            {
                return Ok(Some(lazy));
            }
            // An `Iterable` with its own `iterator` populates the array from
            // it -- lazily when that iterator reports `is-lazy` (#15305).
            if !attributes.contains_key("__mutsu_array_storage")
                && self.has_user_method(&cn, "iterator")
                && self.class_does_role(&cn, "Iterable")
            {
                return self.array_from_iterable_instance(raw).map(Some);
            }
        }
        if let Some(pairs) = self.quanthash_payload_pairs(raw) {
            return Ok(Some(crate::runtime::coerce_to_array(Value::real_array(
                pairs,
            ))));
        }
        if let Some(items) = self.try_iterable_instance_items(raw)? {
            return Ok(Some(crate::runtime::coerce_to_array(Value::real_array(
                items,
            ))));
        }
        let ValueView::Instance { attributes, .. } = raw.view() else {
            return Ok(None);
        };
        let Some(storage) = attributes
            .as_map()
            .get(crate::symbol::wk::array_storage())
            .cloned()
        else {
            return Ok(None);
        };
        Ok(Some(crate::runtime::coerce_to_array(Value::real_array(
            crate::runtime::utils::value_to_list(&storage),
        ))))
    }

    pub(crate) fn try_iterable_instance_items(
        &mut self,
        iterable: &Value,
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        // `IO::Path::Parts` is `Iterable`, its `iterator` the three part pairs.
        if let Some(pairs) = crate::builtins::method_table::io_path_parts_pairs(iterable) {
            return Ok(Some(pairs));
        }
        // A role-punned instance stores its iterator method in the composed
        // role, not in the wrapped class's method table.  List assignment of
        // such an Iterable (for example `@ = DataFrame`) must therefore use
        // the role dispatch path just like reductions and `for` loops do.
        if let ValueView::Mixin(inner, _) = iterable.view() {
            // A `but`-mixed `Iterable` instance (`Q.new but role {...}`) keeps
            // the wrapped class's own `iterator`, with the mixed value as
            // `self` (#15973).
            let inner_iterable = match inner.view() {
                ValueView::Instance { class_name, .. } => {
                    let cn = class_name.resolve();
                    self.class_does_role(&cn, "Iterable") && self.has_user_method(&cn, "iterator")
                }
                _ => false,
            };
            if self.types.mixin_composes_method(iterable, "iterator") || inner_iterable {
                return self.drive_user_iterator_items(iterable).map(Some);
            }
            return Ok(None);
        }
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = iterable.view()
        else {
            return Ok(None);
        };
        if let Some(items) = self.iterable_payload_items(iterable)? {
            return Ok(Some(items));
        }
        let cn = class_name.as_str().to_string();
        if !self.has_user_method(&cn, "iterator") {
            // A class that composes `Iterable` without declaring its own
            // `iterator` inherits `Any.iterator`, which rakudo defines as
            // `self.list.iterator` — so `does Iterable` plus a `list` method is
            // enough to decompose, with no `iterator` anywhere (Selkie::UI's
            // `ReactiveArray`, which is `does Positional does Iterable` and
            // provides `list`/`AT-POS`/`elems` only). Gated on the Iterable
            // role exactly like the `iterator` route below: a plain class with
            // a `list` method is still one item.
            if self.class_does_role(&cn, "Iterable") && self.has_user_method(&cn, "list") {
                let list =
                    self.try_compiled_method_or_interpret(iterable.clone(), "list", vec![])?;
                return Ok(Some(crate::runtime::utils::value_to_list(&list)));
            }
            return Ok(None);
        }
        // An `is Array`/`is List` subclass is Iterable by inheritance, and its
        // OWN `iterator` override wins over the backing storage exactly as a
        // user method wins anywhere else: `class SortedArray is Array { method
        // iterator() { self.sort.iterator } }` iterates sorted in rakudo.
        // Without such an override the storage is still the answer, so the
        // `has_user_method` gate above is what keeps the ordinary subclass on
        // the `value_to_list` path.
        if !attributes.contains_key(crate::symbol::wk::array_storage())
            && !self.class_does_role(&cn, "Iterable")
        {
            return Ok(None);
        }
        self.drive_user_iterator_items(iterable).map(Some)
    }

    /// Like [`Self::try_iterable_instance_items`], but does not require the
    /// class to compose `Iterable`: Rakudo's `.map` reads `self.iterator` for
    /// any class with its own `iterator`, and `Any.iterator` is
    /// `self.list.iterator` for one with its own `list` (#8547, #13748). `.list`
    /// and `@`-assignment do not extend the same way (measured: `$obj.list` on
    /// such a plain class still yields the instance as one item), so they stay
    /// on [`Self::try_iterable_instance_items`]'s stricter Iterable-role gate.
    /// `for` uses this helper: `for $obj` is one item only because `$obj` is
    /// a Scalar container (rakudo's `.map(:item(iscont(..)))`), so a bare
    /// `for Obj.new` / `for $registry.view` iterates (Game::Entities); so does
    /// `.are`. The method dispatch uses `own_iteration_view` (ADR-11276 §9.148).
    pub(crate) fn try_user_iterator_items(
        &mut self,
        iterable: &Value,
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        if let Some(pairs) = crate::builtins::method_table::io_path_parts_pairs(iterable) {
            return Ok(Some(pairs));
        }
        // A `but`-mixed instance iterates through its `iterator` as the bare
        // instance does, with the mixed value as `self` (#14921).
        if let ValueView::Mixin(inner, _) = iterable.view() {
            let inner_class = match inner.view() {
                ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
                _ => None,
            };
            if self.types.mixin_composes_method(iterable, "iterator")
                || inner_class.is_some_and(|cn| self.has_user_method(&cn, "iterator"))
            {
                return self.drive_user_iterator_items(iterable).map(Some);
            }
            return Ok(None);
        }
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = iterable.view()
        else {
            return Ok(None);
        };
        // An `is Array`/`is List` subclass's own iterator override is driven
        // by `positional_subclass_iteration_source` instead.
        if attributes.contains_key(crate::symbol::wk::array_storage()) {
            return Ok(None);
        }
        if let Some(items) = self.iterable_payload_items(iterable)? {
            return Ok(Some(items));
        }
        if let Some(pairs) = self.quanthash_payload_pairs(iterable) {
            return Ok(Some(pairs));
        }
        let cn = class_name.as_str().to_string();
        if !self.has_user_method(&cn, "iterator") {
            // The inherited `Any.iterator` is `self.list.iterator`, so a class
            // that declares only `list` iterates it, `Iterable` or not
            // (measured against Rakudo 2026.09: `for WithList.new` runs once
            // per element, #13748; ADR-11276 §9.148).
            if self.has_user_method(&cn, "list") {
                let list =
                    self.try_compiled_method_or_interpret(iterable.clone(), "list", vec![])?;
                return Ok(Some(crate::runtime::utils::value_to_list(&list)));
            }
            return Ok(None);
        }
        self.drive_user_iterator_items(iterable).map(Some)
    }

    /// The weights of an instance of a `Set`, `Bag` or `Mix` subclass as pairs,
    /// which `for` and an array assignment read, unless the class has its own
    /// `iterator` (#23644).
    // Cost: O(n), n = the elements; O(1) for any other value.
    fn quanthash_payload_pairs(&mut self, iterable: &Value) -> Option<Vec<Value>> {
        let weights = crate::builtins::native_base::quanthash_payload(iterable)?;
        let own_iterator = matches!(iterable.view(), ValueView::Instance { class_name, .. }
            if self.has_user_method(&class_name.resolve(), "iterator"));
        (!own_iterator).then(|| crate::runtime::utils::value_to_list(&weights))
    }

    /// The elements of an instance of a `Seq` or `Range` subclass: the value
    /// it carries, read through the base type's own `list`. Iteration (`for`,
    /// `map`, `@`-assignment) reads `self.iterator`, never a `list` the subclass
    /// declares -- that one answers an explicit `.list` only (#16013); a
    /// subclass with its own `iterator` is iterated through it (#15353).
    // Cost: O(n), n = the sequence's elements.
    fn iterable_payload_items(
        &mut self,
        iterable: &Value,
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        if !crate::builtins::native_base::has_iterable_payload(iterable) {
            return Ok(None);
        }
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = iterable.view()
        else {
            return Ok(None);
        };
        let cn = class_name.resolve();
        if self.has_user_method(&cn, "iterator") {
            return Ok(None);
        }
        let payload = {
            let map = attributes.as_map();
            map.get(crate::builtins::native_base::RANGE_PAYLOAD)
                .or_else(|| map.get(crate::builtins::native_base::SEQ_PAYLOAD))
                .cloned()
        };
        let Some(payload) = payload else {
            return Ok(None);
        };
        let list = self.try_compiled_method_or_interpret(payload, "list", vec![])?;
        Ok(Some(crate::runtime::utils::value_to_list(&list)))
    }

    /// Drain a value's user-defined `iterator` method into its elements.
    pub(crate) fn drive_user_iterator_items(
        &mut self,
        iterable: &Value,
    ) -> Result<Vec<Value>, RuntimeError> {
        self.drive_user_iterator_items_upto(iterable, None)
    }

    /// The `Iterator` a user class's `iterator` method answers for `iterable`
    /// (with the mixed value as `self` under a `but` mixin).
    // Cost: O(1) plus the user `iterator` method's own cost.
    pub(crate) fn user_iterator_of(&mut self, iterable: &Value) -> Result<Value, RuntimeError> {
        Ok(
            if matches!(iterable.view(), ValueView::Mixin(..))
                && self.is_iterator_sequence_instance(iterable)
            {
                self.call_user_iterator_on_mixin(iterable)?
            } else if matches!(iterable.view(), ValueView::Mixin(..))
                && !self.types.mixin_composes_method(iterable, "iterator")
            {
                // Only the wrapped class declares `iterator` (`Q.new but role {...}`):
                // run it with the mixed value as `self` (#15973).
                self.call_user_iterator_on_mixin(iterable)?
            } else if let Some(result) =
                self.dispatch_mixin_method_call(iterable, "iterator", Vec::new())
            {
                result?
            } else {
                self.try_compiled_method_or_interpret(iterable.clone(), "iterator", vec![])?
            },
        )
    }

    /// [`Self::drive_user_iterator_items`] that stops pulling after `limit`
    /// items (`None` pulls to `IterationEnd`): a consumer that needs only a
    /// prefix (`.head(3)`) must not drain an endless iterator (#15081).
    // Cost: O(min(n, limit)) pull-one calls, n = items the iterator yields.
    pub(crate) fn drive_user_iterator_items_upto(
        &mut self,
        iterable: &Value,
        limit: Option<usize>,
    ) -> Result<Vec<Value>, RuntimeError> {
        // The class's own `iterator` of a `but`-mixed `does Sequence` instance
        // runs with the mixed value as `self`; the `Sequence` role's `iterator`
        // would wrap the instance (#14921).
        let iterator = self.user_iterator_of(iterable)?;
        self.drive_iterator_value_items_upto(iterator, limit)
            .map(|(items, _)| items)
    }

    /// Pull every item out of `iterator` (a user `Iterator` instance) via
    /// `pull-one` until `IterationEnd`; also returns the advanced iterator so a
    /// caller that owns it can store the moved cursor back.
    // Cost: O(n) pull-one calls, n = items yielded.
    pub(crate) fn drive_iterator_value_items(
        &mut self,
        iterator: Value,
    ) -> Result<(Vec<Value>, Value), RuntimeError> {
        self.drive_iterator_value_items_upto(iterator, None)
    }

    /// [`Self::drive_iterator_value_items`] that stops after `limit` items
    /// (`None`: until `IterationEnd`); the advanced iterator comes back, so the
    /// unread rest stays available.
    // Cost: O(min(n, limit)) pull-one calls, n = items yielded.
    pub(crate) fn drive_iterator_value_items_upto(
        &mut self,
        iterator: Value,
        limit: Option<usize>,
    ) -> Result<(Vec<Value>, Value), RuntimeError> {
        // Drive `pull-one` through a temp *variable*, not a bare value: a user
        // `Iterator` instance keeps its cursor in its own attributes, and an
        // Instance value clone deep-copies those, so calling `pull-one` on a
        // fresh clone each step would restart from the first element forever.
        // The by-name mut path writes the advanced iterator back to the temp
        // slot so the next `pull-one` sees the moved cursor.
        let tmp = "$__mutsu_for_iterable_iter";
        let saved = self.get_env_with_main_alias(tmp);
        self.set_env_with_main_alias(tmp, iterator);
        let mut items = Vec::new();
        let result = loop {
            if limit.is_some_and(|l| items.len() >= l) {
                break Ok(());
            }
            let cur = self.get_env_with_main_alias(tmp).unwrap_or(Value::NIL);
            let val = match self.call_method_mut_with_values(tmp, cur, "pull-one", vec![]) {
                Ok(v) => v,
                Err(e) => break Err(e),
            };
            if val.is_iteration_end() {
                break Ok(());
            }
            items.push(val);
        };
        let advanced = self.get_env_with_main_alias(tmp).unwrap_or(Value::NIL);
        match saved {
            Some(v) => self.set_env_with_main_alias(tmp, v),
            None => {
                self.env_mut().remove(tmp);
            }
        }
        result?;
        Ok((items, advanced))
    }
}

/// [`crate::runtime::Interpreter::for_streams_map_grep`] for a cached `.map`/`.grep` List
/// (`$seq.list`, #21063). Its elements are the callback's values, not
/// containers of the source variable, and the List keeps what the loop
/// pulls, so a source-variable loop streams it too.
// Cost: O(1).
fn for_streams_cached_map_grep(spec: &ForLoopSpec) -> bool {
    !spec.threaded && !spec.do_writeback && !spec.kv_mode && !spec.zero_positional_params
}

/// Whether `iterable` is a cached, not-yet-finished `.map`/`.grep` List.
// Cost: O(1).
fn is_cached_map_grep_list(iterable: &Value) -> bool {
    matches!(iterable.view(), ValueView::Seq(body) if body.is_cached_map_grep_source())
}

/// Whether `for` iterates `iterable` in place (`ForItemIter::Live`): a
/// plain, non-itemized Array with ordinary storage, bound one element per
/// iteration by a sequential loop. Every other shape keeps the
/// materialized item list — a multi-parameter or threaded loop needs it,
/// an itemized Array is a single item, a shaped Array iterates its
/// leaves, a lazy one must stay lazy, and a native-storage one decodes.
// Cost: O(1).
fn for_iterates_array_in_place(spec: &ForLoopSpec, iterable: &Value) -> bool {
    !spec.threaded
        && !spec.chunks_items()
        && spec.arity <= 1
        && (spec.autothread_params == 0 || spec.do_writeback && crate::vm::has_lazy_tail(iterable))
        && !spec.zero_positional_params
        && !spec.scalar_list_source
        && spec.multi_param_names.is_empty()
        && crate::runtime::Interpreter::for_source_reads_in_place(iterable)
}

/// The element containers of an `is Array` subclass instance with no
/// `iterator` override of its own (#10350): its elements ARE the backing
/// `__mutsu_array_storage` array's slots, so `for` binds those slots —
/// `$_ = 5 for @f` writes `@f`, as the inherited `Array.iterator` does in
/// rakudo. The same promotion `@a.values` hands out; `None` for any other
/// value (and for an `is List` subclass, whose storage is not promotable).
// Cost: O(n), n = the storage's element count (one idempotent promotion
// per element).
fn array_subclass_element_cells(iterable: &Value) -> Option<Vec<Value>> {
    let ValueView::Instance { attributes, .. } = iterable.view() else {
        return None;
    };
    let storage = attributes
        .as_map()
        .get(crate::symbol::wk::array_storage())?
        .deref_container();
    crate::runtime::Interpreter::array_element_cells(&storage)
}

/// The element containers of a shaped array, in iteration order (`my \p =
/// @shaped; .++ for p`, `for $shaped[] { $_ = 0 }`). `None` for any other value,
/// and for a native array.
// Cost: O(E * d), E = elements, d = dimensions; O(1) for another value.
fn shaped_array_cells(iterable: &Value) -> Option<Vec<Value>> {
    use crate::value::shaped_array;
    let shape = shaped_array::shaped_array_shape(iterable)?;
    if shape.len() == 1 {
        return crate::runtime::Interpreter::array_element_cells(iterable);
    }
    (0..shape.iter().product())
        .map(|at| shaped_array::shaped_array_leaf_cell(iterable, at))
        .collect()
}

/// Whether `iterable` yields its items without a container around each, except
/// those that carry one themselves.
// Cost: O(1).
fn holds_values_only(iterable: &Value) -> bool {
    match iterable.view() {
        ValueView::Array(_, kind) => kind.is_immutable_list(),
        ValueView::Seq(_) | ValueView::Slip(_) | ValueView::LazyList(_) => true,
        _ => iterable.is_range(),
    }
}
