use super::vm_control_ops::ForLoopSpec;
use super::*;
use crate::opcode::{CompiledCode, CompiledFns};

/// What one hyper/race worker batch hands back: its interpreter (none for a
/// batch whose worker panicked), the batch result, and the stdout / stderr it
/// produced.
type HyperBatchOut = (
    Option<crate::runtime::Interpreter>,
    Result<Vec<Value>, RuntimeError>,
    String,
    String,
);

impl Interpreter {
    /// Give every plain scalar lexical the body of a threaded `for` names a
    /// shared cell before the batch threads copy the frame's locals
    /// (ADR-16595 rule 2). Without one each batch writes its own copy of the
    /// scalar and the merge keeps a single batch's value, so a
    /// `Lock.protect: { $n++ }` in the body lost all but one batch's updates.
    // Cost: O(b + l), b = ops of the loop body, l = locals of the frame.
    fn box_threaded_body_scalars(
        &mut self,
        code: &CompiledCode,
        body_start: usize,
        loop_end: usize,
    ) {
        for idx in code.threaded_body_shared_slots(body_start, loop_end) {
            let Some(name) = code.locals.get(idx).cloned() else {
                continue;
            };
            if name.starts_with(['@', '%', '&']) || !crate::env::is_plain_user_lexical(&name) {
                continue;
            }
            let cur = &self.locals[idx];
            if cur.is_container_ref()
                || (!cur.is_any_type_object()
                    && matches!(
                        cur.view(),
                        ValueView::Sub(..)
                            | ValueView::Proxy { .. }
                            | ValueView::Seq(..)
                            | ValueView::HyperSeq(..)
                            | ValueView::RaceSeq(..)
                            | ValueView::Slip(..)
                    ))
            {
                continue;
            }
            let container = cur.clone().into_container_ref();
            self.register_container_cell_constraint_for_name(&container, &name);
            self.mark_fresh_cell_declared_untyped(&container, &name);
            self.locals[idx] = container.clone();
            self.env_mut().insert(name, container);
        }
    }

    /// Parallel `hyper for` / `race for`: split the item list into batches,
    /// run the compiled body on a cloned interpreter per batch, concatenate
    /// collected results in input order.
    pub(super) fn exec_threaded_for_loop(
        &mut self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        items: &[Value],
        body_start: usize,
        loop_end: usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        // A `last` or `return` in the body controls the enclosing loop/routine,
        // not merely the worker batch that happens to encounter it.  Submitted
        // batches cannot retract work that has already started, so preserve the
        // sequential control-flow semantics for such bodies.  This deliberately
        // also catches a nested-loop control op: losing parallelism there is safe,
        // while guessing which loop a labelled control targets is not.
        let has_nonlocal_control = code.ops[body_start..loop_end].iter().any(|op| {
            matches!(
                op,
                OpCode::Last(_) | OpCode::Return | OpCode::ReturnFromNonRoutine(..)
            )
        });
        if has_nonlocal_control {
            return self
                .exec_for_loop_body(
                    code,
                    spec,
                    items,
                    None,
                    body_start,
                    loop_end,
                    compiled_fns,
                    0,
                )
                .map(|_| ());
        }
        if items.is_empty() {
            return self
                .exec_for_loop_body(
                    code,
                    spec,
                    items,
                    None,
                    body_start,
                    loop_end,
                    compiled_fns,
                    0,
                )
                .map(|_| ());
        }
        let arity = spec.arity.max(1) as usize;
        let n_iters = items.len().div_ceil(arity);
        let degree = hyper_worker_degree(n_iters);
        let iters_per_batch = n_iters.div_ceil(degree);
        let batch_size = iters_per_batch.saturating_mul(arity).max(arity);
        let batches: Vec<Vec<Value>> = items
            .chunks(batch_size)
            .map(|chunk| chunk.to_vec())
            .collect();
        self.box_threaded_body_scalars(code, body_start, loop_end);
        let locals_snapshot = self.locals.to_vec();
        type ThreadResult = (Result<Vec<Value>, RuntimeError>, Vec<Value>, String, String);
        let mut batch_results: Vec<ThreadResult> = Vec::with_capacity(batches.len());
        let collect = spec.collect;
        let mut handles = Vec::with_capacity(batches.len());
        for batch in batches {
            let task_code = code.clone();
            let task_spec = spec.clone();
            let task_fns = compiled_fns.clone();
            // The for-loop body is the enclosing frame's bytecode, so
            // GetLocal slots must exist. A fork starts a fresh frame for
            // `start {}` / Promise workers; copy the current locals (and
            // upvalues) so the body can run there.
            let task_locals = locals_snapshot.clone();
            let task_upvalues = self.upvalues.clone();
            // Joined hyper/race fan-out belongs on the elastic worker pool
            // (ADR-0020 §3.6), not on one fresh OS thread per batch.
            handles.push(self.cue_on_worker_joinable(move |mut vm| {
                vm.locals.install_root_frame(&task_locals);
                vm.upvalues = task_upvalues;
                let run = crate::vm::guard_worker_panic(|| {
                    vm.exec_for_loop_body(
                        &task_code, &task_spec, &batch, None, body_start, loop_end, &task_fns, 0,
                    )?;
                    let collected = if collect {
                        match vm.stack.pop() {
                            Some(v) => match v.view() {
                                ValueView::Array(items, _) => items.to_vec(),
                                _ => vec![v],
                            },
                            None => Vec::new(),
                        }
                    } else {
                        Vec::new()
                    };
                    Ok(collected)
                });
                let wlocals = vm.locals.to_vec();
                let output = vm.io.take_output();
                let stderr = vm.io.take_stderr_output();
                (run, wlocals, output, stderr)
            }));
        }
        for handle in handles {
            let joined = crate::gc::block_quiescent(|| handle.join()).unwrap_or_else(|_| {
                (
                    Err(RuntimeError::new("thread panicked in race/hyper for")),
                    Vec::new(),
                    String::new(),
                    String::new(),
                )
            });
            batch_results.push(joined);
        }
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::ThreadJoin, 0);
        let mut all_collected = Vec::with_capacity(items.len());
        let mut first_error: Option<RuntimeError> = None;
        for (batch_result, wlocals, output, stderr) in batch_results {
            self.io.emit_output(&output);
            self.emit_stderr(&stderr);
            match batch_result {
                Ok(vals) => {
                    if first_error.is_none() {
                        all_collected.extend(vals);
                    }
                }
                Err(e) => {
                    if first_error.is_none() {
                        first_error = Some(e);
                    }
                }
            }
            // Last-writer-wins merge of outer lexicals the body assigned
            // (`$saw = True if $*THREAD.id != $main`). Raku tells you not
            // to share mutable state in a hyper/race loop; this is enough
            // for the $*THREAD.id probe and similar flags.
            for (i, val) in wlocals.iter().enumerate() {
                if i < self.locals.len() && *val != locals_snapshot[i] {
                    self.locals[i] = val.clone();
                }
            }
        }
        self.sync_shared_vars_to_env();
        if let Some(e) = first_error {
            return Err(e);
        }
        if collect {
            self.stack.push(Value::array(all_collected));
        }
        Ok(())
    }

    /// Parallel map/grep for HyperSeq/RaceSeq.
    /// Each item is processed in its own thread to support concurrent
    /// operations like `await` inside the map/grep block.
    pub(crate) fn exec_hyper_race_map_grep(
        &mut self,
        items: &[Value],
        block: Value,
        is_map: bool,
        _is_hyper: bool,
        config: Option<(Option<i64>, Option<i64>)>,
    ) -> Result<Vec<Value>, RuntimeError> {
        if items.is_empty() {
            return Ok(Vec::new());
        }
        // For grep with non-callable arguments (Regex, Type, etc.),
        // fall back to sequential smartmatch-based grep.
        let is_callable = matches!(
            block.view(),
            ValueView::Sub(..)
                | ValueView::WeakSub(..)
                | ValueView::Routine { .. }
                | ValueView::Mixin(..)
        );
        if !is_map && !is_callable {
            return self.exec_hyper_grep_smartmatch(items, &block);
        }
        // Cap concurrency. For small lists (<=64 items), give each item its
        // own thread so that inter-item synchronization (e.g. Promises) works.
        // Larger lists use one worker per CPU (not a hard cap of 4, and not
        // a sequential fallback past 1000 items). A `:batch` / `:degree` the
        // user gave (`config`) replaces the matching default: `:batch` is the
        // items per worker task, `:degree` the number of tasks in flight.
        let (user_batch, user_degree) = config.unwrap_or((None, None));
        let degree = if items.len() <= 64 {
            items.len()
        } else {
            hyper_worker_degree(items.len())
        };
        let batch_size = match user_batch {
            Some(b) => usize::try_from(b).unwrap_or(1).max(1),
            None => std::cmp::max(
                1,
                items.len().div_ceil(
                    user_degree.map_or(degree, |d| usize::try_from(d).unwrap_or(1).max(1)),
                ),
            ),
        };
        // A callback of several parameters takes its elements in groups, which
        // no batch splits.
        let group = self.callback_group(Some(&block), !is_map);
        let batch_size = batch_size.next_multiple_of(group);
        let in_flight = user_degree.map(|d| usize::try_from(d).unwrap_or(1).max(1));
        let batches: Vec<Vec<Value>> = items
            .chunks(batch_size)
            .map(|chunk| chunk.to_vec())
            .collect();
        let num_batches = batches.len();
        let mut handles: std::collections::VecDeque<
            crate::runtime::worker_pool::TaskHandle<HyperBatchOut>,
        > = std::collections::VecDeque::with_capacity(num_batches);
        let mut joined: Vec<HyperBatchOut> = Vec::with_capacity(num_batches);
        // The first batch a `last` ended; what later ones produced is dropped.
        let ended = std::sync::Arc::new(std::sync::atomic::AtomicUsize::new(usize::MAX));
        for (batch_no, batch) in batches.into_iter().enumerate() {
            // `:degree` bounds the batches in flight: join the oldest first.
            if let Some(limit) = in_flight {
                while handles.len() >= limit {
                    let handle = handles.pop_front().expect("in flight");
                    joined.push(self.join_hyper_batch(handle));
                }
            }
            let block_clone = block.clone();
            let is_map_flag = is_map;
            // Pooled (ADR-0020 slice 3). Inter-batch synchronization (e.g.
            // Promises between items) still works: the submit-side starvation
            // check gives every batch its own worker, same concurrency as
            // thread-per-batch. Workers keep the large user-code stack.
            let ended = std::sync::Arc::clone(&ended);
            handles.push_back(self.cue_on_worker_joinable(move |mut vm| {
                let mut results = Vec::with_capacity(batch.len());
                let mut error: Option<RuntimeError> = None;
                // `next` skips the element, `last` ends the sequence with it.
                let _outer_loops =
                    crate::runtime::loop_handler_depth::LoopHandlerGuard::any_label();
                let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::calling(
                    Some(&block_clone),
                );
                for chunk in batch.chunks(group) {
                    if error.is_some() {
                        break;
                    }
                    // Route the per-item user-code call through the same
                    // panic->X::AdHoc boundary that `start{}`/Promise workers use
                    // (`guard_worker_panic`). Without it, a Rust panic raised by
                    // user code in this batch thread only surfaces as a generic
                    // "Thread panicked in hyper/race" at `join()` and leaks the raw
                    // Rust panic message to stderr; the guard converts it into a
                    // catchable X::AdHoc and suppresses the default backtrace dump,
                    // making worker panic handling uniform across all spawn sites.
                    let call_result = crate::vm::guard_worker_panic(|| {
                        // A Str-keyed Pair element is one positional argument,
                        // not a named one (`pair_as_positional`, as `map`).
                        vm.call_until_no_redo(|vm| {
                            vm.vm_call_on_value(
                                block_clone.clone(),
                                chunk
                                    .iter()
                                    .map(crate::runtime::utils::pair_as_positional)
                                    .collect(),
                                None,
                            )
                        })
                    });
                    match call_result {
                        Ok(val) => {
                            if is_map_flag {
                                // Result Seqs are reified after the join (see
                                // `reify_hyper_map_result`): a sibling item may
                                // still be reading a Seq this block returned
                                // (`$s .= grep(...)` hands back the Seq it
                                // stored in `$s`), and reifying it here would
                                // race that read.
                                if let ValueView::Slip(s) = val.view() {
                                    results.extend(s.iter().cloned());
                                } else {
                                    results.push(val);
                                }
                            } else if val.truthy() {
                                results.push(match chunk {
                                    [item] if group == 1 => item.clone(),
                                    _ => Value::array(chunk.to_vec()),
                                });
                            }
                        }
                        Err(e) if e.is_own_next() || e.is_own_last() => {
                            let last = e.is_own_last();
                            if is_map_flag && let Some(value) = e.return_value {
                                results.push(value);
                            }
                            if last {
                                ended.fetch_min(batch_no, std::sync::atomic::Ordering::AcqRel);
                                break;
                            }
                        }
                        Err(e) => {
                            error = Some(e);
                        }
                    }
                }
                let output = vm.io.take_output();
                let stderr = vm.io.take_stderr_output();
                let final_result = match error {
                    Some(e) => Err(e),
                    None => Ok(results),
                };
                (Some(vm), final_result, output, stderr)
            }));
        }
        let mut all_results = Vec::with_capacity(items.len());
        let mut first_error: Option<RuntimeError> = None;
        for handle in handles {
            joined.push(self.join_hyper_batch(handle));
        }
        let ended = ended.load(std::sync::atomic::Ordering::Acquire);
        for (batch_no, (thread_interp, batch_result, output, stderr)) in
            joined.into_iter().enumerate()
        {
            self.io.emit_output(&output);
            self.emit_stderr(&stderr);
            // Shared vars are synced through the shared Arc<RwLock<>>
            drop(thread_interp);
            if batch_no > ended {
                continue;
            }
            match batch_result {
                Ok(results) => {
                    if first_error.is_none() {
                        all_results.extend(results);
                    }
                }
                Err(e) => {
                    if first_error.is_none() {
                        first_error = Some(e);
                    }
                }
            }
        }
        // GC safepoint (§9.2a `thread_join`): the hyper/race join-merge
        // boundary — every batch worker has joined, its results are owned here.
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::ThreadJoin, 0);
        // Sync any shared variable updates from threads back to our env
        self.sync_shared_vars_to_env();
        if is_map && first_error.is_none() {
            for val in &mut all_results {
                if let Err(e) = self.reify_hyper_map_result(val) {
                    first_error = Some(e);
                    break;
                }
            }
        }
        if let Some(e) = first_error {
            return Err(e);
        }
        Ok(all_results)
    }

    /// One parallel step of a lazy `.hyper` / `.race` map/grep stage (#14421):
    /// pull up to `degree x batch` source elements on this thread, run the
    /// stage over them on the worker pool (`degree` batches of `batch` in
    /// flight, results in source order, which `race` may also use), and append
    /// what came out to the list's cache. How far ahead the source is read is
    /// unspecified in Raku; the pull is bounded by `degree x batch`, never
    /// unbounded. Answers `false` when the stage is not a plain callable
    /// map/grep, so the caller takes the serial path.
    // Cost: O(degree x batch) source pulls and callback calls per step, run
    // `degree` at a time.
    pub(super) fn lazy_pipe_parallel_step(
        &mut self,
        list: &LazyList,
    ) -> Result<bool, RuntimeError> {
        use crate::value::HyperKind;
        let kind = list.hyper_kind();
        if kind == HyperKind::Plain {
            return Ok(false);
        }
        let (source, func, is_grep, source_idx, plain) = {
            let spec = list.lazy_pipe.as_ref().unwrap().lock().unwrap();
            (
                spec.source.clone(),
                spec.func.clone(),
                spec.is_grep,
                spec.source_idx,
                spec.index_transform.is_none() && spec.adaptor.is_none(),
            )
        };
        let callable = matches!(
            func.view(),
            ValueView::Sub(..)
                | ValueView::WeakSub(..)
                | ValueView::Routine { .. }
                | ValueView::Mixin(..)
        );
        if !plain || !callable {
            return Ok(false);
        }
        let (batch, degree) = list.hyper_config().unwrap_or((None, None));
        let batch = batch.map_or(64, |b| b.max(1));
        let degree = degree.map_or_else(
            || {
                std::thread::available_parallelism()
                    .map(|c| c.get() as i64)
                    .unwrap_or(4)
            },
            |d| d.max(1),
        );
        let group = self.callback_group(Some(&func), is_grep);
        let window = usize::try_from(batch.saturating_mul(degree))
            .ok()
            .and_then(|window| window.checked_next_multiple_of(group))
            .unwrap_or(usize::MAX);
        let mut items = Vec::new();
        let mut exhausted = false;
        while items.len() < window {
            match self.pull_source_element(&source, source_idx + items.len())? {
                Some(elem) => items.push(elem),
                None => {
                    exhausted = true;
                    break;
                }
            }
        }
        let produced = if items.is_empty() {
            Vec::new()
        } else {
            self.exec_hyper_race_map_grep(
                &items,
                func,
                !is_grep,
                kind == HyperKind::Hyper,
                Some((Some(batch), Some(degree))),
            )?
        };
        {
            let mut spec = list.lazy_pipe.as_ref().unwrap().lock().unwrap();
            spec.source_idx = source_idx + items.len();
            spec.done |= exhausted;
        }
        list.cache
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .get_or_insert_with(Vec::new)
            .extend(produced);
        Ok(true)
    }

    /// Join one hyper/race worker batch (STW-aware: blocked on a worker join
    /// is quiescent for the GC); a panicked worker is an error result.
    // Cost: O(1) plus the wait for the batch.
    fn join_hyper_batch(
        &mut self,
        handle: crate::runtime::worker_pool::TaskHandle<HyperBatchOut>,
    ) -> HyperBatchOut {
        crate::gc::block_quiescent(|| handle.join()).unwrap_or_else(|_| {
            (
                None,
                Err(RuntimeError::new("Thread panicked in hyper/race")),
                String::new(),
                String::new(),
            )
        })
    }

    /// Reify one `.hyper.map` callback result on the joining thread. A
    /// callback returning a finite lazy `.map`/`.grep` pipe must reify — the
    /// wrapped HyperSeq's downstream `.flat`/`for` use static readers that
    /// cannot force a nested pipe. Same for a callback returning a deferred
    /// `.map` Seq (ADR-0058's `SeqSource::MapGrep`): the HyperSeq is eager by
    /// construction and this is the last place with a VM to run it in. A Seq
    /// another consumer already took is left as it is: rakudo does not touch
    /// a map callback's result Seq either.
    // Cost: O(n) for the n elements the result pipe produces, O(1) otherwise.
    fn reify_hyper_map_result(&mut self, val: &mut Value) -> Result<(), RuntimeError> {
        if let Err(e) = self.reify_map_grep_seq(val)
            && !matches!(val.view(), ValueView::Seq(b) if b.is_consumed())
        {
            return Err(e);
        }
        *val = self.reify_finite_pipe_value(val.clone())?;
        Ok(())
    }

    /// Sequential grep using smartmatch for non-callable matchers.
    fn exec_hyper_grep_smartmatch(
        &mut self,
        items: &[Value],
        matcher: &Value,
    ) -> Result<Vec<Value>, RuntimeError> {
        let mut results = Vec::with_capacity(items.len());
        for item in items {
            if self.try_match_element(item, matcher)? {
                results.push(item.clone());
            }
        }
        Ok(results)
    }
}

/// Worker count for a hyper/race op over `n` iterations: one worker per
/// item for tiny lists (so inter-item `await` still sees a peer thread),
/// otherwise `available_parallelism` (at least 1).
fn hyper_worker_degree(n: usize) -> usize {
    if n == 0 {
        return 1;
    }
    let cores = std::thread::available_parallelism()
        .map(|c| c.get())
        .unwrap_or(4)
        .max(1);
    n.min(cores)
}
