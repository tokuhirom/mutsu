use super::*;
use crate::runtime::utils::is_dynamic_name;

/// Whether the env entry with the name of slot `i` of a `gather` body is
/// another variable than the slot's: an enclosing one, or one of the body's
/// own scopes, that the slot's declaration in a nested block hides
/// (`gather { { my $x = 5 }; take $x }`). The two do not mirror each other.
// Cost: O(f + s), f = the enclosing variables hidden this way (almost always
// none), s = slots of the name (almost always one).
pub(super) fn slot_hides_env_variable(cc: &CompiledCode, i: usize) -> bool {
    cc.local_sym(i).is_some_and(|sym| {
        cc.forced_free_var_syms.contains(&sym)
            || cc
                .local_slots_of(sym)
                .iter()
                .any(|&slot| (slot as usize) < i)
    })
}

impl Interpreter {
    /// Make the running code the compunit a `gather` was written in for the
    /// duration of one pull or force: a `gather` returned from a module names
    /// what that module imported (`take KK` for a constant the module `use`d),
    /// though the forcing frame belongs to a caller that never imported it.
    /// Hands back what [`Self::leave_gather_defining_unit`] restores.
    // Cost: O(1).
    pub(crate) fn enter_gather_defining_unit(
        &mut self,
        list: &LazyList,
    ) -> (usize, Option<(Option<Value>, crate::symbol::Symbol)>) {
        let defining_unit = list.origin.as_ref().map(|origin| origin.defining_unit);
        let saved = defining_unit.map(|unit| self.enter_source_file_sym(unit));
        let frame_len = self.routine_stack().len();
        if let Some(unit) = defining_unit {
            self.push_gather_body_frame(unit);
        }
        (frame_len, saved)
    }

    /// Undo [`Self::enter_gather_defining_unit`].
    // Cost: O(1).
    pub(crate) fn leave_gather_defining_unit(
        &mut self,
        scope: (usize, Option<(Option<Value>, crate::symbol::Symbol)>),
    ) {
        self.truncate_routine_stack(scope.0);
        self.leave_source_file(scope.1);
    }

    /// The first `needed` elements of `list` (fewer when it runs out).
    // Cost: O(needed) for the copy, plus whatever producing the missing
    // elements costs.
    pub(super) fn force_lazy_list_vm_n_inner(
        &mut self,
        list: &LazyList,
        needed: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        self.force_lazy_list_vm_window_inner(list, 0, needed)
    }

    /// Elements `from..needed` of `list` (clamped to what it produces):
    /// fill the cache to `needed`, then copy only the window.
    // Cost: O(needed - from) for the copy, plus whatever producing the
    // missing elements costs.
    pub(super) fn force_lazy_list_vm_window_inner(
        &mut self,
        list: &LazyList,
        from: usize,
        needed: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        if let Some(items) = list.cached_window(from, needed) {
            return Ok(items);
        }
        // Held until the window is copied: a running body has the cache.
        let _producing = list.claim_producer().map_err(RuntimeError::new)?;
        match self.fill_lazy_list_vm_n(list, needed)? {
            Some(items) => Ok(items.get(from..).map(<[Value]>::to_vec).unwrap_or_default()),
            None => Ok(list.cache_window(from, needed)),
        }
    }

    /// Make `list.cache` hold at least `needed` elements, or every element
    /// when the list has fewer. Answers `None` when the result is in the
    /// cache, and `Some(items)` for the two shapes whose result is not
    /// cache-backed (a `WALK` list, the interpreter prefix bridge) — the
    /// caller then reads that vector instead.
    ///
    /// Returning nothing in the cache-backed case is the point (#10780): a
    /// `for` loop pulls one element per iteration, and copying the whole
    /// reified prefix back on every pull made it quadratic.
    // Cost: O(1) amortized per newly produced element, plus the per-element
    // cost of the producer (user code for a gather or a map/grep pipe).
    fn fill_lazy_list_vm_n(
        &mut self,
        list: &LazyList,
        needed: usize,
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        crate::runtime::utils::refuse_permutations(list)?;
        // Check cache first
        {
            let cache = list.cache.lock().unwrap();
            if let Some(cached) = cache.as_ref()
                && cached.len() >= needed
            {
                return Ok(None);
            }
        }
        // A list with no generator (`(5,).lazy`, `lazy <b c d>`) is exactly
        // its cache, however short; running its empty body through the
        // prefix bridge below answered `()` and lost the elements (#10918).
        if list.is_cache_only() {
            return Ok(None);
        }

        // A triangle reduce (`[\op] SOURCE`) produces its elements through its
        // own accumulator walk, not through any of the pull shapes below —
        // `force_lazy_list_vm_inner` already routes the unbounded force here,
        // and a BOUNDED pull (`.head(n)`) must do the same or it reads an
        // empty cache and answers `()`.
        if list.scan_spec.is_some() {
            self.fill_scan_lazy_list(list, needed)?;
            return Ok(None);
        }

        // Lazy `WALK(method)()`: invoke the next MRO-level candidate(s) on demand,
        // one method call per pulled element (Rakudo's lazy WALK semantics).
        if list.walk_pending.is_some() {
            return self.force_walk_pending(list, needed).map(Some);
        }

        // Lazy `IO::CatHandle.lines` / `.handles`: pull the next line / handle
        // from the live cat instance on demand.
        if list.cat_pull.is_some() {
            self.fill_cat_pull(list, needed)?;
            return Ok(None);
        }

        // For sequence-spec lazy lists, generate more elements on demand
        if let Some(ref spec) = list.sequence_spec {
            crate::vm::vm_helpers_junction::fill_sequence_cache(list, spec, needed);
            return Ok(None);
        }

        // For infinite closure-based sequences (`1, 1, * + * ... *`), re-invoke
        // the generator closure over the growing history to produce elements on
        // demand, so an unbounded sequence stays lazy instead of truncating to
        // its eager prefix.
        if list.closure_seq.is_some() {
            self.fill_closure_sequence(list, needed)?;
            return Ok(None);
        }

        // Lazy map/grep pipeline: pull from the source and apply the stage on
        // demand (one source element at a time), so an infinite source stays
        // lazy instead of materializing.
        if list.lazy_pipe.is_some() {
            self.fill_lazy_pipe(list, needed)?;
            return Ok(None);
        }

        // Check if coroutine is finished (body completed, all elements produced)
        if let Some(ref coro_mutex) = list.coroutine {
            let mut coro = coro_mutex.lock().unwrap();
            if coro.finished {
                // Body is done; whatever we have cached is the whole list.
                return Ok(None);
            }
            // The body died after the values cached so far.
            if let Some(error) = coro.dies_with.take() {
                coro.finished = true;
                let error = error
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .take();
                return error.map_or(Ok(None), Err);
            }
        }

        // A pull from inside this gather's own running body.
        if let Some(prefix) = self.async_state.reentrant_gather_pull(list, needed) {
            return prefix.map(Some);
        }

        // Need compiled code
        let (cc, fns) = match (&list.compiled_code, &list.compiled_fns) {
            (Some(cc), Some(fns)) => (cc.clone(), fns.clone()),
            _ => {
                // Fall back to interpreter prefix bridge
                return self.force_lazy_list_prefix_bridge(list, needed).map(Some);
            }
        };

        // RAII (`MarkContextGuard`,
        // `todo/deep/mark-context-flags-leak-across-live-call-boundary.md`):
        // this inline exec is another call boundary that runs a callee's
        // compiled body (fresh or resumed) without going through
        // `vm_run_loop.rs`'s nested-run save/restore -- isolate the "mark
        // context" one-shot flag family so a caller's pending `:=` mark does
        // not leak into the gather body's own vardecl/store opcodes.
        let _mark_context_guard = crate::vm::vm_call_state_guard::MarkContextGuard::new(self);
        // Save current Interpreter state
        // The puller's env is restored exactly as it was (plus the body's
        // merged-back writes), so it is saved as its chain -- an `Arc` clone --
        // not flattened: `clone_env` collapsed a scoped chain into one fresh
        // map, which then became the puller's env. Every pull copied the whole
        // program/module scope and left every per-tier memo (the closure
        // capture's `Tier::capture_sys`) cold, so a closure made after a pull
        // rebuilt it over every name in scope (#19352).
        crate::vm::vm_stats::record_clone_env();
        let saved_env = self.env().clone();
        let saved_locals_base = self.locals.push_frame(0);
        let entry_given_depth = self.topic_state.inline_given_scopes.len();
        let saved_stack = std::mem::take(&mut self.stack);
        // See the matching comment in `force_lazy_list_vm_inner`: this inline
        // exec bypasses closure dispatch, and `LazyList` has no upvalue array
        // of its own, so reset to empty for the duration (the fallback
        // by-name env read is always correct here, since the gather body's
        // captures are reachable through the scoped/resumed env below).
        let upvalues = std::mem::take(&mut self.upvalues);

        // Each gather instance is its own state-variable scope (a fresh block
        // clone per `gather` evaluation): install its id so `state`
        // declarations in the body cannot collide with a sibling gather's
        // separately-compiled (ip-identical) body.
        let saved_state_scope = self.lexicals.state_scope_id.get();
        let gather_scope_id = list
            .coroutine
            .as_ref()
            .map(|m| m.lock().unwrap().state_scope_id)
            .unwrap_or(0);
        if gather_scope_id != 0 {
            self.lexicals
                .state_scope_id
                .set(Some(crate::state_scope::StateScopeId::Block(
                    gather_scope_id,
                )));
        }

        let let_mark = self.control.let_saves_len();
        // Determine starting IP and locals from coroutine state or fresh start
        let mut ip;
        let has_prior_state;
        let mut own_dynamics = Vec::new();

        if let Some(ref coro_mutex) = list.coroutine {
            let coro = coro_mutex.lock().unwrap();
            if !coro.finished && (coro.ip > 0 || coro.started) {
                // Resume from saved state
                ip = coro.ip;
                self.locals.refill_from(&coro.locals.clone());
                self.stack = coro.stack.clone();
                self.topic_state
                    .inline_given_scopes
                    .extend(coro.inline_given_scopes.iter().cloned());
                let puller = self.env().clone();
                *self.env_mut() = coro.env.clone();
                self.async_state.gather_for_loop_resume = coro.for_loop_resume.clone();
                self.async_state.suspended_registries = coro.registries.clone();
                self.async_state.suspended_loop_scopes = coro.loop_scopes.clone();
                self.resume_let_saves(&coro.let_saves);
                own_dynamics.clone_from(&coro.own_dynamics);
                self.inherit_resuming_puller_dynamics(&puller, &own_dynamics);
                has_prior_state = true;
            } else {
                // Fresh start (scoped overlay over the gather's captured env; see
                // docs/vm-dual-store.md Slice 6). On suspend the scoped env is
                // saved into the coroutine state and restored on resume (clone
                // preserves overlay+parent+tombstones), so the body's writes
                // accumulate across takes without forking `list.env`.
                ip = 0;
                let puller = self.env().clone();
                *self.env_mut() = crate::env::Env::scoped_child(list.env.flattened());
                self.inherit_puller_dynamics(&puller);
                self.locals.refill_slots(cc.locals.len());
                for (i, name) in cc.locals.iter().enumerate() {
                    if slot_hides_env_variable(&cc, i) {
                        continue;
                    }
                    if let Some(val) = self.env().get_for(name, cc.locals_sym.get(i).copied()) {
                        self.locals[i] = val.clone();
                    }
                }
                self.stack = Vec::new();
                has_prior_state = false;
            }
        } else {
            // Fresh start (no coroutine slot yet)
            ip = 0;
            let puller = self.env().clone();
            *self.env_mut() = crate::env::Env::scoped_child(list.env.flattened());
            self.inherit_puller_dynamics(&puller);
            self.locals.refill_slots(cc.locals.len());
            for (i, name) in cc.locals.iter().enumerate() {
                if slot_hides_env_variable(&cc, i) {
                    continue;
                }
                if let Some(val) = self.env().get_for(name, cc.locals_sym.get(i).copied()) {
                    self.locals[i] = val.clone();
                }
            }
            self.stack = Vec::new();
            has_prior_state = false;
        }

        // Push gather items collector with the take limit
        let saved_gather_len = self.async_state.gather_items_len();
        // A stale deferred-suspension flag from an enclosing pull must not
        // fire this run's first loop boundary.
        self.async_state.gather_suspend_pending = false;

        // If resuming, MOVE the already-cached items into the gather collector
        // so the take_value limit check (and a `:=` self-reference read)
        // accounts for them; they move back into the cache when the run ends.
        // Copying them in and the grown collector back out cost O(cached) per
        // pull, which made a one-element-per-iteration consumer quadratic
        // (#10780).
        let base = saved_locals_base.base();
        let puller = self.gather_puller(saved_env, Some(upvalues), base);
        let already_cached = if has_prior_state {
            let items = list.cache.lock().unwrap().take().unwrap_or_default();
            let len = items.len();
            self.async_state.open_gather(
                list,
                items,
                Some(needed),
                self.control.control_handlers.len(),
                puller,
            );
            len
        } else {
            self.async_state.open_gather(
                list,
                Vec::new(),
                Some(needed),
                self.control.control_handlers.len(),
                puller,
            );
            0
        };
        crate::vm::vm_helpers_lazy_reentrant::set_gather_running_collector(
            list,
            Some(saved_gather_len),
        );
        // The body's own frame counts in the recorded depths below.
        let gather_scope = self.enter_gather_defining_unit(list);
        // Record this pull's VM and interpreter routine depths so `take_value`
        // can detect a take arriving from a NESTED routine call, where
        // suspension is unsound (see the corresponding field docs).
        let saved_pull_depth = self
            .async_state
            .lazy_pull_entry_call_depth
            .replace(self.call_frames.len());
        let saved_routine_depth = self
            .async_state
            .lazy_pull_entry_routine_depth
            .replace(self.lazy_pull_routine_depth());
        let saved_body_dynamics =
            self.async_state
                .gather_body_dynamics
                .replace(super::GatherBodyDynamics {
                    code: cc.ops.as_ptr() as usize,
                    loop_depth: self.topic_state.loop_local_vars.len(),
                    names: own_dynamics,
                });
        let saved_loop_depth = self
            .async_state
            .lazy_pull_entry_loop_depth
            .replace(self.topic_state.loop_local_vars.len());
        // An enclosing multi-take op's deferral belongs to the OUTER pull; this
        // pull's own takes suspend normally.
        let saved_take_defer_to_op_end =
            std::mem::replace(&mut self.async_state.take_defer_to_op_end, false);
        // Likewise a condition-driven loop around the forcing site (a `supply`
        // block's run loop) is not a loop of this body: a take with no loop of
        // its own to defer to suspends at the limit, instead of running the
        // body on past it (#13318).
        let saved_lazy_take_boundary_defer =
            std::mem::replace(&mut self.async_state.lazy_take_boundary_defer, false);

        let saved_chain = self.open_gather_chain(list, &cc, entry_given_depth);

        // Run the compiled code
        let run_fns = fns.as_ref();
        let mut run_result = Ok(());
        let mut body_finished = false;
        let mut suspended = false;

        // A gather handles an unlabeled `last` that leaves its body: the
        // gather ends with what it took so far (#22015).
        let gather_last_guard = crate::runtime::loop_handler_depth::LoopHandlerGuard::new();
        let polls = crate::vm::vm_poll::DispatchPolls::enter(&cc);
        while ip < cc.ops.len() {
            match self.exec_one_ladder_polled(&cc, &mut ip, run_fns, polls, entry_given_depth) {
                Ok(()) => {}
                Err(e) if e.is_last() && e.label.is_none() || e.is_succeed() => {
                    // Also where a clause of the body's own ends it.
                    self.topic_state.set_when_matched(false);
                    ip = cc.ops.len();
                    break;
                }
                Err(e) if e.is_warn() => {
                    if !self.io.warning_suppressed() {
                        self.write_warn_to_stderr(&e.message);
                    }
                    if let Some(v) = e.return_value {
                        self.stack.push(v);
                    }
                    ip += 1;
                    continue;
                }
                // Suspended in a routine the body called: `ip` is the call
                // op (or the loop or `try` around it), run again on resume.
                Err(e) if Self::is_await_park(&e) => {
                    suspended = true;
                    self.async_state.gather_take_return = None;
                    self.stack = self
                        .async_state
                        .task_park
                        .parked_stack
                        .take()
                        .unwrap_or_default();
                    break;
                }
                Err(e)
                    if e.message == crate::runtime::Interpreter::LAZY_GATHER_TAKE_LIMIT_SIGNAL =>
                {
                    // Take limit reached — the gather body yielded.
                    suspended = true;
                    if self.async_state.gather_for_loop_resume.is_some() {
                        // From inside a compound ForLoop op — keep ip here.
                    } else {
                        // ip points to the Take instruction; advance past it.
                        // A `take` called in the middle of an expression
                        // (`10 + take $i`) resumes with the value the call
                        // returns on the stack (#19830).
                        if crate::runtime::start_task::is_take_call(&cc, &cc.ops[ip])
                            && let Some(value) = self.async_state.gather_take_return.take()
                        {
                            self.stack.push(value);
                        }
                        ip += 1;
                    }
                    self.async_state.gather_take_return = None;
                    break;
                }
                Err(e) => {
                    run_result = Err(e);
                    break;
                }
            }
            if self.control.is_halted() {
                break;
            }
        }

        drop(gather_last_guard);
        let parked_calls =
            std::mem::replace(&mut self.async_state.task_park, saved_chain).parked_frames;
        // If we exited the loop normally (ip >= cc.ops.len()), body is finished.
        // One that yielded in its last statement ends with the next pull, which
        // takes back what `temp` saved.
        let ends_later = suspended && self.control.let_saves_len() > let_mark;
        if run_result.is_ok() && ip >= cc.ops.len() && !ends_later {
            body_finished = true;
        }
        if body_finished || run_result.is_err() {
            let value = self.stack.last().cloned();
            self.settle_gather_let_saves(&cc, let_mark, body_finished, value.as_ref());
        }

        self.leave_gather_defining_unit(gather_scope);
        self.async_state.lazy_pull_entry_call_depth = saved_pull_depth;
        self.async_state.lazy_pull_entry_routine_depth = saved_routine_depth;
        self.async_state.lazy_pull_entry_loop_depth = saved_loop_depth;
        let own_dynamics = std::mem::replace(
            &mut self.async_state.gather_body_dynamics,
            saved_body_dynamics,
        )
        .map_or_else(Vec::new, |own| own.names);
        self.async_state.take_defer_to_op_end = saved_take_defer_to_op_end;
        self.async_state.lazy_take_boundary_defer = saved_lazy_take_boundary_defer;
        // A handler or phaser took what the pull asked for and then died: hand
        // the values out first, as rakudo does, which stops at the `take`.
        let mut dies_with = None;
        if self.async_state.gather_suspend_pending
            && let Err(mut e) = run_result
        {
            // Which handlers have run says nothing to those of a later pull.
            e.set_catch_inline_verdict(None);
            e.set_catch_inline_payload(None);
            dies_with = Some(Arc::new(std::sync::Mutex::new(Some(e))));
            run_result = Ok(());
        }
        // The body may finish (or error) with the deferred-suspension flag
        // still set (straight-line takes, last iteration); it must not leak
        // into an unrelated later loop.
        self.async_state.gather_suspend_pending = false;
        // Collect gather items
        let (items, puller) = self.async_state.close_gather(saved_gather_len);
        let (saved_env, saved_upvalues) = self.gather_puller_state(puller);

        // Sync locals back to env, by their pre-interned symbols (this runs
        // once per pull).
        for (i, name) in cc.locals.iter().enumerate() {
            // Each write of a dynamic variable goes to the env, where callees
            // look it up. One whose block is suspended has left the env, and
            // its slot must not put it back there for good.
            // The topic of a block with a slot for it has no name at all, and
            // nested ones would show each other's.
            if slot_hides_env_variable(&cc, i)
                || is_dynamic_name(name)
                || crate::symbol::is_topic_slot_name(name)
            {
                continue;
            }
            let value = self.locals[i].clone();
            match cc.locals_sym.get(i) {
                Some(&sym) => self.env_mut().insert_sym_noting(sym, value),
                None => self.env_mut().insert(name.clone(), value),
            };
        }

        // Save coroutine state before restoring outer env
        if !body_finished && run_result.is_ok() {
            let for_loop_resume = self.async_state.gather_for_loop_resume.take();
            // A resume restores this stack, not the owed record (ADR-20111).
            self.pay_owed_args_from(0);
            let coro_state = GatherCoroutineState {
                ip,
                locals: self.locals.to_vec(),
                stack: self.stack.clone(),
                inline_given_scopes: self.topic_state.inline_given_scopes[entry_given_depth..]
                    .to_vec(),
                env: self.env().clone(),
                finished: false,
                started: true,
                for_loop_resume,
                state_scope_id: gather_scope_id,
                running_collector: None,
                parked_calls,
                registries: std::mem::take(&mut self.async_state.suspended_registries),
                loop_scopes: std::mem::take(&mut self.async_state.suspended_loop_scopes),
                let_saves: self.suspend_let_saves(let_mark),
                own_dynamics,
                dies_with,
            };
            if let Some(ref coro_mutex) = list.coroutine {
                *coro_mutex.lock().unwrap() = coro_state;
            }
            // Note: if list.coroutine is None, we can't save state (shouldn't happen
            // for gather-based lists since we set it up in MakeGather)
        } else if let Some(ref coro_mutex) = list.coroutine {
            let mut coro = coro_mutex.lock().unwrap();
            coro.finished = true;
            coro.running_collector = None;
        }

        // Merge env changes back to outer scope
        let gather_result_env = self.env().clone();
        let initial_env = &list.env;
        let mut merged_env = saved_env.clone();
        // The body's OWN declarations (`my`, `for`-loop params) never merge
        // back: a body loop var shadowing a same-named consumer lexical would
        // otherwise clobber it (see CompiledCode::self_declared_names).
        let body_declared = cc.self_declared_names();
        // The body's writes are all in the env's own overlay: a layered capture
        // (`Env::layered_capture`) keeps its shared system-name layers in a
        // fallback no write reaches, so walking those too would only compare
        // every unchanged system name in scope on every force (#9170).
        for (k, v) in gather_result_env.overlay_iter() {
            // The set probe first: it is O(1), while the consumer probe walks
            // the consumer's chain and, inside a module's closure, every
            // capture fallback on it (#19680).
            if body_declared.contains(k) {
                continue;
            }
            // Nothing to merge for a name the consumer already has this very
            // value under. Every pull lends the body the consumer's dynamic
            // variables, which then differ from the captured ones
            // (`$*ARGFILES`) without the body having written them (#17530).
            if saved_env
                .get_sym(*k)
                .is_none_or(|held| held.same_binding(v))
            {
                continue;
            }
            if let Some(initial) = initial_env.get_sym(*k) {
                // The same heap allocation stringifies the same, so a name the
                // body never rebound skips the render: stringifying a large
                // captured Hash/Array on every force made each pull O(size of
                // every collection in scope) (Math::Sequences A000009).
                if !v.same_binding(initial) && v.to_string_value() != initial.to_string_value() {
                    merged_env.insert_sym(*k, v.clone());
                }
            } else {
                merged_env.insert_sym(*k, v.clone());
            }
        }
        *self.env_mut() = merged_env;
        // Precise (env_dirty-independent) writeback of the gather body's
        // captured-outer writes — see the matching comment in
        // `force_lazy_list_vm_inner`.
        self.coherence
            .record_gather_free_var_writeback(cc.as_ref(), &list.env);

        // Restore Interpreter state
        self.lexicals.state_scope_id.set(saved_state_scope);
        self.unwind_inline_given_scopes(entry_given_depth);
        self.locals.pop_frame(saved_locals_base);
        self.stack = saved_stack;
        self.upvalues = saved_upvalues;

        // The collector is append-only and started from the moved-out cache:
        // on success it is the new cache; on error the cache keeps only what
        // it held before this pull.
        let mut items = items;
        if run_result.is_err() {
            items.truncate(already_cached);
        }
        if run_result.is_ok() || has_prior_state {
            *list.cache.lock().unwrap() = Some(items);
        }
        run_result?;
        Ok(None)
    }

    /// Produce at least `needed` output elements of a lazy `map`/`grep` pipeline
    /// (a `LazyList` carrying a [`crate::value::MapGrepSpec`]).
    ///
    /// Elements are produced by pulling from the stage's source one at a time
    /// and applying the `map`/`grep` callback, accumulating outputs in the
    /// list's cache. A `grep` stage filters (0 or 1 output per source element);
    /// a `map` stage transforms (a `Slip` result contributes multiple). The
    /// source itself may be another lazy pipeline, so chains nest.
    // Cost: O(needed) for the copy, plus the pipe's per-element cost.
    pub(crate) fn force_lazy_pipe(
        &mut self,
        list: &LazyList,
        needed: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        self.fill_lazy_pipe(list, needed)?;
        Ok(list.cache_window(0, needed))
    }

    /// The first `needed` elements of `list`, each as it was when it was
    /// pulled. The block of `(1..Inf).map({ $k = $_ })` answers `$k` itself
    /// every time, and `.head(3)` reads it between two calls: `(1 2 3)`. A
    /// container that still holds the same value is handed on as it is.
    // Cost: as [`Self::force_lazy_pipe`], plus O(1) per element.
    pub(super) fn lazy_prefix_as_pulled(
        &mut self,
        list: &LazyList,
        needed: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        if list.lazy_pipe.is_none() {
            return self.force_lazy_list_vm_n(list, needed);
        }
        let mut pulled = Vec::new();
        while pulled.len() < needed {
            let at = pulled.len();
            let Some(element) = self.force_lazy_list_vm_window(list, at, at + 1)?.pop() else {
                break;
            };
            let held = element
                .is_container_ref()
                .then(|| element.deref_container());
            let bare = held.is_none();
            pulled.push((element, held));
            if bare {
                // A block that answers values: the rest in one go.
                let rest = self.force_lazy_list_vm_window(list, at + 1, needed)?;
                pulled.extend(rest.into_iter().map(|element| (element, None)));
                break;
            }
        }
        Ok(pulled
            .into_iter()
            .map(|(element, held)| match held {
                Some(held) if held != element.deref_container() => held,
                _ => element,
            })
            .collect())
    }

    /// [`Self::force_lazy_pipe`] without the copy: run the pipe until its
    /// cache holds `needed` elements or the source is exhausted.
    // Cost: O(1) amortized per produced element, plus the stage callback.
    pub(super) fn fill_lazy_pipe(
        &mut self,
        list: &LazyList,
        needed: usize,
    ) -> Result<(), RuntimeError> {
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let callback = list
            .lazy_pipe
            .as_ref()
            .map(|pipe| pipe.lock().unwrap_or_else(|e| e.into_inner()).func.clone());
        let _loop_handler =
            crate::runtime::loop_handler_depth::LoopHandlerGuard::calling(callback.as_ref());
        loop {
            // Fast path: enough already cached, or the source is exhausted.
            {
                let cache = list.cache.lock().unwrap();
                let done = list
                    .lazy_pipe
                    .as_ref()
                    .map(|p| p.lock().unwrap().done)
                    .unwrap_or(true);
                if let Some(c) = cache.as_ref()
                    && (c.len() >= needed || done)
                {
                    return Ok(());
                }
            }

            // A lazy list the last `map` callback slipped is read before the
            // callback runs again (#14295).
            let pending = list.lazy_pipe.as_ref().and_then(|p| {
                p.lock()
                    .unwrap_or_else(|e| e.into_inner())
                    .pending_slip
                    .take()
            });
            if let Some((slipped, at)) = pending {
                let elem = self.pull_source_element(&slipped, at)?;
                if let Some(pipe) = list.lazy_pipe.as_ref() {
                    pipe.lock().unwrap_or_else(|e| e.into_inner()).pending_slip =
                        elem.is_some().then(|| (slipped, at + 1));
                }
                if let Some(elem) = elem {
                    list.cache
                        .lock()
                        .unwrap_or_else(|e| e.into_inner())
                        .get_or_insert_with(Vec::new)
                        .push(elem);
                }
                continue;
            }

            // A stateful adaptor stage (`.skip`/`.rotor`/`Z`/`X`/..., #9159)
            // runs its own pull step instead of the map/grep callback.
            if list.lazy_pipe.as_ref().is_some_and(|p| {
                p.lock()
                    .unwrap_or_else(|e| e.into_inner())
                    .adaptor
                    .is_some()
            }) {
                self.step_lazy_adaptor(list)?;
                continue;
            }

            // A lazy `.hyper` / `.race` stage runs a batch window on the worker
            // pool (#14421).
            if self.lazy_pipe_parallel_step(list)? {
                continue;
            }

            // Snapshot the stage so no pipe lock is held across the pull/apply
            // (which may recursively pull from a nested pipe source).
            let (source, func, is_grep, source_idx, index_transform) = {
                let spec = list.lazy_pipe.as_ref().unwrap().lock().unwrap();
                (
                    spec.source.clone(),
                    spec.func.clone(),
                    spec.is_grep,
                    spec.source_idx,
                    spec.index_transform,
                )
            };

            match self.pull_source_element(&source, source_idx)? {
                None => {
                    // Source exhausted: mark done and return what we have.
                    if list.end_pipe_at(source_idx) {
                        return Ok(());
                    }
                }
                Some(elem) if index_transform.is_some() && !is_grep => {
                    // `.pairs`/`.antipairs`/`.kv` over a lazy source: emit the
                    // index-based transform using the source position as the key,
                    // bypassing the map/grep callback entirely.
                    let idx = Value::int(source_idx as i64);
                    let produced: Vec<Value> = match index_transform.unwrap() {
                        crate::value::IndexTransform::SkipFirst => {
                            if source_idx == 0 {
                                Vec::new()
                            } else {
                                vec![elem]
                            }
                        }
                        crate::value::IndexTransform::Pairs => {
                            vec![Value::value_pair(idx, elem)]
                        }
                        crate::value::IndexTransform::AntiPairs => {
                            vec![Value::value_pair(elem, idx)]
                        }
                        crate::value::IndexTransform::Kv => vec![idx, elem],
                        crate::value::IndexTransform::Keys => vec![idx],
                        crate::value::IndexTransform::Identity => vec![elem],
                        crate::value::IndexTransform::Flat => {
                            // `flat_val` is pure and sees a deferred Seq (a
                            // nested gather, a `.map`) as empty: pull what it
                            // will descend into first.
                            self.touch_flat_operand(&elem)?;
                            let elem = self.iterable_instance_list(&elem)?.unwrap_or(elem);
                            let mut out = Vec::new();
                            crate::builtins::flat_val(&elem, &mut out, true);
                            out
                        }
                        crate::value::IndexTransform::Tree(depth) => {
                            // As for `Flat`: the walk is pure.
                            if depth > 0 {
                                self.touch_flat_operand(&elem)?;
                            }
                            vec![crate::value::flat::tree_to_depth(&elem, depth)]
                        }
                    };
                    list.commit_pipe_step(source_idx, produced, None);
                }
                Some(elem) => {
                    // Apply the stage with Interpreter-native dispatch so the callback
                    // runs in *this* Interpreter (keeping locals/env coherent and letting
                    // side effects reach the enclosing scope). A `grep` keeps the
                    // element when the matcher is truthy; a `map` transforms it (a
                    // `Slip` result contributes multiple elements).
                    //
                    // Loop control inside the callback is honored: `last` ends the
                    // sequence (excluding the current element), `next` skips the
                    // current element. This makes `(^Inf).grep({last if …})`
                    // terminate instead of running forever.
                    let mut pending_slip: Option<Value> = None;
                    // A callback that is `$_ OP constant` over an Int is
                    // computed by the built-in operator itself: no closure
                    // call, which cost ~14k instructions per element
                    // (#14370). The operator is the one the opcode would run
                    // as long as no user `infix:` is declared.
                    let native = if self.dispatch.user_declared_infix_ops.is_empty() {
                        super::vm_map_grep_pure::pure_int_topic_op(Some(&func))
                            .and_then(|op| op.apply(&elem))
                    } else {
                        None
                    };
                    let applied: Result<Vec<Value>, RuntimeError> = if let Some(value) = native {
                        if !is_grep {
                            Ok(vec![value])
                        } else if value.truthy() {
                            Ok(vec![elem])
                        } else {
                            Ok(Vec::new())
                        }
                    } else if is_grep {
                        match self.vm_grep_item_matches(&func, &elem) {
                            Ok(true) => Ok(vec![elem]),
                            Ok(false) => Ok(Vec::new()),
                            Err(e) => Err(e),
                        }
                    } else {
                        // A callback result that is itself a finite pipe or a
                        // plain gather is reified like the eager map path does
                        // (`reify_finite_pipe_value`, #9584).
                        self.call_until_no_redo(|vm| {
                            vm.vm_call_on_value(func.clone(), vec![elem.clone()], None)
                        })
                        .and_then(|v| self.reify_finite_pipe_value(v))
                        .map(|v| {
                            if v.is_lazy_tail_slip() {
                                // Its tail cannot be seen to end: the stage
                                // reads it before the next callback call.
                                pending_slip = Some(Self::lazy_slip_receiver(v, ""));
                                return Vec::new();
                            }
                            match v.view() {
                                ValueView::Slip(items) => items.to_vec(),
                                _ => vec![v],
                            }
                        })
                    };
                    let produced: Vec<Value> = match applied {
                        Ok(p) => p,
                        Err(e) if e.is_own_last() => {
                            // `last`: terminate the sequence, current element excluded.
                            if list.end_pipe_at(source_idx) {
                                return Ok(());
                            }
                            continue;
                        }
                        // `next`: skip the current element and continue.
                        Err(e) if e.is_own_next() => Vec::new(),
                        Err(e) => return Err(e),
                    };
                    // `.grep(&f, :k)`: the position of an accepted element.
                    let produced = match (index_transform, produced.as_slice()) {
                        (Some(transform), [elem]) => {
                            let at = Value::int(source_idx as i64);
                            match transform {
                                crate::value::IndexTransform::Keys => vec![at],
                                crate::value::IndexTransform::Kv => vec![at, elem.clone()],
                                crate::value::IndexTransform::Pairs => {
                                    vec![Value::value_pair(at, elem.clone())]
                                }
                                _ => produced,
                            }
                        }
                        _ => produced,
                    };
                    list.commit_pipe_step(source_idx, produced, pending_slip);
                }
            }
        }
    }

    /// Produce at least `needed` elements of a lazy `IO::CatHandle.lines` /
    /// `.handles` list (a `LazyList` carrying a [`crate::value::CatPullSpec`]).
    ///
    /// Each element is pulled from the *live* cat instance: `.lines` calls
    /// `.get`, `.handles` yields the current active handle then `.next-handle`
    /// for each subsequent one. Because the cat shares its attribute cell with
    /// the user's `$cat`, mid-iteration mutations (`.chomp = …`, `.nl-in = …`,
    /// `.encoding: …`) take effect on later pulls and `.path`/`on-switch` track
    /// the current handle, matching Rakudo's lazy iterators.
    // Cost: O(needed) for the copy, plus one cat read per pulled element.
    pub(crate) fn force_cat_pull(
        &mut self,
        list: &LazyList,
        needed: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        self.fill_cat_pull(list, needed)?;
        Ok(list.cache_window(0, needed))
    }

    /// [`Self::force_cat_pull`] without the copy.
    // Cost: O(1) amortized per pulled element, plus the cat read.
    fn fill_cat_pull(&mut self, list: &LazyList, needed: usize) -> Result<(), RuntimeError> {
        use crate::value::CatPullMode;
        loop {
            // Fast path: enough cached, or the cat is exhausted.
            {
                let cache = list.cache.lock().unwrap();
                let done = list
                    .cat_pull
                    .as_ref()
                    .map(|p| p.lock().unwrap().done)
                    .unwrap_or(true);
                if let Some(c) = cache.as_ref()
                    && (c.len() >= needed || done)
                {
                    return Ok(());
                }
            }

            // Snapshot the spec without holding its lock across the (re-entrant)
            // method call into the cat.
            let (cat, mode, started) = {
                let spec = list.cat_pull.as_ref().unwrap().lock().unwrap();
                (spec.cat.clone(), spec.mode, spec.started)
            };

            let pulled: Value = match mode {
                // One blocking receive; a closed channel ends the list, a sent
                // `Nil` is a real element, and a failed channel rethrows its
                // cause.
                CatPullMode::ChannelReceive => match cat.view() {
                    ValueView::Channel(ch) => match ch.receive_result() {
                        Ok(Some(item)) => {
                            list.cache
                                .lock()
                                .unwrap_or_else(|e| e.into_inner())
                                .get_or_insert_with(Vec::new)
                                .push(item);
                            continue;
                        }
                        Ok(None) => Value::NIL,
                        Err(cause) => {
                            let ex = crate::runtime::promise_errors::promise_cause_value(cause);
                            let mut err = RuntimeError::new(ex.to_string_value());
                            err.exception = Some(Box::new(ex));
                            return Err(err);
                        }
                    },
                    _ => Value::NIL,
                },
                CatPullMode::UserIterator => {
                    let item =
                        self.try_compiled_method_or_interpret(cat.clone(), "pull-one", vec![])?;
                    if item.is_iteration_end() {
                        if let Some(spec) = list.cat_pull.as_ref() {
                            spec.lock().unwrap_or_else(|e| e.into_inner()).done = true;
                        }
                        return Ok(());
                    }
                    // A `Nil` item is a real element here, not the end marker.
                    list.cache
                        .lock()
                        .unwrap_or_else(|e| e.into_inner())
                        .get_or_insert_with(Vec::new)
                        .push(item);
                    continue;
                }
                CatPullMode::SupplyReceive => {
                    let next = cat
                        .as_int()
                        .and_then(|id| crate::runtime::native_methods::supply_pull_next(id as u64));
                    match next {
                        Some(Ok(item)) => {
                            list.cache
                                .lock()
                                .unwrap_or_else(|e| e.into_inner())
                                .get_or_insert_with(Vec::new)
                                .push(item);
                            continue;
                        }
                        Some(Err(reason)) => {
                            if let Some(spec) = list.cat_pull.as_ref() {
                                spec.lock().unwrap_or_else(|e| e.into_inner()).done = true;
                            }
                            return Err(Self::runtime_error_from_supply_reason(reason));
                        }
                        None => {
                            if let Some(spec) = list.cat_pull.as_ref() {
                                spec.lock().unwrap_or_else(|e| e.into_inner()).done = true;
                            }
                            return Ok(());
                        }
                    }
                }
                CatPullMode::Lines => {
                    self.try_compiled_method_or_interpret(cat.clone(), "get", vec![])?
                }
                CatPullMode::Handles if !started => {
                    // First pull: the currently-active handle, opened on demand
                    // but without advancing past it.
                    {
                        let mut spec = list.cat_pull.as_ref().unwrap().lock().unwrap();
                        spec.started = true;
                    }
                    // `.path` ensures the first source is opened if nothing has
                    // been read yet, then we read the live active handle.
                    let _ = self.try_compiled_method_or_interpret(cat.clone(), "path", vec![]);
                    match cat.view() {
                        ValueView::Instance { attributes, .. } => attributes
                            .as_map()
                            .get("active")
                            .cloned()
                            .unwrap_or(Value::NIL),
                        _ => Value::NIL,
                    }
                }
                CatPullMode::Handles => {
                    self.try_compiled_method_or_interpret(cat.clone(), "next-handle", vec![])?
                }
            };

            if pulled.is_nil() {
                let mut spec = list.cat_pull.as_ref().unwrap().lock().unwrap();
                spec.done = true;
                return Ok(());
            }

            let mut cache = list.cache.lock().unwrap();
            cache.get_or_insert_with(Vec::new).push(pulled);
        }
    }
}
