use super::*;

impl Interpreter {
    /// Fast path for calling simple compiled functions.
    /// Eligible when: zero args, no params, no return type spec or a
    /// capture-free one (ADR-21102 §2.5, `fast_return_spec_ok`), not a test
    /// assertion, package is GLOBAL. Skips block_stack, caller_env, readonly vars, and
    /// callframe bookkeeping for significant performance gains in tight loops.
    ///
    /// Unlike `call_compiled_function_named`, this does NOT save/restore the env via
    /// Arc clone. Instead, it runs the function in-place and cleans up the function's
    /// local variables from env afterward. This avoids the expensive deep clone
    /// triggered by Arc::make_mut when the function body mutates env.
    ///
    /// DOES push a `RoutineFrame` (see `RoutineFrame`'s doc comment): this used
    /// to be skipped here specifically to avoid several `String` allocations
    /// per call, which silently dropped the `in sub <name>` backtrace frame
    /// (and every other `routine_stack` consumer — `&?ROUTINE`, `CALLER::`)
    /// on every call PAST THE FIRST to the same routine, since a call site is
    /// only routed through this fast path once it has already been seen
    /// (`todo/tickets/repeat-call-loses-backtrace-frame.md`). Now that
    /// `RoutineFrame`'s fields are interned `Symbol`s, the push is a plain
    /// `Vec::push` (worst case one thread-local intern-cache lookup per
    /// field, no allocation on a repeat call), cheap enough to do
    /// unconditionally like every other call path. `callframe()`/`caller()`
    /// still need the full `call_compiled_function_named` path (they read a
    /// separate `callframe_stack`, not `routine_stack`) — `is_fast_call_eligible`
    /// already excludes `cf.code.uses_callframe`, so that is unaffected here.
    pub(super) fn call_compiled_function_fast(
        &mut self,
        cf: &CompiledFunction,
        fn_name: &str,
        fn_name_sym: Symbol,
        compiled_fns: &CompiledFns,
    ) -> Result<Value, RuntimeError> {
        // ADR-0100: refuse the call while there is still stack left to raise
        // with, so deep recursion becomes a catchable exception instead of a
        // guard-page abort. Same boundary as this path's `Call` GC safepoint.
        crate::guard_native_stack!(
            self,
            self.call_compiled_function_fast(cf, fn_name, fn_name_sym, compiled_fns)
        );
        // GC safepoint (§9.2a `call`): this fast path skips push_call_frame,
        // so it emits the call safepoint itself.
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::Call, 0);
        // RAII (`MarkContextGuard`,
        // `todo/deep/mark-context-flags-leak-across-live-call-boundary.md`):
        // isolate the "mark context" one-shot flag family (bind_context et
        // al.) so a caller's pending `:=` mark does not leak into this
        // callee's own vardecl/store opcodes -- restored on every exit path,
        // including a Rust panic unwind through the body loop below.
        let _mark_context_guard = crate::vm::vm_call_state_guard::MarkContextGuard::new(self);
        self.record_cf_deprecation(cf);
        let saved_unit = self.enter_compilation_unit(cf);
        // A routine declared directly in this body is lexical; snapshot the
        // registry so it is removed on return unless it escaped (see
        // `call_compiled_function_named` / `return_value_escapes_routine`).
        let routine_snapshot = if cf.declares_inner_routines {
            Some(self.snapshot_routine_registry())
        } else {
            None
        };
        let closures_created_before = self.closures_created;
        // Only save env when there are local variables to clean up.
        // When the function has no locals, the env save/restore is a
        // no-op (nothing to remove), but still causes an Arc clone that
        // raises the refcount and triggers O(env_size) deep clones on
        // any env write inside the function body (e.g. `$ = expr`).
        // A lean anonymous `state $` slot never reaches the env (see
        // `CompiledCode::has_env_reaching_locals`), so a body whose only
        // locals are such slots counts as local-free here (#7573).
        let has_locals = cf.code.has_env_reaching_locals();
        // Scoped-overlay pilot (docs/vm-dual-store.md Slice 6): instead of cloning
        // the whole caller env and merging non-local writes back with an
        // O(full-env) scan, install an empty scoped overlay over the caller. The
        // callee's writes accumulate in the overlay; on return we merge the
        // *overlay only* (the callee's actual writes) back, and discard
        // callee-local writes for free. Gated to bodies that never capture or
        // iterate the env for a full lexical view: no inner subs (no
        // closure/thread/block creation).
        // A routine with no compiled locals may still write implicit match
        // state by name. It needs the same boundary: in particular,
        // `reset_capture_env_vars` removes inherited `$<name>` keys, which
        // must become callee-local tombstones instead of deleting the caller's
        // binding directly. Ordinary no-write helpers retain the allocation-free
        // in-place path.
        //
        // The pilot slice additionally required `!reflective_name_access_possible()`
        // (docs/vm-dual-store.md Slice 6), but that flag is program-global and
        // monotonic: one `EVAL` anywhere in the program — as in every file that
        // loads the vendored upstream `Test` — turned the boundary off for EVERY
        // zero-local routine in that program, and a routine that then reset its
        // captures deleted its CALLER's `$<name>` (`t/match-vars-are-routine-scoped.t`).
        // The safety invariant the gate stood in for is enforced structurally
        // instead: every consumer that captures or iterates the env for a full
        // lexical view flattens a scoped env first, which is why the
        // positional-light path has always installed this overlay without
        // consulting the flag.
        // A routine whose frame skips its callers for a lexical (ADR-12529
        // phase 3) marks its root when it gets one.
        // A body that creates closures or calls a code value runs in a root of
        // its own named after the routine, as on the light paths (ADR-20479):
        // a closure captures up to that root and its `return` targets the
        // routine named there. Eligibility admits such a body only when its
        // inner code is closures (`inner_subs_are_closures`).
        let closure_frame = crate::vm::vm_light_closure_frame::light_body_needs_own_frame(cf);
        let outer_is_unit = cf.code.links_frame_to_unit();
        // Only a body that names lexicals by string needs the root forced: the
        // rest may run in the caller's env as before, unmarked.
        let forced_root = outer_is_unit && cf.code.static_name_lookup;
        // A body that touches `$/`, `$!` or `$_` needs a root to own them
        // (`env::routine_owned`).
        let use_scoped = closure_frame
            || forced_root
            || has_locals
            || (cf.code.is_routine
                && (cf.code.has_env_writes || cf.code.uses_routine_state || cf.code.reads_topic));
        // A reader of deeper caller frames in what this routine calls counts
        // this call as a frame, as on the light paths.
        let pushed_caller_frame = self.push_light_call_caller_frame(self.locals.base());
        let caller_env: Option<Env> = if use_scoped {
            // Chain a child over the whole caller env (itself possibly scoped):
            // no flatten, so nested fast calls don't pay the O(env) merge.
            let parent = self.env().clone();
            let mut scoped = crate::env::Env::scoped_child(parent);
            if cf.code.is_routine {
                scoped.mark_owns_routine_state();
            }
            Some(std::mem::replace(self.env_mut(), scoped))
        } else {
            None
        };
        let names_frame = self.name_light_closure_frame(cf, fn_name_sym);
        let saved_env = if !use_scoped && has_locals {
            crate::vm::vm_stats::record_clone_env();
            Some(self.clone_env())
        } else {
            None
        };
        // Open the callee's frame at its real size in one step: sizing it later
        // (an empty `push_frame` plus a `refill_slots`) cost a second
        // out-of-line `Vec::resize` per call. Nothing between here and the
        // parameter bind reads `self.locals`.
        let num_locals = cf.code.locals.len();
        let saved_locals_base = self.locals.push_frame(num_locals);
        let saved_stack_depth = self.stack.len();
        // Isolate the caller's loop-body-local declaration scope. `run()` saves
        // and restores these per invocation; this fast path bypasses `run()` and
        // drives the body via `exec_one`, so without this a callee's `my $x`
        // (or its own for/while loop) would register in the *caller's* active
        // loop-local scope and get restored (clobbered) at the caller's loop
        // exit. Repro: `sub f { my $r=0; for ^2 { f() if ...; $r+=100 }; $r }` —
        // the inner `my $r` polluted the outer loop's scope, resetting $r to 0.
        let saved_loop_local_vars = self.topic_state.loop_local_vars.push_frame();
        let saved_loop_local_saved_env = self.topic_state.loop_local_saved_env.push_frame();
        // ADR-0023: this fast path bypasses `with_nested_registers`, so
        // isolate the caller's active-loop-param stack the same way — a
        // callee's own free variable must not be mistaken for an outer
        // loop's per-iteration parameter binding just because it shares a
        // name.
        let saved_active_loop_param_names = self.topic_state.active_loop_param_names.push_frame();
        // Isolate the caller's block-scope `my`-declaration tracking (see the
        // matching comment in `call_compiled_function_positional_light`): a
        // callee's routine-level `my $x` must not register in the caller's active
        // `BlockScope` frame and be reverted at the caller's block exit.
        let saved_block_declared_vars = self.lexicals.block_declared_vars.push_frame();
        // `:=` / sigilless bind pairs are per-frame slot indices: a callee's
        // pairs must neither see the caller's nor outlive the call (they
        // accumulated once per call and made every later store scan them).
        let mut saved_local_bind_pairs = std::mem::take(&mut self.local_bind_pairs);
        // So do the names a running closure holds: here they mean others.
        let mut saved_frame_authoritative = std::mem::take(&mut self.frame_authoritative);

        // Raku: routines get their own $_ initialized to (Any). A body that
        // reads it (or holds a block that does) runs under a root that answers
        // it (`env::routine_owned`); one that does not cannot observe it.
        // ...and that fresh `$_` is WRITABLE, whatever the caller's topic was:
        // `readonly_vars` is keyed by bare name, so a caller that marked its own
        // topic immutable (`for 1, 2 { f() }`, `(1, 2).map({ f() })`) would
        // otherwise leave the mark in force inside the routine and reject its
        // `$_ = ...`. The other call paths get this from
        // `unmark_readonly_topic` under a journaled readonly frame; this fast
        // path deliberately opens no frame, so save the kind and put it back on
        // the way out (every error arm above `break`s to that same tail).
        let saved_topic_readonly = cf.code.is_routine.then(|| {
            let kind = self.lexicals.readonly_kind_sym(crate::symbol::wk::topic());
            self.lexicals.unmark_readonly_topic();
            kind
        });

        // Reuse a pooled locals vec to avoid per-call allocation
        // Seed from the pre-interned local names (see the matching comment in
        // `call_compiled_function_positional_light`). A frame linked to the
        // program scope (ADR-12529) is marked first, so the seed reads through
        // the link rather than a caller's same-named lexical (#12478); this
        // path binds no parameters, so nothing after it reads the caller.
        if outer_is_unit && caller_env.is_some() {
            self.link_frame_to_code_unit(&cf.code);
        }
        let seeded_by_name = cf.code.locals_sym.len() != num_locals;
        if !seeded_by_name {
            for (i, sym) in cf.code.locals_sym.iter().enumerate() {
                if cf.code.is_fresh_local(i)
                    || crate::vm::vm_call_state_seed::is_state_slot(&cf.code, i)
                {
                    continue;
                }
                if let Some(val) = self.env().get_sym(*sym) {
                    self.locals[i] = val.clone();
                }
            }
        } else {
            for (i, local_name) in cf.code.locals.iter().enumerate() {
                if let Some(val) = self.env().get(local_name) {
                    self.locals[i] = val.clone();
                }
            }
        }
        // Run the body under the routine's own `state` scope so this path's
        // load/sync and the body's `StateVarInit` agree on ONE key shape with
        // the full named path — see `enter_routine_state_scope`.
        let saved_state_scope = self.enter_routine_state_scope(cf, fn_name, fn_name_sym);
        // Load persisted state variable values (and seed a not yet
        // initialized one by name, which the loop above skipped).
        self.load_routine_state_locals(&cf.code, seeded_by_name);

        // Set current_package to the routine's declaring package so package-scoped
        // variable resolution (`our $x` / a `package { my $x }` lexical) works on
        // this fast path too. The fast path is taken for cached 2nd+ calls and does
        // NOT otherwise set current_package, so a by-name call into another package
        // (`P::show()` from GLOBAL) would run the body under GLOBAL and silently
        // lose package-var reads/writes.
        let mut saved_package = self.enter_routine_package(cf);
        // Lexical pragmas (`use fatal`, `use strict`, `use MONKEY-TYPING`,
        // `use newline`) are scoped to the compilation unit where they appear.
        // Save and restore around the body so callee's `use fatal` never leaks.
        let saved_pragmas = self.save_pragma_state();
        // #9521: `use fatal` is lexical to the callee's OWN declaration site,
        // not the caller's dynamic state -- initialise it from what was
        // captured when this routine was registered (mirrors closures'
        // `captured_fatal_mode`), so a sub declared outside a `use fatal`
        // block never inherits one merely because its caller is inside one.
        self.module.lexical_fatal_mode = cf.captured_fatal_mode;
        // Push a routine frame for the duration of the body so backtraces
        // (`die`/`fail`/type errors), `&?ROUTINE`, `CALLER::`, and `callframe`
        // see this call — see the doc comment above and `RoutineFrame`'s own.
        // `line`/`file` are the CALLER's current position (the call-site);
        // `def_file` is where this routine's body was declared. `file` is
        // `executing_source_file_sym()`, NOT `current_source_file_sym()`'s
        // dynamically-scoped `?FILE` (#8743) — the call site is in the
        // CALLER's own lexical file, which once a module has finished
        // loading `?FILE` no longer names.
        self.push_routine_with_visibility(
            cf.package_sym(),
            fn_name_sym,
            self.current_source_line(),
            self.executing_source_file_sym(),
            cf.source_file_sym(),
            cf.is_hidden_from_backtrace,
            Arc::as_ptr(&cf.code) as usize,
            cf.code.outer_is_unit,
        );
        self.bind_lexsub_call_cells(Arc::as_ptr(&cf.code) as usize, fn_name_sym, None);
        if names_frame {
            self.bind_top_invocation();
        }
        let routine_frame_index = self.routine_stack_len() - 1;
        let let_mark = self.control.let_saves_len();
        // Frame-less path: roll back the line the body's ops advanced to manually.
        let saved_line = self.cur_source_line;
        // ADR-19820 §5: a routine a parkable frame calls may join the chain
        // of parkable frames (`vm_task_park`); a resumed one continues where
        // it parked.
        let task_claim = self.claim_routine_frame(cf, saved_stack_depth, false);
        let task_frame = !matches!(task_claim, super::vm_task_park::TaskRootClaim::No);
        let (mut ip, is_task_root) = self.task_frame_start(&cf.code, task_claim, saved_stack_depth);
        let mut result = Ok(());
        let mut explicit_return: Option<Value> = None;
        let mut explicit_origin = crate::value::ReturnOrigin::Routine;
        let mut fail_bypass = false;
        let polls = crate::vm::vm_poll::DispatchPolls::enter(&cf.code);
        let frame_caller_code = self.current_code;
        let entry_given_depth = self.topic_state.inline_given_scopes.len();
        while ip < cf.code.ops.len() {
            // JIT entry (ADR-0004 J2): same hook as vm_call_light.rs — at body
            // start, run the whole body natively when the chunk is hot and
            // Tier A-compilable; the native outcome threads through the same
            // match arms below.
            let step = if ip == 0
                && !is_task_root
                && let Some(r) = crate::vm::vm_jit::try_enter(self, &cf.code, compiled_fns, polls)
            {
                ip = cf.code.ops.len();
                r
            } else {
                self.exec_one_ladder_polled(
                    &cf.code,
                    &mut ip,
                    compiled_fns,
                    polls,
                    entry_given_depth,
                )
            };
            match step {
                Ok(()) => {}
                // An untargeted `leave` (the one a trapped `exit` raises,
                // `builtin_exit`) ends this routine, as the named path's
                // frame match does (`vm_call_named_inner.rs`). A frame-lexical
                // routine (ADR-0113 / ADR-20766) reaches this path without
                // ever passing through the named one.
                Err(mut e)
                    if e.is_leave
                        && e.return_value.is_none()
                        && e.leave_callable_id().is_none()
                        && e.label.is_none()
                        && e.leave_routine().is_none_or(|r| {
                            r == crate::qualified::qualified(cf.package_sym(), fn_name_sym).as_str()
                        }) =>
                {
                    e.is_leave = false;
                    e.control = None;
                    explicit_return = Some(Value::NIL);
                    self.stack.truncate(saved_stack_depth);
                    self.stack.push(Value::NIL);
                    self.resolve_frame_let_saves(let_mark, &Value::NIL);
                    result = Ok(());
                    break;
                }
                Err(e)
                    if e.return_value.is_some()
                        && !e.is_yield_signal()
                        && !cf.code.lets_succeed_through(&e) =>
                {
                    // A `return` a `CATCH` handler raised at this routine's
                    // throw site (ADR-0072) returns from the routine that
                    // installed the handler, not from the routine that threw:
                    // pass it on, as the light and named paths do for any
                    // targeted return (`vm_call_light.rs`). Only that kind:
                    // this path binds no callable id, so an ordinary `return`
                    // of the routine's own carries the caller's stamp.
                    // A closure body's frame is named after the routine
                    // (`name_light_closure_frame`), so there any targeted
                    // `return` that is not this routine's passes on, as on the
                    // light paths.
                    if e.catch_return_passes_frame(routine_frame_index)
                        .unwrap_or_else(|| {
                            (closure_frame || e.raised_by_catch().is_some())
                                && e.return_target().is_some_and(|target| {
                                    !target.names(
                                        self.registration_clone_id(&cf.package, fn_name),
                                        self.invocation_at(routine_frame_index),
                                    )
                                })
                        })
                    {
                        loan_env!(self, restore_let_saves(let_mark));
                        result = Err(e);
                        break;
                    }
                    explicit_origin = e.return_origin();
                    let ret_val = e.return_value.unwrap();
                    explicit_return = Some(ret_val.clone());
                    self.stack.truncate(saved_stack_depth);
                    self.stack.push(ret_val.clone());
                    self.resolve_frame_let_saves(let_mark, &ret_val);
                    result = Ok(());
                    break;
                }
                Err(e) if e.is_fail() => {
                    if e.fail_passes_frame(
                        self.registration_clone_id(&cf.package, fn_name),
                        self.invocation_at(routine_frame_index),
                    ) {
                        loan_env!(self, restore_let_saves(let_mark));
                        result = Err(e);
                        break;
                    }
                    fail_bypass = true;
                    let failure = self.fail_error_to_failure_value(&e);
                    loan_env!(self, restore_let_saves(let_mark));
                    self.stack.truncate(saved_stack_depth);
                    self.stack.push(failure);
                    result = Ok(());
                    break;
                }
                Err(mut e) => {
                    if is_task_root
                        && self.frame_parks(&mut e, &cf.code, &mut ip, saved_stack_depth)
                    {
                        self.park_routine_frame(cf, ip);
                    }
                    loan_env!(self, restore_let_saves(let_mark));
                    result = Err(e);
                    break;
                }
            }
            if self.control.is_halted() {
                break;
            }
        }
        self.current_code = frame_caller_code;
        if task_frame {
            self.async_state.leave_task_frame(&result);
        }

        let ret_val = if result.is_ok() {
            if self.stack.len() > saved_stack_depth {
                self.stack.pop().unwrap_or(Value::NIL)
            } else {
                Value::NIL
            }
        } else {
            Value::NIL
        };
        self.unwind_inline_given_scopes(entry_given_depth);

        // Natural fall-through completion (no explicit return / fail / error
        // break arm): resolve the body's own `let`/`temp` saves against the
        // value it produced, so a `sub f { temp $x = ... }` with no explicit
        // return does not leak the temporized value into the caller's scope and
        // a `sub f { let $x = ...; Nil }` restores it (#7646).
        if result.is_ok() && explicit_return.is_none() && !fail_bypass {
            self.resolve_frame_let_saves(let_mark, &ret_val);
        }

        self.stack.truncate(saved_stack_depth);
        self.pop_routine();
        // The declared return type, resolved in the routine's own package and
        // env as the full call path does (ADR-21102 §2.5): only a
        // capture-free spec reaches here (`fast_return_spec_ok`), so this is
        // the routine's cache probe.
        // A value the declared core type admits by its tag (`returns Bool` of
        // a `Bool`) needs neither the resolution nor the general check.
        let admitted = result.is_ok()
            && !fail_bypass
            && cf.return_type.is_some()
            && self.core_return_type_admits(cf, explicit_return.as_ref().unwrap_or(&ret_val));
        let return_spec =
            cf.return_type.as_deref().filter(|_| !admitted).map(|spec| {
                self.resolve_routine_return_spec(cf, &cf.package, cf.package_sym(), spec)
            });

        self.pop_light_call_caller_frame(pushed_caller_frame);
        self.cur_source_line = saved_line;
        // Sync state variables back to persistent storage. Prefer the env
        // value over locals because methods like .push() mutate the Value
        // in the env in-place, and the locals copy may be stale.
        self.sync_routine_state_locals(&cf.code);
        self.lexicals.leave_routine_state_scope(saved_state_scope);

        // Flush any dirty locals to env before restoring, so that captured
        // outer variable modifications (e.g. $a++ where $a is from outer scope)
        // are visible in env for the merge step below.

        // Restore state
        self.locals.pop_frame(saved_locals_base);
        self.topic_state
            .loop_local_vars
            .pop_frame(saved_loop_local_vars);
        self.topic_state
            .loop_local_saved_env
            .pop_frame(saved_loop_local_saved_env);
        self.topic_state
            .active_loop_param_names
            .pop_frame(saved_active_loop_param_names);
        self.lexicals
            .block_declared_vars
            .pop_frame(saved_block_declared_vars);
        self.local_bind_pairs = std::mem::take(&mut saved_local_bind_pairs);
        self.frame_authoritative = std::mem::take(&mut saved_frame_authoritative);

        // Restore env: if env was mutated, merge non-local changes back.
        // When has_locals is false, saved_env is None and no restore is needed
        // (functions without locals cannot leak local variables into the
        // caller's env — any env writes they do are intentional global state).
        // `$!` is scoped per routine: the callee got a fresh `Nil` on entry, so
        // its value must not be merged back over the caller's. A block shares
        // its enclosing routine's `$!` (a `CATCH` writes it there), so this only
        // applies to routine frames.
        let bang_is_callee_private = cf.code.is_routine;
        self.leave_routine_statics(&mut saved_package);
        if saved_unit != self.current_unit && caller_env.is_some() {
            // What a routine of another file bound means that file's variables.
            self.finish_light_env(cf, caller_env);
        } else if let Some(caller_env) = caller_env {
            // Scoped path: restore the caller env, then merge the callee's
            // overlay (its own writes only) back, dropping callee-local writes.
            // The callee-local test reads the compile-time `Symbol` set instead
            // of building a `HashSet<&str>` on every call (see
            // `call_compiled_function_positional_light`).
            let scoped = std::mem::replace(self.env_mut(), caller_env);
            // The callee's private topic / arg array / routine-id / `$!` must not
            // leak to the caller (the caller env already holds its own).
            let is_callee_private = |k: Symbol| {
                k == crate::sym!("_")
                    || k == crate::sym!("@_")
                    || k == crate::sym!("%_")
                    || (bang_is_callee_private
                        && k.with_str(crate::symbol::is_routine_scoped_implicit_var))
                    || cf.is_callee_local_sym(k)
            };
            for (k, v) in scoped.overlay_iter() {
                if is_callee_private(*k) {
                    continue;
                }
                // Usually the binding the caller already has: a class-body
                // `my` put back by `leave_routine_statics`.
                self.env_mut().insert_sym_unless_same(*k, v.clone());
            }
        } else if let Some(saved_env) = saved_env {
            if saved_env.ptr_eq(self.env()) {
                // No env changes, nothing to merge
            } else {
                // Use declared_locals to only filter out function-local vars.
                // Captured outer variables should propagate their modifications.
                let mut restored_env = saved_env;
                for (k, v) in self.env().iter() {
                    if bang_is_callee_private
                        && k.with_str(crate::symbol::is_routine_scoped_implicit_var)
                    {
                        continue;
                    }
                    if !cf.is_callee_local_sym(*k) {
                        restored_env.insert_sym(*k, v.clone());
                    }
                }
                *self.env_mut() = restored_env;
                // Mark env as dirty so caller re-syncs its locals from env.
                // This is needed when captured outer variables were modified
                // by the function (e.g. $a++ where $a is from the caller's scope).
            }
        } else {
            // Slice 6.3 step 2: the no-merge case — a 0-local function (no overlay,
            // no env clone). Its body wrote directly to the live caller env, so we
            // can't detect a captured-outer write by a merge. Gate on the
            // compile-time `has_env_writes` flag instead of the old blanket
            // post-call mark: a body that performs NO env write (`sub f { 42 }`,
            // no assign / increment / nested call / registration) cannot dirty a
            // caller slot — the dispatch's routine `_` is restored above — so it
            // needs no pull. Only a body that can write env forces the re-sync.
            if cf.code.has_env_writes {}
        }

        // The readonly marking is not env-scoped, so it is restored on both the
        // scoped and the clone path.
        if let Some(kind) = saved_topic_readonly {
            self.lexicals.restore_topic_readonly(kind);
        }

        self.leave_routine_package(saved_package);
        // Restore the caller's pragma state (fatal/strict/newline/monkey-typing).
        self.restore_pragma_state(saved_pragmas);

        let final_result = match result {
            Ok(()) if fail_bypass => Ok(ret_val),
            Ok(()) => match return_spec {
                None => Ok(explicit_return.unwrap_or(ret_val)),
                Some(resolved) => self.finish_fast_return(
                    cf,
                    fn_name_sym,
                    &resolved,
                    explicit_return.map(|v| (v, explicit_origin)),
                    ret_val,
                ),
            },
            Err(e) => Err(e),
        };
        // Restore the routine registry (removing this body's lexical routines)
        // unless an inner routine escaped via the return value, or a closure
        // literal created during the call may have escaped via a side channel
        // (e.g. handed to `.tap`) — see `closures_created`.
        if let Some(snapshot) = routine_snapshot
            && !self.inner_routines_escaped(&cf.code, closures_created_before, &final_result)
        {
            self.restore_routine_registry(snapshot);
        }
        self.current_unit = saved_unit;
        final_result
    }
}
