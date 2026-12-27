use super::*;
use mutsu_core::op_scan_index::PhaserState;

/// Whether any class attribute anywhere in the program has ever been
/// declared with an inline `where` constraint (`has Numeric $.lat where {
/// -90 <= $_ <= 90 }`), process-wide and monotonic. Gates
/// `Interpreter::self_attr_where_constraint` so the per-assignment
/// attribute-constraint lookup -- paid on every scalar attribute store --
/// does not additionally search `class_def.attributes` when no class in the
/// program ever declares one, which is the overwhelming common case.
static ATTR_WHERE_CONSTRAINT_SEEN: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

impl Interpreter {
    /// Record that a class attribute was declared with an inline `where`
    /// constraint. Called once per such attribute at class/role registration
    /// time (see `registration_class_body_attr.rs`, `registration_role_body.rs`,
    /// `registration_class_augment.rs`).
    pub(crate) fn mark_attr_where_constraint_seen() {
        ATTR_WHERE_CONSTRAINT_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
    }

    /// The declared `where` constraint (if any) of the scalar attribute that a
    /// local/env name refers to (`!x` / `.x` inside a method), mirroring
    /// `self_attr_type_constraint`'s MRO walk. Construction already enforces
    /// this constraint (`enforce_attribute_where_constraints`), but a later
    /// `$!x = v` inside a method reaches the plain scalar-assignment paths,
    /// which only ever consulted the attribute's declared TYPE
    /// (`scalar_attr_type_constraint`) and silently accepted any value that
    /// merely satisfied that type -- so `has Numeric $.lat where { -90 <= $_
    /// <= 90 }; method lat(Numeric $v) { $!lat = $v }` never rejected an
    /// out-of-range `$v` (ecosystem `Date::Event` t/5-lat-lon.t).
    ///
    /// Returns the predicate together with the scope its declaration was
    /// written in (`attribute_decl_scope`), which the check must run under.
    pub(crate) fn self_attr_where_constraint(
        &self,
        attr_name: &str,
    ) -> Option<(crate::opcode::DeclTraitArg, crate::runtime::AttrWhereScope)> {
        if !ATTR_WHERE_CONSTRAINT_SEEN.load(std::sync::atomic::Ordering::Relaxed) {
            return None;
        }
        let self_val = self.get_env_self()?;
        let class_name = self_val.with_deref(|v| match v.view() {
            crate::value::ValueView::Instance { class_name, .. } => Some(class_name.as_str()),
            crate::value::ValueView::Mixin(inner, _) => match inner.view() {
                crate::value::ValueView::Instance { class_name, .. } => Some(class_name.as_str()),
                _ => None,
            },
            _ => None,
        })?;
        let (bare, sigil) = if let Some((bare, _)) = crate::value::attr_twigil_base(attr_name) {
            (
                bare,
                crate::value::attr_twigil_sigil(attr_name).unwrap_or('$'),
            )
        } else {
            // A plain lexical (`my $day`) is not the attribute `$!day`, even
            // when a method of the class that declares one is on the stack.
            return None;
        };
        self.class_attr_where_constraint(class_name, bare, sigil)
    }

    /// The declared `where` constraint of `class_name`'s attribute `bare`
    /// (with `sigil`), searched along the MRO, with the scope it was declared
    /// in. Gated like [`Self::self_attr_where_constraint`].
    // Cost: O(M + A), M = MRO length, A = attributes declared along it.
    pub(crate) fn class_attr_where_constraint(
        &self,
        class_name: &str,
        bare: &str,
        sigil: char,
    ) -> Option<(crate::opcode::DeclTraitArg, crate::runtime::AttrWhereScope)> {
        if !ATTR_WHERE_CONSTRAINT_SEEN.load(std::sync::atomic::Ordering::Relaxed) {
            return None;
        }
        self.types
            .mro_syms_readonly(class_name)
            .iter()
            .find_map(|cls| {
                self.types
                    .registry()
                    .classes
                    .get(cls.as_str())
                    .and_then(|class_def| {
                        class_def
                            .attributes
                            .iter()
                            .find(|attr| attr.name == bare && attr.sigil == sigil)
                            .and_then(|attr| {
                                let pred = attr.where_constraint.clone()?;
                                Some((pred, self.module.attribute_decl_scope(attr, cls.as_str())))
                            })
                    })
            })
    }

    /// Check a scalar attribute's own `where` constraint (if it declared one)
    /// against a freshly assigned value, after the ordinary type check has
    /// already accepted it. No-op for `Nil` (which resets the attribute to
    /// its type object elsewhere) and for an attribute with no `where`
    /// clause. Called from the plain scalar-assignment paths
    /// (`exec_set_local_op_inner`, `exec_assign_expr_local_op_inner`, and the
    /// name-based `AssignExpr` path in `vm_misc_assign.rs`) right after their
    /// own type-constraint handling.
    pub(crate) fn check_scalar_attr_where_on_assign(
        &mut self,
        name: &str,
        val: &Value,
    ) -> Result<(), RuntimeError> {
        if val.is_nil() {
            return Ok(());
        }
        let Some((pred, scope)) = self.self_attr_where_constraint(name) else {
            return Ok(());
        };
        if self.check_attribute_where_constraint(&pred, val, scope)? {
            return Ok(());
        }
        Err(self.type_check_assignment_failure(name, "<anon>", val))
    }

    /// Drop the catch markers of the BEGIN/CHECK regions this run entered
    /// and an error is leaving (see `check_phaser_catch_marks`).
    // Cost: O(r) expected, r = regions left.
    fn unwind_check_phaser_catch_marks(&mut self, entry_regions: usize) {
        let saved_errors: Vec<Option<Value>> = self
            .control
            .check_phaser_error_values
            .drain(entry_regions..)
            .collect();
        for saved in saved_errors.into_iter().rev() {
            self.env_mut().end_phaser_error_var(saved);
        }
        let saved_programs: Vec<Option<(Value, Value)>> = self
            .control
            .check_phaser_program_values
            .drain(entry_regions.min(self.control.check_phaser_program_values.len())..)
            .collect();
        for saved in saved_programs.into_iter().rev() {
            self.leave_compile_time_program(saved);
        }
        if let Some(&mark) = self.control.check_phaser_catch_marks.get(entry_regions) {
            self.control.catch_handlers.truncate(mark);
            self.control
                .check_phaser_catch_marks
                .truncate(entry_regions);
        }
    }

    /// A BEGIN/CHECK region (a phaser body, a `constant` initializer) of a
    /// module unit runs at the module's compile time, and in rakudo a module
    /// compiles in its precompilation process, whose `$*PROGRAM` is the
    /// module's own file, whoever imports it (#21922). Bind both names to that
    /// file and answer what they held, for [`Self::leave_compile_time_program`].
    /// `None` outside a module unit. The mainline still runs under the
    /// importer's names, as in rakudo.
    // Cost: O(1) outside a module; one `IO::Path` construction in one.
    pub(crate) fn enter_compile_time_program(&mut self) -> Option<(Value, Value)> {
        if !crate::unit_source_text::active_unit_is_module() {
            return None;
        }
        let file = crate::unit_source_file::current()?;
        let file = file.resolve();
        let path = std::path::absolute(&file)
            .map(|p| p.to_string_lossy().into_owned())
            .unwrap_or_else(|_| file.to_string());
        let saved = (
            self.env().get("*PROGRAM").cloned().unwrap_or(Value::NIL),
            self.env()
                .get("*PROGRAM-NAME")
                .cloned()
                .unwrap_or(Value::NIL),
        );
        let io_path = self.make_io_path_instance(&path);
        self.env_mut().insert("*PROGRAM".to_string(), io_path);
        self.env_mut()
            .insert("*PROGRAM-NAME".to_string(), Value::str(path));
        Some(saved)
    }

    /// Put back what [`Self::enter_compile_time_program`] replaced.
    // Cost: O(1).
    pub(crate) fn leave_compile_time_program(&mut self, saved: Option<(Value, Value)>) {
        if let Some((program, name)) = saved {
            self.env_mut().insert("*PROGRAM".to_string(), program);
            self.env_mut().insert("*PROGRAM-NAME".to_string(), name);
        }
    }

    /// Run the compiled bytecode. Always returns the interpreter back
    /// (even on error) so the caller can restore it.
    ///
    /// The actual exec loop runs inside a `catch_unwind` boundary so that a Rust
    /// `panic!`/`unwrap`/index-OOB/capacity-overflow triggered by user code is
    /// converted into a catchable `X::AdHoc` `RuntimeError` (exit 1, flows through
    /// `try`/`CATCH`) instead of crashing the whole process (exit 101). This also
    /// covers EVAL and sub-VMs, which run through `Interpreter::run`. Stack overflow
    /// `abort`s rather than unwinding, so it is out of scope here.
    pub(crate) fn run_top(
        &mut self,
        code: &CompiledCode,
        compiled_fns: &CompiledFns,
    ) -> Result<Option<Value>, RuntimeError> {
        self.run_inner_guarded(code, compiled_fns)
    }

    /// Run `run_inner` inside the `catch_unwind` panic->`X::AdHoc` boundary so a
    /// Rust `panic!`/overflow/index-OOB triggered by user code becomes a
    /// catchable `RuntimeError` instead of crashing the process. This is the
    /// boundary the old ping-pong `Interpreter::run` provided; both `run_top` (outermost)
    /// and `run_nested` (re-entrant carriers like `run_compiled_block`,
    /// `eval_block_value`, `run_block_raw` invoked by `dies-ok`/`try`) route
    /// through it so nested user-code panics still flow through try/CATCH.
    fn run_inner_guarded(
        &mut self,
        code: &CompiledCode,
        compiled_fns: &CompiledFns,
    ) -> Result<Option<Value>, RuntimeError> {
        install_vm_panic_hook();
        // Save/restore the flag so nested boundaries (EVAL, sub-VMs) don't
        // clobber an outer boundary's state.
        let prev = IN_VM_PANIC_BOUNDARY.with(|f| f.replace(true));
        // Snapshot the call-frame/stack depth so a panic caught below can be
        // recovered from — see `recover_call_frames_after_panic`.
        let entry_call_frame_depth = self.call_frames.len();
        let entry_stack_depth = self.stack.len();
        let entry_caller_env_depth = self.caller_frame_depth();
        let entry_let_saves_mark = self.control.let_saves_len();
        let entry_test_assertion_depth = self.io.test_assertion_line_stack_depth();
        let entry_given_depth = self.topic_state.inline_given_scopes.len();
        // Every frame run restores its caller's chunk address, whatever path it
        // leaves by (the frame's own chunk may be dropped on return).
        let caller_code = self.current_code;
        let caught = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            self.run_inner(code, compiled_fns)
        }));
        self.current_code = caller_code;
        IN_VM_PANIC_BOUNDARY.with(|f| f.set(prev));
        match caught {
            Ok(r) => r,
            Err(payload) => {
                self.unwind_inline_given_scopes(entry_given_depth);
                self.recover_call_frames_after_panic(
                    entry_call_frame_depth,
                    entry_stack_depth,
                    entry_caller_env_depth,
                    entry_let_saves_mark,
                    entry_test_assertion_depth,
                );
                Err(vm_panic_error(panic_payload_message(payload.as_ref())))
            }
        }
    }

    /// Run `body` (user code the interpreter re-enters) inside the same
    /// `catch_unwind` panic->`X::AdHoc` boundary as [`Self::run_inner_guarded`],
    /// restoring the call-frame state the unwind skipped. For a re-entry that
    /// reaches the body without going through `run_nested`, such as a closure
    /// called straight onto `call_compiled_closure`.
    // Cost: O(d), d = the call frames the panic unwound past (O(1) when it does not panic).
    pub(crate) fn run_guarded_against_panic<T>(
        &mut self,
        body: impl FnOnce(&mut Self) -> Result<T, RuntimeError>,
    ) -> Result<T, RuntimeError> {
        install_vm_panic_hook();
        let prev = IN_VM_PANIC_BOUNDARY.with(|f| f.replace(true));
        let entry_call_frame_depth = self.call_frames.len();
        let entry_stack_depth = self.stack.len();
        let entry_caller_env_depth = self.caller_frame_depth();
        let entry_let_saves_mark = self.control.let_saves_len();
        let entry_test_assertion_depth = self.io.test_assertion_line_stack_depth();
        let entry_given_depth = self.topic_state.inline_given_scopes.len();
        let caught = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| body(self)));
        IN_VM_PANIC_BOUNDARY.with(|f| f.set(prev));
        match caught {
            Ok(r) => r,
            Err(payload) => {
                self.unwind_inline_given_scopes(entry_given_depth);
                self.recover_call_frames_after_panic(
                    entry_call_frame_depth,
                    entry_stack_depth,
                    entry_caller_env_depth,
                    entry_let_saves_mark,
                    entry_test_assertion_depth,
                );
                Err(vm_panic_error(panic_payload_message(payload.as_ref())))
            }
        }
    }

    /// The exec loop, borrowing `&mut self` so the `catch_unwind` closure in
    /// `run` does not move `self.interpreter` out (the caller must always get the
    /// interpreter back, even on panic).
    // Cost: O(L) entry (env->locals seeding, L = the chunk's own locals; label
    // validation is O(1) amortized) and exit (state/env sync), then O(1) per dispatched op:
    // an `ip` compare (a poll only at entry and on a backward transfer, or every op while
    // the profiler is armed; a GC safepoint / profiler sample amortized O(1)) plus `exec_one`.
    fn run_inner(
        &mut self,
        code: &CompiledCode,
        compiled_fns: &CompiledFns,
    ) -> Result<Option<Value>, RuntimeError> {
        validate_labels(code)?;
        // Initialize local variable slots
        self.locals.refill_slots(code.locals.len());
        for (i, name) in code.locals.iter().enumerate() {
            // The invocant is in the frame record, not in the env (ADR-14843).
            if name == "self" {
                if let Some(invocant) = self.frame_fixtures().and_then(|f| f.invocant.as_ref()) {
                    self.locals[i] = invocant.clone();
                }
            } else if code.hiding_block_slots.contains(&(i as u32)) {
                // The entry is the variable that the slot's hides.
            } else if let Some(val) = self.env().get(name) {
                self.locals[i] = val.clone();
            }
        }
        self.load_state_locals(code);
        let root_once_scope = self.control.next_once_scope_id();
        self.control.push_once_scope(root_once_scope);
        // CheckPhaserStart/CheckPhaserEnd are ops inlined into `code` around a
        // CHECK/BEGIN phaser body (`compile_check_phaser`); a normal run pairs
        // every Start with a matching End. When the phaser body throws, the
        // error short-circuits this loop below and the End op is never
        // reached, so `check_phaser_depth` would otherwise leak past this
        // call — wrapping an unrelated LATER error (e.g. a die in an INIT
        // phaser evaluated by a subsequent EVAL sharing this Interpreter) in
        // X::Comp::BeginTime too. Snapshot the entry depth so every error
        // exit below can restore it after deciding whether to wrap.
        let entry_check_phaser_depth = self.control.check_phaser_depth;
        let entry_check_phaser_kinds = self.control.check_phaser_kinds.len();
        // ADR-0041 §9: the BEGIN-time visibility frames are pushed by
        // `CheckPhaserStart` AND by the value-position `BEGIN` opcode (which
        // does not raise `check_phaser_depth`), so unwind them by their own
        // entry depth rather than by the phaser depth.
        let entry_begin_time_depth = self.control.begin_time_hidden.len() as u32;
        let entry_given_depth = self.topic_state.inline_given_scopes.len();
        let mut ip = 0;
        // VM poll (design doc §1.2): between instructions no container borrow
        // is live, so a cycle collect may run here. Fires on worker threads
        // too: the dead sweep runs while other mutators are live, the cycle
        // scan first stops the world (`gc::stw`, design §6.1). Placement —
        // entry and backward transfers only, unless the profiler is armed —
        // and its stop-the-world bound: `vm_poll::DispatchPolls`.
        let polls = crate::vm::vm_poll::DispatchPolls::enter(code);
        let mut poll_due = true;
        // The entry poll is not a loop arrival (`poll_code`'s `arrival`);
        // every later due poll follows a backward transfer.
        let mut at_entry = true;
        while ip < code.ops.len() {
            if polls.due(poll_due) {
                crate::vm::vm_poll::poll_code(
                    crate::gc::SafepointKind::Backedge,
                    ip as u32,
                    code,
                    self,
                    poll_due && !at_entry,
                );
                at_entry = false;
            }
            let op_ip = ip;
            if let Err(e) = self.exec_one(code, &mut ip, compiled_fns, polls) {
                // A callee's `succeed`/`proceed` a flattened ladder catches
                // (ADR-22515 D4).
                if let Some(target_ip) = self.ladder_catch(code, entry_given_depth, op_ip, &e) {
                    ip = target_ip;
                    poll_due = ip <= op_ip;
                    continue;
                }
                if e.is_goto()
                    && let Some(label) = e.label.as_deref()
                    && let Some(target_ip) = self.find_label_target(code, label)
                {
                    ip = target_ip;
                    poll_due = ip <= op_ip;
                    continue;
                }
                if e.is_warn() && self.control.control_handler_depth == 0 {
                    if !self.io.warning_suppressed() {
                        self.write_warn_to_stderr(&e.message);
                    }
                    if let Some(v) = e.return_value {
                        self.stack.push(v);
                    }
                    ip += 1;
                    poll_due = ip <= op_ip;
                    continue;
                }
                self.unwind_inline_given_scopes(entry_given_depth);
                self.sync_state_locals(code);
                self.control.pop_once_scope();
                // An uncaught CX::Return signal that escapes the top-level
                // Interpreter loop means the lexical target routine was not on the
                // dynamic call stack when `return` executed, so it surfaces
                // as `X::ControlFlow::Return` with out-of-dynamic-scope set.
                // Only perform this conversion when the current dynamic call
                // stack contains no routine — otherwise the return is meant
                // for an enclosing routine that will catch it via its own
                // call-frame handling further up the stack.
                if e.is_return() && self.routine_stack().is_empty() && self.nested_run_depth == 0 {
                    let inner_err = self.dead_return_error();
                    if self.control.check_phaser_depth > entry_check_phaser_depth {
                        let phaser = self
                            .control
                            .check_phaser_kinds
                            .last()
                            .copied()
                            .unwrap_or("CHECK");
                        let wrapped = self.begin_time_error(inner_err, phaser);
                        self.control.check_phaser_depth = entry_check_phaser_depth;
                        self.control
                            .check_phaser_kinds
                            .truncate(entry_check_phaser_kinds);
                        self.unwind_check_phaser_catch_marks(entry_check_phaser_kinds);
                        self.begin_time_unwind_to(entry_begin_time_depth);
                        return Err(wrapped);
                    }
                    self.control.check_phaser_depth = entry_check_phaser_depth;
                    self.control
                        .check_phaser_kinds
                        .truncate(entry_check_phaser_kinds);
                    self.unwind_check_phaser_catch_marks(entry_check_phaser_kinds);
                    self.begin_time_unwind_to(entry_begin_time_depth);
                    return Err(inner_err);
                }
                // Wrap only an error leaving a BEGIN/CHECK region this run
                // entered. A nested run inside one (an `EVAL` the phaser body
                // calls, `throws-like 'code', ...`) hands its error back to that
                // body as is, so the body can still catch it; the run that owns
                // the region wraps whatever escapes it.
                if self.control.check_phaser_depth > entry_check_phaser_depth {
                    let phaser = self
                        .control
                        .check_phaser_kinds
                        .last()
                        .copied()
                        .unwrap_or("CHECK");
                    let wrapped = self.begin_time_error(e, phaser);
                    self.control.check_phaser_depth = entry_check_phaser_depth;
                    self.control
                        .check_phaser_kinds
                        .truncate(entry_check_phaser_kinds);
                    self.unwind_check_phaser_catch_marks(entry_check_phaser_kinds);
                    self.begin_time_unwind_to(entry_begin_time_depth);
                    return Err(wrapped);
                }
                self.control.check_phaser_depth = entry_check_phaser_depth;
                self.control
                    .check_phaser_kinds
                    .truncate(entry_check_phaser_kinds);
                self.unwind_check_phaser_catch_marks(entry_check_phaser_kinds);
                self.begin_time_unwind_to(entry_begin_time_depth);
                return Err(e);
            }
            poll_due = ip <= op_ip;
            if self.control.is_halted() {
                break;
            }
        }
        self.unwind_inline_given_scopes(entry_given_depth);
        self.sync_state_locals(code);
        self.control.pop_once_scope();
        // ADR-0041 §9 safety net: a BEGIN-time region whose closing opcode was
        // skipped (a caught throw, a `halt`) would otherwise keep sub
        // declarations rolled out of the registry for the rest of the program.
        self.begin_time_unwind_to(entry_begin_time_depth);
        // Sync local variables back to the interpreter's env so that
        // callers (e.g. eval_block_value) can observe side effects.
        self.sync_env_from_locals(code);
        let last_stack_value = self.stack.last().cloned();
        let fallback = self.topic_state.last_topic_value.clone();
        Ok(last_stack_value.or(fallback))
    }

    /// CP-3 collapse PoC: run a compiled block re-entrantly on the *existing* Interpreter,
    /// without the `mem::take(self)` + `Interpreter::new(self)` + `*self = interp`
    /// ping-pong that the interpreter-side carriers (`run_compiled_block`,
    /// `run_block_raw`, `eval_precompiled_block_fast`) use today.
    ///
    /// The ping-pong only exists because those carriers live on the `Interpreter`
    /// (no live Interpreter there), so each one spins up a fresh `Interpreter` whose per-execution
    /// registers (stack/locals/call_frames/topic/…) start empty. This method
    /// reproduces that "fresh registers, shared interpreter + env" semantics in
    /// place: it saves the current per-execution registers, resets them to the
    /// `Interpreter::new` defaults, runs the block (sharing `self.interpreter`/`self.env`
    /// directly), then restores. This is the mechanism that replaces the
    /// ping-pong once the `Interpreter` struct is dissolved into the Interpreter.
    ///
    /// Shared state (interpreter fields, env, registry/io/output handles) is
    /// intentionally *not* reset — the nested block must observe and mutate the
    /// same state, exactly as the inner ping-pong Interpreter does (it shares the moved
    /// interpreter and the loaned env). Caches are gen-counted, so keeping them
    /// across the nested run is correct and avoids churn.
    pub(crate) fn run_nested(
        &mut self,
        code: &CompiledCode,
        compiled_fns: &CompiledFns,
    ) -> Result<Option<Value>, RuntimeError> {
        // Use the guarded runner so a Rust panic in a re-entrant carrier
        // (run_compiled_block / eval_block_value / run_block_raw — e.g. a
        // `dies-ok { ... }` block) is caught and converted, exactly as the old
        // ping-pong `Interpreter::run` did. (The map/grep `run_reuse` loops call
        // `with_nested_registers` directly and keep their no-boundary behavior.)
        self.with_nested_registers(|me| me.run_inner_guarded(code, compiled_fns))
    }

    /// [`Self::run_nested`] for the body of a module, class or role.
    pub(crate) fn run_nested_declaration_body(
        &mut self,
        code: &CompiledCode,
        compiled_fns: &CompiledFns,
    ) -> Result<Option<Value>, RuntimeError> {
        self.with_nested_registers_keeping_marks(|me| me.run_inner_guarded(code, compiled_fns))
    }

    /// Take the recorded resume point if (and only if) it belongs to `code`.
    /// A mismatched fingerprint means the point was recorded in a different
    /// (typically callee) frame — resuming there would jump to an arbitrary
    /// op in this frame, so it is discarded instead.
    #[inline]
    pub(crate) fn take_resume_ip_for(&mut self, code: &CompiledCode) -> Option<usize> {
        match self.resume_ip {
            Some((fp, ip)) if fp == resume_code_fp(code) => {
                self.resume_ip = None;
                Some(ip)
            }
            _ => None,
        }
    }

    /// Take the pending `TagContainerRef` signal if (and only if) it was set
    /// by `code`. The tag is emitted immediately before the for/given op that
    /// consumes it, always in the same code object, so a fingerprint mismatch
    /// means the tag leaked out of a callee frame (a routine body's own
    /// tagged loop that returned before any same-frame consumer ran) — it is
    /// discarded, never applied to this frame's locals.
    #[inline]
    pub(crate) fn take_container_ref_for(
        &mut self,
        code: &CompiledCode,
    ) -> Option<(String, Option<u32>)> {
        let (name, slot, fp) = self.topic_state.container_ref_var.take()?;
        (fp == resume_code_fp(code)).then(|| (name.as_str().to_string(), slot))
    }

    pub(crate) fn with_nested_registers<R>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        // Read-only marks are kept by bare name, so a `my $p` in the nested
        // code lifts the mark of an outer read-only `$p`. The scope puts back
        // what the run changed, once per run and not per loop iteration
        // (#23433).
        let _readonly_guard = crate::vm::vm_call_state_guard::ReadonlyFrameGuard::new(self);
        self.with_nested_registers_keeping_marks(f)
    }

    /// [`Self::with_nested_registers`] for the body of a module, class or role:
    /// a `my @names is List` there stays read-only for the routines of that
    /// body, which run after it, so its marks outlive the run.
    fn with_nested_registers_keeping_marks<R>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        // GC safepoint (§9.2a `nested_run`): the nested-VM entry boundary.
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::NestedRun, 0);
        // Save the per-execution registers (the fields `Interpreter::new` initializes
        // fresh) and reset them to their fresh-Interpreter defaults for the nested run.
        let saved_stack = std::mem::take(&mut self.stack);
        let saved_locals_base = self.locals.push_frame(0);
        let entry_given_depth = self.topic_state.inline_given_scopes.len();
        let saved_upvalues = std::mem::take(&mut self.upvalues);
        // ADR-19969: the suspended run's call frames are parked where an
        // inline `CATCH` handler it installed can find them again.
        self.control
            .nested_run_frames
            .push(std::mem::take(&mut self.call_frames));
        let saved_resume_ip = self.resume_ip.take();
        // ADR-19969 (amending ADR-0072): the outer run's CATCH regions stay
        // registered, so a `die` inside the nested run (a map/grep callback,
        // an EVAL) runs an outer handler at its throw site and `.resume`
        // continues the callback, as on rakudo. A region the nested run
        // leaves open (it ended by unwinding) is dropped on the way out.
        let saved_catch_handlers_len = self.control.catch_handlers.len();
        let saved_last_topic = self.topic_state.last_topic_value.take();
        let saved_topic_save_stack = std::mem::take(&mut self.topic_state.topic_save_stack);
        let saved_topic_source_var = self.topic_state.take_topic_source();
        let saved_element_source = self.topic_state.element_source.take();
        let saved_element_topic_cell = self.topic_state.element_topic_cell.take();
        let saved_container_ref_var = self.topic_state.container_ref_var.take();
        let saved_container_ref_reversed = self.topic_state.container_ref_reversed;
        let saved_quanthash_bind_params =
            std::mem::take(&mut self.topic_state.quanthash_bind_params);
        let saved_for_param_restore_stack =
            std::mem::take(&mut self.topic_state.for_param_restore_stack);
        let saved_local_bind_pairs = std::mem::take(&mut self.local_bind_pairs);
        let saved_block_declared_vars = self.lexicals.block_declared_vars.push_frame();
        let saved_loop_local_vars = self.topic_state.loop_local_vars.push_frame();
        let saved_loop_local_saved_env = self.topic_state.loop_local_saved_env.push_frame();
        // ADR-0027: a nested run (EVAL, dies-ok/lives-ok block, ...) starts
        // with an empty loop-owned vouch, for the same isolation rationale as
        // `active_loop_param_names` below — its own closures must not
        // inherit an unrelated enclosing loop's frozen-capture vouch.
        let saved_frame_owned = std::mem::take(&mut self.frame_owned);
        // ADR-0023: a routine called from a loop body starts with an empty
        // active-loop-param stack, so a spawn inside the callee whose free
        // variable merely shares an OUTER loop's parameter name is not
        // mistaken for that loop's own per-iteration binding.
        let saved_active_loop_param_names = self.topic_state.active_loop_param_names.push_frame();
        let saved_outer_scope_locals = std::mem::take(&mut self.outer_scope_locals);
        let saved_pending_alias_bind_names =
            std::mem::take(&mut self.coherence.pending_alias_bind_names);
        let saved_in_smartmatch_rhs = self.topic_state.in_smartmatch_rhs;
        let saved_transliterate = self.topic_state.transliterate_in_smartmatch;
        let saved_substitution = self.topic_state.substitution_in_smartmatch;
        let saved_copy = self.topic_state.copy_in_smartmatch;
        let saved_method_dispatch_pure = self.dispatch.method_dispatch_pure;
        // Save AND clear the whole mark-context one-shot flag family in one
        // step (`crate::runtime::mark_context`): they are a single packed
        // word plus the share-source name, so this boundary no longer spells
        // out nine `get`s here and nine `set(false)`s below. Folding them
        // also closed a gap — `param_raw_bind_context` was the one member
        // this boundary never isolated, though `MarkContextGuard` (the same
        // isolation for an ordinary call) always did.
        let (saved_mark_flags, saved_mark_share_source) = self.mark_ctx.take_all();
        let saved_loop_cond_active = self.topic_state.loop_cond_active;
        let saved_state_scope_id = self.lexicals.state_scope_id.take();
        // A fallback-dispatched routine body hands its registration clone id
        // across this register reset (see `pending_nested_state_scope`).
        self.lexicals
            .state_scope_id
            .set(self.lexicals.pending_nested_state_scope.take());
        let saved_gather_for_loop_resume = self.async_state.gather_for_loop_resume.take();
        let saved_rw_map_topic_capture = self.async_state.rw_map_topic_capture.take();
        // A nested-registers run (the map/grep/first eager fast paths above
        // all) executes its whole Rust-level loop over `list_items` in one
        // shot with no way to snapshot/resume mid-iteration — unlike a
        // bytecoded `ForLoop`/`while`, there is no `ForLoopResumeState` for
        // "which source index was this run resumed at" (and the line above
        // already discards any inner `gather_for_loop_resume` this run sets,
        // for exactly that reason: it can't be honored across this
        // boundary). So a `take` reaching the gather's take-limit here must
        // never raise the immediate suspend signal (`take_value`'s
        // non-deferred branch) — that would abandon every following element
        // of this run's OWN loop, silently truncating the result (#8783: a
        // `gather @list.map: *.take` consumed lazily one pull at a time only
        // ever produced the single element pulled through before the first
        // `take` hit `needed`). Deferring instead (mirroring the
        // condition-driven while/C-style loops' own boundary defer) lets the
        // run's loop keep going to its natural end, taking every element in
        // one pass — the same "whole batch in one pull" shape the coroutine
        // driver already accepts for e.g. `deepmap`.
        let saved_lazy_take_boundary_defer =
            std::mem::replace(&mut self.async_state.lazy_take_boundary_defer, true);
        let saved_gather_suspend_pending =
            std::mem::replace(&mut self.async_state.gather_suspend_pending, false);
        // `current_code` is the raw address of the *caller's* live `CompiledCode`
        // (see `exec_one`'s `self.current_code = code as *const CompiledCode as
        // usize;` and the unsafe deref in `writeback_multidim_var_to_local`).
        // `f` below runs a nested, ephemeral `CompiledCode` (e.g. a `dies-ok { }`
        // block's `compile_block_value` result, owned by a stack-local in
        // `eval_block_value`) that is dropped the instant `f` returns. Without
        // restoring the caller's address here, `current_code` is left dangling —
        // pointing at freed stack memory the next nested call's frame promptly
        // reuses — and any *later* unsafe deref of it is undefined behavior
        // (observed as a SIGABRT "slice::from_raw_parts requires the pointer to
        // be aligned and non-null" panic inside `builtin_multidim_delete`,
        // roast S32-array/multislice-6e.t, whenever a `dies-ok`/`lives-ok`/
        // `throws-like`/EVAL block ran earlier in the same program).
        let saved_current_code = self.current_code;

        self.topic_state.in_smartmatch_rhs = false;
        self.topic_state.transliterate_in_smartmatch = false;
        self.topic_state.substitution_in_smartmatch = false;
        self.topic_state.copy_in_smartmatch = false;
        self.dispatch.method_dispatch_pure = false;
        self.topic_state.container_ref_reversed = false;
        self.accessor_ref().set(false);
        self.topic_state.loop_cond_active = false;
        self.nested_run_depth += 1;

        let result = f(self);

        self.nested_run_depth = self.nested_run_depth.saturating_sub(1);

        // Restore the outer execution registers.
        self.unwind_inline_given_scopes(entry_given_depth);
        self.stack = saved_stack;
        self.locals.pop_frame(saved_locals_base);
        self.upvalues = saved_upvalues;
        self.call_frames = self.control.nested_run_frames.pop().unwrap_or_default();
        self.resume_ip = saved_resume_ip;
        self.control
            .catch_handlers
            .truncate(saved_catch_handlers_len);
        self.topic_state.last_topic_value = saved_last_topic;
        self.topic_state.topic_save_stack = saved_topic_save_stack;
        self.topic_state
            .restore_topic_source(saved_topic_source_var);
        self.topic_state.element_source = saved_element_source;
        self.topic_state.element_topic_cell = saved_element_topic_cell;
        self.topic_state.container_ref_var = saved_container_ref_var;
        self.topic_state.container_ref_reversed = saved_container_ref_reversed;
        self.topic_state.quanthash_bind_params = saved_quanthash_bind_params;
        self.topic_state.for_param_restore_stack = saved_for_param_restore_stack;
        self.local_bind_pairs = saved_local_bind_pairs;
        self.lexicals
            .block_declared_vars
            .pop_frame(saved_block_declared_vars);
        self.topic_state
            .loop_local_vars
            .pop_frame(saved_loop_local_vars);
        self.topic_state
            .loop_local_saved_env
            .pop_frame(saved_loop_local_saved_env);
        self.frame_owned = saved_frame_owned;
        self.topic_state
            .active_loop_param_names
            .pop_frame(saved_active_loop_param_names);
        self.outer_scope_locals = saved_outer_scope_locals;
        self.coherence.pending_alias_bind_names = saved_pending_alias_bind_names;
        self.topic_state.in_smartmatch_rhs = saved_in_smartmatch_rhs;
        self.topic_state.transliterate_in_smartmatch = saved_transliterate;
        self.topic_state.substitution_in_smartmatch = saved_substitution;
        self.topic_state.copy_in_smartmatch = saved_copy;
        self.dispatch.method_dispatch_pure = saved_method_dispatch_pure;
        self.mark_ctx
            .restore_all(saved_mark_flags, saved_mark_share_source);
        self.topic_state.loop_cond_active = saved_loop_cond_active;
        self.lexicals.state_scope_id.set(saved_state_scope_id);
        self.async_state.gather_for_loop_resume = saved_gather_for_loop_resume;
        self.async_state.rw_map_topic_capture = saved_rw_map_topic_capture;
        self.current_code = saved_current_code;
        self.async_state.lazy_take_boundary_defer = saved_lazy_take_boundary_defer;
        // A `take` in `f` that reached the pull's limit still waits for the
        // next boundary outside it. (A pull run inside `f` cleared its own.)
        self.async_state.gather_suspend_pending |= saved_gather_suspend_pending;

        // The nested run shares `self.env` and may have mutated outer lexicals
        // (e.g. a deferred role-body statement writing an enclosing `my $x`).
        // Those writes land in `env`, but the restored outer `locals` slots are
        // stale, so flag the dual-store dirty to force a reload from env before
        // the outer execution next reads a local. (The ping-pong achieved this
        // implicitly: the inner Interpreter's env flowed back through the interpreter and
        // the caller re-synced from it.)

        result
    }

    /// Run compiled bytecode without consuming self.
    /// Used by map/grep to avoid Interpreter creation/destruction per iteration.
    // Cost: O(L) per call, L = the body's OWN locals (seeded from env by name, as
    // MoarVM initializes a frame's registers) -- independent of the enclosing frame's
    // size; label validation is O(1) amortized -- then O(1) per op.
    pub(crate) fn run_reuse(
        &mut self,
        code: &CompiledCode,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        self.run_reuse_seeded(code, compiled_fns, None, &mut Vec::new())
    }

    /// [`Self::run_reuse`] with local slot `seed.0` started at `seed.1`
    /// instead of at the env's binding of its name: an inline map/grep loop
    /// hands its body the topic this way (#19323).
    // Cost: as `run_reuse`.
    pub(crate) fn run_reuse_seeded(
        &mut self,
        code: &CompiledCode,
        compiled_fns: &CompiledFns,
        mut seed: Option<(usize, Value)>,
        params: &mut Vec<(usize, Value)>,
    ) -> Result<(), RuntimeError> {
        let entry_given_depth = self.topic_state.inline_given_scopes.len();
        validate_labels(code)?;
        self.stack.clear();
        // Initialize local variable slots
        self.locals.resize_slots(code.locals.len());
        let loop_topic = crate::symbol::wk::loop_topic();
        for (i, name) in code.locals.iter().enumerate() {
            if let Some((_, val)) = seed.take_if(|(slot, _)| *slot == i) {
                self.locals[i] = val;
            } else if let Some(pos) = params.iter().position(|(slot, _)| *slot == i) {
                // A slot-bound parameter of an inline loop body (#22907).
                self.locals[i] = params.swap_remove(pos).1;
            } else if code.locals_sym.get(i) == Some(&loop_topic) {
                // An unseeded topic slot starts at the env's topic, the
                // binding a `$_` read by name would have found.
                self.locals[i] = self
                    .env()
                    .get_sym(crate::symbol::wk::topic())
                    .cloned()
                    .unwrap_or(Value::NIL);
            } else if let Some(val) = self.env().get(name) {
                self.locals[i] = val.clone();
            } else {
                self.locals[i] = Value::NIL;
            }
        }
        self.load_state_locals(code);
        let root_once_scope = self.control.next_once_scope_id();
        self.control.push_once_scope(root_once_scope);
        let mut ip = 0;
        // VM poll (design doc §1.2): between instructions no container borrow
        // is live, so a cycle collect may run here. Fires on worker threads
        // too: the dead sweep runs while other mutators are live, the cycle
        // scan first stops the world (`gc::stw`, design §6.1). Placement —
        // entry and backward transfers only, unless the profiler is armed —
        // and its stop-the-world bound: `vm_poll::DispatchPolls`.
        let polls = crate::vm::vm_poll::DispatchPolls::enter(code);
        let mut poll_due = true;
        // The entry poll is not a loop arrival (`poll_code`'s `arrival`);
        // every later due poll follows a backward transfer.
        let mut at_entry = true;
        while ip < code.ops.len() {
            if polls.due(poll_due) {
                crate::vm::vm_poll::poll_code(
                    crate::gc::SafepointKind::Backedge,
                    ip as u32,
                    code,
                    self,
                    poll_due && !at_entry,
                );
                at_entry = false;
            }
            let op_ip = ip;
            if let Err(e) = self.exec_one(code, &mut ip, compiled_fns, polls) {
                // A callee's `succeed`/`proceed` a flattened ladder catches
                // (ADR-22515 D4).
                if let Some(target_ip) = self.ladder_catch(code, entry_given_depth, op_ip, &e) {
                    ip = target_ip;
                    poll_due = ip <= op_ip;
                    continue;
                }
                if e.is_goto()
                    && let Some(label) = e.label.as_deref()
                    && let Some(target_ip) = self.find_label_target(code, label)
                {
                    ip = target_ip;
                    poll_due = ip <= op_ip;
                    continue;
                }
                if e.is_warn() && self.control.control_handler_depth == 0 {
                    if !self.io.warning_suppressed() {
                        self.write_warn_to_stderr(&e.message);
                    }
                    if let Some(v) = e.return_value {
                        self.stack.push(v);
                    }
                    ip += 1;
                    poll_due = ip <= op_ip;
                    continue;
                }
                self.unwind_inline_given_scopes(entry_given_depth);
                self.sync_state_locals(code);
                self.control.pop_once_scope();
                return Err(e);
            }
            poll_due = ip <= op_ip;
            if self.control.is_halted() {
                break;
            }
        }
        self.unwind_inline_given_scopes(entry_given_depth);
        self.sync_state_locals(code);
        self.control.pop_once_scope();
        Ok(())
    }

    /// The `state` scope a code object's body must run under.
    ///
    /// A NAMED sub's is its REGISTRATION clone id (env
    /// `__mutsu_callable_id::Pkg::name`, refreshed on every `RegisterSub`
    /// execution) — the same id the cold named path uses — so a nested named sub
    /// re-initializes per enclosing call while a top-level sub's state persists,
    /// regardless of which dispatch path a call takes. Anonymous closures (and
    /// named subs with no registration record) keep the Sub value's identity,
    /// which is minted afresh by each `MakeClosure` and so IS the clone.
    ///
    /// A closure clone of a named routine (`&f.clone`, `&f but R`) carries its
    /// own scope in its routine cell and runs there, not in the routine's
    /// registration scope (#18165).
    pub(crate) fn sub_state_scope_id(&self, data: &crate::value::SubData) -> u64 {
        if let Some(scope) = data.routine_cell.shared_state_scope() {
            return scope;
        }
        if !crate::value::SubData::is_named_routine(data) {
            return data.id;
        }
        let key =
            crate::runtime::runtime_var_meta::callable_id_key_for_syms(data.package, data.name);
        self.registration_callable_id(key)
            .map_or(data.id, |i| i as u64)
    }

    /// A direct block owns its clone; a routine also bounds per-call blocks.
    // Cost: O(1) expected, including a named routine's registration probe.
    pub(crate) fn callable_state_scope(
        &self,
        data: &crate::value::SubData,
    ) -> crate::state_scope::StateScopeId {
        let id = self.sub_state_scope_id(data);
        crate::state_scope::StateScopeId::for_callable(id, data.is_bare_block)
    }

    /// Publish a just-written local to the state store when that slot holds a
    /// `state` variable.
    ///
    /// A `state` variable is one CONTAINER shared by every invocation of its
    /// clone, so a re-entrant call must observe a mutation the outer frame has
    /// already made. The slot is per-frame and only syncs to the store at frame
    /// exit, so without this write-through the inner frame's `load_state_locals`
    /// read the value from *before* the outer frame ran — which made
    /// `sub f { my @a = 1, (f() unless $++) }` (roast S02-types/array.t
    /// "works fine when re-entrant") recurse until the stack overflowed.
    ///
    /// Free for the overwhelmingly common state-free `CompiledCode`: one
    /// `is_empty` test. Otherwise one hash probe on the chunk's op-scan index,
    /// however many `state` declarations the chunk holds (#11347).
    pub(crate) fn publish_state_local(&mut self, code: &CompiledCode, slot: u32) {
        if code.state_locals.is_empty() {
            return;
        }
        let slot = slot as usize;
        let Some(key) = code.state_key_for_slot(slot) else {
            return;
        };
        let Some(local) = self.locals.get(slot) else {
            return;
        };
        let scoped = self.state_store_key(code, key);
        // The store already holds this very cell (every store after
        // `StateVarInit` boxed the variable): the write went through it, so
        // there is nothing to re-key. Re-inserting it cost a clone, a release
        // and a second probe per store (#7573).
        //
        // A store that holds a different cell is a `:=` rebind of the
        // variable (`$m := $v`): it rebinds the name for this call only, and
        // the next call still sees the original state container, as in Rakudo
        // (#22371). So that is not published either.
        if local.is_container_ref()
            && self
                .lexicals
                .get_state_var(scoped)
                .is_some_and(|stored| stored.same_binding(local) || stored.is_container_ref())
        {
            return;
        }
        let val = local.clone();
        loan_env!(self, set_state_var(scoped, val));
    }

    /// The key under which the store holds the `state` variable `key` of `code`:
    /// one for each clone of a closure, one for all of them if the variable is of
    /// an `ENTER` phaser's block.
    // Cost: that of `CompiledCode::is_enter_state`, almost always O(1).
    #[inline]
    pub(crate) fn state_store_key(
        &self,
        code: &CompiledCode,
        key: Symbol,
    ) -> crate::state_scope::StateKey {
        if code.is_enter_state(key) {
            return (key, None);
        }
        self.lexicals.scoped_state_key(key)
    }

    // Both loaders/syncers resolve the key through `scoped_state_key`, matching
    // `StateVarInit`/`StateVarInitGuard`/`reset_state_locals_in_range` — the
    // store must be read and written under ONE key shape or a scope-id'd init
    // and a raw sync silently diverge (a no-op when `state_scope_id` is None,
    // which is every path that existed before the inline-map scoping).
    fn load_state_locals(&mut self, code: &CompiledCode) {
        for (slot, key) in code.frame_state_locals() {
            let scoped_key = self.lexicals.scoped_state_key(*key);
            if let Some(val) = self.lexicals.get_state_var(scoped_key) {
                self.locals[*slot] = val.clone();
            }
        }
    }

    fn sync_state_locals(&mut self, code: &CompiledCode) {
        for (slot, key) in code.frame_state_locals() {
            let local_name = &code.locals[*slot];
            // A slot-only state local has no current env mirror under the
            // precise-sync regime; an older declaration seed may still be
            // present there.  Persist the authoritative slot in that case.
            // Name-based consumers are folded into `needs_env_sync` and retain
            // the env-first path for their out-of-slot mutations.
            let val = if code.needs_env_sync.get(*slot).copied().unwrap_or(true) {
                self.env()
                    .get(local_name)
                    .cloned()
                    .unwrap_or_else(|| self.locals[*slot].clone())
            } else {
                self.locals[*slot].clone()
            };
            let scoped_key = self.lexicals.scoped_state_key(*key);
            self.sync_state_var(scoped_key, val);
        }
    }

    /// Sync only state variables whose `StateVarInit` opcode falls within
    /// the given instruction range [start..end). This avoids prematurely
    /// syncing state variables that haven't been initialized yet.
    pub(crate) fn sync_state_locals_in_range(
        &mut self,
        code: &CompiledCode,
        start: usize,
        end: usize,
    ) {
        // Only the state locals initialised in this loop's own range (#11347).
        code.for_each_state_local_in_range(start, end, |i| {
            if code.phaser_state(i).is_some() {
                return;
            }
            let (slot, key) = &code.state_locals[i];
            let local_name = &code.locals[*slot];
            // Same store-selection rule as the routine-exit sibling in
            // `vm_closure_dispatch` (see its comment): read whichever store is
            // authoritative for this slot. Once ADR-0018 narrowed a for-loop
            // frame's env sync from a frame-wide blanket to the loop's own baked
            // slots, a plain `state $t` in the body no longer mirrors to env, so
            // an env-first read persisted the value the DECLARATION seeded and
            // the accumulation vanished (`gather { for 1..3 { state $t = 0; $t =
            // $t + 1; take $t } }` yielded 1 1 1). A state var that IS
            // env-synced keeps its mirror current and may have been written
            // there by name — a dynamic `s///` replacement bumping it leaves the
            // slot at the pre-replacement value — so that case still reads env
            // first.
            let slot_authoritative = !code.needs_env_sync.get(*slot).copied().unwrap_or(false);
            let scoped_key = self.lexicals.scoped_state_key(*key);
            // The steady state of a loop body's `state` cell: the authoritative
            // store already IS the state store's binding, so there is nothing
            // to persist and no value to clone (#7573).
            let current = if slot_authoritative {
                self.locals.get(*slot)
            } else {
                self.env()
                    .get(local_name)
                    .or_else(|| self.locals.get(*slot))
            };
            if current.is_some_and(|v| self.lexicals.state_var_holds(scoped_key, v)) {
                return;
            }
            let val = if slot_authoritative {
                self.locals
                    .get(*slot)
                    .cloned()
                    .unwrap_or_else(|| self.env().get(local_name).cloned().unwrap_or(Value::NIL))
            } else {
                self.env()
                    .get(local_name)
                    .cloned()
                    .unwrap_or_else(|| self.locals[*slot].clone())
            };
            self.sync_state_var(scoped_key, val);
        });
    }

    /// Reset (drop from the state store) every state variable whose
    /// `StateVarInit` falls within [start..end). Called on entry to a compound
    /// loop opcode: each execution of the loop *statement* is a fresh clone of
    /// its body block (Raku clones a block each time its enclosing block
    /// runs), so `state` declarations inside the body — including nested loop
    /// bodies — re-run their initializers. Iterations within one execution
    /// share state (the loop re-invokes the same clone), which is why this
    /// runs at statement entry, not per iteration. Callers must skip this when
    /// resuming a suspended gather coroutine into the same loop opcode.
    // Cost: O(log p + m), p = StateVarInit ops of the chunk, m = those in the
    // range (`crate::op_scan_index`).
    pub(crate) fn reset_state_locals_in_range(
        &mut self,
        code: &CompiledCode,
        start: usize,
        end: usize,
    ) {
        code.for_each_state_local_in_range(start, end, |i| {
            if code.phaser_state(i) == Some(PhaserState::Enter) {
                return;
            }
            let scoped_key = self.lexicals.scoped_state_key(code.state_locals[i].1);
            self.remove_state_var(scoped_key);
        });
        code.for_each_block_once_in_range(start, end, |slot| {
            self.locals[slot as usize] = Value::NIL;
        });
    }

    /// Execute opcodes in [start..end), used by loop compound opcodes.
    /// Like `run_range`, but installs a `catch_unwind` boundary so a Rust panic
    /// (unwrap/index-OOB/overflow/...) raised anywhere inside the executed range
    /// — however deeply nested through other (unguarded) `run_range`/`run_reuse`
    /// frames — is converted into a catchable `X::AdHoc` `RuntimeError` rather
    /// than crashing the process. Used for the `try`/`CATCH` body so user error
    /// handlers can catch otherwise-fatal internal panics. The intermediate
    /// frames need no guard: Rust unwinding propagates through them up to this
    /// boundary, where it becomes a normal `Err` and flows through the existing
    /// exception machinery.
    pub(crate) fn run_range_guarded(
        &mut self,
        code: &CompiledCode,
        start: usize,
        end: usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        install_vm_panic_hook();
        let prev = IN_VM_PANIC_BOUNDARY.with(|f| f.replace(true));
        // Snapshot the call-frame/stack depth so a panic caught below can be
        // recovered from — see `recover_call_frames_after_panic`.
        let entry_call_frame_depth = self.call_frames.len();
        let entry_stack_depth = self.stack.len();
        let entry_caller_env_depth = self.caller_frame_depth();
        let entry_let_saves_mark = self.control.let_saves_len();
        let entry_test_assertion_depth = self.io.test_assertion_line_stack_depth();
        let entry_given_depth = self.topic_state.inline_given_scopes.len();
        let caught = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            self.run_range(code, start, end, compiled_fns)
        }));
        IN_VM_PANIC_BOUNDARY.with(|f| f.set(prev));
        match caught {
            Ok(r) => r,
            Err(payload) => {
                self.unwind_inline_given_scopes(entry_given_depth);
                self.recover_call_frames_after_panic(
                    entry_call_frame_depth,
                    entry_stack_depth,
                    entry_caller_env_depth,
                    entry_let_saves_mark,
                    entry_test_assertion_depth,
                );
                Err(vm_panic_error(panic_payload_message(payload.as_ref())))
            }
        }
    }

    // Cost: O(1) amortized JIT-entry probe (4-slot lock-free cache; O(r) under a mutex
    // for a chunk with more hot ranges, r = its ranges) plus O(1) per op run.
    pub(crate) fn run_range(
        &mut self,
        code: &CompiledCode,
        start: usize,
        end: usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        // The per-iteration poll of a compound loop (`vm_poll::DispatchPolls`):
        // each iteration enters its body here, and the poll is taken at the
        // range's first op whether it then runs natively or interpreted.
        self.run_range_polled(code, start, end, compiled_fns, true)
    }

    /// [`Self::run_range`] without its entry poll, for a loop's condition and
    /// step ranges: every iteration that runs one of them also runs the body
    /// through `run_range`, which polls, so a second poll per iteration buys
    /// no bound the first does not already give. The range's own back-edges
    /// still poll.
    // Cost: as `run_range`.
    pub(crate) fn run_range_unpolled(
        &mut self,
        code: &CompiledCode,
        start: usize,
        end: usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        self.run_range_polled(code, start, end, compiled_fns, false)
    }

    // Cost: as `run_range`.
    fn run_range_polled(
        &mut self,
        code: &CompiledCode,
        start: usize,
        end: usize,
        compiled_fns: &CompiledFns,
        entry_poll: bool,
    ) -> Result<(), RuntimeError> {
        let given_depth = self.topic_state.inline_given_scopes.len();
        let result = self.run_range_polled_inner(code, start, end, compiled_fns, entry_poll);
        if result.as_ref().is_err_and(|e| {
            !Self::is_await_park(e)
                && !crate::vm::vm_try_catch_gather::is_gather_take_limit_signal(e)
        }) {
            self.unwind_inline_given_scopes(given_depth);
        }
        result
    }

    // Cost: as `run_range`.
    fn run_range_polled_inner(
        &mut self,
        code: &CompiledCode,
        start: usize,
        end: usize,
        compiled_fns: &CompiledFns,
        entry_poll: bool,
    ) -> Result<(), RuntimeError> {
        if start >= end {
            // An empty body still has to poll: `while $cond {}` repeats through
            // its (unpolled) condition range and this body alone. A profile
            // run needs nothing here: the condition's ops poll one by one.
            if crate::vm::vm_poll::DispatchPolls::enter(code).due_without_ops(entry_poll) {
                crate::vm::vm_poll::poll_code(
                    crate::gc::SafepointKind::Backedge,
                    start as u32,
                    code,
                    self,
                    false,
                );
            }
            return Ok(());
        }
        // Hot-loop entry (ADR-0004 J4b): compound-loop bodies/conds call
        // run_range once per iteration, so a hot sub-range gets JIT-compiled
        // and runs natively. On a native-body error, the two signals the
        // interpreter loop resumes in place — goto to an in-range label and a
        // resumable warn — re-enter the interpreter loop below mid-range (all
        // state lives on the Interpreter, so continuing at the recorded ip is
        // exactly what the interpreter would have done); everything else
        // (control signals, exceptions) propagates to the caller unchanged.
        // While a parkable `start` body runs here (ADR-19820 §2), its own
        // ranges stay interpreted, so an `await` in them runs where it can
        // park, and every range is counted: an `await` parks only when the
        // construct running it can resume it (`TaskPark::ranges`).
        if !self.async_state.task_park.active.is_empty() {
            return self.run_range_counted(code, start, end, compiled_fns, entry_poll);
        }
        #[cfg(feature = "jit")]
        if let Some(r) =
            crate::vm::vm_jit::try_enter_range(self, code, start, end, compiled_fns, entry_poll)
        {
            return self.finish_native_range(code, start, end, compiled_fns, r);
        }
        self.run_range_from(code, start, start, end, compiled_fns, entry_poll)
    }

    /// [`Self::run_range_polled`] while a parkable `start` body runs on this
    /// interpreter (see there).
    // Cost: as `run_range`.
    #[cold]
    fn run_range_counted(
        &mut self,
        code: &CompiledCode,
        start: usize,
        end: usize,
        compiled_fns: &CompiledFns,
        entry_poll: bool,
    ) -> Result<(), RuntimeError> {
        self.async_state.enter_task_range();
        #[cfg(feature = "jit")]
        let r = if self.in_task_root_frame(code) {
            None
        } else {
            crate::vm::vm_jit::try_enter_range(self, code, start, end, compiled_fns, entry_poll)
        };
        #[cfg(feature = "jit")]
        let r = match r {
            Some(r) => self.finish_native_range(code, start, end, compiled_fns, r),
            None => self.run_range_from(code, start, start, end, compiled_fns, entry_poll),
        };
        #[cfg(not(feature = "jit"))]
        let r = self.run_range_from(code, start, start, end, compiled_fns, entry_poll);
        self.async_state.leave_task_range();
        r
    }

    /// The outcome of one native run of the range `[start, end)`: the two
    /// signals the interpreter loop resumes in place -- a goto to an in-range
    /// label and a resumable warn -- continue in the interpreter loop
    /// mid-range; everything else is the range's outcome unchanged.
    // Cost: O(1); a goto pays `find_label_target`, O(p), p = ops of the chunk.
    #[cfg(feature = "jit")]
    pub(super) fn finish_native_range(
        &mut self,
        code: &CompiledCode,
        start: usize,
        end: usize,
        compiled_fns: &CompiledFns,
        r: Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        let e = match r {
            Ok(()) => return Ok(()),
            Err(e) => e,
        };
        if e.is_goto()
            && let Some(label) = e.label.as_deref()
            && let Some(target_ip) = self.find_label_target(code, label)
            && (start..end).contains(&target_ip)
        {
            return self.run_range_from(code, target_ip, start, end, compiled_fns, false);
        }
        if e.is_warn() && self.control.control_handler_depth == 0 {
            if !self.io.warning_suppressed() {
                self.write_warn_to_stderr(&e.message);
            }
            if let Some(v) = e.return_value.clone() {
                self.stack.push(v);
            }
            // Every JIT shim that can surface a warn (CallFunc /
            // CallMethod / step) records a resume point; without
            // one there is no way to know where to continue, so
            // propagate loudly instead of guessing.
            if let Some(resume_point) = self.take_resume_ip_for(code) {
                return self.run_range_from(code, resume_point, start, end, compiled_fns, false);
            }
        }
        Err(e)
    }

    /// The interpreter loop of [`Self::run_range`], entered at `from` (== `start`
    /// except when resuming mid-range after a JIT'd body's goto/warn).
    // Cost: O(1) per dispatched op (an `ip` compare for the back-edge poll plus `exec_one`); a `goto`
    // pays `find_label_target`, O(p), p = ops of the chunk.
    fn run_range_from(
        &mut self,
        code: &CompiledCode,
        from: usize,
        start: usize,
        end: usize,
        compiled_fns: &CompiledFns,
        entry_poll: bool,
    ) -> Result<(), RuntimeError> {
        let mut ip = from;
        // The scope records this run may open, which only it may resume into.
        let given_base = self.topic_state.inline_given_scopes.len();
        // Same poll placement as the outer loop (`vm_poll::DispatchPolls`);
        // `entry_poll` is false for a loop's condition/step range and when
        // resuming mid-range after a native body, whose entry already polled.
        let polls = crate::vm::vm_poll::DispatchPolls::enter(code);
        let mut poll_due = entry_poll;
        while ip < end {
            if polls.due(poll_due) {
                crate::vm::vm_poll::poll_code(
                    crate::gc::SafepointKind::Backedge,
                    ip as u32,
                    code,
                    self,
                    poll_due,
                );
            }
            let op_ip = ip;
            if let Err(e) = self.exec_one(code, &mut ip, compiled_fns, polls) {
                // A callee's `succeed`/`proceed` a flattened ladder catches
                // (ADR-22515 D4).
                if let Some(target_ip) = self.ladder_catch(code, given_base, op_ip, &e) {
                    ip = target_ip;
                    poll_due = ip <= op_ip;
                    continue;
                }
                if e.is_goto()
                    && let Some(label) = e.label.as_deref()
                    && let Some(target_ip) = self.find_label_target(code, label)
                    && (start..end).contains(&target_ip)
                {
                    ip = target_ip;
                    poll_due = ip <= op_ip;
                    continue;
                }
                // Handle warn signals inline when no CONTROL handler is active.
                if e.is_warn() && self.control.control_handler_depth == 0 {
                    if !self.io.warning_suppressed() {
                        self.write_warn_to_stderr(&e.message);
                    }
                    if let Some(v) = e.return_value {
                        self.stack.push(v);
                    }
                    // If a resume point was recorded for the original warn
                    // site (e.g., when a CONTROL block rethrew the CX::Warn),
                    // resume there so execution continues after the warn
                    // rather than past whatever op propagated the signal.
                    if let Some(resume_point) = self.take_resume_ip_for(code) {
                        ip = resume_point;
                    } else {
                        ip += 1;
                    }
                    poll_due = ip <= op_ip;
                    continue;
                }
                return Err(e);
            }
            poll_due = ip <= op_ip;
            if self.control.is_halted() {
                break;
            }
        }
        Ok(())
    }

    /// Run LEAVE/KEEP/UNDO phaser queue with per-phaser error guarding.
    /// Each individual LEAVE phaser (delimited by `LeaveGuard` opcodes) is
    /// run independently. If one throws, the error is collected and execution
    /// continues with the next phaser. Collected exceptions are returned as
    /// an `X::PhaserExceptions` error at the end.
    // Cost: O(q) guard scan plus the phasers run, q = ops in the LEAVE/KEEP/UNDO queue.
    pub(crate) fn run_leave_queue_guarded(
        &mut self,
        code: &CompiledCode,
        start: usize,
        end: usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        if start >= end {
            return Ok(());
        }
        // Check if there are any LeaveGuard markers in this range
        let has_guards = (start..end).any(|i| matches!(code.ops[i], OpCode::LeaveGuard { .. }));
        if !has_guards {
            return self.run_range(code, start, end, compiled_fns);
        }

        let mut collected_errors: Vec<RuntimeError> = Vec::new();
        let mut ip = start;
        let polls = crate::vm::vm_poll::DispatchPolls::enter(code);
        let given_base = self.topic_state.inline_given_scopes.len();
        while ip < end {
            match &code.ops[ip] {
                OpCode::LeaveGuard { next } => {
                    let guard_next = *next as usize;
                    // Run this phaser's body (from ip+1 to guard_next). The
                    // guard catches what it throws, so it blocks the inline
                    // CATCH chain like a `try` does (ADR-0072): a `die` in a
                    // LEAVE is collected here, never handled at its throw.
                    self.push_catch_marker();
                    let result = self.run_range(code, ip + 1, guard_next, compiled_fns);
                    self.control.catch_handlers.pop();
                    if let Err(e) = result {
                        collected_errors.push(e);
                    }
                    ip = guard_next;
                }
                _ => {
                    // Non-guarded code before the first guard; run normally
                    self.exec_one_ladder_polled(code, &mut ip, compiled_fns, polls, given_base)?;
                }
            }
        }

        if collected_errors.is_empty() {
            Ok(())
        } else if collected_errors.len() == 1 {
            Err(collected_errors.into_iter().next().unwrap())
        } else {
            // Create X::PhaserExceptions with all collected exceptions
            let exceptions: Vec<Value> = collected_errors
                .iter()
                .map(|e| {
                    if let Some(ex) = e.exception.as_ref() {
                        *ex.clone()
                    } else {
                        let mut attrs = std::collections::HashMap::new();
                        attrs.insert("message".to_string(), Value::str(e.message.to_string()));
                        Value::make_instance(crate::sym!("Exception"), attrs)
                    }
                })
                .collect();
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("exceptions".to_string(), Value::array(exceptions));
            let exception = Value::make_instance(crate::sym!("X::PhaserExceptions"), attrs);
            let mut err = RuntimeError::new("Multiple exceptions in LEAVE phasers".to_string());
            err.exception = Some(Box::new(exception));
            Err(err)
        }
    }

    // Cost: O(1) amortized (the chunk's label table -- `crate::op_scan_index`).
    pub(crate) fn find_label_target(&self, code: &CompiledCode, label: &str) -> Option<usize> {
        code.label_target(label)
    }

    /// Itemize a value read from a `$` scalar container so it behaves as a
    /// single element in list context. Arrays/Lists flip to their itemized
    /// `ArrayKind`; a Hash sets its `itemized` flag (mirroring `ArrayKind` — the
    /// value stays a `Hash` value, so value operations never see a wrapper and
    /// nothing leaks); a Seq is wrapped in a `Scalar`. Already-itemized
    /// values and non-container scalars pass through unchanged. (Set/Bag/Mix are
    /// only itemized in the `@a = $var` path — see `ItemizeVar` — not in general
    /// `$(...)` itemization, to avoid leaking a `Scalar` wrapper into set ops.)
    pub(crate) fn itemize_value(val: Value) -> Value {
        // A raw VM collection has no itemized form: a `$` container holds the
        // same raw object (ADR-12666), as `.item` keeps it.
        // A lazy Match is stored as it is (the `_` arm below), and viewing it
        // would materialize its attribute map.
        // A scalar leaf (Int, Num, Str, Bool, Nil, a type object) passes
        // through (the `_` arm below): answer from the tag (ADR-22594).
        if val.is_scalar_leaf()
            || val.is_vm_collection()
            || val.is_iteration_buffer_view()
            || val.is_lazy_match_value()
        {
            return val;
        }
        // An Array/List takes its arm below through the typed peek; an
        // itemized one passes through (the `_` arm).
        let array_item = val.as_array().map(|(items, kind)| {
            (!kind.is_itemized()).then(|| Value::array_with_kind(items.clone(), kind.itemize()))
        });
        if let Some(item) = array_item {
            return item.unwrap_or(val);
        }
        match val.view() {
            ValueView::Array(items, kind) if !kind.is_itemized() => {
                Value::array_with_kind(items.clone(), kind.itemize())
            }
            ValueView::Hash(_) => val.with_hash_itemized(true),
            // A `Slip` records the `$` container on the value too (`slip(5, 6)
            // .item.raku` is `$(slip(5, 6))`), as a second tag over the same
            // element `Arc`. It must NOT become a `Scalar` wrapper: that is the
            // "stop flattening" marker, and a `$`-held Slip still flattens
            // (`my $x = slip(5, 6); (1, $x, 2).elems` is 4).
            ValueView::Slip(_) => val.with_slip_itemized(true),
            ValueView::Seq(body) if body.view() == crate::value::SeqView::ItemList => val,
            ValueView::Seq(body) if body.view() == crate::value::SeqView::List => {
                Value::seq_body(body.as_item_list_view())
            }
            ValueView::Seq(body) => Value::scalar(Value::seq_body(body.clone())),
            ValueView::HyperSeq(_) | ValueView::RaceSeq(_) => Value::scalar(val),
            ValueView::Instance { .. } => val.with_instance_itemized(true),
            // `{ ... } but R` is a Mixin wrapping the container, and the
            // itemization the `$` confers belongs to the container inside it:
            // `my $h = { a => 1 } but R; $h.raku` is `${:a(1)}`, exactly as it
            // is without the role. Itemize through the wrapper rather than
            // letting the Mixin hide the container from this match. A Seq takes
            // its item view: a `Scalar` box would hide it from the rows a mixin
            // looks up for what it wraps (#24280).
            ValueView::Mixin(inner, overrides) => Value::mixin_parts(
                std::sync::Arc::new(Self::itemize_value_for_element_store((**inner).clone())),
                overrides.clone(),
            ),
            // The cell an attribute was `:=`-bound to (`$!rc := Thing`) as an
            // accessor read hands it back from a `but`-mixin invocant: the item
            // is the cell's content, so `$.rc.^name` / `$.rc.new` see the value.
            ValueView::ContainerRef(cell) => Self::itemize_value(cell.load()),
            _ => val,
        }
    }

    /// [`Self::itemize_value`] for a genuine `Array`/`Hash` ELEMENT STORE
    /// (`%h<k> = val`, `@a[i] = val` — ADR-0040 slice 1), where a `Seq`
    /// value needs different handling than `itemize_value`'s general one.
    ///
    /// `itemize_value`'s `Seq` arm wraps it in a `Value::scalar` — correct
    /// for most callers (e.g. array-LITERAL construction, `my @a =
    /// (1..5).Seq,;`, whose pinned `.raku` rendering must NOT show the `$`
    /// marker for a Seq the way it does for List/Array/Hash — measured
    /// against raku, `t/collections/array/array-single-listy-raku-comma.t`
    /// row 16). But a genuine element STORE needs the `Seq` kept as a `Seq`
    /// (tagged `ItemSeq`, like `itemize_scalar_store_value`'s plain-scalar
    /// `$x = SEQ` already does), not wrapped in `Scalar`: the wrapper drops
    /// the NaN-boxed `Kind::Seq` tag, so `is_seq_value()` (a pure tag probe)
    /// reports `false` for a value that is still logically a Seq, and the
    /// reify-before-stringify guard in `coerce_stringy_operand` never runs —
    /// `eq`/interpolation on a still-deferred Seq stored into an element then
    /// silently reads the empty not-yet-pulled generation instead of
    /// reifying first (found via Net::Netmask's `enumerate(:nets)` results
    /// compared through `Test::is`).
    ///
    /// The `ItemSeq` view is also what keeps a bare `%h<k> .= unique;`
    /// statement's implicit sink from consuming the element it just stored
    /// (ADR-21448 D1; `t/lang/operators/dot-eq.t`'s `%a<foo>.=unique`).
    pub(crate) fn itemize_value_for_element_store(val: Value) -> Value {
        if let ValueView::Seq(body) = val.view() {
            return match body.view() {
                crate::value::SeqView::ItemList | crate::value::SeqView::ItemSeq => val,
                crate::value::SeqView::List => Value::seq_body(body.as_item_list_view()),
                crate::value::SeqView::Seq => Value::seq_body(body.as_item_seq_view()),
            };
        }
        Self::itemize_value(val)
    }

    /// Itemize an aggregate VALUE stored into a `$` scalar container by
    /// assignment (`=`), so a later read reflects the Scalar container:
    /// `my $x = [1,2,3]; $x.raku` is `$[1, 2, 3]` (rakudo checks
    /// `nqp::iscont(SELF)` in `Array.raku`). Only the Value-level `ArrayKind`
    /// flips (identity of the backing `ArrayData` is preserved, so `=`-shared
    /// containers keep aliasing). Binds (`:=`) must NOT go through this — they
    /// install the value itself, not a Scalar container. The topic `_` is
    /// excluded (container-alias writeback, see `itemize_scalar_assign_result`),
    /// as are `&`-sigiled and internal `__mutsu_` names.
    pub(crate) fn itemize_scalar_store(name: &str, val: Value) -> Value {
        if name_is_itemize_exempt(name) {
            return val;
        }
        Self::itemize_scalar_store_value(val)
    }

    /// [`Self::itemize_scalar_store`] for the parameter `name` of a loop's
    /// block. A `$_` written there (`for @a -> $_`) is a parameter as any
    /// other, not the topic that aliases its source (#24172). It holds the
    /// value the item had when the iteration began, not the item's container.
    // Cost: O(1).
    pub(crate) fn itemize_loop_param(name: &str, item: Value) -> Value {
        let item = crate::vm::vm_scalar_param_bind::bound_argument_value(item);
        if name == "_" {
            return Self::itemize_scalar_store_value(item);
        }
        Self::itemize_scalar_store(name, item)
    }

    /// What the plain `$` container of an untyped variable holds after `= val`:
    /// `val` as one item, and the default type object for `Nil`.
    // Cost: O(1).
    pub(crate) fn assigned_scalar_value(val: Value) -> Value {
        if val.is_nil() {
            return Value::package(crate::symbol::wk::any());
        }
        Self::itemize_scalar_store_value(val)
    }

    /// The value half of [`Self::itemize_scalar_store`], for a caller that has
    /// already settled the name half.
    pub(crate) fn itemize_scalar_store_value(val: Value) -> Value {
        // A raw VM collection stays raw in a `$` container (ADR-12666). A lazy
        // Match is stored as it is (the `_` arm below), and viewing it would
        // materialize its attribute map.
        // A scalar leaf (Int, Num, Str, Bool, Nil, a type object) passes
        // through (the `_` arm below): answer from the tag (ADR-22594).
        if val.is_scalar_leaf()
            || val.is_vm_collection()
            || val.is_iteration_buffer_view()
            || val.is_lazy_match_value()
        {
            return val;
        }
        // A plain instance takes its arm below through the header peek, not
        // the general view (ADR-22594).
        if val.plain_instance_class().is_some() {
            return val.with_instance_itemized(true);
        }
        // An Array/List takes its arm below through the typed peek; an
        // itemized one passes through (the `_` arm).
        let array_item = val.as_array().map(|(items, kind)| {
            (!kind.is_itemized()).then(|| Value::array_with_kind(items.clone(), kind.itemize()))
        });
        if let Some(item) = array_item {
            return item.unwrap_or(val);
        }
        match val.view() {
            ValueView::Array(items, kind) if !kind.is_itemized() => {
                Value::array_with_kind(items.clone(), kind.itemize())
            }
            // A Hash stored in a `$` scalar container is itemized per-holder:
            // `my $h = %x; $h.raku` is `${...}` while `%x.raku` stays `{...}`.
            // The per-holder itemization is a Value-level flag on the Hash
            // variant (mirroring `ArrayKind::ItemArray`): it shares the SAME
            // `HashData` Gc, so `=`-shared mutation still tracks, and the view
            // stays a plain hash so every consumer is transparent.
            ValueView::Hash(_) => val.with_hash_itemized(true),
            // A `Slip` stored in a `$` scalar container is itemized on the
            // value, by the same second-tag mechanism as the Hash arm above:
            // `my $x = slip(5, 6); $x.raku` is `$(slip(5, 6))` while a bare
            // `slip(5, 6).raku` stays `slip(5, 6)`. The view stays a `Slip`,
            // so the value keeps flattening everywhere it did before — a
            // `Scalar` wrapper would mean the opposite (stop flattening).
            ValueView::Slip(_) => val.with_slip_itemized(true),
            // A deferred `.cache` result is a List-view handle rather than a
            // real Array. Retag the handle without pulling its source, exactly
            // as the Array arm changes List -> ItemList without copying data.
            //
            // The item view is what exempts a `$`-held Seq/List from an
            // implicit statement sink (`my $s = (1,2,3).Seq;` alone must not
            // exhaust it; `$obj.w = (1,2,3).Seq;` neither, #9042): the sink
            // reads the handle, not the shared core (ADR-21448 D1).
            ValueView::Seq(body) if body.view() == crate::value::SeqView::ItemList => val,
            ValueView::Seq(body) if body.view() == crate::value::SeqView::List => {
                Value::seq_body(body.as_item_list_view())
            }
            // A real `Seq` records the `$` container on the HANDLE (a second
            // `SeqView` tag over the same reification core), not as a `Scalar`
            // wrapper: rakudo's single-argument rule still flattens a `$`-held
            // `Seq` into a `+@` slurpy (`my $s = (1,2,3).Seq; map {...}, $s`
            // yields three elements, unlike a `$`-held `List`), so the value
            // must stay a `Seq` to every consumer while `.raku` renders the
            // container. Retagging pulls nothing, so a lazy source stays lazy.
            ValueView::Seq(body) if body.view() == crate::value::SeqView::Seq => {
                Value::seq_body(body.as_item_seq_view())
            }
            // Unlike Arrays and Hashes, a Range has no itemized representation
            // of its own. A scalar container therefore keeps it as a Scalar
            // wrapper, making `$range` one subscript whose numeric value is the
            // range's element count rather than a slice selector.
            ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. } => val.item(),
            // A `but`-mixed container keeps the itemization the `$` confers —
            // see the Mixin arm of `itemize_value`.
            ValueView::Mixin(inner, overrides) => Value::mixin_parts(
                std::sync::Arc::new(Self::itemize_scalar_store_value((**inner).clone())),
                overrides.clone(),
            ),
            _ => val,
        }
    }

    /// Assigning `Nil` to an *untyped* scalar container resets it to the
    /// container's default type object, `Any` (`my $x = 5; $x = Nil` leaves
    /// `$x =:= Any`). Typed scalars reset to their own type object, handled
    /// separately. Only applies to genuine user scalar names — not `@`/`%`/`&`
    /// containers (which hold Nil as an element) nor internal `__mutsu_` temps.
    ///
    /// A scalar with an explicit `is default(X)` trait keeps its own default (the
    /// caller has already applied it), even when that default is `Nil` — e.g.
    /// `my $foo is default(Nil) = 42; $foo = Nil` leaves `$foo` as `Nil`, not
    /// `Any` — so such vars are excluded here.
    pub(crate) fn reset_nil_untyped_scalar(&self, name: &str, val: Value) -> Value {
        if val.is_nil()
            && !name.starts_with('@')
            && !name.starts_with('%')
            && !name.starts_with('&')
            // `$/` and `$!` default to Nil, not Any.
            && name != "/"
            && name != "!"
            && !name.contains("__mutsu")
            && self.var_default(name).is_none()
        {
            // A typed scalar attribute (`has Foo $.f; ... $!f = Nil`) resets to
            // its own type object, not Any. Attribute vars reach this untyped
            // branch because their type lives in the class registry, not in a
            // per-var constraint.
            if let Some(attr) = name.strip_prefix('!').or_else(|| name.strip_prefix('.'))
                && !attr.is_empty()
                && let Some(tc) = self.self_attr_type_constraint(name)
            {
                let (base, _) = crate::runtime::types::strip_type_smiley(&tc);
                return Value::package(crate::symbol::Symbol::intern(base));
            }
            Value::package(crate::symbol::wk::any())
        } else {
            val
        }
    }

    /// The declared type of the scalar attribute that a local/env name refers
    /// to (`!x` / `.x` inside a method), for the assignment type check. The
    /// per-variable `__mutsu_type::` lane cannot carry this: it is keyed by
    /// bare name and would conflate `!n` across unrelated classes, so the
    /// constraint is resolved against the current `self`'s class instead.
    ///
    /// `None` for non-attribute names, for `@`/`%` attributes (whose declared
    /// type constrains the *elements*, checked on the container paths) and for
    /// unconstrained `Mu`/`Any` attributes, so the ordinary untyped-scalar
    /// handling is untouched.
    pub(crate) fn scalar_attr_type_constraint(&self, name: &str) -> Option<String> {
        if name.starts_with('@') || name.starts_with('%') {
            return None;
        }
        let (_, _) = crate::value::attr_twigil_base(name)?;
        let tc = self.self_attr_type_constraint(name)?;
        (!matches!(tc.as_str(), "Mu" | "Any"))
            .then(|| self.package_type_spelling(&tc).unwrap_or(tc))
    }

    /// [`Self::scalar_attr_type_constraint`] for a caller that already holds
    /// `name`'s interned form.
    // Cost: O(1) on a memo hit (see `vm_attr_type_constraint`).
    pub(crate) fn scalar_attr_type_constraint_sym(
        &self,
        name: &str,
        name_sym: crate::symbol::Symbol,
    ) -> Option<String> {
        if name.starts_with('@') || name.starts_with('%') {
            return None;
        }
        let (_, _) = crate::value::attr_twigil_base(name)?;
        let tc = self.self_attr_type_constraint_sym(name, name_sym)?;
        (!matches!(tc.as_str(), "Mu" | "Any"))
            .then(|| self.package_type_spelling(&tc).unwrap_or(tc))
    }

    /// De-itemize a `for … -> @a` chunk element while preserving its element
    /// type. An element-typed array (`array[int]`) keeps its type — only the
    /// itemization/scalar wrap is stripped, which is exactly the de-itemization
    /// the binding needs. Every other value flattens via the existing `.list`
    /// semantics (preserving prior behavior exactly).
    pub(crate) fn deitemize_for_bind(&mut self, val: Value) -> Result<Value, RuntimeError> {
        let deitemized = val.clone().deitemize_for_sigil_bind();
        let direct_aggregate = match val.view() {
            // A nested aggregate element arrives through a Scalar/container
            // holder.  The sigil binder needs that aggregate itself, not a
            // one-element list produced by calling `.list` on the holder.
            ValueView::Scalar(_) | ValueView::ContainerRef(_) => {
                matches!(
                    deitemized.view(),
                    ValueView::Array(..) | ValueView::Hash(..)
                )
            }
            // Preserve the existing typed-array fast path.  A plain outer
            // array still goes through `.list`, which retains metadata such
            // as an object-hash default during destructuring.
            ValueView::Array(data, _) => data.value_type.is_some() || data.declared_type.is_some(),
            _ => false,
        };
        if direct_aggregate {
            return Ok(deitemized);
        }
        self.try_compiled_method_or_interpret(val, "list", vec![])
    }
}

// Cost: O(1) amortized, on every `run_inner`/`run_reuse` entry (the label
// table is built once per chunk -- `CompiledCode::duplicate_label`).
fn validate_labels(code: &CompiledCode) -> Result<(), RuntimeError> {
    match code.duplicate_label() {
        Some(label_name) => Err(RuntimeError::new(format!(
            "X::Redeclaration: Label '{}' already declared",
            label_name
        ))),
        None => Ok(()),
    }
}

/// Build a catchable `X::AdHoc` error from a caught panic message.
pub(crate) fn vm_panic_error(message: String) -> RuntimeError {
    let message = format!("Internal error: {message}");
    let mut err = RuntimeError::new(message.clone());
    let mut attrs = HashMap::new();
    attrs.insert("message".to_string(), Value::str(message));
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::AdHoc"),
        attrs,
    )));
    err
}

/// Run `f` with fresh per-execution registers (stack/locals/call_frames/topic/
/// context flags reset to their `Interpreter::new` defaults), restoring the outer
/// registers afterwards and flagging `env_dirty` so the outer execution
/// re-syncs its locals from env. This is the in-place replacement for the old
/// `mem::take(self)` + `Interpreter::new` ping-pong: shared state (env, interpreter
/// fields, registry/io/output handles, gen-counted caches) is *not* reset, so
/// the nested work observes and mutates the same state. Used by `run_nested`
/// (single compiled block) and by the map/sort `run_reuse` loops (many
/// iterations sharing one fresh-register scope).
/// Identity fingerprint of a CompiledCode for resume-point validation.
/// A recorded `resume_ip` is only meaningful inside the code object whose
/// op array it indexes; the ops pointer distinguishes frames cheaply.
#[inline]
pub(crate) fn resume_code_fp(code: &CompiledCode) -> usize {
    code.ops.as_ptr() as usize
}

/// True when the topic's current alias target is anything but a bare
/// (non-itemized) Array/Hash, i.e. it aliases a `Scalar` rather than a whole
/// `@`/`%` container. Elements and `$` variables hold scalars or itemized
/// aggregates; `given @a` aliases the bare container itself.
// Cost: O(1).
pub(crate) fn topic_holds_scalar(cur: &Value) -> bool {
    let cur = if let ValueView::ContainerRef(cell) = cur.view() {
        cell.load()
    } else {
        cur.clone()
    };
    match cur.view() {
        ValueView::Array(_, kind) => kind.is_itemized(),
        ValueView::Hash(_) => cur.hash_is_itemized(),
        _ => true,
    }
}

/// True when a name is exempt from scalar-store itemization: the topic, a
/// `&`-sigiled Callable binding, and the internal `__mutsu*` keys. Purely a
/// property of the name, so a caller binding the same name repeatedly (a
/// routine parameter, on every call) can settle it once -- see
/// `CompiledFunction::param_itemize_on_bind`.
#[inline]
pub(crate) fn name_is_itemize_exempt(name: &str) -> bool {
    crate::param_bind_shape::name_is_itemize_exempt(name)
}

/// True when a scalar store is an identity restore: the incoming value is
/// the SAME backing array with the SAME kind the slot already holds (the
/// compiler-emitted hyper-func-op writeback re-storing an unmutated left
/// operand). Skipping itemization then preserves a `:=`-bound bare List —
/// re-storing what was read must not manufacture a Scalar container.
///
/// A `:=`-bound slot holds its binding's holder (ADR-0097 §19); the
/// restore is compared against the value the holder binds.
pub(crate) fn is_identity_scalar_restore(current: &Value, val: &Value) -> bool {
    if current.is_bound_decont_holder() || val.is_bound_decont_holder() {
        return is_identity_scalar_restore(&current.deref_container(), &val.deref_container());
    }
    if let (ValueView::Array(cur, ck), ValueView::Array(new, nk)) = (current.view(), val.view()) {
        crate::gc::Gc::ptr_eq(&cur, &new) && ck == nk
    } else {
        false
    }
}

/// The rvalue produced by a *scalar* assignment expression is the itemized
/// container value, so a following list context sees it as one element:
/// `@p = ($x = 3, 4)` gives `((3,4),)`. `@`/`%`/`&` names keep their value.
///
/// The topic `$_` is excluded: when it aliases a whole container (`given @a {
/// .=reverse }`) the assignment writes back through the alias, and itemizing
/// the result would wrap the container written back to `@a`.
/// `Interpreter::itemize_topic_assign_value` handles the topic that holds a
/// scalar.
pub(crate) fn itemize_scalar_assign_result(name: &str, val: Value) -> Value {
    if name.starts_with('@') || name.starts_with('%') || name.starts_with('&') || name == "_" {
        val
    } else {
        crate::runtime::Interpreter::itemize_value(val)
    }
}

impl crate::runtime::lexical_state::LexicalState {
    /// Resolve a state variable key, applying the current closure scope if
    /// set. A Copy tuple, not a `format!`ed `String` — `publish_state_local`
    /// runs on every `SetLocal`/`SetLocalDecl` write to a `state` local
    /// (including the JIT shims, see `vm_jit_helpers::{set_local,
    /// set_local_decl}`), so this must be free.
    pub(crate) fn scoped_state_key(&self, key: Symbol) -> crate::state_scope::StateKey {
        (key, self.state_scope_id.get())
    }
}
