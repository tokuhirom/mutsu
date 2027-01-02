use super::*;
use crate::meta_ns::MetaNs;

impl Interpreter {
    /// The compile-time `$*CU`: the unit's retained parser tree converted
    /// with the search paths its `use` lines were scanned with, so a class
    /// an earlier `use` imported is a type and not a call (`Sum.()`). While
    /// the program's parse runs, the pending compunit the parse fills.
    // Cost: O(n * d) on first read, O(1) later; n = unit tree size,
    // d = scope depth. A unit without a retained tree also pays parse cost.
    pub(crate) fn compile_time_cu_value(&self) -> Option<Value> {
        // A `BEGIN` the parse of the program, of an `EVAL` or of a `Str.AST`
        // unit runs, in that unit (not a module the parse loads): the unit's
        // tree does not exist yet, and its `$*CU` is the pending compunit the
        // parse fills (#20242, #20953).
        if (crate::runtime::compile_time_begin::is_program_parse()
            || crate::runtime::compile_time_begin::is_eval_parse()
            || crate::runtime::compile_time_begin::is_ast_unit_parse())
            && let Some(cu) = crate::unit_values::parse_time_cu()
        {
            return Some(cu);
        }
        self.set_parser_lib_paths_for_parse();
        // A type the unit imported resolves as an import, as at the end of
        // the BEGIN prologue (`OpCode::EndBeginPrologue`): its short name is
        // no class-table key (`class Foo is export` in `unit module TT` is
        // `TT::Foo`).
        let cu = crate::unit_values::compile_time_cu(
            &|routine| self.unit_routine_imported(routine),
            &|name| {
                self.types.has_class(name)
                    || self.slang_minted_type(name)
                    || self.main_unit_imports_type(name)
            },
        );
        crate::parser::clear_parser_lib_paths();
        cu
    }

    /// Whether the unit being compiled can call `routine` by now: a routine of
    /// the running scope, or one the importing unit has imported so far. The
    /// resolution `$*CU` answers for an imported routine is built from it.
    // Cost: O(1) expected, a few hashed lookups.
    pub(crate) fn unit_routine_imported(&self, routine: &str) -> bool {
        self.resolve_function(routine).is_some()
            || matches!(
                self.resolve_code_var(routine).view(),
                crate::value::ValueView::Sub(_)
            )
            // A module reading `$*CU` (static's `CHECK`) has none of the
            // unit's imports in its own scope: ask the unit that called it.
            || self
                .unit_import_routine(crate::runtime::main_unit(), routine)
                .is_some()
    }

    /// Whether the running scope declares `name`: a variable by its sigil, else
    /// a term or a type.
    // Cost: O(1) expected, a few hashed lookups.
    pub(crate) fn scope_declares(&self, name: &str) -> bool {
        if name.starts_with(['$', '@', '%', '&']) {
            let key = name.strip_prefix('$').unwrap_or(name);
            return self.env().contains_key(key);
        }
        self.compile_time_term(name).is_some() || self.slang_minted_type(name)
    }

    /// Whether `name` is a type object bound in the running scope that the
    /// class table does not know: a class a slang production minted and bound
    /// as a constant (Qwiratry's `aggsub Tally`).
    // Cost: O(1) expected, a few hashed lookups.
    pub(crate) fn slang_minted_type(&self, name: &str) -> bool {
        self.resolve_bareword_type_name(name).is_some()
            || self
                .get_env_with_main_alias(name)
                .is_some_and(|value| matches!(value.view(), crate::value::ValueView::Package(_)))
            || self
                .module
                .package_symbol_alias(name)
                .is_some_and(|value| matches!(value.view(), crate::value::ValueView::Package(_)))
    }

    /// Grab an argument buffer from the args-scratch pool. The named/spec light
    /// call paths drain `self.stack` into a contiguous `Vec<Value>` to bind
    /// from; `drain(..).collect()` was a malloc/free pair per call. Pair with
    /// [`Self::recycle_args_scratch`].
    ///
    /// This is deliberately *not* the locals pool, which it used to borrow: an
    /// argument buffer is an owned vector, and ADR-0077 turns
    /// [`crate::runtime::Locals`] into a
    /// window into a shared stack that cannot be handed out as one.
    #[inline]
    pub(super) fn take_args_scratch(&mut self) -> Vec<Value> {
        let mut v = self.args_scratch_pool.pop().unwrap_or_default();
        v.clear();
        v
    }

    /// Return an argument buffer to the args-scratch pool (bounded; excess is
    /// dropped). Clearing here drops the argument values at a well-defined
    /// point instead of inside the pool.
    #[inline]
    pub(super) fn recycle_args_scratch(&mut self, mut used: Vec<Value>) {
        const ARGS_SCRATCH_POOL_MAX: usize = 64;
        if self.args_scratch_pool.len() < ARGS_SCRATCH_POOL_MAX {
            used.clear();
            self.args_scratch_pool.push(used);
        }
    }

    /// [`Interpreter::push_caller_env`] for a call that has already opened its
    /// call frame: the calling frame is the one that frame recorded.
    ///
    /// `callee_reads_caller` is the callee chunk's `uses_callframe` (see
    /// [`Interpreter::push_caller_env_of_frame`]).
    pub(super) fn push_caller_env_in_call_frame(&mut self, callee_reads_caller: bool) {
        let caller = self.call_frames.last().and_then(|frame| {
            frame
                .saved_locals_base
                .as_ref()
                .map(|base| (frame.caller_code, base.base()))
        });
        match caller {
            Some((code, base)) => self.push_caller_env_of_frame(code, base, callee_reads_caller),
            None => self.push_caller_env_for_callee(callee_reads_caller),
        }
    }

    /// Save the current env, locals, stack depth, and readonly vars into a new
    /// call frame.
    pub(super) fn push_call_frame(&mut self) {
        // GC safepoint (§9.2a `call`): the frame-push boundary holds no
        // container borrow. Self-gated — one cached load unless `MUTSU_GC`
        // arms a trigger.
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::Call, 0);
        crate::vm::vm_stats::record_clone_env();
        // Save the caller env by an O(1) clone (an Arc bump, even when scoped):
        // it is only restored on return, so it need not be flattened. The callee
        // chains a fresh overlay over it (multi-tier), so nested calls no longer
        // pay the per-call O(env) flatten. Long-lived captures (Sub closures, END
        // phasers, threads) still flatten via `clone_env` at the capture site.
        let frame = VmCallFrame {
            saved_env: self.env().clone(),
            caller_code: self.current_code,
            call_capture: None,
            saved_cur_line: self.cur_source_line,
            readonly_mark: self.lexicals.enter_readonly_frame(),
            saved_locals_base: Some(self.locals.push_frame(0)),
            saved_spill: self.take_call_frame_spill(),
            saved_stack_depth: self.stack.len(),
            saved_inline_given_depth: self.topic_state.inline_given_scopes.len(),
            saved_loop_local_vars: Some(self.topic_state.loop_local_vars.push_frame()),
            saved_loop_local_saved_env: Some(self.topic_state.loop_local_saved_env.push_frame()),
            saved_block_declared_vars: Some(self.lexicals.block_declared_vars.push_frame()),
            saved_active_loop_param_names: Some(
                self.topic_state.active_loop_param_names.push_frame(),
            ),
            saved_active_loop_rw_param_names: Some(
                self.topic_state.active_loop_rw_param_names.push_frame(),
            ),
            slot: false,
        };
        self.call_frames.push(frame);
    }

    /// Lightweight call frame for simple methods. Historically this skipped
    /// the whole-set readonly snapshot and tracked param deltas by hand; the
    /// journal (`enter_readonly_frame`) made that split obsolete — both frame
    /// flavors now open a scope for two integer ops.
    pub(super) fn push_light_call_frame(&mut self) {
        // GC safepoint (§9.2a `call`) — see `push_call_frame`.
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::Call, 0);
        crate::vm::vm_stats::record_clone_env();
        let frame = VmCallFrame {
            saved_env: self.env().clone(),
            caller_code: self.current_code,
            call_capture: None,
            saved_cur_line: self.cur_source_line,
            readonly_mark: self.lexicals.enter_readonly_frame(),
            saved_locals_base: Some(self.locals.push_frame(0)),
            saved_spill: self.take_call_frame_spill(),
            saved_stack_depth: self.stack.len(),
            saved_inline_given_depth: self.topic_state.inline_given_scopes.len(),
            saved_loop_local_vars: Some(self.topic_state.loop_local_vars.push_frame()),
            saved_loop_local_saved_env: Some(self.topic_state.loop_local_saved_env.push_frame()),
            saved_block_declared_vars: Some(self.lexicals.block_declared_vars.push_frame()),
            saved_active_loop_param_names: Some(
                self.topic_state.active_loop_param_names.push_frame(),
            ),
            saved_active_loop_rw_param_names: Some(
                self.topic_state.active_loop_rw_param_names.push_frame(),
            ),
            slot: false,
        };
        self.call_frames.push(frame);
    }

    /// Pop the most recent call frame and restore locals and readonly vars.
    /// Returns the frame so callers can access `saved_env` for site-specific merge logic.
    pub(super) fn pop_call_frame(&mut self) -> VmCallFrame {
        // GC safepoint (§9.2a `return`): the frame-pop / return-merge boundary
        // holds no container borrow (the return value is an owned stack root).
        crate::vm::vm_poll::poll(crate::gc::SafepointKind::Return, 0);
        let mut frame = self
            .call_frames
            .pop()
            .expect("pop_call_frame: no frame to pop");
        self.unwind_inline_given_scopes(frame.saved_inline_given_depth);
        self.cur_source_line = frame.saved_cur_line;
        if let Some(caller) = frame.saved_locals_base.take() {
            self.locals.pop_frame(caller);
        }
        if frame.slot {
            // A slot frame moved nothing else out (ADR-18393 D1).
            return frame;
        }
        if let Some(caller) = frame.saved_loop_local_vars.take() {
            self.topic_state.loop_local_vars.pop_frame(caller);
        }
        if let Some(caller) = frame.saved_loop_local_saved_env.take() {
            self.topic_state.loop_local_saved_env.pop_frame(caller);
        }
        if let Some(caller) = frame.saved_block_declared_vars.take() {
            self.lexicals.block_declared_vars.pop_frame(caller);
        }
        if let Some(caller) = frame.saved_active_loop_param_names.take() {
            self.topic_state.active_loop_param_names.pop_frame(caller);
        }
        if let Some(caller) = frame.saved_active_loop_rw_param_names.take() {
            self.topic_state
                .active_loop_rw_param_names
                .pop_frame(caller);
        }
        self.lexicals.exit_readonly_frame(frame.readonly_mark);
        self.restore_call_frame_spill(frame.saved_spill.take());
        frame
    }

    /// Move the caller registers a [`VmCallFrameSpill`] holds out of the
    /// interpreter, or `None` when every one of them is empty (the common
    /// case, which then allocates nothing).
    // Cost: O(1).
    #[inline]
    fn take_call_frame_spill(&mut self) -> Option<Box<VmCallFrameSpill>> {
        if self.upvalues.is_empty()
            && self.local_bind_pairs.is_empty()
            && self.frame_authoritative.is_empty()
            && self.frame_owned.is_empty()
            && self.coherence.pending_caller_var_writeback.is_empty()
            && self.rw_param_rebinds.is_empty()
        {
            return None;
        }
        Some(Box::new(VmCallFrameSpill {
            saved_upvalues: std::mem::take(&mut self.upvalues),
            saved_local_bind_pairs: std::mem::take(&mut self.local_bind_pairs),
            saved_frame_authoritative: std::mem::take(&mut self.frame_authoritative),
            saved_frame_owned: std::mem::take(&mut self.frame_owned),
            saved_pending_caller_var_writeback: std::mem::take(
                &mut self.coherence.pending_caller_var_writeback,
            ),
            saved_rw_param_rebinds: std::mem::take(&mut self.rw_param_rebinds),
        }))
    }

    /// Give the caller back the registers [`Self::take_call_frame_spill`]
    /// saved, dropping what the callee left in them. With no spill the
    /// caller's were all empty: only a register the callee filled is
    /// cleared. The callee's unclaimed caller-var writebacks belong further
    /// up either way, so they are kept beside the caller's.
    // Cost: O(1), plus O(w) to merge w unclaimed writebacks over a spilled set.
    #[inline]
    fn restore_call_frame_spill(&mut self, spill: Option<Box<VmCallFrameSpill>>) {
        let Some(spill) = spill else {
            if !self.upvalues.is_empty() {
                self.upvalues = Vec::new();
            }
            if !self.local_bind_pairs.is_empty() {
                self.local_bind_pairs = Vec::new();
            }
            if !self.frame_authoritative.is_empty() {
                self.frame_authoritative = Vec::new();
            }
            if !self.frame_owned.is_empty() {
                self.frame_owned = Vec::new();
            }
            if !self.rw_param_rebinds.is_empty() {
                self.rw_param_rebinds = Vec::new();
            }
            return;
        };
        let VmCallFrameSpill {
            saved_upvalues,
            saved_local_bind_pairs,
            saved_frame_authoritative,
            saved_frame_owned,
            saved_pending_caller_var_writeback,
            saved_rw_param_rebinds,
        } = *spill;
        self.upvalues = saved_upvalues;
        self.local_bind_pairs = saved_local_bind_pairs;
        self.frame_authoritative = saved_frame_authoritative;
        self.frame_owned = saved_frame_owned;
        self.rw_param_rebinds = saved_rw_param_rebinds;
        let inner = std::mem::replace(
            &mut self.coherence.pending_caller_var_writeback,
            saved_pending_caller_var_writeback,
        );
        if !inner.is_empty() {
            self.coherence.pending_caller_var_writeback.extend(inner);
        }
    }

    /// Recover `self.call_frames` (and the per-frame registers `pop_call_frame`
    /// restores: `locals`, `upvalues`, `env`, ...) after a Rust panic was caught
    /// at a `catch_unwind` boundary (`run_inner_guarded`/`run_range_guarded`).
    ///
    /// A nested call (`call_compiled_closure`, `call_compiled_function_named_inner`,
    /// ...) pushes a call frame, runs the callee body, and only calls
    /// `pop_call_frame` on its normal return path. When the callee body panics,
    /// the unwind skips straight past that `pop_call_frame` call — Rust does not
    /// run non-`Drop` cleanup code on unwind — so `self.call_frames` is left
    /// holding every frame pushed since the boundary was entered, and
    /// `self.locals`/`self.upvalues`/`self.env` still belong to the deepest
    /// panicking callee. Left alone, the code that resumes at the boundary (the
    /// `try` body's next statement, or the top-level program after an `EVAL`)
    /// indexes `self.locals` with slot numbers valid for ITS OWN locals array,
    /// not the leftover callee one — an immediate out-of-bounds panic on the
    /// very next `GetLocal`, observed via `t/vm-panic-boundary.t`'s `dies-ok {
    /// @a[2**64-1] = 1 }` (invoking the block through `$code()` pushes exactly
    /// one such frame before the array-index panic).
    ///
    /// Pop every frame pushed since `entry_depth` (LIFO, so each `pop_call_frame`
    /// naturally restores its caller's state) and truncate the value stack back
    /// to `entry_stack_depth` for the same reason.
    ///
    /// Also truncates further side-channel stacks that are pushed/popped
    /// separately from `call_frames` and would otherwise leak the same way:
    /// `callframe_stack` (pushed by `push_caller_env`,
    /// popped by `pop_caller_env`/`pop_caller_env_with_writeback` -- the
    /// `CALLER::`/backtrace machinery) back to `entry_caller_env_depth`,
    /// `let_saves` (the `let`/`temp` restore-on-exit log) back to
    /// `entry_let_saves_mark`, and `test_assertion_line_stack` (Test-module
    /// failure-line bookkeeping) back to `entry_test_assertion_depth`. All
    /// three are bare truncates (discard), not their normal pop-with-effect:
    /// the frame whose state those entries were meant to write into no
    /// longer exists by the time this runs. See
    /// `todo/deep/panic-unwind-leaks-side-channel-call-state.md`.
    pub(crate) fn recover_call_frames_after_panic(
        &mut self,
        entry_depth: usize,
        entry_stack_depth: usize,
        entry_caller_env_depth: crate::runtime::callframe_stack::CallFrameDepth,
        entry_let_saves_mark: usize,
        entry_test_assertion_depth: usize,
    ) {
        self.unwind_call_frames_to(entry_depth);
        self.stack.truncate(entry_stack_depth.min(self.stack.len()));
        self.truncate_caller_env_stack(entry_caller_env_depth);
        self.control.truncate_let_saves(entry_let_saves_mark);
        self.io
            .truncate_test_assertion_line_stack(entry_test_assertion_depth);
    }

    /// Close the call frames above `depth`, which a panic left open: each
    /// still holds the locals base and env of the frame below it. A light
    /// call, whose own frame is not on `call_frames`, does this before it
    /// restores its caller's state, or those frames would be closed over a
    /// locals stack already cut below them.
    // Cost: O(f), f = the frames closed.
    pub(super) fn unwind_call_frames_to(&mut self, depth: usize) {
        let mut restored_env = None;
        while self.call_frames.len() > depth {
            let frame = self.pop_call_frame();
            restored_env = Some(frame.saved_env);
        }
        if let Some(env) = restored_env {
            self.set_env(env);
        }
    }

    /// Look up an `our`-scoped variable by trying the bare (unqualified) name
    /// after stripping pseudo-package prefixes like GLOBAL::, MY::, etc. An
    /// `OUR::` name is the running package's, never the program's `our`
    /// variable of the bare name.
    // Cost: O(n), n = name length.
    pub(crate) fn our_var_pseudo_unqualified(&self, name: &str) -> Option<Value> {
        if let Some(key) = self.our_pseudo_var_key(name) {
            return self.get_our_var(&key);
        }
        pseudo_package_unqualified_name(name).and_then(|bare| self.get_our_var(&bare))
    }

    /// Resolve a bare enum-member name through the current package chain
    /// (`EnumC::Lists` for `Lists` read with `current_package == "EnumC"`).
    /// Qualified enum-member env keys survive a loading module's package-block
    /// rollback (only bare keys are dropped), so this recovers members that a
    /// nested `use` made invisible under their bare name. Walks up the package
    /// chain like `resolve_type_in_current_package`.
    pub(super) fn resolve_enum_member_in_current_package(&self, name: Symbol) -> Option<Value> {
        if name.as_str().is_empty() || crate::qualified::is_qualified(name) {
            return None;
        }
        let probe_chain = |root: Symbol| -> Option<Value> {
            for pkg in crate::qualified::package_ancestors(root) {
                if crate::qualified::is_global_package(pkg) {
                    return None;
                }
                let qualified = crate::qualified::qualified(pkg, name);
                if let Some(v) = self.env().get(qualified.as_str())
                    && matches!(v.view(), ValueView::Enum { .. })
                {
                    return Some(v.clone());
                }
            }
            None
        };
        if let Some(v) = probe_chain(self.current_package_sym()) {
            return Some(v);
        }
        // Inside a method body the runtime package is often GLOBAL; the
        // declaring scope is the invocant's class (`self`), so probe its
        // package chain too (`unit class EnumC; our enum HF <… Lists>;
        // method new(:$h = Lists)` reads `Lists` as `EnumC::Lists`).
        let self_value = self.frame_invocant();
        let invocant_class = match self_value.as_ref().map(|v| v.view()) {
            Some(ValueView::Instance { class_name, .. }) => Some(class_name),
            Some(ValueView::Package(p)) => Some(p),
            _ => None,
        }?;
        probe_chain(invocant_class)
    }

    /// Read a bare free-variable name from the enclosing package's variable
    /// store: the `our` store via the reconstructed `Pkg::name` key, or the
    /// package-block `my` lexical store (`package_lexicals`). Mirrors the
    /// `GetGlobal` read fallbacks so the fused `AtomicCompoundVar` / inc-dec
    /// RMW paths see the same value a plain `Var` read would. Returns the raw
    /// stored value (the caller decont's if needed).
    pub(super) fn read_package_scope_var(&self, name: Symbol) -> Option<Value> {
        // The symbol mirror, not `current_package()`: that takes the `RwLock`
        // and clones the `String` on every free-variable read.
        let cur = self.current_package_sym();
        if let Some(candidate) = package_qualified_candidate(name, cur)
            && let Some(v) = self.get_our_var(candidate.as_str())
        {
            return Some(v.clone());
        }
        let home = self.package_lexical_home(name.as_str()).unwrap_or(cur);
        if let Some(v) = self
            .lexicals
            .package_lexicals
            .read()
            .get(home.as_str())
            .and_then(|m| m.get(name.as_str()))
        {
            return Some(v.clone());
        }
        // A class nested in a class body sees the enclosing class's `my`
        // lexicals (the write side resolves the same owner).
        if crate::qualified::is_global_package(cur)
            || crate::qualified::is_routine_scoped_package(cur)
        {
            return None;
        }
        crate::qualified::package_ancestors(cur)
            .filter(|pkg| *pkg != cur)
            .find_map(|pkg| {
                self.lexicals
                    .package_lexicals
                    .read()
                    .get(pkg.as_str())
                    .and_then(|m| m.get(name.as_str()))
                    .cloned()
            })
    }

    /// Resolve a bare free-variable name through the enclosing package chain
    /// (`M::R` -> `M`): a method of class `M::R` declared inside `module M`
    /// lexically sees M's `our` variables and package-block `my` lexicals
    /// (e.g. Cro::HTTP::Router's `our $link-plugin` read from RouteSet
    /// methods). For each package prefix, the `our` store, the qualified env
    /// key, and the `package_lexicals` store are consulted in that order.
    /// Callers use this AFTER the live env misses, so an in-scope binding
    /// always wins. Never falls through to the bare (GLOBAL) name — the
    /// lexical alias for `our` is block-scoped.
    pub(crate) fn package_chain_var_fallback(&self, name: Symbol) -> Option<Value> {
        if !name_has_package_candidates(name) {
            return None;
        }
        // Both questions are decided by the package name's TEXT, so they are
        // asked of the symbol once rather than re-scanned on every
        // free-variable read (#8899).
        let cur_sym = self.current_package_sym();
        if crate::qualified::is_global_package(cur_sym)
            || crate::qualified::is_routine_scoped_package(cur_sym)
        {
            return None;
        }
        let name_str = name.as_str();
        // A term key (`\Bool`, asked by `term_binding_sym` for every bareword
        // type name on the type-check memo's hit path) is never a process
        // dynamic, an `@`/`%` lane, an `our` mirror, an unmerged package
        // variable or a twigil alias, so of the `get_env_with_main_alias_sym`
        // cascade only its direct env probe can answer for one (#18274).
        let term_candidate = name_str.starts_with(crate::term_names::TERM_PREFIX);
        // A lexical type's type-namespace key (`\u{1}Name`, asked by
        // `lexical_type_binding_sym` for a bareword type read) is likewise
        // none of those, but a module's file-scope `my class` is a unit
        // lexical, which the cascade finds under `Pkg::\u{1}Name` before its
        // env probe; those two probes, in that order, are all it needs.
        let lexical_type_candidate = name_str.starts_with(crate::term_names::LEXICAL_TYPE_PREFIX);
        // Each step's `<sigil><pkg>::<rest>` key and the walk itself are
        // memoized per symbol: no `format!` and no `"::"` search per read.
        for pkg in crate::qualified::package_ancestors(cur_sym) {
            // A package whose body does not enclose the running class's
            // declaration has no names in its scope (#22972).
            if pkg != cur_sym && !self.package_body_encloses(cur_sym, pkg) {
                continue;
            }
            let candidate = crate::qualified::qualified_var(pkg, name);
            // The candidate is already interned: both probes take it as a
            // `Symbol`, so a miss -- the common outcome, a bareword type name
            // such as `Bool` probed under every enclosing package -- does not
            // re-intern its text in each store it asks.
            if !(term_candidate && self.lexicals.our_table().is_repeated_term(candidate))
                && let Some(v) = self.get_our_var_sym(candidate)
            {
                return Some(v);
            }
            let env_hit = if term_candidate {
                let narrow = self.env().get_sym(candidate).cloned();
                // `term_key_may_be_bound_outside_env` relies on this: no
                // env binds a package-qualified term key.
                debug_assert!(narrow.is_none(), "an env binds {candidate:?}");
                debug_assert_eq!(
                    narrow.is_some(),
                    // The cascade also asks the `our` store, which has one
                    // value for a term that several scopes declare, and the
                    // file's lexicals, which are not this package's.
                    !self.lexicals.our_table().is_repeated_term(candidate)
                        && self
                            .unit_scope_lexical(candidate.as_str(), Some(candidate))
                            .is_none()
                        && self
                            .get_env_with_main_alias_sym(candidate.as_str(), candidate)
                            .is_some(),
                    "a term-key candidate {candidate:?} found only by the alias cascade"
                );
                narrow
            } else if lexical_type_candidate {
                let narrow = self.lexical_type_candidate_probe(candidate);
                debug_assert_eq!(
                    narrow.is_some(),
                    self.get_env_with_main_alias_sym(candidate.as_str(), candidate)
                        .is_some(),
                    "a lexical-type candidate {candidate:?} found only by the alias cascade"
                );
                narrow
            } else {
                self.get_env_with_main_alias_sym(candidate.as_str(), candidate)
            };
            if let Some(v) = env_hit {
                return Some(v);
            }
            if let Some(v) = self
                .lexicals
                .package_lexicals
                .read()
                .get(pkg.as_str())
                .and_then(|m| m.get(name_str))
                .cloned()
            {
                return Some(v);
            }
        }
        None
    }

    /// The two probes of the `get_env_with_main_alias_sym` cascade that can
    /// answer for a package-qualified lexical-type key (`Pkg::\u{1}Name`), in
    /// the cascade's order: the running compunit's file-scope lexicals
    /// (skipped when an enclosing routine binds the name, as the cascade
    /// does), then the env.
    // Cost: `unit_scope_lexical`'s probe plus one env lookup.
    fn lexical_type_candidate_probe(&self, candidate: Symbol) -> Option<Value> {
        let name = candidate.as_str();
        if !self.running_code_routine_scoped(name, Some(candidate))
            && let Some(v) = self.unit_scope_lexical(name, Some(candidate))
        {
            return Some(v.into_deref());
        }
        self.env().get_sym(candidate).cloned()
    }

    /// Resolve a regex body's bare lexical through its defining grammar's
    /// package and inherited grammar packages. A derived grammar executes an
    /// inherited token body under the derived dispatch package, but the body
    /// still closes over package-scoped lexicals declared by its base grammar.
    /// Ordinary variable reads intentionally do not use this inherited lookup;
    /// it is only for regex interpolation, where the token resolver has already
    /// selected an inherited definition.
    pub(crate) fn regex_package_chain_var_fallback(&self, name: &str) -> Option<Value> {
        let name_sym = Symbol::intern(name);
        if let Some(value) = self.package_chain_var_fallback(name_sym) {
            return Some(value);
        }
        // A scalar's package keys carry no sigil (`our $bm` in `M` is
        // `M::bm`, the key a bare `GetGlobal` read walks), so `$bm` is also
        // asked of the chain by its bare name.
        if let Some(bare) = name.strip_prefix('$')
            && let Some(value) = self.package_chain_var_fallback(Symbol::intern(bare))
        {
            return Some(value);
        }
        // `$OUR::x` is the running package's own `$x`.
        if let Some(own) = name.strip_prefix("$OUR::") {
            let key = crate::qualified::qualified_text(self.current_package_sym().as_str(), own);
            return self
                .get_our_var(key.as_str())
                .or_else(|| self.get_env_with_main_alias(key.as_str()))
                .or_else(|| self.get_env_with_main_alias(own));
        }
        if crate::qualified::is_qualified(name_sym) {
            return None;
        }
        let cur = self.current_package_sym();
        // A sub running under GLOBAL (or a routine-scoped package) has no
        // inherited definitions to walk, but a `constant` its module imported
        // still lives in the module-scope table (last resort below).
        let mro = if crate::qualified::is_global_package(cur)
            || crate::qualified::is_routine_scoped_package(cur)
        {
            Vec::new()
        } else {
            self.types.mro_readonly(cur.as_str())
        };
        for mro_pkg in mro {
            for pkg in crate::qualified::package_ancestors(crate::symbol::Symbol::intern(&mro_pkg))
            {
                if pkg.as_str() != cur.as_str() {
                    if let Some(candidate) = package_qualified_candidate(name_sym, pkg)
                        && let Some(value) = self.get_our_var(candidate.as_str())
                    {
                        return Some(value);
                    }
                    if let Some(candidate) = package_qualified_candidate(name_sym, pkg)
                        && let Some(value) = self.get_env_with_main_alias(candidate.as_str())
                    {
                        return Some(value);
                    }
                    if let Some(value) = self
                        .lexicals
                        .package_lexicals
                        .read()
                        .get(pkg.as_str())
                        .and_then(|entries| entries.get(name))
                        .cloned()
                    {
                        return Some(value);
                    }
                    if let Some(value) = self
                        .module
                        .world
                        .module_scope_lexicals
                        .read()
                        .get(pkg.as_str())
                        .and_then(|entries| entries.get(name))
                        .cloned()
                    {
                        return Some(value);
                    }
                }
            }
        }
        // Last resort: a `constant` / `our` the running module imported from
        // another module (`use Vars;` then `s/ $WS /X/`), which lives only in
        // the module-scope table, never in this frame's env.
        let bare = name.trim_start_matches('$');
        self.module_scope_lexical(name)
            .or_else(|| self.module_scope_lexical(bare))
            // A `use` at a compunit's top level binds its imports into the
            // unit pad rather than the module-scope table.
            .or_else(|| self.unit_scope_lexical(name, None))
            .or_else(|| self.unit_scope_lexical(bare, None))
    }

    /// Return the value of a bare package-block `my` lexical (`package P { my $x;
    /// sub f { $x } }`) recorded in `package_lexicals` by `exec_package_scope_op`.
    /// This store is the *authoritative* lexical scope a package's named subs close
    /// over, so callers consult it BEFORE `env`: two stale `env` shadows would
    /// otherwise win — a boxed lexical's prior-call return-merge copy, and the
    /// package block's own `my $x` top-level local slot flushed to `env` as the
    /// type object after the block exits. A returned `ContainerRef` is the live
    /// shared cell (writes mutate it in place); a plain value is the current
    /// snapshot (writes go via `writeback_package_scope_var`). Gated on a real
    /// (non-GLOBAL, non-mangled) `current_package`, so a bare reference after the
    /// block (running under GLOBAL) never resolves here. A name shadowed by the
    /// sub's own `my`/param is a local slot (GetLocal), so it never reaches here.
    /// [`Self::package_scope_lexical`] for a read in `code`, except that a
    /// name an enclosing routine declares (`code.routine_scoped_free`) is that
    /// routine's own binding, never the same-named class/package `my`.
    // Cost: O(f), f = |code.routine_scoped_free| + |code.body_block_free|
    // (usually 0).
    pub(crate) fn package_scope_lexical_in(
        &self,
        code: &crate::opcode::CompiledCode,
        name: &str,
    ) -> Option<Value> {
        if !code.routine_scoped_free.is_empty()
            && code.is_routine_scoped_free(crate::qualified::known_symbol(name))
        {
            return None;
        }
        // A block that stands in the package's body has one of the name too.
        if !code.body_block_free.is_empty()
            && code.means_block_in_package_body(crate::qualified::known_symbol(name))
        {
            return None;
        }
        // `code` can be a default of a routine that is not running yet.
        if !code.our_over_my.is_empty() {
            let sym = crate::qualified::known_symbol(name);
            if code.our_over_my.contains(&sym) && !self.records_constant_of(code, sym, name) {
                return None;
            }
        }
        // The variable of a package body around the running package's: `code`
        // can be a default of a routine that is not running yet.
        if let Some(home) = code
            .package_homes
            .first()
            .and_then(|_| code.package_home(crate::qualified::known_symbol(name)))
        {
            let table = self.lexicals.package_lexicals.read();
            if let Some(held) = table.get(home.as_str()).and_then(|names| names.get(name)) {
                return Some(held.clone());
            }
        }
        self.package_scope_lexical(name)
    }

    pub(crate) fn package_scope_lexical(&self, name: &str) -> Option<Value> {
        // A block standing in the body declares it nearer than the body, for
        // the `our sub` of the block that runs: `module M { my $z; { my $z;
        // our sub f { { $z }() } } }`.
        if !self.lexicals.escaping_our_lexical_names.is_empty()
            && let Some(cell) = self.escaping_our_read(name).filter(Value::is_container_ref)
        {
            // An `our` of the block is in the store of its own; what was
            // recorded for the name is the body's `my`.
            let means_our = self
                .running_code()
                .is_some_and(|code| code.our_over_my.contains(&Symbol::intern(name)));
            return (!means_our).then_some(cell);
        }
        // An unqualified name is looked up under itself: when no package holds
        // it at all (the table's key union says so), skip the key derivation
        // and its interns -- the common answer for a routine's free variable
        // (#18274). A qualified name's key is derived, so it takes the full path.
        if !crate::qualified::is_qualified_str(name)
            && !self.lexicals.package_lexicals.read().contains_name(name)
        {
            return None;
        }
        let (home, key) = self.package_scope_lexical_key(name)?;
        let table = self.lexicals.package_lexicals.read();
        table.get(home).and_then(|m| m.get(key.as_ref()).cloned())
    }

    /// [`Self::records_package_constant`] for the package whose variable `code`
    /// means by the free `name`.
    // Cost: O(h) + as `records_package_constant`, h = `code.package_homes`.
    pub(super) fn records_constant_of(
        &self,
        code: &crate::opcode::CompiledCode,
        sym: Symbol,
        name: &str,
    ) -> bool {
        let home = code.package_home(sym);
        self.records_package_constant(home.unwrap_or_else(|| self.current_package_sym()), name)
    }

    /// Whether the record of `name` in the body of `package` is that of its
    /// `our` constant, or of a package around it: a constant is recorded as the
    /// body's `my` are.
    // Cost: O(d * (|package| + |name|)), d = depth of the package's name.
    fn records_package_constant(&self, package: Symbol, name: &str) -> bool {
        let table = self.lexicals.package_lexicals.read();
        let recorded = table
            .get(package.as_str())
            .and_then(|names| names.get(name))
            .filter(|held| {
                matches!(held.view(), ValueView::ContainerRef(cell) if cell.readonly_kind().is_some())
            });
        recorded.is_some_and(|held| {
            let name = Symbol::intern(name);
            let value = held.deref_container();
            crate::qualified::package_ancestors(package)
                .find_map(|around| {
                    self.get_our_var(crate::qualified::qualified(around, name).as_str())
                })
                .is_some_and(|ours| ours.deref_container().same_binding(&value))
        })
    }

    /// The package and the store key [`Self::package_scope_lexical`] looks
    /// `name` up under, or `None` when no package-block lexical can be meant.
    // Cost: O(|name|) for the memoized qualified-name split; O(1) otherwise.
    pub(super) fn package_scope_lexical_key<'a>(
        &self,
        name: &'a str,
    ) -> Option<(&'static str, std::borrow::Cow<'a, str>)> {
        // Most programs never run a bare `package P { my $x; ... }` block, so
        // the store is empty and nothing below can resolve: answer before the
        // package probe and the two name scans, which every free-variable read
        // in a routine body otherwise paid.
        if self.lexicals.package_lexicals.read().is_empty() {
            return None;
        }
        // Both questions are decided by the package name's TEXT, so they are
        // asked of the symbol once rather than re-scanned on every
        // free-variable read (#8899).
        let cur_sym = self.current_package_sym();
        if crate::qualified::is_global_package(cur_sym)
            || crate::qualified::is_routine_scoped_package(cur_sym)
        {
            return None;
        }
        // The running code means the package's `our` of the name, declared
        // nearer than the body's `my` (#23622).
        if self.running_code().is_some_and(|code| {
            !code.our_over_my.is_empty() && code.our_over_my.contains(&Symbol::intern(name))
        }) && !self.records_package_constant(cur_sym, name)
        {
            return None;
        }
        // A closure's authoritative capture -- a `my` its creating routine
        // declared and never writes -- is lexically nearer than the package
        // body: a method's `my $enc` read by a block it hands to `.map` must
        // not resolve to the class body's `my $enc` (#10651). The running
        // frame vouches for exactly those names (`frame_authoritative`), and
        // its env holds their captured values.
        if !self.frame_authoritative.is_empty()
            && self.frame_authoritative.contains(&Symbol::intern(name))
        {
            return None;
        }
        // Nor does the body answer for a variable of a block standing in it.
        if self.running_code().is_some_and(|code| {
            !code.body_block_free.is_empty()
                && code.means_block_in_package_body(Symbol::intern(name))
        }) {
            return None;
        }
        // Nor does the body's constant answer for a `my` declared nearer.
        if self.running_code().is_some_and(|code| {
            !code.my_over_our.is_empty() && code.my_over_our.contains(&Symbol::intern(name))
        }) && self.records_package_constant(cur_sym, name)
        {
            return None;
        }
        let cur: &str = cur_sym.as_str();
        // `package_lexicals` is keyed by the package's own env name for the
        // lexical: scalars sigil-less (`CONFIG`), `@`/`%`/`&` keep their sigil
        // (`@a`). A free-var read reaches this with the name in one of two shapes:
        //   * BARE (`CONFIG` / `@a`) — emitted when the body compiles under the
        //     mangled `Pkg::&sub/arity` scope (`compile_sub_body`), which does not
        //     qualify names. Looked up directly.
        //   * QUALIFIED (`MyCLI::CONFIG` / `@MyCLI::a`) — emitted when the body
        //     compiles under the PLAIN package name (`compile_block_raw`, used by
        //     the `call_function_def` slow path that runs an exported `MAIN`), which
        //     auto-qualifies free vars. Resolve ONLY when the qualifier is the
        //     current package, so `$Other::x` from outside never reaches another
        //     package's `my` lexical (Raku: `my` lexicals are not package-public).
        // Interning is behind the empty-store gate above, so the common
        // program never pays it; the split itself is memoized per symbol.
        let key: std::borrow::Cow<str> =
            if let Some(crate::qualified::QualifiedVar { sigil, pkg, bare }) =
                crate::qualified::split_qualified_var(Symbol::intern(name))
            {
                if pkg != cur {
                    return None;
                }
                // A class-body `my` static lives in `package_lexicals` for BARE-name
                // reuse, but a QUALIFIED `$C::x` is a distinct package variable, not
                // the static — do not resolve it here (t/package-lookup.t).
                if self
                    .lexicals
                    .class_body_static_names
                    .read()
                    .get(pkg)
                    .is_some_and(|s| s.contains(bare))
                {
                    return None;
                }
                match sigil {
                    // `@`/`%`/`&` lexicals are stored WITH their sigil; a scalar (`$`
                    // or sigil-less) is stored sigil-less.
                    "@" | "%" | "&" => std::borrow::Cow::Owned(format!("{sigil}{bare}")),
                    _ => std::borrow::Cow::Borrowed(bare),
                }
            } else {
                std::borrow::Cow::Borrowed(name)
            };
        // The variable of a package body around the running package's.
        let home = self
            .package_lexical_home(&key)
            .or_else(|| self.role_body_lexical_home(cur_sym, &key));
        Some((home.map_or(cur, |package| package.as_str()), key))
    }

    /// The package whose body declares the running code's free variable `name`
    /// when that is not the package the code runs in.
    // Cost: O(1) for code in no nested package; else as
    // `CompiledCode::package_home`.
    #[inline]
    pub(crate) fn package_lexical_home(&self, name: &str) -> Option<Symbol> {
        let code = self.running_code()?;
        if code.package_homes.is_empty() {
            return None;
        }
        code.package_home(Symbol::intern(name))
    }

    /// Outer-lexical fallback for auto-qualified `@`/`%` reads, mirroring the
    /// bare-component fallback in `GetGlobal`. Each class-body statement
    /// compiles as its own chunk under the class package, so a read of a `my`
    /// declared by an EARLIER body statement is compiled package-qualified
    /// (`%C::predef`) while the declaration flushed to env under the bare
    /// sigiled name (`%predef`). When the qualifier is exactly the current
    /// package (i.e. the compiler added it, not the user), retry env with the
    /// bare sigiled name. An explicitly written foreign qualifier
    /// (`%Other::h`) never matches `current_package`, so `my` lexicals stay
    /// invisible across packages.
    pub(super) fn auto_qualified_bare_env_read(&self, name: Symbol) -> Option<Value> {
        let cur_sym = self.current_package_sym();
        if crate::qualified::is_global_package(cur_sym) {
            return None;
        }
        let split = crate::qualified::split_qualified_var(name)?;
        if !matches!(split.sigil, "@" | "%")
            || split.bare.is_empty()
            || split.pkg != cur_sym.as_str()
        {
            return None;
        }
        self.get_env_with_main_alias(&format!("{}{}", split.sigil, split.bare))
    }

    /// Read a file-scope `my` lexical of the compunit the running routine belongs
    /// to (see [`LexicalState::unit_lexicals`](crate::runtime::lexical_state::LexicalState::unit_lexicals)). Consulted BEFORE `env`, because the
    /// whole point of the store is that the loading scope's same-named `my` — which
    /// occupies the very same env key — must not be reachable from the module's own
    /// routines. Returns the shared cell; every read path already derefs.
    ///
    /// Gated on the table being non-empty, so a program that loads no such module
    /// pays one `is_empty` test per variable access.
    pub(crate) fn unit_scope_lexical(&self, name: &str, name_sym: Option<Symbol>) -> Option<Value> {
        self.unit_lexical_slot(name, name_sym)
    }

    /// The raw `ContainerRef` cell backing a compunit's own file-scope
    /// `@`/`%` lexical, or `None` if `name` is not a unit lexical or its
    /// stored value is not (yet) a `ContainerRef`. Unlike
    /// [`Self::unit_scope_lexical`] (which derefs), this is for write
    /// chokepoints (element-delete, ADR-0039 slice 1's `:delete` fix; and the
    /// cross-thread sync chokepoints in `sync_shared_vars_to_env` /
    /// `builtins_atomic_shared.rs`) that need to write back THROUGH the cell
    /// rather than just read its current contents once.
    ///
    /// Consults the mainline bucket (`unit_lexicals[MAINLINE_UNIT_KEY]`)
    /// UNCONDITIONALLY first, deliberately bypassing
    /// `unit_lexical_slot`'s `mainline_lexical_frame_active()` gate (which
    /// requires the CURRENTLY RUNNING frame to itself be the mainline named
    /// sub that captured `name`). That gate is correct for an ordinary name
    /// *read* -- disambiguating a captured mainline scalar from an unrelated
    /// same-named module/package lexical -- but wrong for these write
    /// chokepoints, which are reached from whatever frame happens to be
    /// active when a worker thread's result lands, almost never the
    /// capturing sub's own frame. This function used to be two separate
    /// helpers -- `mainline_lexical_cell` (deliberately frame-unconditional)
    /// and this one (frame-gated via `unit_lexical_slot`, for module
    /// file-scope containers) -- until the ADR-0039 slice 1 cross-thread fix
    /// collapsed callers onto this one alone, silently losing the
    /// unconditional mainline check: `$port = await $tap.socket-port`
    /// resolving directly at mainline/bare-block scope (not inside a named
    /// sub) then failed to write through the cell that a later-called named
    /// sub's closure still read, permanently stranding it on the pre-await
    /// value (roast `S32-io/IO-Socket-Async.t`, "Connection refused" on a
    /// stale port after the first tap's listener already closed). Falls
    /// through to [`Self::unit_lexical_slot`] for the module file-scope case,
    /// which is unaffected by the mainline gate.
    pub(crate) fn unit_lexical_container_cell(
        &self,
        name: &str,
    ) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
        // Same gate [`Self::unit_lexical_slot`] opens with, hoisted above the
        // MAINLINE bucket probe below: a program with no unit lexicals at all
        // (no mainline sub captured a file-scope `my`) cannot have a cell here,
        // and this runs on EVERY element store and delete. Without it those
        // stores paid two SipHash string lookups plus a name scan each.
        // A sub frame linked to its declaring activation holds the cell in
        // its capture (#12692), which the env resolves.
        if self.env().frame_capture_holds_name(name, None) {
            return None;
        }
        if let Some(ValueView::ContainerRef(arc)) = self.lexsub_alias_slot(name).map(Value::view) {
            return Some(crate::gc::Gc::clone(&arc));
        }
        if self.lexicals.unit_lexicals.read().is_empty()
            || !self.lexicals.unit_lexicals_may_hold(name, None)
        {
            return None;
        }
        if crate::runtime::utils::has_anon_marker(name) {
            return None;
        }
        // The running routine's own answer comes first: a module's sub, or one
        // of a block, may have a variable of the mainline's spelling.
        if let Some(slot) = self.unit_lexical_slot(name, None) {
            return match slot.view() {
                ValueView::ContainerRef(arc) => Some(crate::gc::Gc::clone(&arc)),
                _ => None,
            };
        }
        if crate::qualified::is_qualified(Symbol::intern(name)) {
            return None;
        }
        let eval_key = self.eval_unit_declaring_key();
        let cell = match self
            .lexicals
            .unit_lexicals
            .read()
            .get(
                eval_key
                    .as_deref()
                    .unwrap_or(crate::runtime::MAINLINE_UNIT_KEY),
            )
            .and_then(|m| m.get(name))
            .map(Value::view)
        {
            Some(ValueView::ContainerRef(arc)) => crate::gc::Gc::clone(&arc),
            _ => return None,
        };
        self.mainline_cell_is_read_here(name, &cell).then_some(cell)
    }

    /// ADR-0024: true while the running routine is a mainline-declared named
    /// sub that captured at least one mainline `my` scalar free variable into
    /// `unit_lexicals[MAINLINE_UNIT_KEY]` at its own registration
    /// (`exec_register_sub_op`). Used both by [`Self::unit_lexical_slot`] (the
    /// read/write/declaredness resolver) and by `capture_closure_env` (a
    /// closure created while this holds must capture the cells, not the
    /// shadowed env value — ADR-0024 §4).
    ///
    /// Gated cheaply: the map-presence check runs first, so a program with no
    /// mainline capture pays only that one `is_empty` beyond what
    /// `unit_lexical_slot` already tests.
    ///
    /// Deliberately checks ONLY the last routine-stack frame, not an
    /// innermost-named-frame walk: a block frame on top (a closure body
    /// created inside the marked sub, or any nested block) opts OUT of the
    /// store, so a closure created in a shadow block and invoked from inside
    /// the marked sub keeps reading its own captured (shadowed) binding
    /// (ADR-0024 row "adv" — raku-verified `inner`, not the mainline `outer`).
    pub(super) fn mainline_lexical_frame_active(&self) -> bool {
        self.active_unit_lexical_bucket().is_some()
    }

    /// The capture bucket of the EVAL unit whose own top level is running, or
    /// `None` for the program's mainline (and for any frame below a unit's top
    /// level). The declaring side of [`Self::active_unit_lexical_bucket`]: the
    /// statements of a unit adopt the cells its subs captured under this key,
    /// as the mainline's do under `MAINLINE_UNIT_KEY` (#16476).
    // Cost: O(1); the common case (no EVAL unit running) is one field test.
    pub(super) fn eval_unit_declaring_key(&self) -> Option<std::sync::Arc<str>> {
        let key = self.module.eval_unit_capture_key.as_ref()?;
        (self.at_eval_unit_top_level() && !self.module.module_load_active()).then(|| key.clone())
    }

    /// The `unit_lexicals` bucket the running routine's own captured free
    /// variables live in, or `None` when the running routine captured none.
    ///
    /// This is the generalized form of [`Self::mainline_lexical_frame_active`]:
    /// a sub declared at mainline answers `UNIT<mainline>`, a sub declared
    /// inside a bare block answers its own `UNIT<block ...>` bucket. The frame
    /// discipline is identical (and deliberately last-frame-only, see above) —
    /// only *which* bucket holds the cells differs, because mainline is one
    /// scope while sibling blocks are many.
    pub(super) fn active_unit_lexical_bucket(&self) -> Option<&str> {
        self.active_unit_lexical_entry().map(|(key, _)| key)
    }

    /// [`Self::active_unit_lexical_bucket`] with the bucket's cells, found by
    /// the one table probe that decided the bucket is non-empty, so a read that
    /// wants a cell does not probe the bucket table a second time.
    // Cost: as `active_unit_lexical_bucket`.
    pub(super) fn active_unit_lexical_entry(
        &self,
    ) -> Option<(&str, std::cell::Ref<'_, crate::runtime::NameMap<Value>>)> {
        if self.lexicals.mainline_lexical_subs.is_empty() {
            return None;
        }
        let frame = self.routine_stack().last()?;
        // Subs capture through a bucket, methods do not: one that shares the
        // name of a sub is no such sub.
        if frame.is_block || frame.is_method {
            return None;
        }
        let in_package = frame.package != crate::symbol::wk::global_package();
        // The running body's bucket: a same-named routine that captured
        // nothing (a routine-nested `sub acc`) has none (#13613). A frame that
        // does not record its body takes the latest registration's.
        let owners = self
            .lexicals
            .mainline_lexical_subs
            .get(frame.name.as_str())?;
        let key = &if frame.code == 0 {
            owners.last()?
        } else {
            owners.iter().find(|owner| owner.runs_code(frame.code))?
        }
        .bucket;
        // A routine of a package captures through a bucket only when an EVAL
        // unit declared it (#17944) or a class body did (#24964): the
        // program's own packages keep their lexicals in the package store.
        if in_package && !crate::runtime::is_package_capture_key(key) {
            return None;
        }
        // A snapshot of the world table (ADR-17216 §2.5, #18136).
        let cells = std::cell::Ref::filter_map(self.lexicals.unit_lexicals.read(), |table| {
            table.get(key).filter(|cells| !cells.is_empty())
        })
        .ok()?;
        Some((key.as_str(), cells))
    }

    /// The file's own scalar `name` that the running code closes over:
    /// [`Self::unit_lexical_slot`] without the variable of a routine that
    /// encloses the running sub. A sub called through its code object reads its
    /// capture instead, which holds the file's variables when no routine
    /// encloses the sub.
    // Cost: as `unit_lexical_slot`; O(1) for a captured name.
    pub(crate) fn own_unit_variable(&self, name: &str, sym: Symbol) -> Option<Value> {
        if self.env().frame_capture_holds_name(name, Some(sym)) {
            return self
                .running_code()
                .filter(|code| code.is_routine && !code.declared_in_routine)
                .and_then(|_| self.env().get_sym(sym))
                .filter(|captured| captured.is_container_ref())
                .cloned();
        }
        if self.lexsub_alias_slot_sym(name, Some(sym)).is_some() {
            return None;
        }
        self.unit_lexical_slot(name, Some(sym))
    }

    /// The store entry `name` names from the frame that is running, or `None`.
    ///
    /// A free reference reaches here in one of two shapes, exactly as it does for
    /// [`Self::package_scope_lexical`]:
    ///
    /// * BARE (`output`) — resolved against the frame that is running. The first
    ///   candidate is the frame's `lexical_package`, i.e. the package whose compunit
    ///   lexicals are visible to it, because that is the only one that survives a
    ///   *mixin*: a role method reached through `$fh does M::R` runs with both
    ///   `current_package` and its method class set to `IO::Handle+{M::R}`, a name
    ///   no `::` walk reduces to `M`. The remaining candidates mirror
    ///   `lookup_in_running_package` (method class, frame package, current package),
    ///   each walked up its `::` chain so a class declared inside the module
    ///   resolves through its owner.
    /// * QUALIFIED (`Mod::output`) — emitted when the body compiles under the plain
    ///   package name and the compiler auto-qualifies its free variables, which is
    ///   what an END phaser declared in a `unit module` does. Resolved only when the
    ///   qualifier IS the current package: an explicitly written `$Other::x` is a
    ///   package variable and must never reach a `my` lexical.
    ///
    /// `name_sym` is `name` interned when the caller holds it (a read path's
    /// constant-pool symbol); otherwise it is looked up only past the
    /// empty-store early-outs, so a program with no unit lexicals never pays
    /// for it. Asking the symbol whether the name is qualified is a memoized
    /// flag read.
    pub(crate) fn unit_lexical_slot(&self, name: &str, name_sym: Option<Symbol>) -> Option<Value> {
        // An EVAL mainline resolves a name from the lexical frame selected at
        // its call site. A same-named file lexical belongs to an outer scope
        // and must not intercept either the read or the matching write.
        if self.routine_stack().len() <= self.module.eval_unit_routine_depth
            && self
                .module
                .eval_context_lexicals
                .as_ref()
                .is_some_and(|names| {
                    names.contains(&name_sym.unwrap_or_else(|| Symbol::intern(name)))
                })
        {
            return None;
        }
        if self.eval_unit_declares(name, name_sym) || self.role_body_declares(name, name_sym) {
            return None;
        }
        // A sub called through the code object its declaring activation
        // made reads that activation's cells from its capture (#12692).
        if self.env().frame_capture_holds_name(name, name_sym) {
            return None;
        }
        // So does a closure that holds the variable of a block.
        if self.frame_holds_cell(name, name_sym) {
            return None;
        }
        // mutsu#9111: a routine-nested sub's own binding of its free variable.
        if let Some(found) = self.lexsub_alias_slot_sym(name, name_sym) {
            return Some(found.clone());
        }
        if self.lexicals.unit_lexicals.read().is_empty() || name.is_empty() {
            return None;
        }
        if !self.lexicals.unit_lexicals_may_hold(name, name_sym) {
            return None;
        }
        // Code of a regex in an `EVAL` that declares the name means that one.
        if self.unit_hides_held(name) {
            return None;
        }
        // An enclosing routine's own binding shadows the file-scope one, and
        // so does the variable of a package body.
        if self.running_code_routine_scoped(name, name_sym)
            || self.package_lexical_home(name).is_some()
        {
            return None;
        }
        // See `unit_lexical_slot_mut`: the frame's own same-named variable.
        if self.frame_binds_own(name, name_sym) {
            return None;
        }
        let lexical_owner = self.routine_stack().last().and_then(|frame| {
            self.lexical_package_for_frame(frame.def_file)
                .or(frame.lexical_package)
        });
        // EVAL's own code reads its `$=pod` from the env. A routine called
        // from another unit keeps reading the document of its lexical owner.
        if name == "=pod"
            && self
                .env()
                .get("__mutsu_in_eval")
                .is_some_and(|v| v.truthy())
            && self.routine_stack().len() <= self.module.eval_unit_routine_depth
        {
            return None;
        }
        // Classified and split once per symbol (`None` for an unqualified name).
        let split = crate::qualified::split_qualified_var(
            name_sym.unwrap_or_else(|| crate::qualified::known_symbol(name)),
        );
        let qualified = split.is_some();
        // ADR-0024: a mainline named sub's free-variable read consults its own
        // captured cells first. Tried before the package-chain candidates
        // below, which all explicitly exclude `GLOBAL` — the running routine's
        // package IS `GLOBAL` for a mainline sub, so those candidates would
        // never reach a mainline capture on their own.
        if !qualified
            && let Some((_, cells)) = self.active_unit_lexical_entry()
            && let Some(found) = cells.get(name)
        {
            // A by-name `for` parameter of the running routine shadows the
            // captured cell while its loop runs (#13420): the parameter is
            // the env binding.
            if self.topic_state.name_bound_by_loop_param(name) {
                return None;
            }
            crate::vm::vm_stats::record_mainline_lexical_hit();
            return Some(found.clone());
        }
        // The body of a class in the file declares one too, nearer than the
        // file's.
        if !qualified && self.package_body_has_nearer(name) {
            return None;
        }
        // A package-less module file's own file-scope lexical, found by the
        // file the running routine was declared in.
        if !qualified && let Some(unit) = self.compunit_lexical_bucket(name) {
            return self
                .lexicals
                .unit_lexicals
                .read()
                .get(unit.as_str())
                .and_then(|m| m.get(name))
                .cloned();
        }
        // `&'static str` off the atomic symbol mirror: `current_package()` takes
        // the `RwLock` and clones the `String` on every free-variable read.
        let cur_sym = self.current_package_sym();
        let cur: &str = cur_sym.as_str();
        if let Some(split) = split {
            // Only scalars are in the store (see `collect_unit_lexical_names`) and
            // a scalar is keyed sigil-less, so the only sigil that can appear here
            // is its own.
            let (pkg, bare) = unit_lexical_scalar_split(split)?;
            if pkg != cur || crate::qualified::is_global_package(cur_sym) {
                return None;
            }
            return lookup_unit_lexical_chain(
                &self.lexicals.unit_lexicals.read(),
                cur_sym,
                bare,
                lexical_owner,
            )
            .cloned();
        }
        let table = self.lexicals.unit_lexicals.read();
        let candidates = self.unit_lexical_candidates(cur_sym);
        for (i, candidate) in candidates.iter().enumerate() {
            let Some(candidate) = *candidate else {
                continue;
            };
            // The frame's lexical package, its method class, its package and
            // the current package are usually the same few names; a repeat
            // walks the very chain its first occurrence already missed.
            if candidates[..i].contains(&Some(candidate)) {
                continue;
            }
            if let Some(found) = lookup_unit_lexical_chain(&table, candidate, name, lexical_owner) {
                return Some(found.clone());
            }
        }
        None
    }

    /// Whether the running code is an `EVAL`'s own, outside every routine of
    /// it: what it declares is no variable of a file.
    // Cost: O(1).
    pub(super) fn in_eval_unit_code(&self) -> bool {
        self.routine_stack().len() <= self.module.eval_unit_routine_depth
            && !self.module.module_load_active()
            && self
                .env()
                .get_sym(crate::sym!("__mutsu_in_eval"))
                .is_some_and(Value::truthy)
    }

    /// Whether slot `idx` of the running `code` is a variable that a routine or
    /// an `EVAL` declares: no variable around it is meant by the slot.
    // Cost: O(1).
    pub(super) fn binds_own_slot(&self, code: &CompiledCode, idx: usize) -> bool {
        code.binds_slot_in_routine(idx)
            || Self::declares_variable_of(code, idx) && self.in_eval_unit_code()
    }

    /// Whether the running `EVAL`'s own code declares the variable `name`, in
    /// a scope that is open.
    // Cost: O(1) outside an `EVAL`'s own code; else as `local_in_scope`.
    pub(super) fn eval_unit_declares(&self, name: &str, name_sym: Option<Symbol>) -> bool {
        self.in_eval_unit_code()
            && self.running_code().is_some_and(|code| {
                let sym = name_sym.unwrap_or_else(|| Symbol::intern(name));
                code.local_slots_of(sym).iter().any(|slot| {
                    let slot = *slot as usize;
                    // An `our` and a `state &f` are declarations as well.
                    Self::declares_variable_of(code, slot)
                        || code.our_locals.iter().any(|(our, _)| *our == slot)
                        || code.state_locals.iter().any(|(state, _)| *state == slot)
                }) && self.local_in_scope(code, sym)
            })
    }

    /// Whether `code` declares the variable of slot `idx` itself. The slot's
    /// own mark (`declares_slot`) leaves code variables out.
    // Cost: O(1) expected.
    pub(super) fn declares_variable_of(code: &CompiledCode, idx: usize) -> bool {
        code.declares_slot(idx)
            || code.locals[idx].starts_with('&')
                && code
                    .local_sym(idx)
                    .is_some_and(|sym| code.my_declared_sym.contains(&sym))
    }

    /// Whether the body of a package inside the file declares the variable
    /// `name` that the running code means: it is nearer than the file's.
    // Cost: as `nested_package_lexical`.
    pub(super) fn package_body_has_nearer(&self, name: &str) -> bool {
        let current = self.current_package_sym();
        // A method of a file without a package can run in the package of its
        // caller. The class's `our` is nearer for the class's own methods only.
        let class = self.running_method_class().filter(|class| {
            *class != current
                && !self
                    .running_code()
                    .is_some_and(|code| code.declared_in_role)
        });
        self.nested_package_lexical(current, name)
            || class.is_some_and(|class| self.nested_package_lexical(class, name))
            || self.role_body_lexical_home(current, name).is_some()
            || self.running_code().is_some_and(|code| {
                !code.body_block_free.is_empty()
                    && code.means_block_in_package_body(Symbol::intern(name))
            })
    }

    /// The package that holds the variable `key` of a role's body for the
    /// running method of the role. A closure made in the method runs under the
    /// role's package, and an `EVAL` of the method under the class's, but the
    /// variables they see are the composing class's copy, which the method
    /// itself reads (`role R { my @a; method m { @a.map({ @a.elems }) } }`,
    /// #21714). The closure's creator record names that class as `?CLASS`
    /// beside the role as `?ROLE`. The role body's own scope in the class is
    /// nearer than the class.
    // Cost: O(1).
    pub(super) fn role_body_lexical_home(&self, current: Symbol, key: &str) -> Option<Symbol> {
        let fixtures = self.frame_fixtures()?;
        let role = fixtures.role?;
        let ValueView::Package(class) = fixtures.class.as_ref()?.view() else {
            return None;
        };
        let scope = self.types.role_body_scope(class, role);
        if role != current && class != current && scope != Some(current) {
            return None;
        }
        let home = scope.unwrap_or(class);
        self.lexicals
            .package_lexicals
            .read()
            .get(home.as_str())
            .is_some_and(|names| names.contains_key(key))
            .then_some(home)
    }

    /// Whether the body of the package `current`, or of one around it that is
    /// still inside its file, has the variable `name`, a `my` or an `our`: that
    /// one is nearer than the file's (#25921).
    // Cost: O(1) while no package has one; else O(d) probes, d = the package's
    // depth.
    fn nested_package_lexical(&self, current: Symbol, name: &str) -> bool {
        let bodies = self.lexicals.package_lexicals.read();
        let container = name.starts_with(['@', '%']);
        let ours = match container {
            true => self
                .lexicals
                .our_var_unqualified_exists_sym(crate::qualified::known_symbol(name)),
            false => self.lexicals.our_table().has_scalar_keys(),
        };
        if !(ours || bodies.contains_name(name)) || crate::qualified::is_global_package(current) {
            return false;
        }
        let sym = Symbol::intern(name);
        let files = self.lexicals.unit_lexicals.read();
        for package in crate::qualified::package_ancestors(current) {
            if package != current && !self.package_body_encloses(current, package) {
                continue;
            }
            if files
                .get(package.as_str())
                .is_some_and(|names| names.contains_key(name))
            {
                return false;
            }
            if bodies
                .get(package.as_str())
                .is_some_and(|names| names.contains_key(name))
                || (ours
                    && package_qualified_candidate(sym, package).is_some_and(
                        |key| match container {
                            true => self.get_our_var_sym(key).is_some(),
                            false => self.lexicals.our_table().is_scalar_key(key),
                        },
                    )
                    && !self.running_code_means_enclosing_my(sym))
            {
                return true;
            }
        }
        false
    }

    /// The packages a free-variable read probes the unit-lexical store
    /// under, in order: the frame's lexical package, the method-class-stack
    /// top, the frame's own package, then `cur`. A global or routine-scope
    /// mangled package is never a candidate; both are flag reads on the
    /// symbol, not string compares.
    // Cost: O(1).
    pub(super) fn unit_lexical_candidates(&self, cur: Symbol) -> [Option<Symbol>; 4] {
        let frame = self.routine_stack().last();
        [
            self.candidate_scope_lexical_package()
                .or_else(|| frame.and_then(|f| f.lexical_package)),
            self.running_method_class(),
            frame.map(|f| f.package),
            Some(cur),
        ]
        .map(|candidate| {
            candidate.filter(|pkg| {
                !crate::qualified::is_global_package(*pkg)
                    && !crate::qualified::is_routine_scoped_package(*pkg)
            })
        })
    }

    /// True when `name` resolves to a file-scope lexical of the compunit the
    /// running routine belongs to — the non-cloning predicate form of
    /// [`Self::unit_scope_lexical`].
    ///
    /// `use strict` needs this: such a name is declared, but its home is this
    /// store rather than `env` (that is the whole point of the store), so an
    /// `env`-only "is it declared?" test rejects a module writing its own
    /// file-scope `my` from any frame that does not also carry it in `env`.
    pub(super) fn has_unit_scope_lexical(&self, name: &str, name_sym: Option<Symbol>) -> bool {
        self.unit_lexical_slot(name, name_sym).is_some()
    }

    /// ADR-0024: `name`'s mainline-captured cell, if it has one. `pub(crate)`
    /// (not `pub(super)`) because it has two call sites outside the `vm`
    /// module tree: the `:=`-bind "reuse an existing cell instead of minting
    /// a disconnected one" lookups in `vm_var_assign_set_local.rs`, which
    /// read `self.env().get(name)` (or a same-frame `code.locals` slot)
    /// directly and so cannot see past an INTERVENING frame's own
    /// identically-named local shadowing it in the ordinary env chain (e.g. a
    /// constructor's raw-captured parameter that happens to share the
    /// mainline lexical's bare name); and `assign_rw_target_expr`
    /// (`runtime/builtins_lvalue.rs`), the `is rw` sub `f() = val` mechanism,
    /// which extracts the target *name* from the callee's own AST body via
    /// `rw_sub_target_expr` and assigns it directly in the CALLING frame —
    /// not the callee's — via a raw `self.env.insert`, so it must resolve the
    /// cell itself rather than relying on `mainline_lexical_frame_active()`
    /// (false there, since the callee's frame is not on top). Deliberately
    /// NOT gated on `mainline_lexical_frame_active()` in either case: unlike
    /// an ordinary captured-lexical read/write, both exist purely to reach a
    /// name mainline already boxed from whatever frame happens to be running.
    pub(crate) fn mainline_lexical_cell(
        &self,
        name: &str,
    ) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
        // The RUNNING routine's own bucket is tried first. For a mainline sub
        // that is `MAINLINE_UNIT_KEY` itself, so nothing changes; for a sub
        // declared inside a bare block it is that sub's own bucket, which the
        // unconditional mainline probe below cannot reach. The frame gate is
        // required for the block case and only for it: sibling blocks are
        // distinct scopes that may each declare the same name, so an
        // unconditional scan across block buckets would fuse them.
        if let Some(bucket) = self.active_unit_lexical_bucket()
            && let Some(ValueView::ContainerRef(arc)) = self
                .lexicals
                .unit_lexicals
                .read()
                .get(bucket)
                .and_then(|m| m.get(name))
                .map(Value::view)
        {
            return Some(arc.clone());
        }
        let eval_key = self.eval_unit_declaring_key();
        match self
            .lexicals
            .unit_lexicals
            .read()
            .get(
                eval_key
                    .as_deref()
                    .unwrap_or(crate::runtime::MAINLINE_UNIT_KEY),
            )?
            .get(name)?
            .view()
        {
            ValueView::ContainerRef(arc) => Some(arc.clone()),
            _ => None,
        }
    }

    /// Write companion of [`Self::unit_scope_lexical`]: when `name` is a file-scope
    /// lexical of the running routine's own compunit, update its shared cell in
    /// place and report `true` so the caller skips the bare `env` store entirely.
    /// Writing `env` as well would put the module's value back under the key the
    /// loading scope's own `my` uses, which is the collision this store exists to
    /// end.
    ///
    /// ADR-0039 slice 1: a whole-container (`@`/`%`) reassignment must go
    /// through [`crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity`], which copies
    /// the new contents INTO the cell's existing backing `Gc` node rather than
    /// swapping the cell to point at a fresh one. A plain `clone_from` here
    /// orphans every by-value holder of the old `Gc` (e.g. a raw-captured
    /// argument evaluated before this write that still references the old
    /// array/hash node directly) — exactly the aliasing hazard
    /// `cell_store_preserving_container_identity`'s own doc comment describes.
    /// This bit for scalars only by accident: a scalar has no secondary `Gc`
    /// node for another holder to alias independently of the cell, so the
    /// naive replace was invisible until `@`/`%` joined this store.
    pub(super) fn unit_scope_lexical_write(
        &mut self,
        name: &str,
        name_sym: Option<Symbol>,
        val: &Value,
    ) -> bool {
        let Some(slot) = self.unit_lexical_slot(name, name_sym) else {
            return false;
        };
        if let ValueView::ContainerRef(cell) = slot.view() {
            // A whole-container `:=` bind installs the target cell in the
            // unit-lexical store separately (`unit_scope_lexical_bind`). Do
            // not treat that cell as a value to store through the old cell:
            // when both are the same cell this would make it contain itself,
            // and the next definedness/read-through would deadlock while
            // recursively locking the same Mutex (#8048).
            if matches!(val.view(), ValueView::ContainerRef(new_cell) if crate::gc::Gc::ptr_eq(&cell, &new_cell))
            {
                return true;
            }
            crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
                name, &cell, val,
            );
            return true;
        }
        false
    }

    /// Rebind companion of [`Self::unit_scope_lexical_write`]: a `:=` of `name`
    /// to a VALUE (`@b := [9]`, `$D := 0`) from inside a routine whose store
    /// entry for `name` is a binding cell (see `binding_cell_of`) seats the new
    /// binding inside that cell and reports `true`, so the caller skips every
    /// other store. The declaring frame's slot holds the same binding cell, so
    /// it sees the rebind, while a name `:=`-bound to the old container keeps
    /// it. A write THROUGH the cell would instead reach that old container
    /// (#9416). Reports `false`, touching nothing, for any other name.
    /// `source_kind` is the readonly kind of the binding the value came from
    /// (see `seat_in_binding_cell`).
    pub(super) fn unit_scope_lexical_rebind(
        &mut self,
        name: &str,
        val: &Value,
        source_kind: Option<crate::ast::ReadonlyKind>,
    ) -> bool {
        let scalar = !name.starts_with(['@', '%', '&']);
        if let Some(cell) = self
            .unit_lexical_slot(name, None)
            .and_then(|v| Self::binding_cell_of(&v))
        {
            crate::vm::vm_var_assign_set_local::seat_in_binding_cell(
                val.clone(),
                cell,
                scalar,
                source_kind,
            );
            return true;
        }
        // No binding cell. A compunit lexical reached through the package
        // chain (a module's file-scope `my`, read by the module's own
        // routines) has no live declaring frame whose slot would need to see
        // the rebind, so the rebind REPLACES the store's binding with a fresh
        // container. Writing through the existing cell would instead reach
        // every name `:=`-bound to it earlier (`my $new := $buf; $buf := X`
        // turned `$new` into X as well, #11797). A mainline or block bucket
        // keeps its declaring frame's slot in step through a binding cell
        // instead, and a routine-nested sub's own alias is per activation.
        if (self.lexsub_alias_frame_active() && self.lexsub_alias_slot(name).is_some())
            || self.active_unit_lexical_bucket().is_some_and(|bucket| {
                self.lexicals
                    .unit_lexicals
                    .read()
                    .get(bucket)
                    .is_some_and(|m| m.contains_key(name))
            })
        {
            return false;
        }
        if self.unit_lexical_slot(name, None).is_none() {
            return false;
        }
        let (container, decision) =
            crate::vm::vm_var_assign_set_local::rebound_container(val.clone(), scalar, source_kind);
        if scalar
            && !val.is_container_ref()
            && let ValueView::ContainerRef(fresh) = container.view()
        {
            fresh.set_binding_decision(decision);
        }
        self.unit_lexical_slot_replace(name, None, container)
    }

    /// Bind companion of [`Self::unit_scope_lexical_write`]: a `:=` installs a
    /// whole new binding for `name`, so it must REPLACE the store's cell rather
    /// than store a value through the existing one. Reports `true` when `name`
    /// is a file-scope lexical of the running routine's own compunit (or a
    /// mainline lexical that routine captured, ADR-0024), so the caller skips
    /// the bare `env` store entirely.
    ///
    /// Skipping it is the point, not an optimisation. `env`'s key for such a
    /// name belongs to whatever scope is *calling* us -- that collision is the
    /// very thing this store exists to end -- and a `:=` cell written there
    /// lands in the callee's own overlay, from which the call-return merge
    /// copies every non-callee-local entry into the caller's tier. When the
    /// caller shadows the name with a `my` of its own kept in a local slot (so
    /// nothing in its env contradicts the merge), its next `GetLocal` adopts
    /// the cell through the lazy-sync in `exec_get_local_op_inner` and the two
    /// independent lexicals become one container: the caller's later writes
    /// reach the compunit's variable and vice versa
    /// (`t/free-var-bind-does-not-alias-caller-lexical.t`).
    pub(crate) fn unit_scope_lexical_bind(&mut self, name: &str, container: &Value) -> bool {
        self.unit_lexical_slot_replace(name, None, container.clone())
    }

    /// Resolve an `OUR::`-qualified *variable* read (scalar/array/hash) scoped
    /// to the current package. `OUR::` names the `our` variables of the current
    /// package: `$OUR::x` inside `package A {}` is `A::x`; at file scope
    /// (`current_package == GLOBAL`) it is the bare `x`. **Authoritative** — a
    /// miss returns `Some(Nil)` (the variable is genuinely absent from THIS
    /// package), so the caller must not fall through to the bare-name
    /// resolution, which would leak a same-named GLOBAL `our`. Returns `None`
    /// only when `name` is not an `OUR::` *variable* form (a `&OUR::` code
    /// name or an `OUR::Type` package), which the caller resolves normally.
    // Cost: O(n), n = name length (plus the `our`-store / env probes).
    pub(super) fn our_pseudo_var_read(&self, name: &str) -> Option<Value> {
        let qkey = self.our_pseudo_var_key(name)?;
        if let Some(cell) = self.root_stash_scalar(&qkey) {
            return Some(cell.clone());
        }
        // The `our` store holds both the bare and package-qualified keys and
        // survives block-scope restoration (env drops the bare key on block
        // exit); fall back to env for a live qualified alias. A miss is an
        // authoritative Nil — the var is genuinely absent from THIS package.
        Some(
            self.get_our_var(&qkey)
                // The key of a `$GLOBAL::P::q` is `name` itself.
                .or_else(|| (qkey != name).then(|| self.get_env_with_main_alias(&qkey))?)
                .unwrap_or(Value::NIL),
        )
    }

    /// The `our`-store key an `OUR::`-qualified *variable* name denotes in the
    /// current package: the bare name at file scope, `Pkg::name` inside
    /// `package Pkg`, keeping an `@`/`%` sigil. `None` when `name` is not an
    /// `OUR::` variable form (a `&OUR::` code name or an `OUR::Type` package).
    /// `$GLOBAL::P::q` beside a lexical `P` is its own key, which the store
    /// reads as the global package's.
    // Cost: O(n), n = name length.
    pub(crate) fn our_pseudo_var_key(&self, name: &str) -> Option<String> {
        // `@`/`%` keep their sigil in the env/our-store key; a scalar reaches
        // GetGlobal sigil-less (`OUR::x`), and `&OUR::f` is code (handled below).
        let (sigil, rest) = match name.as_bytes().first() {
            Some(b'@' | b'%') => (&name[..1], &name[1..]),
            _ => ("", name),
        };
        let global = rest.starts_with("GLOBAL::");
        let bare = match rest.strip_prefix("OUR::") {
            Some(bare) => bare,
            // The store itself tells `$GLOBAL::P::q` from the `$P::q` of a
            // lexical `P`.
            None if global && self.global_key_beside_lexical(name).is_some() => rest,
            None => return None,
        };
        if bare.is_empty() {
            return None;
        }
        // A sigil-less name whose final segment starts uppercase is a package
        // or type (`OUR::A36`), not a variable — resolved elsewhere. A
        // `constant $C` of several scopes is known to be one.
        if sigil.is_empty()
            && !self
                .lexicals
                .our_table()
                .is_repeated_term(Symbol::intern(bare))
        {
            // `name` carries `OUR::`, so it always splits; the last segment
            // is memoized per symbol.
            let last = crate::qualified::split_qualified_var(Symbol::intern(name))
                .map_or(bare, |q| q.bare);
            if last.chars().next().is_some_and(|c| c.is_uppercase()) {
                return None;
            }
        }
        let cur_sym = self.our_stash_package();
        let cur: &str = cur_sym.as_str();
        Some(if global || crate::qualified::is_global_package(cur_sym) {
            format!("{sigil}{bare}")
        } else {
            format!("{sigil}{cur}::{bare}")
        })
    }

    /// Write-back companion of [`Self::read_package_scope_var`]: if a bare free
    /// variable resolves to an existing package-scope store entry (`our` var
    /// or package-block `my` lexical), update it in place so a mutation made
    /// from inside a named sub persists across calls. Returns `true` when an
    /// entry was found and updated. A SetGlobal / RMW of a name that is NOT a
    /// package-scope var (a fresh global, a dynamic var, `$_`, ...) returns
    /// `false` and the caller's normal store path applies unchanged.
    pub(super) fn writeback_package_scope_var(&mut self, name: &str, val: &Value) -> bool {
        // Both branches below require a hit in `our_vars` (package-qualified `our`
        // var) or `package_lexicals` (package-block `my` static). When both stores
        // are empty — the common case for a plain-lexical hot loop — there is
        // nothing to write back, so skip the `current_package()` RwLock read +
        // `String` clone entirely. This is the dominant cost of the inc-dec
        // write-back path once the type-constraint check is gated away.
        if self.lexicals.our_vars_is_empty() && self.lexicals.package_lexicals.read().is_empty() {
            return false;
        }
        // The symbol mirror, not `current_package()`: that takes the `RwLock`
        // and clones the `String` on every free-variable read.
        let cur_sym = self.current_package_sym();
        let cur: &str = cur_sym.as_str();
        let name_sym = Symbol::intern(name);
        // A lexical of the running code (`frame_authoritative`) is no
        // package's variable, as for a read (`package_scope_lexical_key`).
        if !self.frame_authoritative.is_empty()
            && self
                .frame_authoritative
                .contains(&crate::qualified::unqualified_part(name_sym))
        {
            return false;
        }
        if self.running_code().is_some_and(|code| {
            code.means_block_in_package_body(name_sym) || code.is_routine_scoped_free(name_sym)
        }) {
            return false;
        }
        let role_home = self.role_body_lexical_home(cur_sym, name);
        let own = package_qualified_candidate(name_sym, cur_sym)
            .filter(|_| role_home.is_none())
            .filter(|candidate| self.has_our_var(candidate.as_str()))
            .or_else(|| {
                // A lexical package (`my class C { module M { our @a } }`)
                // keeps it under another spelling, which a read finds.
                self.our_package_container_key(name)
                    .map(|key| Symbol::intern(&key))
            });
        if let Some(candidate) = own
            && !self.running_code_means_enclosing_my(name_sym)
        {
            // A plain `our $x` keeps its value in ONE shared cell that the
            // declaring slot, both env keys and this store all point at
            // (`OpCode::DeclareOurScalar`). Replacing the entry with a plain
            // value would sever this store from that cell, leaving the two
            // holding independent values; write THROUGH it instead.
            if let Some(ValueView::ContainerRef(cell)) = self
                .get_our_var(candidate.as_str())
                .as_ref()
                .map(Value::view)
            {
                crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
                    candidate.as_str(),
                    &cell,
                    val,
                );
                return true;
            }
            self.set_our_var(candidate.as_str().to_string(), val.clone());
            // Keep an existing qualified env entry coherent for a same-frame
            // read by the qualified name (`$P::X`).
            if self.env().contains_key_sym(candidate) {
                self.set_env_with_main_alias(candidate.as_str(), val.clone());
            }
            return true;
        }
        // Probe read-only before reaching for the write side. `package_lexicals`
        // is one of the `Arc`-shared program tables (see the note on
        // `Interpreter`), so a mutable borrow taken while a thread clone still
        // shares it copies the whole table -- and this function is called on
        // every package-scope write-back, the vast majority of which miss.
        // Cro's HTTP/2 parser hit exactly that: one table copy per HEADERS
        // frame, for a lookup that found nothing.
        let holds = |pkg: &str| {
            self.lexicals
                .package_lexicals
                .read()
                .get(pkg)
                .is_some_and(|m| m.contains_key(name))
        };
        // The package that owns the lexical: the current one, else the nearest
        // enclosing one. A method of `class Outer::N` declared inside `class
        // Outer` writes `Outer`'s class-body `my $s`, as its reads already
        // resolve it (`package_chain_var_fallback`); writing only the current
        // package's store left the enclosing class's own methods on the old value.
        let owner: Symbol = if let Some(home) = self
            .package_lexical_home(name)
            .filter(|home| holds(home.as_str()))
            .or(role_home)
        {
            home
        } else if holds(cur) {
            cur_sym
        } else if crate::qualified::is_global_package(cur_sym)
            || crate::qualified::is_routine_scoped_package(cur_sym)
        {
            return false;
        } else {
            match crate::qualified::package_ancestors(cur_sym).find(|pkg| {
                *pkg != cur_sym && holds(pkg.as_str()) && self.package_body_encloses(cur_sym, *pkg)
            }) {
                Some(pkg) => pkg,
                None => return false,
            }
        };
        let cur: &str = owner.as_str();
        // `get_value_mut`, not `get_mut`: the entry is known to exist (the
        // probe above proved it) and only its VALUE is written here, so the
        // table's name filter stays valid. Reaching the inner map through
        // `DerefMut` would drop that filter on every package-scope write-back.
        // A boxed lexical's cell is shared with every reader (on every
        // thread); mutate it in place rather than replacing the entry with a
        // plain value (which would sever the sharing). That needs no table
        // write. A plain entry is replaced under the table's write lock.
        let cell = self
            .lexicals
            .package_lexicals
            .read()
            .get(cur)
            .and_then(|store| store.get(name))
            .and_then(|slot| match slot.view() {
                ValueView::ContainerRef(arc) => Some(arc.clone()),
                _ => None,
            });
        if let Some(arc) = cell {
            arc.lock().unwrap().clone_from(val);
            return true;
        }
        // TRIR's free-variable cache may hold the old plain value
        // (`package_lexicals_write` moves its generation).
        self.lexicals
            .package_lexicals_write(|table| match table.get_value_mut(cur, name) {
                Some(slot) => {
                    *slot = val.clone();
                    true
                }
                None => false,
            })
    }

    /// Look up a sigiled variable name (e.g. "@z") in the locals array by its
    /// bare (sigil-stripped) name.  This handles function parameters that are
    /// stored without sigils in the compiled-function locals.
    pub(super) fn get_local_by_bare_name(&self, code: &CompiledCode, name: &str) -> Option<Value> {
        // Strip the leading sigil (@, %)
        let bare = name.strip_prefix('@').or_else(|| name.strip_prefix('%'))?;
        // `$*x` is another variable than `@*x`.
        if bare.starts_with('*') && !crate::runtime::utils::is_builtin_dynamic_var(name) {
            return None;
        }
        // Respect lexical shadowing by resolving the most recently-declared local.
        let idx = code.locals.iter().rposition(|n| n == bare)?;
        Some(self.locals.get(idx)?.clone())
    }

    /// The dereferenced value of a compunit's own file-scope `@`/`%`/`$`
    /// lexical (or a mainline named sub's captured free variable), or `None`
    /// if `name` is not one — i.e. just the `unit_scope_lexical` half of
    /// [`Self::get_env_with_main_alias`], exposed outside `crate::vm` for
    /// callers (`push_to_shared_var`, ADR-0039 slice 1) that must prefer this
    /// store over a plain `env` lookup for the SAME reason
    /// `get_env_with_main_alias` does, but must NOT fall through to that
    /// function's other env/atomic-store branches when `name` is not a unit
    /// lexical — those callers have their own, different fallback order for
    /// the non-unit-lexical case.
    pub(crate) fn unit_lexical_container(&self, name: &str) -> Option<Value> {
        self.unit_scope_lexical(name, None).map(Value::into_deref)
    }

    #[inline]
    pub(crate) fn get_env_with_main_alias(&self, name: &str) -> Option<Value> {
        self.get_env_with_main_alias_sym(name, Symbol::intern(name))
    }

    /// The invocant, `self`, read through the same by-name chokepoint.
    ///
    /// `self` is the single most-read name on the dispatch path (a mutating
    /// method's receiver, every `$!attr` cell read, the `$!x`-without-`self`
    /// diagnostics, ...), and reading it by string re-interned `"self"` on
    /// every one of them: a thread-local round trip plus a string hash and a
    /// `memcmp`, ~16 times per construction on `benchmarks/bench-ctor.raku`
    /// (issue #7568 round 7). The well-known symbol resolves once per process,
    /// so the 19 `self` readers pay nothing for the name.
    #[inline]
    pub(crate) fn get_env_self(&self) -> Option<Value> {
        self.get_env_with_main_alias_sym("self", crate::symbol::wk::self_())
    }

    /// [`Self::get_env_with_main_alias`] for a caller that already holds
    /// `name`'s interned form — an opcode whose name operand is a constant-pool
    /// index, which [`CompiledCode::const_sym`] memoizes per chunk, or a fixed
    /// name with a well-known symbol (see [`Self::get_env_self`]).
    ///
    /// The env is `Symbol`-keyed, so this chokepoint interned its `&str`
    /// argument again on every read. That is a thread-local `RefCell` borrow
    /// plus a string hash per variable read, and it is the *only* read path for
    /// an `@`/`%` name (the `GetGlobal` scalar shortcut excludes those sigils by
    /// construction), so a hash-heavy program paid it once per element access.
    /// Every branch below the direct env probe is a miss-path alias cascade
    /// building its own fresh name, so only that probe takes the symbol.
    pub(crate) fn get_env_with_main_alias_sym(&self, name: &str, sym: Symbol) -> Option<Value> {
        // `self` of an exported sub declared in a method body is the latest
        // activation's (mutsu#14870).
        if sym == crate::symbol::wk::self_()
            && let Some(v) = self.exported_sub_latest_self()
        {
            return Some(v);
        }
        // The fixed per-call names are the frame record's alone (ADR-14843).
        if sym == crate::symbol::wk::self_() {
            return self.frame_invocant();
        }
        if sym == crate::symbol::wk::class_decl() || sym == crate::symbol::wk::role_decl() {
            return self.frame_fixture_value(sym);
        }
        // A process-level dynamic written at run time (`$PROCESS::OUT = ...`,
        // possibly by another thread) lives only in the process stash, and a
        // read reaching the process binding must see it (ADR-11318). Asked
        // first: a dynamic is never a compunit lexical, but a mainline named
        // sub that mentions `$*OUT` can leave a stale copy in the unit-lexical
        // store below. One relaxed load when nothing was ever published.
        if let Some(v) = self.process_dynamic_read(name) {
            return Some(v);
        }
        // A file-scope lexical of the running routine's own compunit is NOT in
        // `env` — that key belongs to whatever scope loaded the module. This is
        // the by-name chokepoint every remaining reader goes through (a mutating
        // method's receiver, `@a.push`'s writeback, ...), so the redirect lives
        // here rather than in each of them. Yields the cell's current value: a
        // container's `Gc` is shared with the cell, so an in-place mutation of
        // what this returns is a mutation of the module's own container.
        // A worker thread reading an `@`/`%` lexical through a lexical sub's
        // alias cell (`sub outer { my @o; sub peek { @o.elems } ... }`) has to
        // see the cross-thread atomic lane first, exactly as a by-name read
        // does below: a closure running on the same worker pushes into the
        // lane, where the alias cell is not reachable from its frame, so the
        // cell alone read stale (#11238, Cro::WebSocket's message serializer).
        if self.io.is_thread_clone()
            && name.starts_with(['@', '%'])
            && self.lexsub_alias_slot(name).is_some()
            && let Some(v) = self.atomic_lane_value(name)
        {
            return Some(v);
        }
        // A qualified variable of a package not merged here is its own,
        // autovivified store, never the module's variable (#13942).
        if let Some(key) = self.unmerged_package_var_key(sym) {
            return Some(self.unmerged_package_var(key));
        }
        // A free variable an enclosing routine declares is that routine's
        // binding, which the running closure reaches through its capture in
        // `env`: the module stores asked before `env` below (the compunit's
        // file-scope `my`, an `our` mirror, a unit module's imported
        // file-scope name) are scopes outside that routine (#17466).
        let routine_scoped = self.running_code_routine_scoped(name, Some(sym));
        // The variable of a block in a package body, for the `our sub` of the
        // block and for the unit of an `EVAL` in it; the env may have the
        // body's.
        if let Some(code) = self.running_code()
            && let Some(own) = self.body_block_binding(code, sym)
        {
            return Some(own.into_deref());
        }
        if !routine_scoped && let Some(v) = self.unit_scope_lexical(name, Some(sym)) {
            return Some(v.into_deref());
        }
        // An `our @a` / `our %h` of the package the running routine belongs to
        // is likewise NOT reachable under its bare env key — the module's own
        // routines compile the bare name (the sub-body state-scope package
        // disables qualification), while the container itself lives under the
        // package-qualified mirror `@Pkg::a`. Prefer that mirror over the env
        // key, which belongs to whatever scope loaded the module. Checked
        // AFTER `unit_scope_lexical` so a compunit's file-scope `my` still
        // wins over a same-named package variable. See `vm_our_package_vars`.
        if !routine_scoped && let Some(v) = self.our_package_container_for(name, Some(sym)) {
            return Some(v);
        }
        // The scalar twin of the redirect above. A scalar has no shared `Gc`
        // node, so preferring the package mirror on a read is only half the
        // fix — see `our_package_scalar_for` and the matching write gate in the
        // `SetGlobal` arm. Same position in the order, and for the same
        // reason: a compunit's own file-scope `my` (checked first) still wins
        // over a same-named package variable.
        if !routine_scoped && let Some(v) = self.our_package_scalar_for(name, Some(sym)) {
            return Some(v);
        }
        // A unit module's imported file-scope names are lexical to the module,
        // not dynamically inherited from the scope that happened to load it.
        // The compiler emits a global read for such a name, so prefer the
        // module table here when the running routine carries the unit owner;
        // ordinary local lexicals use a local-slot opcode and are unaffected.
        if !routine_scoped
            && self.any_lexical_package_frame()
            && let Some(v) = self.module_imported_lexical(name)
        {
            return Some(v);
        }
        if !routine_scoped && let Some(v) = self.package_own_term(name) {
            return Some(v);
        }
        // Raku allows underscore variants of kebab-case identifiers
        // (e.g. $*EXECUTABLE_NAME is equivalent to $*EXECUTABLE-NAME).
        // Try the kebab-case equivalent first if the name contains underscores.
        // Only a dynamic name has such a variant: `$a_b` and `$a-b` are two
        // lexicals, and `$_` -- read by name in every statement-modifier
        // loop -- paid a `-` lookup per read (#17429).
        if name.contains('_')
            && name
                .trim_start_matches(['$', '@', '%', '&'])
                .starts_with('*')
        {
            let kebab = name.replace('_', "-");
            if let Some(val) = self.get_env_with_main_alias_inner(&kebab, Symbol::intern(&kebab)) {
                return Some(val);
            }
        }
        self.get_env_with_main_alias_inner(name, sym)
            // A method frame that wrote no env keys answers its fixed names
            // from its record (ADR-14633).
            .or_else(|| self.frame_fixture_value(sym))
            // Under `no strict` an undeclared name is the package variable,
            // which outlives the block whose write auto-declared it (#10622).
            .or_else(|| self.no_strict_package_var(name, sym))
            // An `our` variable of a file without a package, in a routine of
            // the file that a block imported (#25995).
            .or_else(|| Some(self.root_variable_out_of_sight(name, sym)?.1))
            // A module's top-level qualified `constant` is a package symbol,
            // never a frame-env entry (ADR-12529 phase 1). Miss path only: an
            // env binding of the same name shadows it.
            .or_else(|| {
                crate::qualified::is_qualified(sym)
                    .then(|| self.toplevel_package_symbol_sym(sym))
                    .flatten()
            })
    }

    /// The cross-thread atomic lane entry for an `@`/`%` name, unless this
    /// lineage re-declared the name (the lane then describes the shadowed
    /// outer binding) or no lane entry exists at all.
    // Cost: O(1) when no atomic lane was ever created; else one key build and
    // one shared-store probe.
    fn atomic_lane_value(&self, name: &str) -> Option<Value> {
        if !self.container_lane_applies(name)
            || !crate::runtime::shared_store::atomic_lane_entries_exist()
        {
            return None;
        }
        let is_hash = name.starts_with('%');
        let atomic_key = crate::runtime::shared_store::atomic_lane_key(name, is_hash);
        self.threads.get_shared_var(atomic_key.as_str())
    }

    fn get_env_with_main_alias_inner(&self, name: &str, sym: Symbol) -> Option<Value> {
        // Atomic array/hash CAS stores the authoritative copy under an internal
        // key. Always check it first so both thread-clone and non-clone reads
        // observe the latest CAS'd value. Without the hash arm, a thread's own
        // `%h{$k} = $v` (routed through `shared_hash_elem_set`) was invisible
        // to its own re-read: the base-key snapshot below is stale.
        //
        // Both preferences are skipped for a name this lineage RE-DECLARED: the
        // store is keyed by BARE NAME across the whole process, so its entries
        // under such a name describe the *shadowed* outer binding, and
        // preferring them makes a routine's (or a worker's) own `my @a` read as
        // the caller's.
        //
        // The probe is skipped entirely until some atomic array/hash lane entry
        // has actually been created (`atomic_lane_entries_exist`). A lane can
        // only be *read* after it has been *written*, and the write arms the
        // flag, so this changes nothing for concurrent programs — but it keeps
        // every `@`/`%` read in a program that never runs an atomic container op
        // from building a `format!` key and walking the store chain for an entry
        // that cannot exist. That probe was ~1 heap allocation + 1 chained hash
        // lookup on every array/hash variable read.
        let redeclared = !self.container_lane_applies(name);
        if redeclared || !crate::runtime::shared_store::atomic_lane_entries_exist() {
            // fall through to the env read below
        } else if name.starts_with('@') {
            let atomic_key = crate::runtime::shared_store::atomic_lane_key(name, false);
            if let Some(v) = self.threads.get_shared_var(atomic_key.as_str()) {
                return Some(v);
            }
        } else if name.starts_with('%') {
            let atomic_key = crate::runtime::shared_store::atomic_lane_key(name, true);
            if let Some(v) = self.threads.get_shared_var(atomic_key.as_str()) {
                return Some(v);
            }
        }
        // Thread-clone @/% lookups must prefer the shared copy. Child thread
        // env snapshots can lag behind sibling mutations even when Lock::Async
        // serializes the writes through shared_vars.
        if !redeclared
            && self.io.is_thread_clone()
            && (name.starts_with('@') || name.starts_with('%'))
            && let Some(v) = self.threads.get_shared_var(name)
        {
            return Some(v);
        }
        // Otherwise check local env first so that function parameters and
        // lexical variables take precedence over shared_vars. Without this,
        // recursive `start` blocks can read stale parameter values from
        // shared_vars instead of the locally-bound ones.
        if let Some(val) = self.env().get_sym(sym) {
            return Some(val.clone());
        }
        // $*DISTRO/$*PERL/$*RAKU/$*VM/$*KERNEL are not in env or the base
        // tier at all (todo/tickets/magic-vars-should-be-built-lazily.md
        // Slice 2) — materialize them here, right after the direct env miss
        // and before the alias-cascade checks below. It must sit HERE, not at
        // the bottom of this function: several of those checks (e.g.
        // `twigil_dynamic_alias`) `return` unconditionally the moment they
        // compute a candidate alias, even when that alias also misses, so a
        // tail check would never be reached for a name any of them touch.
        // None of them apply to these plain bareword keys anyway (no `::`
        // qualifier, no `@`/`%` sigil), so checking first changes nothing for
        // any other name and is cheap on the actual hot-hit path (only a
        // handful of `&str` comparisons, paid only after a real env miss).
        // `$*CU` is built with the routines the unit has imported so far, which
        // its lookups resolve to `Declaration::Import` (#15610).
        // `$*R`: the compile-time resolver, visible while a BEGIN / CHECK phaser
        // runs (rakudo binds it for the compile of the unit and it is undefined
        // at run time, which is what `unless $*W || $*R` gates on). A `sub
        // EXPORT` call binds its own (`bind_compile_time_resolver`).
        if matches!(name, "$*R" | "*R") && self.control.check_phaser_depth > 0 {
            return Some(crate::runtime::attach_target::compile_resolver_handle());
        }
        if matches!(name, "$*CU" | "*CU") {
            return self.compile_time_cu_value();
        }
        if let Some(v) = Self::lazy_magic_dynamic_var(name) {
            return Some(v);
        }
        // Anonymous scalar placeholders (from bare `$`) are invocation-local.
        if name.starts_with("__ANON_STATE#") {
            return None;
        }
        // Fall back to shared_vars for cross-thread visibility of variables
        // that were explicitly updated by other threads.
        if let Some(v) = self.threads.get_shared_var(name) {
            return Some(v);
        }
        if let Some(alias) = twigil_dynamic_alias(name) {
            return self
                .env()
                .get(&alias)
                .cloned()
                .or_else(|| self.global_package_dynamic_fallback(name));
        }
        if let Some(alias) = main_unqualified_name(name) {
            return self.env().get(&alias).cloned();
        }
        if let Some(qualified) = main_qualified_name(name, Some(sym)) {
            return self.env().get(qualified.as_str()).cloned();
        }
        // Strip GLOBAL::, OUR::, MY:: pseudo-package qualifiers to find
        // the variable under its bare name in the environment.
        if let Some(bare) = pseudo_package_unqualified_name(name) {
            // `$PROCESS::OUT` shares the env key `*OUT` with a `my $*OUT`, which
            // shadows only `$*OUT`: under such a declaration the process value
            // is the base-tier seed (nothing was published, or the stash read
            // above answered).
            if is_process_qualified(name)
                && let Some(seed) = self.process_seed_if_shadowed(&bare)
            {
                return Some(seed);
            }
            // `@OUR::a` is the package variable, which the bare env key no
            // longer is once a sub rebound the `our` alias (#17508).
            // A miss is final: the bare name is another package's variable.
            if let Some(val) = self.our_pseudo_var_read(name) {
                return (!val.is_nil()).then_some(val);
            }
            // `$GLOBAL::x` is no lexical `$x`, which the bare env key may hold.
            if name
                .trim_start_matches(['$', '@', '%'])
                .starts_with("GLOBAL::")
                && let Some(val) = self.get_our_var(&bare)
            {
                return Some(val);
            }
            if let Some(val) = self.env().get(&bare) {
                return Some(val.clone());
            }
            // `our @a = ...` / `our %h = ...` declared inside a NESTED block
            // publishes into the `our` store, but block exit deliberately drops
            // the bare env alias (`vm_misc_scope.rs`: an `our` declared only
            // inside a block keeps its lexical alias block-scoped). The SCALAR
            // read path already copes — `GetGlobal` calls `our_pseudo_var_read`,
            // which consults `our_vars` before env — but the `@`/`%` read
            // opcodes (`GetArrayVar`/`GetHashVar`) resolve only through here,
            // so `@OUR::a` read back an empty array while `$OUR::s` read back
            // its value. Consulting the `our` store here is purely additive:
            // every lookup that already succeeded through `env` above still
            // does, and a genuine miss still falls through to the sigil's
            // empty-container default.
            return self
                .our_pseudo_var_read(name)
                .filter(|v| !v.is_nil())
                .or_else(|| self.get_our_var(&bare));
        }
        // Placeholder block parameters are stored as "^name". Allow lexical
        // access by the de-careted name inside the same block. Gated on the
        // process-global latch: without a `^name` key anywhere, the `format!` +
        // interning probe can only miss.
        if crate::env::placeholder_var_possible() && !name.starts_with('^') {
            // Memoized per name symbol (see `placeholder_key_sym`): a program
            // that declares one placeholder parameter anywhere would otherwise
            // `format!` a fresh key on every variable read in the rest of it.
            let placeholder =
                crate::runtime::runtime_var_meta::placeholder_key_sym(Symbol::intern(name));
            if let Some(val) = self.env().get_sym(placeholder) {
                return Some(val.clone());
            }
            if let Some(val) = self.threads.get_shared_var(placeholder.as_str()) {
                return Some(val);
            }
        }
        // A dynamic variable nobody declared in the dynamic scope falls back to
        // the same-named `GLOBAL::` package variable (`%*X` reads `%GLOBAL::X`),
        // as rakudo's dynamic lookup ends at `GLOBAL`.
        self.global_package_dynamic_fallback(name)
    }

    /// Before a write to the dynamic variable `name`: when the `GLOBAL::`
    /// variable answers for it, let the frame hold that variable's container,
    /// which the write then goes through.
    // Cost: O(1) for a name the env holds, else O(|name|).
    pub(crate) fn bring_in_global_dynamic(&mut self, name: &str) {
        if self.env().contains_key(name) {
            return;
        }
        let Some(value) = self.global_package_dynamic_fallback(name) else {
            return;
        };
        let container = if name.starts_with(['@', '%']) || value.is_container_ref() {
            value
        } else {
            let cell = value.into_container_ref();
            let bare = name.trim_start_matches(['$', '*']);
            self.set_our_var(format!("GLOBAL::{bare}"), cell.clone());
            cell
        };
        self.env_mut().insert(name.to_string(), container);
    }

    // Cost: O(|name|) plus one env probe.
    pub(crate) fn global_package_dynamic_fallback(&self, name: &str) -> Option<Value> {
        let (sigil, rest) = match name.chars().next()? {
            c @ ('@' | '%') => (Some(c), &name[1..]),
            _ => (None, name),
        };
        let rest = rest.strip_prefix('*')?;
        if rest.is_empty() || crate::qualified::is_qualified_str(rest) {
            return None;
        }
        let key = match sigil {
            Some(c) => format!("{c}GLOBAL::{rest}"),
            None => format!("GLOBAL::{rest}"),
        };
        // The `our` store first: it is the variable's one home, and the env
        // copy of the frame that wrote it goes stale once a routine writes it
        // (#18835).
        self.get_our_var(&key)
            .or_else(|| self.env().get(&key).cloned())
            .or_else(|| self.our_pseudo_var_read(&key))
            // An `our @a` of the mainline is stored under its bare name.
            .or_else(|| self.get_our_var(&format!("{}{rest}", sigil?)))
            .filter(|v| !v.is_nil())
    }

    pub(crate) fn set_env_with_main_alias(&mut self, name: &str, value: Value) {
        self.set_env_with_main_alias_inner(name, None, value, false, false);
    }

    /// The env mirror of a store to a variable the running routine declares
    /// itself (a typed, `is default` or shaped `@`/`%`, ... that the general
    /// store takes): the routine's own binding, never the compunit's
    /// same-named file-scope variable (#19887). As
    /// [`Self::set_env_with_main_alias`] minus the unit-scope redirect.
    // Cost: as `set_env_with_main_alias`.
    pub(super) fn set_env_routine_own(&mut self, name: &str, value: Value) {
        self.set_env_routine_own_for(name, None, value);
    }

    /// [`Self::set_env_routine_own`] for a caller that may already hold the
    /// name's symbol.
    pub(super) fn set_env_routine_own_for(
        &mut self,
        name: &str,
        sym: Option<Symbol>,
        value: Value,
    ) {
        self.set_env_with_main_alias_inner(name, sym, value, false, true);
    }

    /// Like [`Self::set_env_with_main_alias`] but for a genuinely FRESH binding — an
    /// expression-position `my` declaration (`if (my $a = 0) {...}`) whose name
    /// happens to collide, by bare env key, with an outer captured lexical's
    /// shared `ContainerRef` cell (see `CompiledCode::expr_declared_syms`). Such
    /// a declaration must NOT write through that cell: it is not a write to the
    /// outer variable at all, just an unrelated new binding that shadows it by
    /// name for the rest of this expression. Skips only the write-through
    /// check that `set_env_with_main_alias_sym` performs first; every other
    /// alias-maintenance branch of that function is unreachable for a fresh
    /// declaration's plain lexical name, so sharing the general helper (guarded
    /// by `fresh_binding`) is simpler than duplicating them here.
    pub(super) fn set_env_with_main_alias_fresh_binding(&mut self, name: &str, value: Value) {
        self.set_env_with_main_alias_inner(name, None, value, true, false);
    }

    /// [`Self::set_env_with_main_alias_fresh_binding`] for a constant that the
    /// code of a pattern declares: neither the compunit's variable of the name
    /// nor a cell the scope around the match has is it.
    // Cost: as `set_env_with_main_alias`.
    pub(super) fn set_env_pattern_constant(&mut self, name: &str, value: Value) {
        self.set_env_with_main_alias_inner(name, None, value, true, true);
    }

    /// The by-name env write for a *plain lexical* (see
    /// [`CompiledCode::is_plain_local`]): everything
    /// [`Self::set_env_with_main_alias_sym`] does minus the alias maintenance, every
    /// branch of which is unreachable for such a name.
    ///
    /// The name has no sigil, so it cannot be a `Main::`/`GLOBAL::`/`OUR::`/`MY::`
    /// qualified or unqualified form (all of which need a `::` this name cannot
    /// contain), nor an `&infix:<...>` operator alias; it has no `*` twigil, so it
    /// has no `$*x`/`*x` dynamic-alias pair; and it is not a compiler-internal
    /// `__ANON_STATE#*`. What is left is the carrier log, the (latched)
    /// placeholder probe, and one Symbol-keyed insert -- which is what a
    /// `my $x = ...` in a hot loop should cost.
    pub(super) fn set_env_plain_lexical(&mut self, name: &str, sym: Option<Symbol>, value: Value) {
        if let Some(set) = self.coherence.carrier_writes.as_mut() {
            set.insert(name.to_string());
        }
        if crate::env::placeholder_var_possible() {
            // The `^name` key as a symbol: memoized per name symbol when the
            // caller has one (every compiled `SetLocal` does), so a program
            // that declares one placeholder parameter anywhere does not pay a
            // `format!` + intern on every local store in the rest of it.
            let placeholder_sym = match sym {
                Some(sym) => crate::runtime::runtime_var_meta::placeholder_key_sym(sym),
                None => Symbol::intern(&format!("^{name}")),
            };
            if self.env().contains_key_sym(placeholder_sym) {
                let placeholder: &str = placeholder_sym.as_str();
                loan_env!(self, set_shared_var(placeholder, value.clone()));
                self.env_mut().insert_sym(placeholder_sym, value);
                return;
            }
        }
        // No thread publishes this write: it is the one-Symbol env insert
        // `set_shared_var_sym` ends in, without its `value` clone and key probes.
        if let Some(sym) = sym
            && (!self.threads.shared_vars_active
                || crate::runtime::shared_store::is_user_lexical_key_with(name, Some(sym)))
        {
            crate::env::note_env_key(name);
            self.env_mut().insert_sym(sym, value);
            return;
        }
        loan_env!(self, set_shared_var_sym(name, sym, value));
    }

    /// Like `set_env_with_main_alias` but accepts a pre-interned Symbol
    /// to avoid Symbol::intern() overhead on hot paths.
    pub(super) fn set_env_with_main_alias_sym(
        &mut self,
        name: &str,
        name_sym: Option<Symbol>,
        value: Value,
    ) {
        self.set_env_with_main_alias_inner(name, name_sym, value, false, false);
    }

    /// Shared body of [`Self::set_env_with_main_alias`] / [`Self::set_env_with_main_alias_sym`]
    /// / [`Self::set_env_with_main_alias_fresh_binding`]. `fresh_binding` distinguishes
    /// a genuinely new declaration (which must NOT write through a same-named
    /// outer cell) from every other by-name write (which must).
    fn set_env_with_main_alias_inner(
        &mut self,
        name: &str,
        name_sym: Option<Symbol>,
        value: Value,
        fresh_binding: bool,
        routine_own: bool,
    ) {
        // The frame record owns `self`, `?CLASS` and `?ROLE`: a by-name store
        // of one reaches the record, never an env key (ADR-14843). A `self`
        // with no record to take it is a local of the running code.
        match name {
            "self" => {
                if let Some(slot) = self.frame_invocant_mut() {
                    *slot = value;
                }
                return;
            }
            "?CLASS" | "?ROLE" => return,
            _ => {}
        }
        // Every probe below is keyed by the name's symbol: intern it once here
        // rather than once per probe.
        let sym = name_sym.unwrap_or_else(|| Symbol::intern(name));
        let name_sym = Some(sym);
        // Write companion of the redirect in `get_env_with_main_alias`: the
        // compunit's own cell is this name's only home while one of its routines
        // is running, so the write must not land on the loading scope's env key.
        // `set_env_plain_lexical` deliberately does NOT redirect — a routine's own
        // plain `my` shadowing a compunit lexical is a distinct variable.
        // A routine's own variable is not the compunit's variable of that
        // name (#19887).
        if !routine_own && self.unit_scope_lexical_write(name, name_sym, &value) {
            return;
        }
        // Like the read path, a write to a package's declared `our` scalar
        // reaches its canonical cell before the caller's bare env binding.
        // A fresh declaration or incoming cell installs a binding instead.
        if !fresh_binding
            && !value.is_container_ref()
            && self.our_package_scalar_write_for(name, name_sym, &value)
        {
            return;
        }
        // Write companion of the unmerged-package redirect (#13942).
        if let Some(key) = self.unmerged_package_var_key(sym) {
            self.env_mut().insert_sym(key, value);
            return;
        }
        if let Some(key) = self.nested_package_var_key(sym) {
            self.set_env_with_main_alias_inner(
                key.as_str(),
                Some(key),
                value,
                fresh_binding,
                routine_own,
            );
            return;
        }
        // `$PROCESS::OUT` maps to the sigilless `*OUT`: a write to the process
        // stash, which every thread reads — including one already running
        // (ADR-11318, #11318). It is mirrored into this env below (the pseudo-
        // package branch) only when the binding here is the process one: a
        // `my $*OUT` in scope keeps its own value.
        if is_process_qualified(name)
            && let Some(key) = pseudo_package_unqualified_name(name)
            && !self.publish_process_dynamic(&key, value.clone())
        {
            return;
        }
        // Likewise a write to a dynamic whose binding is the process one (no
        // `my $*X` in scope) is published. A declaration (`fresh_binding`) is
        // a new lexical binding, never the process one.
        if !fresh_binding {
            self.publish_process_dynamic_write(name, &value);
        }
        // `$OUR::x = v` assigns the current package's `$x`, declared with `our`
        // or not (#24462): through the cell of a declared one, which its
        // lexical alias (and a sub that captured the alias) reads (#17508).
        if !fresh_binding
            && !value.is_container_ref()
            && let Some(key) = self.our_pseudo_var_key(name)
        {
            let stored = self.root_stash_scalar(&key).cloned();
            match stored
                .or_else(|| self.get_our_var(&key))
                .as_ref()
                .map(Value::view)
            {
                Some(ValueView::ContainerRef(cell)) => {
                    crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
                        &key, &cell, &value,
                    );
                }
                _ => self.set_our_var(key, value),
            }
            return;
        }
        // Write through an existing ContainerRef in env, mirroring the generic
        // check in the `SetGlobal` opcode handler (`vm_exec_dispatch.rs`) —
        // this helper is ALSO reached by non-opcode-dispatch writers (an
        // async/`await` continuation resuming a plain mainline reassignment
        // after a genuine I/O wait calls this directly, not through the
        // `SetGlobal` opcode), which would otherwise silently orphan an
        // existing cell instead of writing through it: replacing the env
        // entry with a plain value here leaves any OTHER reader still holding
        // the cell (e.g. ADR-0024's `unit_lexicals[MAINLINE_UNIT_KEY]`, whose
        // entry IS this same cell) permanently stale. Skipped for a value
        // that is itself a fresh `ContainerRef` bind target — a `:=` bind
        // replacing the whole binding must not be redirected into the OLD
        // cell's contents. Also skipped for a `fresh_binding`: an
        // expression-position `my` declaration is a new variable, not a write
        // to whatever cell an outer scope happens to have registered under
        // this bare name (see `set_env_with_main_alias_fresh_binding`). A
        // routine's own variable has its cell in the routine's frame, if it
        // has one: a cell below the frame is a caller's or the file's variable
        // of the name (#25896).
        if !fresh_binding
            && !matches!(value.view(), ValueView::ContainerRef(_))
            && let Some(cell_val) = if routine_own {
                self.env().get_sym_in_frame(sym)
            } else {
                self.env().get_for(name, name_sym)
            }
            .cloned()
            && let ValueView::ContainerRef(arc) = cell_val.view()
        {
            crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
                name, &arc, &value,
            );
            return;
        }
        // Slice B (docs/vm-single-store.md): while a carrier (EVAL / interpreter
        // fallback) is active, log every by-name env write so the carrier-return
        // writeback can reconcile exactly these names into the caller's slots
        // (replacing the blanket `env_dirty` pull). Logging a superset is safe —
        // the writeback filters by the caller's compiled-local slots.
        if let Some(set) = self.coherence.carrier_writes.as_mut() {
            set.insert(name.to_string());
        }
        if name.starts_with("__ANON_STATE#") {
            self.env_mut().insert(name.to_string(), value);
            return;
        }
        // A placeholder param (`$^a`) is bound under its careted name, so a write
        // to the de-careted lexical must land on it. Skipped outright unless some
        // `^name` key has ever been created (the common program), which otherwise
        // costs a `format!` + an interning env probe on every mirrored local store.
        if crate::env::placeholder_var_possible() && !name.starts_with('^') {
            let placeholder = crate::runtime::runtime_var_meta::placeholder_key_sym(sym);
            // `insert_sym` skips `env::note_env_key`, which is sound here (and
            // is what the `name_sym` branch above already does): the key is only
            // written after `contains_key_sym` found it, so its creator already
            // flipped `PLACEHOLDER_KEY_SEEN` — which this branch is gated on.
            if self.env().contains_key_sym(placeholder) {
                loan_env!(self, set_shared_var(placeholder.as_str(), value.clone()));
                self.env_mut().insert_sym(placeholder, value);
                return;
            }
        }
        loan_env!(self, set_shared_var_sym(name, name_sym, value.clone()));
        if let Some(alias) = twigil_dynamic_alias(name) {
            self.env_mut().insert(alias, value.clone());
        }
        if let Some(inner) = name
            .strip_prefix("&infix:<")
            .or_else(|| name.strip_prefix("&prefix:<"))
            .or_else(|| name.strip_prefix("&postfix:<"))
            && let Some(op_name) = inner.strip_suffix('>')
        {
            self.env_mut()
                .insert(format!("&{}", op_name), value.clone());
        }
        if let Some(alias) = main_unqualified_name(name) {
            self.env_mut().insert(alias, value);
            return;
        }
        if let Some(qualified) = main_qualified_name(name, name_sym)
            && self.env().contains_key_sym(qualified)
        {
            self.env_mut().insert(qualified.resolve(), value);
            return;
        }
        // Write through GLOBAL::, OUR::, MY:: pseudo-package qualifiers to the
        // bare variable name in the environment.
        if let Some(bare) = pseudo_package_unqualified_name(name) {
            // (`$PROCESS::X` was published to the process stash at the top
            // of this function; this is the env mirror.)
            if let Some(alias) = twigil_dynamic_alias(&bare) {
                self.env_mut().insert(alias, value.clone());
            }
            self.env_mut().insert(bare, value);
        } else if let Some(bare) = name.strip_prefix("GLOBAL::")
            && self.env().contains_key(bare)
        {
            self.env_mut().insert(bare.to_string(), value);
        }
    }

    /// A local value that is safe to overwrite from env during a carrier
    /// writeback: an immutable, cell-free scalar. A container (Array/Hash/...),
    /// an Instance, or a binding cell/ref may hold *live* `:=` cells whose
    /// authoritative state lives in the slot, not env — env may hold a
    /// COW-detached copy (autovivified during the carrier's reads). Overwriting
    /// such a slot from env destroys the live cell (regressed
    /// S03-binding/nested.t). Those names fall back to the `env_dirty` barrier
    /// pull, whose HashEntryRef skip + deferred timing handled them before. The
    /// common EVAL case (`$x = scalar`) is a plain scalar and stays precise.
    pub(crate) fn is_writeback_safe_scalar(v: &Value) -> bool {
        matches!(
            v.view(),
            ValueView::Int(_)
                | ValueView::BigInt(_)
                | ValueView::Num(_)
                | ValueView::Str(_)
                | ValueView::Bool(_)
                | ValueView::Rat(..)
                | ValueView::FatRat(..)
                | ValueView::BigRat(..)
                | ValueView::Complex(..)
                | ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::Package(_)
                | ValueView::Enum { .. }
                | ValueView::Version { .. }
                | ValueView::Uni(_)
                | ValueView::Nil
                | ValueView::Whatever
        )
    }

    /// Reconcile the *plain-scalar* names a carrier wrote into the current
    /// frame's slots (Slice B). Reads the current env value for each written
    /// scalar name that has a slot in `code.locals`, so the subsequent
    /// `env_dirty` barrier pull finds it already coherent (the reverse sync for
    /// carrier scalar writes becomes precise). A slot holding a
    /// container/instance/binding cell is left to the barrier pull — overwriting
    /// it from a possibly COW-detached env copy would clobber a live `:=` cell
    /// (regressed S03-binding/nested.t). `env_dirty` is still set by the carrier
    /// site as the safety net for those (and for implicit reconcile dependencies
    /// the carrier did not itself write, e.g. a prior `:=` bind); Slice F removes
    /// it once those are explicit. Mirrors `sync_locals_from_env`'s per-slot
    /// skips (HashEntryRef / `!attr`).
    /// Slice F write-through for a `~~` regex match: copy the env values the match
    /// produced — the match variable `$/`, numbered captures (`$0`/`$1`/…), and
    /// any embedded `{ }` / `:my` / `:let` block writes (`extra` = the
    /// `pending_local_updates` names) — straight into the caller's local slots, so
    /// the slots stay coherent without the reverse `sync_locals_from_env` pull.
    ///
    /// Unlike `writeback_carrier_writes` (conservative — never overwrites a
    /// container slot, to protect live `:=` cells), a match RESULT is a freshly
    /// produced value (Match / capture list) with no shared interior cell, so it
    /// is always safe to overwrite the slot — mirroring exactly what the reverse
    /// pull does (which copies unconditionally except for `HashEntryRef`/`!attr`).
    // Cost: O(m + e), m = match-variable slots of `code` (`$/`, `$0`, ...), e =
    // names in `extra` (one index probe each) -- both from the chunk's slot
    // index, so the frame's other locals are never visited.
    pub(crate) fn writeback_match_locals(
        &mut self,
        code: &CompiledCode,
        extra: &std::collections::HashSet<String>,
    ) {
        let mut slots: Vec<u32> = code.match_name_local_slots().to_vec();
        for name in extra {
            if let Some(sym) = crate::symbol::Symbol::lookup(name) {
                slots.extend_from_slice(code.local_slots_of(sym));
            }
        }
        for slot in slots {
            let i = slot as usize;
            if i >= self.locals.len() {
                continue;
            }
            let name = &code.locals[i];
            // Mirror the reverse pull's invariants: never clobber a live `:=`
            // binding cell or an attribute slot managed via GetLocal/SetLocal.
            if matches!(self.locals[i].view(), ValueView::HashEntryRef { .. })
                || name.starts_with('!')
            {
                continue;
            }
            if let Some(val) = self.env().get(name).cloned().or_else(|| {
                name.strip_prefix('$')
                    .or_else(|| name.strip_prefix('@'))
                    .or_else(|| name.strip_prefix('%'))
                    .or_else(|| name.strip_prefix('&'))
                    .and_then(|b| self.env().get(b).cloned())
            }) {
                self.locals[i] = val;
            }
        }
    }

    pub(super) fn writeback_carrier_writes(
        &mut self,
        code: &CompiledCode,
        written: &std::collections::HashSet<String>,
    ) -> bool {
        if written.is_empty() {
            return true;
        }
        // Tracks whether every written name with a caller slot was made coherent
        // here (so the caller can drop the blanket `env_dirty` net). A name left
        // to the barrier pull flips this to false.
        let mut fully = true;
        for (i, name) in code.locals.iter().enumerate() {
            if name.starts_with('!') {
                continue;
            }
            let bare = name
                .strip_prefix('$')
                .or_else(|| name.strip_prefix('@'))
                .or_else(|| name.strip_prefix('%'))
                .or_else(|| name.strip_prefix('&'));
            // Only reconcile slots the carrier actually wrote by name.
            if !written.contains(name) && !bare.is_some_and(|b| written.contains(b)) {
                continue;
            }
            let env_val = self
                .env()
                .get(name)
                .cloned()
                .or_else(|| bare.and_then(|b| self.env().get(b).cloned()));
            let Some(env_val) = env_val else {
                // The carrier logged the name but env no longer holds it (e.g. a
                // scoped key dropped on block exit). Nothing to reconcile.
                continue;
            };
            // The carrier rebound the variable (`eval_caller_rebind_cell`): the
            // slot takes the new binding, whatever it was bound to.
            if Self::binding_cell_of(&env_val).is_some() {
                self.locals[i] = env_val;
                continue;
            }
            // A plain scalar is safe to copy from env: it carries no live `:=`
            // cell, so overwriting the slot cannot clobber shared state. This is
            // the common EVAL case (`$x = scalar`).
            //
            // The eligibility is on the *new env value*, not the old slot value:
            // when the carrier reassigned the variable to a plain scalar (the env
            // now holds e.g. `Int(1)`), writing it through is safe regardless of
            // what the slot held before — there is no container COW-copy hazard in
            // a scalar value. This covers `my $a = []; EVAL q'$a = 1'` (slot held
            // an Array, env now holds a scalar), which the old "slot is a scalar"
            // test missed, leaving it to the blanket reconcile (a no-op under
            // double-OFF, so `$a` stayed the stale Array). The only excluded slots
            // are live `:=` binding cells (ContainerRef/HashEntryRef), where the
            // slot must keep routing through the bound cell.
            // So is the cell that code of the carrier made of a `&f` parameter.
            let new_is_scalar = Self::is_writeback_safe_scalar(&env_val)
                || (name.starts_with('&') && env_val.is_container_ref());
            let slot_is_bind_cell = matches!(
                self.locals[i].view(),
                ValueView::ContainerRef(_) | ValueView::HashEntryRef { .. }
            );
            // The carrier gave a `$` variable its container (`EVAL '$x = 6'`
            // hands on that of `$x`), which the slot is to share.
            let new_is_its_cell = bare.is_none()
                && env_val.is_container_ref()
                && crate::env::is_plain_user_lexical(name);
            if Self::is_writeback_safe_scalar(&self.locals[i])
                || ((new_is_scalar || new_is_its_cell) && !slot_is_bind_cell)
            {
                self.locals[i] = env_val;
                continue;
            }
            // A container/instance slot is NEVER overwritten from env: env may
            // hold a COW-detached copy whose write would destroy a live interior
            // `:=` cell (regressed S03-binding/nested.t). It is coherent already
            // iff env and the slot share the same Arc (an in-place mutation the
            // slot observes through the shared container). If they diverge (a
            // whole-container reassignment, or a detached copy), leave it to the
            // `env_dirty` barrier pull and signal "not fully reconciled".
            if !crate::vm::vm_method_dispatch::cheaply_unchanged(&self.locals[i], &env_val) {
                fully = false;
            }
        }
        fully
    }

    /// Whether local `i`, called `name`, holds `Nil` because its declaration has
    /// not run, or is over: the env has nothing of the name, or an array or a
    /// hash, which a `BEGIN` may have filled already.
    // Cost: O(1).
    fn slot_is_undeclared(&self, i: usize, name: &str) -> bool {
        self.locals[i].is_nil() && (name.starts_with(['@', '%']) || !self.env().contains_key(name))
    }

    /// Whether local `i`, called `name`, is the unit-level slot of a `BEGIN`'s
    /// value that the prologue stored by name only: the local still has what
    /// the declaration gave it, and the env has the value.
    // Cost: O(1); O(|name|) for such a slot.
    fn begin_value_slot_is_behind(&self, i: usize, name: &str) -> bool {
        crate::anon_names::is_begin_value_slot(name)
            && (self.locals[i].is_nil() || self.locals[i].is_package_value())
            && self.env().contains_key(name)
    }

    /// Unlike the two mirrors below, this one DOES keep publishing to the
    /// cross-thread store. It runs at frame teardown (`run_inner`), where the
    /// frame's own bindings — parameters included — are exactly what a worker
    /// spawned from this routine must see under their names: roast
    /// `S17-channel/stress.t`'s `sub bogosort_concurrent(@list)` reaches its
    /// `@list` from inside a `start` block through this lane, and without the
    /// publish it read the *previous* sub's same-named parameter instead.
    pub(super) fn sync_env_from_locals(&mut self, code: &CompiledCode) {
        for (i, name) in code.locals.iter().enumerate() {
            // §1.4 shadow slots: a name occupying several slots (an inner-block
            // shadow under MUTSU_SHADOW_SLOTS) cannot be broadcast — env holds
            // one value per name, and pushing an arbitrary (last-iterated)
            // same-named slot clobbers the live value with an uninitialized
            // sibling's. The per-write mirror (`flush_local_to_env`) keeps env
            // tracking the live slot instead. All-false with the gate off.
            if code.dup_named_locals.get(i).copied().unwrap_or(false)
                || crate::opcode::is_lex_free_slot(name)
            {
                continue;
            }
            if self.begin_value_slot_is_behind(i, name) {
                continue;
            }
            // The slot is a nested block's own variable. The enclosing one of
            // that name is the env entry, written by name.
            if code.hiding_block_slots.contains(&(i as u32))
                || code
                    .local_sym(i)
                    .is_some_and(|sym| code.forced_free_var_syms.contains(&sym))
            {
                continue;
            }
            // Do not CREATE an env entry from a Nil slot: a package block's own
            // lexical (`module M { our $plugin = ... }`) is deliberately dropped
            // from env at scope exit (`exec_package_scope_op`) and its local slot
            // restored to the pre-entry value (Nil). Broadcasting that Nil would
            // resurrect the dropped name as a stale env shadow that later wins
            // over the package-store fallbacks (a method of `M::R` reading
            // `$plugin` got Nil instead of `M`'s `our` value). Updating an
            // EXISTING entry with Nil stays allowed — only key creation is
            // suppressed.
            if self.slot_is_undeclared(i, name) {
                continue;
            }
            // While threads exist, an immutable scalar the slot still holds
            // exactly as `env` already has it was neither assigned nor bound by
            // this frame: it is the ambient copy the slot was seeded with at
            // entry. Mirroring it back would republish that copy under the bare
            // name and mark it dirty, so the next `await` of the thread that
            // owns the name pulled the store's older copy over its live binding
            // (a worker routine with a local `$i` pinned the caller's loop
            // variable to its value at the spawn).
            if self.threads.shared_vars_active
                && self.env().get(name).is_some_and(|current| {
                    crate::runtime::runtime_shared_vars::is_unchanged_scalar_write(
                        current,
                        &self.locals[i],
                    )
                })
            {
                continue;
            }
            // A variable this code declares itself is its own binding, never
            // the compunit's same-named file-scope variable: a `my class` body
            // run inside a routine (`my class A { my $y = 4 }`) must not store
            // its `$y` into the file-scope `$y` the routine reads (#22043), as
            // a routine's own declaration does not (#19887).
            if code.declares_slot(i) || self.binds_own_slot(code, i) {
                self.set_env_routine_own(name, self.locals[i].clone());
            } else {
                self.set_env_with_main_alias(name, self.locals[i].clone());
            }
        }
    }

    /// Like [`Self::sync_env_from_locals`], but suppresses the cross-thread
    /// `shared_vars` publish for a slot `code.needs_env_sync` marks as having
    /// no by-name reader (`compute_needs_env_sync`) — the env write itself
    /// stays unconditional (identical to `sync_env_from_locals`), because a
    /// gated env write reopens a separate hole: a slot-only name's own
    /// declaration-time env placeholder is never corrected once its ordinary
    /// per-store mirror is skipped, and this is the only remaining publish
    /// point that would otherwise refresh it (see the `start`-block spawn
    /// call sites below).
    ///
    /// Gating only the `shared_vars` half prevents a slot no code can reach
    /// by name — most commonly a variable whose real assignment has not run
    /// yet at the point a `start { ... }` block sitting earlier in the same
    /// call's argument list spawns (`my $p = f(start { ... }, start { ... })`)
    /// — from publishing its current (stale/placeholder) value into the
    /// cross-thread store, where it would sit dirty and later clobber the
    /// real value once any `await` pulls dirty keys back into env (see
    /// `sync_shared_vars_to_env`). A name that a nested closure genuinely
    /// needs by name (an ordinary free-var read, a container-mutate form, or
    /// an rw-arg-sink target such as `cas` — `needs_env_sync` covers all
    /// three) keeps publishing exactly as before.
    pub(super) fn sync_env_from_locals_needed(&mut self, code: &CompiledCode) {
        for (i, name) in code.locals.iter().enumerate() {
            if code.dup_named_locals.get(i).copied().unwrap_or(false)
                || crate::opcode::is_lex_free_slot(name)
            {
                continue;
            }
            if self.begin_value_slot_is_behind(i, name) {
                continue;
            }
            if self.slot_is_undeclared(i, name)
                || self.slot_of_closed_block(code, code.local_sym(i))
            {
                continue;
            }
            if !self.lexicals.dynamic_local_slot_is_live(code, i, name) {
                continue;
            }
            let publish = code.needs_env_sync.get(i).copied().unwrap_or(true);
            let saved_suppress = self.threads.suppress_shared_publish;
            self.threads.suppress_shared_publish = saved_suppress || !publish;
            // A variable of the routine's own is not the file's of that name
            // (see `sync_env_from_locals`): a `start` in `sub r(@n)` stored
            // the argument into the file's `@n` (#25896).
            if code.declares_slot(i) || self.binds_own_slot(code, i) {
                self.set_env_routine_own(name, self.locals[i].clone());
            } else {
                self.set_env_with_main_alias(name, self.locals[i].clone());
            }
            self.threads.suppress_shared_publish = saved_suppress;
        }
    }

    /// Publish the local slots named in `names` (env-key spellings: `x` for
    /// `$x`, `@a`, `&f`) into env for the regex engine's by-name readers (see
    /// `vm_smartmatch_sync`).
    // Cost: O(n), n = names (one slot-index probe each).
    pub(super) fn sync_regex_interpolation_env_for_names(
        &mut self,
        code: &CompiledCode,
        names: &[String],
        publish_set_slots: bool,
    ) {
        let saved_suppress = self.threads.suppress_shared_publish;
        self.threads.suppress_shared_publish = true;
        for name in names {
            let Some(sym) = crate::symbol::Symbol::lookup(name) else {
                continue;
            };
            for &slot in code.local_slots_of(sym) {
                self.sync_regex_interpolation_slot(code, slot as usize, publish_set_slots);
            }
        }
        self.threads.suppress_shared_publish = saved_suppress;
    }

    /// Publish local slot `i` into env for a by-name reader in the regex
    /// engine, unless it is match state or must not be broadcast by name.
    // Cost: O(1).
    fn sync_regex_interpolation_slot(
        &mut self,
        code: &CompiledCode,
        i: usize,
        publish_set_slots: bool,
    ) {
        let Some(name) = code.locals.get(i) else {
            return;
        };
        if i >= self.locals.len()
            || name == "_"
            || name == "/"
            || name == "!"
            || name == "\u{a2}"
            || name.chars().all(|ch| ch.is_ascii_digit())
        {
            return;
        }
        // A shadow-duplicated name cannot be broadcast by name — see
        // `sync_env_from_locals` above.
        if code.dup_named_locals.get(i).copied().unwrap_or(false) {
            return;
        }
        // Only sync locals that already exist in the env.  This prevents
        // compile-time-allocated but not-yet-declared locals (from later
        // block scopes) from being prematurely introduced into the env,
        // which would cause bare-word class name resolution to fail when
        // a later block declares `my $x` and the class is named `x`.
        // A slot that already holds a value is the exception for a regex WITH
        // ADVERBS (`publish_set_slots`): a slot-only lexical (`my $re = "met"`)
        // that `m:i/$re/` names has no `env` entry yet, and that pattern text is
        // resolved by name, so skipping it left the variable undeclared (`<!>`,
        // never matching) until some other match published it. Only a still-unset
        // slot (`Nil`) is a later scope's.
        if !self.env().contains_key(name) && !(publish_set_slots && !self.locals[i].is_nil()) {
            return;
        }
        // Never clobber a name that is currently bound as a readonly param
        // (a `for ... -> $x` / sub param). The compiler allocates one slot
        // per *name* across the whole unit, so a sibling scope's `my $x`
        // produces a `code.locals` entry that shares this name but whose
        // slot is an uninitialised stale value here. The live binding lives
        // in `env` (params are env-authoritative), so pushing the stale
        // slot would overwrite the param with Nil. Skip it.
        if self.lexicals.is_readonly(name) {
            return;
        }
        if !self.lexicals.dynamic_local_slot_is_live(code, i, name) {
            return;
        }
        self.set_env_with_main_alias(name, self.locals[i].clone());
    }

    /// Write-through mirror of a single local slot into the interpreter env.
    ///
    /// Replaces the lazy `ensure_env_synced` batch flush (Slice 6.2): instead of
    /// marking the slot dirty and flushing all dirty slots at the next barrier, a
    /// local write mirrors to env *immediately*, so a name-based reader
    /// (GetGlobal-family op, closure capture, interpreter bridge) always observes
    /// the current value with no stale window. Only mirrors slots that such a
    /// reader can actually name (`needs_env_sync`) and that the old flush would
    /// have mirrored (bare-name lexicals and params); a slot-only local (read via
    /// GetLocal, e.g. `fib`'s `$n`) never reaches env.
    #[inline]
    pub(super) fn flush_local_to_env(&mut self, code: &CompiledCode, idx: usize) {
        let Some(name) = code.locals.get(idx) else {
            return;
        };
        // Slot-only locals (no name-based reader) never need to reach env. A
        // dynamic (`my $*OUT`) always has one: `say` / `put` / `print` and every
        // callee read it by name, so an assignment after the declaration must
        // reach the env (and its `$*OUT` twin) too (#15647).
        if !code.needs_env_sync.get(idx).copied().unwrap_or(true) && !name.starts_with('*') {
            return;
        }
        let sym = code.locals_sym.get(idx).copied();
        // A plain lexical (the overwhelmingly common local: `my $x`, a scalar
        // param) has no aliases to maintain, so it takes the cheap writer. The
        // predicate is precomputed per slot; `is_plain_local` is a strict subset
        // of `is_bare_param_name`, so the remaining mirrored names (dynamic `*x`,
        // `__ANON*`) still take the full alias-maintaining path below.
        if code.is_plain_local(idx) {
            crate::vm::vm_stats::record_env_flush(1);
            self.set_env_plain_lexical(name, sym, self.locals[idx].clone());
            return;
        }
        // Skip topic (_), attributes (.x, !x), and package-qualified names to
        // avoid corrupting outer scope.
        if is_bare_param_name(name, sym.unwrap_or_else(|| Symbol::intern(name))) {
            crate::vm::vm_stats::record_env_flush(1);
            let value = self.locals[idx].clone();
            if code.hiding_block_slots.contains(&(idx as u32)) || self.binds_own_slot(code, idx) {
                // Never the variable of an enclosing scope that it hides.
                self.set_env_routine_own_for(name, sym, value);
            } else {
                self.set_env_with_main_alias_sym(name, sym, value);
            }
        }
    }

    /// Slice F (env<->locals coherence): drain the `is rw` / aliased-container
    /// parameter (and captured-outer-write) sources recorded by the call
    /// dispatch paths and write each caller variable's new `env` value straight
    /// through to its local slot in the caller's frame (`code`). This keeps the
    /// slot coherent at the call site. Invariant: never clobber a live
    /// `HashEntryRef` binding slot. Sources whose name is not a local of this
    /// frame are dropped here; cross-frame propagation up to an ancestor's slot
    /// is handled by the env_dirty-gated `reconcile_locals_from_env_at_site` that
    /// `drain_and_reconcile_after_cached_call` (and the slow call path) runs at
    /// each frame's call site.
    /// The `is_empty` guard is inlined and the body is not: this runs on the
    /// hottest call path, where the pending list is almost always empty, so an
    /// out-of-line call whose whole work is one `is_empty()` was pure call
    /// overhead (1.3% of `bench-fib`'s self time).
    #[inline]
    pub(crate) fn apply_pending_rw_writeback(&mut self, code: &CompiledCode) {
        if !self.coherence.pending_rw_writeback_sources.is_empty() {
            self.apply_pending_rw_writeback_slow(code);
        }
        // Runs unconditionally: the rw drain above may PUSH into the caller-var
        // list, but that list is also filled by `$CALLER::x = v` writers that
        // never touch `pending_rw_writeback_sources` at all.
        self.apply_pending_caller_var_writeback(code);
    }

    #[inline(never)]
    fn apply_pending_rw_writeback_slow(&mut self, code: &CompiledCode) {
        {
            let sources = std::mem::take(&mut self.coherence.pending_rw_writeback_sources);
            #[cfg(debug_assertions)]
            self.debug_assert_no_name_drain_in_slot_frame(&sources);
            // The sources this drain already wrote into one of THIS frame's
            // slots. The list can name a variable twice (a call's rw writeback
            // plus an alias-chain write of the same caller variable); the
            // second copy is the same write, and its baked slot was consumed by
            // the first, so it would otherwise read as "baked for another
            // frame" and park in the retain-on-miss list for the rest of the
            // frame, which also keeps every method-table site lane off.
            let mut applied: Vec<String> = Vec::new();
            for source in sources {
                if applied.contains(&source) {
                    continue;
                }
                // `self` is the implicit invocant binding of the current method
                // frame, never a caller lexical. A nested accessor/Proxy callback
                // may temporarily reuse that env key for its `$self` parameter;
                // treating the deferred name as a caller slot would copy the
                // callback argument back over the live invocant.
                if source == "self" {
                    continue;
                }
                // §1.4/§1.5: prefer the compiler-baked caller slot for this source
                // (folded in at arg-binding time) so the write lands on the LIVE
                // (inner shadow) slot, not the by-name `position` (outer) slot. Fall
                // back to the name search for sources with no baked slot (a
                // captured-outer free-var write, undefine env-identity, …).
                // Remove this source's baked slot only when the owning frame
                // consumes it. A blanket clear would wrongly drop an OUTER call's
                // still-pending slot when a NESTED call drains first (`f($a)` whose
                // body calls `g($b)` — g's drain must not lose f's `a` slot).
                let baked_raw = self
                    .coherence
                    .pending_rw_writeback_slots
                    .get(&source, self.call_frames.len())
                    .map(|(slot, owner_depth)| (slot as usize, owner_depth));
                // A baked slot index is only meaningful in the frame it was baked
                // in. When a NESTED call drains a source whose slot was baked for an
                // ANCESTOR frame (`f(@a, %h)` whose body calls `@a.map(...)` — the
                // `.map` mut-op drains f's still-pending `@a`/`%h` writeback), that
                // caller-frame index can collide with THIS frame's `locals` range
                // (`s < locals.len()`) yet name a *different* variable — writing the
                // wrong value into an unrelated slot (a Hash param clobbered by an
                // Array source). The owner depth and local name must both match;
                // otherwise retain the source for its owning frame's drain.
                let baked = baked_raw.filter(|&(s, owner_depth)| {
                    owner_depth == self.call_frames.len()
                        && s < self.locals.len()
                        && code.locals.get(s).is_some_and(|n| n == &source)
                });
                let slot = if let Some((slot, _)) = baked {
                    Some(slot)
                } else if baked_raw.is_some() {
                    // Baked for a different frame: retain for the owning frame.
                    None
                } else {
                    // No baked slot (a captured-outer free-var write, …): resolve
                    // the owning slot by name within this frame's code.
                    self.slot_of_written_name(code, &source)
                        .filter(|&slot| !self.slot_alone_holds_container(code, slot))
                };
                if let Some(slot) = slot {
                    if baked_raw.is_some() {
                        self.coherence
                            .pending_rw_writeback_slots
                            .remove(&source, self.call_frames.len());
                    }
                    // A caller's rw parameter may already be the shared cell
                    // captured by the callee. Replacing that slot with the
                    // environment's value would detach it from the source
                    // variable before the caller's next write. Captured outer
                    // lexicals also queue writeback, but have no baked rw slot
                    // and must still refresh their caller's local.
                    let shared_rw_cell = baked_raw.is_some()
                        && matches!(self.locals[slot].view(), ValueView::ContainerRef(_));
                    // A variable `:=`-bound to a missing element holds the
                    // deferred entry token: the callee's write is a write
                    // through the variable, which creates the element and
                    // installs its cell, as `$c = 5` would (#18186).
                    if matches!(self.locals[slot].view(), ValueView::HashEntryRef { .. }) {
                        if let Some(val) = self.env().get(&source).cloned()
                            && !matches!(val.view(), ValueView::HashEntryRef { .. })
                            && val != self.locals[slot].hash_entry_read()
                        {
                            // TODO: a failed store (a constrained element)
                            // cannot surface from this drain; it keeps the
                            // token as before.
                            let _ = self.materialize_bound_slot_to_cell(code, slot, val);
                        }
                    } else if !shared_rw_cell && let Some(val) = self.env().get(&source).cloned() {
                        // The value of a variable that a closure binds goes to
                        // the container it is bound to.
                        if !val.is_container_ref()
                            && let Some(binding) = Self::binding_cell_of(&self.locals[slot])
                        {
                            Self::value_cell_of(&binding).store(val);
                        } else {
                            self.locals[slot] = val;
                        }
                    }
                    applied.push(source);
                } else {
                    // The owning slot is not in THIS frame. Don't drop the source:
                    // it belongs to a frame further up the stack (e.g. a sibling
                    // `submethod BUILD`'s `$counter++` queued for the outer `.new`
                    // site, consumed here by a *nested* call inside another BUILD —
                    // S12-construction/BUILD.t). Move it to the retain-on-miss
                    // caller-var list so the owning frame's drain refreshes its slot
                    // instead of leaving it stale.
                    //
                    // Except a compiler bind temp (`__mutsu_bind_index_ref_N`, the
                    // per-site wrapper around a subscript's element reference): it
                    // is an env name of the frame that made it, never a local of any
                    // frame, so no drain up the stack can claim it, and a same-named
                    // temp of another chunk (`N` is per chunk) is a different
                    // binding. Retained, it stayed in the list for the life of the
                    // frame chain and every later call drained it again (#17331).
                    if !source.starts_with("__mutsu_bind_index_ref_") {
                        self.coherence
                            .pending_caller_var_writeback
                            .insert(Symbol::intern(&source));
                    }
                }
            }
        }
    }

    /// Carry a still-unclaimed RUNTIME-NAME write ACROSS a frame boundary.
    ///
    /// `pending_runtime_name_writes` names a lexical that some nested frame wrote
    /// through a name resolved at RUN time — `$::($n) = v`, `::('$x') = v`, an
    /// assignment inside an `EVAL`'d snippet — and whose owning local slot has not
    /// been found yet (retain-on-miss, see `apply_pending_caller_var_writeback`).
    /// The slot drain reads the value out of `env`, so the value has to survive the
    /// frame exit that is about to replace `self.env` with the caller's saved env.
    ///
    /// The frame-exit writebacks in `call_compiled_closure_with_topic` /
    /// `call_compiled_function_named_inner` cannot do that on their own: every one
    /// of their filters is keyed on compile-time knowledge (`free_var_syms`,
    /// `free_var_writes`, `captured_names`, "the caller env already has the key"),
    /// and a runtime-resolved target satisfies none of them. Such a write was
    /// therefore dropped at the frame boundary and silently lost
    /// (`my $z = 1; my $c = { $::('z') = 33 }; $c()` left `$z` at 1).
    ///
    /// So: copy those names' live values into the caller's env as the frame dies.
    /// `callee_private` excludes names the callee declared itself (they are not the
    /// caller's lexical, whatever they are named). No-op — and no cost — for any
    /// program that never made a runtime-name write.
    pub(super) fn propagate_pending_caller_writes(
        &self,
        restored_env: &mut crate::env::Env,
        callee_private: &dyn Fn(&str) -> bool,
    ) {
        if self.coherence.pending_runtime_name_writes.is_empty() {
            return;
        }
        for name in &self.coherence.pending_runtime_name_writes {
            if callee_private(name) {
                continue;
            }
            if let Some(v) = self.env().get_through_callers(name).cloned() {
                restored_env.insert(name.clone(), v);
            }
        }
    }

    /// Drain caller-frame-targeted writes (`$CALLER::x = v` / `callframe(d).my.<$x>
    /// = v`). Unlike `pending_rw_writeback_sources`, a source whose slot is NOT in
    /// this frame's `code` is RETAINED rather than dropped, because the target slot
    /// lives an unknown number of frames up: the writer may make an intervening
    /// *deeper* call (whose code lacks the slot) before returning to the frame that
    /// owns it, and that deeper call's drain must not consume the pending write.
    /// Each matched source is removed so it is applied exactly once.
    /// Guard inlined, body out of line -- see
    /// [`Self::apply_pending_rw_writeback`] for why.
    #[inline]
    pub(super) fn apply_pending_caller_var_writeback(&mut self, code: &CompiledCode) {
        if self.coherence.pending_caller_var_writeback.is_empty() {
            return;
        }
        self.apply_pending_caller_var_writeback_slow(code);
    }

    /// When the pending set is at least as large as the frame, the search runs
    /// **frame-locals outwards**, not pending-sources inwards:
    /// walk this frame's `code.locals` once and ask the pending set about each,
    /// rather than asking `find_local_slot` — a linear `code.locals` scan — about
    /// each pending source. Same answer (a source names one variable, so no two
    /// can want the same slot, and taking slots in index order still resolves a
    /// duplicated name to its first slot exactly as `find_local_slot` did), at
    /// O(locals) hash lookups instead of O(pending * locals) string comparisons.
    ///
    /// That matters because the pending set is long-lived and large. Retain-on-miss
    /// never removes a name no frame will ever own, and `merge_method_env` feeds it
    /// every caller-visible env key a method changed — which, while a module loads,
    /// means its enum values, constants and exported symbols. Running
    /// `Cro::HTTP2::RequestParser`'s HTTP/2 header path left 313 such permanently
    /// unclaimable names (`PROTOCOL_ERROR`, `State::header-c`,
    /// `CBOR::Simple::CBORMajorType::CBOR_Array`, …), and rescanning all of them on
    /// every call return made this function 8.0% of all instructions executed in a
    /// local `callgrind` run — second only to `malloc`. See
    /// [#7667](https://github.com/tokuhirom/mutsu/issues/7667).
    ///
    /// The names themselves still accumulate; what stops costing is looking at
    /// them. Dropping an unclaimed source instead is NOT sound: a proxy-bound
    /// writeback (`my $r := substr-rw($s, 0, 5); $r = "..."`) is recorded while a
    /// `code` without the slot is current and is claimed by a later drain in the
    /// very same frame (`t/substr-rw-lvalue-writeback-coherence.t`).
    ///
    /// Whichever side is smaller drives the search. The pending set is usually
    /// a handful of names while a frame can have dozens of locals, and this
    /// runs on every call return while the set is non-empty: asking the set
    /// about every local of a Text::CSV `parse` frame (two hash probes per
    /// local, per method call it makes) was ~3% of parsing a CSV file (#9494).
    /// Looking the few pending names up in the chunk's name index
    /// ([`CompiledCode::local_slots_named`]) instead reaches the same
    /// first-slot-per-name matches, applied in the same slot order.
    ///
    /// That lookup must be the index, not a `code.locals` scan: the pending
    /// side is taken whenever `p < l`, and a frame with many locals meets a
    /// large pending set exactly when a module exported many symbols -- the
    /// mainline holds every imported name as a local, and the module's load
    /// left those same names pending. `use Math::Sequences::Integer` (~300
    /// exports) made every call return in the mainline compare ~300 pending
    /// names against ~300 locals, a closure call ~100x slower than without the
    /// `use`, and pushed the distribution's `t/OEIS.rakutest` past its own
    /// per-sequence timeout (#19324).
    // Cost: O(min(p, l)) hash probes, p = pending names, l = the frame's live
    // locals (the locals side probes the pending set once per local; the
    // pending side probes the chunk's name index once per pending name, taken
    // only when p < l).
    #[inline(never)]
    fn apply_pending_caller_var_writeback_slow(&mut self, code: &CompiledCode) {
        // `code.locals` can in principle outrun the frame's live slot region; only
        // slots that exist are writable, and a name past the end stays pending.
        let live = self.locals.len().min(code.locals.len());
        if self.coherence.pending_caller_var_writeback.len() < live {
            // The first slot bearing the name, if it is live: the same slot a
            // scan of `code.locals[..live]` finds first.
            let mut slots: Vec<usize> = self
                .coherence
                .pending_caller_var_writeback
                .iter()
                .filter_map(|&pending| {
                    code.local_slots_of(pending)
                        .first()
                        .map(|&slot| slot as usize)
                        .filter(|&slot| slot < live)
                })
                .collect();
            slots.sort_unstable();
            for slot in slots {
                self.claim_pending_caller_var_writeback(code, slot);
            }
        } else {
            for slot in 0..live {
                self.claim_pending_caller_var_writeback(code, slot);
            }
        }
    }

    /// Whether `slot` holds the container a `:=` declaration seated there and
    /// is the variable's only home: no closure, named sub or reflective lookup
    /// reaches the name. A pending write of that name is then one to another
    /// variable, the callee's own of the same name, and the env entry it left
    /// is not this variable's.
    // Cost: O(1) expected (hash-set probes).
    fn slot_alone_holds_container(&self, code: &CompiledCode, slot: usize) -> bool {
        self.locals.get(slot).is_some_and(Value::is_container_ref)
            && self.env_free_scalar_bind_static(code, slot).is_some()
    }

    /// Apply the pending caller-var writeback for `code.locals[slot]`, if its
    /// name is pending and this frame owns it (see
    /// [`Self::apply_pending_caller_var_writeback`]).
    // Cost: O(1) expected, plus O(r) when r runtime-name writes are pending.
    fn claim_pending_caller_var_writeback(&mut self, code: &CompiledCode, slot: usize) {
        let name = &code.locals[slot];
        // `remove` is the membership test and the "matched -> do not retain"
        // step in one: a source is applied at most once, at the first slot
        // bearing its name.
        let baked_owner = self
            .coherence
            .pending_rw_writeback_slots
            .get(name.as_str(), self.call_frames.len())
            .map(|(slot, owner_depth)| (slot as usize, owner_depth));
        if baked_owner.is_some_and(|(slot, owner_depth)| {
            owner_depth != self.call_frames.len()
                || code.locals.get(slot).is_none_or(|local| local != name)
        }) {
            return;
        }
        let Some(sym) = code.local_sym(slot) else {
            return;
        };
        // This frame's env never had the variable's value, so no write by name
        // reached it: the write is one to a variable of an outer frame.
        if self.coherence.pending_caller_var_writeback.contains(&sym)
            && !self.locals[slot].is_nil()
            && self.env().overlay_get_sym(sym).is_some_and(Value::is_nil)
        {
            return;
        }
        if !self.coherence.pending_caller_var_writeback.remove(&sym) {
            return;
        }
        if baked_owner.is_some() {
            self.coherence
                .pending_rw_writeback_slots
                .remove(name.as_str(), self.call_frames.len());
        }
        // A write that is not this variable's is dropped rather than left for
        // an outer frame: a variable out there that the callee does reach is
        // captured, and so shared by its cell.
        if !matches!(self.locals[slot].view(), ValueView::HashEntryRef { .. })
            && !self.slot_alone_holds_container(code, slot)
            && let Some(val) = self.env().get(name).cloned()
        {
            self.locals[slot] = val;
        }
        // Keep the runtime-name list in step: once the frame that owns the
        // slot has absorbed the value there is nothing left to carry across
        // further frame exits, and leaving the entry behind would keep
        // replaying a stale value upward.
        if !self.coherence.pending_runtime_name_writes.is_empty() {
            self.coherence
                .pending_runtime_name_writes
                .retain(|n| n != name);
        }
    }

    /// Drain `pending_local_updates` logged by an embedded regex `{ ... }` block
    /// (via `execute_regex_code_blocks`) into the caller's local slots after a
    /// method call. A `Grammar.parse` runs its rule's embedded code blocks inside
    /// this same interpreter, writing caller lexicals straight into `env` (e.g.
    /// `regex TOP { x { $x = 42 } }` mutating an outer `$x`); like the smartmatch
    /// path (`vm_smartmatch_ops`), write those through to the caller's local slots
    /// so the slot stays coherent, and record the miss for a caller-var writeback
    /// when the owning slot lives further up the stack. No-op unless a block wrote.
    pub(super) fn drain_pending_local_updates_after_call(&mut self, code: &CompiledCode) {
        if self.coherence.pending_local_updates.is_empty() {
            return;
        }
        // Only reconcile plain user variable names; internal/magic keys the block
        // touches (`?LINE`, `__mutsu_*`, `$/`-derived, …) are not caller lexicals.
        let is_user_var = |n: &str| -> bool {
            let n = n.strip_prefix(['@', '%', '&']).unwrap_or(n);
            !n.is_empty()
                && !n.starts_with('?')
                && !n.starts_with("__")
                && n.chars()
                    .all(|c| c.is_alphanumeric() || matches!(c, '_' | ':' | '-' | '\''))
        };
        let written: std::collections::HashSet<String> = self
            .coherence
            .pending_local_updates
            .iter()
            .map(|(n, _)| n.clone())
            .filter(|n| is_user_var(n))
            .collect();
        self.writeback_match_locals(code, &written);
        for name in &written {
            let is_match_name =
                name == "/" || (!name.is_empty() && name.bytes().all(|b| b.is_ascii_digit()));
            if is_match_name || self.find_local_slot(code, name).is_some() {
                continue;
            }
            self.record_caller_var_writeback(name);
        }
        self.coherence.pending_local_updates.clear();
    }

    /// Slice F (multi-frame coherence): drain after a *cached fast-call* dispatch
    /// (positional-light / light / 0-arg fast / OTF), mirroring the slow path's
    /// post-`dispatch_func_call_inner` reconcile.
    ///
    /// `apply_pending_rw_writeback` is precise but single-frame: it writes only
    /// the sources THIS caller frame recorded. A captured-outer write performed by
    /// a *nested* callee (`via()` -> `bump-outer()` -> `$acc = $acc + 10`) is
    /// recorded against the intermediate `via` frame, whose code has no `$acc`
    /// slot, so the drain there discards it (`mem::take`) one frame too deep. The
    /// write still lands in the shared env and propagates up, but the top-level
    /// `$acc` slot stays stale across calls — so `via(); via()` fails to accumulate
    /// (10, not 20) once the reverse `sync_locals_from_env` pull is gone.
    ///
    /// The slow `exec_call_func_op` path already handles this with an env_dirty-
    /// gated `reconcile_locals_from_env_at_site`; the cached fast paths returned
    /// early without it. Add the same gated reconcile here. It is gated on
    /// `env_dirty` exactly like the slow path: the light merges set `env_dirty`
    /// only when the callee wrote a captured-outer (non-local) name, so a pure
    /// call (e.g. `fib`) never trips it and pays nothing.
    pub(super) fn drain_and_reconcile_after_cached_call(&mut self, code: &CompiledCode) {
        self.apply_pending_rw_writeback(code);
    }

    /// Whether the scalar `name` means a variable of a package body or a
    /// package variable in the running code, and neither one of the running
    /// frame nor of a routine around it.
    // Cost: O(1) while no package has one of the name; else as
    // `package_scope_lexical_in` and `our_package_scalar_cell`.
    pub(crate) fn means_package_variable(&self, name: &str) -> bool {
        !self.running_frame_declares(Symbol::intern(name))
            && self.running_code().is_some_and(|code| {
                self.package_scope_lexical_in(code, name).is_some()
                    || (!code.is_routine_scoped_free(Symbol::intern(name))
                        && self.our_package_scalar_cell(name).is_some())
            })
    }

    /// Whether the running sub holds the variable `name` of a scope around it
    /// in a cell: a write reaches the variable there, and what the callers
    /// have under the name is another one.
    // Cost: as `unit_lexical_slot`.
    pub(crate) fn sub_holds_cell(&self, name: Symbol) -> bool {
        // The capture of the code object that the sub was called through.
        if self
            .env()
            .frame_capture_holds_name(name.as_str(), Some(name))
        {
            return true;
        }
        self.unit_lexical_slot(name.as_str(), Some(name))
            .is_some_and(|held| held.is_container_ref() || name.as_str().starts_with(['@', '%']))
    }

    /// Box each captured-outer scalar that a carrier body (`EVAL`, an embedded
    /// regex `{...}` block) WRITES into a `ContainerRef` cell shared across the
    /// live `env` and every saved call frame's `saved_env`, so the carrier's
    /// by-name write reaches the owner frame even after the owner's env is
    /// restored on return (the multi-frame accumulation wall — a captured-outer
    /// write hidden inside an `EVAL` string is invisible to the static
    /// `free_var_writes` analysis at the owner's decl site, so it cannot be boxed
    /// there; box it here at carrier-run time instead).
    ///
    /// Cell boxing is the permanent coherence mechanism (the env→locals reconcile
    /// is retired), so this always boxes when there are free-var writes.
    pub(crate) fn box_carrier_free_var_writes(&mut self, code: &CompiledCode) {
        if code.free_var_writes.is_empty() {
            return;
        }
        // Restrict to the EVAL carrier (`__mutsu_in_eval`). The other
        // eval_block_value users — supply/whenever/gather bodies — have their own
        // concurrent-cell coherence (Track C, the hardest/last cluster); boxing
        // their captured vars here conflicts with that machinery, so leave them be.
        if self.env().get("__mutsu_in_eval").is_none() {
            return;
        }
        let names: Vec<String> = code.free_var_writes.iter().map(|s| s.resolve()).collect();
        for name in names {
            if name == "_" || name == "$_" || name == "@_" || name == "%_" {
                continue;
            }
            // Scalars only (containers share via Arc already); never hide a
            // type object / sub / instance behind a cell.
            if name.starts_with('@') || name.starts_with('%') || name.starts_with('&') {
                continue;
            }
            // A sigilless alias (`sub swap(\x,\y){ y=x }`) is NOT a captured-outer
            // lexical: `x` resolves through `__mutsu_sigilless_alias::x` to the
            // caller's `$a`, and writes propagate via that chain (#3318). Boxing
            // `x` into a cell detaches it from `$a` — skip it.
            if self
                .env()
                .get_sym(MetaNs::SigillessAlias.key_for_str(&name))
                .is_some()
            {
                continue;
            }
            // The variable of a package body, or an `our`, is written through
            // its own store: what the env has under the name is another one.
            if self.means_package_variable(&name) {
                continue;
            }
            // So is one the sub around the `EVAL` holds: the env has that of a
            // block which called the sub.
            if !self.regex_state.in_regex_code_block && self.sub_holds_cell(Symbol::intern(&name)) {
                continue;
            }
            let cur = match self.env().get(&name) {
                Some(v) => v.clone(),
                None => continue,
            };
            if cur.is_container_ref() {
                // Code of a stored regex finds the container of its own
                // scope's variable here. Its owner has it already, and the
                // frame that runs the match can have another variable of the
                // name (#26162).
                if !self.regex_state.in_regex_code_block {
                    self.seat_cell_in_owner(Symbol::intern(&name), &cur);
                }
                continue;
            }
            if matches!(
                cur.view(),
                ValueView::Package(_)
                    | ValueView::Array(..)
                    | ValueView::Hash(..)
                    | ValueView::Sub(..)
                    | ValueView::Instance { .. }
                    | ValueView::Proxy { .. }
            ) {
                continue;
            }
            // A genuine type/`where` constraint must keep flowing through the
            // assignment chokepoint (write-through bypasses the re-check); `Mu`
            // is universal so it is safe to box (mirrors slice 1.5).
            let mut tc = loan_env!(self, var_type_constraint(&name));
            if tc.is_none() {
                tc = loan_env!(self, var_type_constraint(name.trim_start_matches('$')));
            }
            if matches!(tc.as_deref(), Some(t) if t != "Mu") {
                continue;
            }
            let before = cur.clone();
            let container = cur.into_container_ref();
            self.mark_boxed_env_term(Symbol::intern(&name), &container);
            self.set_env_with_main_alias(&name, container.clone());
            // The locals are the caller's here, not those of `code`.
            //
            // A variable of the running frame itself is in no other frame: what
            // they hold under this name is another variable (#24533).
            let name_sym = Symbol::intern(&name);
            let mut spliced = false;
            let owner = if self.running_frame_declares(name_sym) {
                Some(self.call_frames.len())
            } else {
                let (holding, owner) = self.frames_holding_variable(name_sym, &before);
                for index in holding {
                    self.call_frames[index]
                        .saved_env
                        .insert(name.clone(), container.clone());
                    spliced = true;
                }
                owner
            };
            // The owner's slot takes the cell now. When the owner is not known,
            // its call site drains the cell into it by name (ADR-0097 §15
            // env/slot invariant).
            let settled = owner
                .and_then(|depth| self.slot_of_frame(depth, name_sym))
                .is_some_and(|slot| self.seat_cell_in_slot(slot, &container));
            if !settled && (spliced || owner.is_some()) {
                self.record_caller_var_writeback(&name);
            }
            if self.threads.shared_vars_active {
                loan_env!(self, set_shared_var(&name, container.clone()));
            }
        }
    }

    /// The call frames whose saved env holds the variable the running code
    /// knows as `name`, which has the value `value`: up to the frame of the
    /// routine that declares it, without a routine in between that merely has
    /// a variable of the same name. With it, that last frame if it is known.
    // Cost: O(f * n), f = live call frames, n = chunks nested in their code.
    fn frames_holding_variable(&self, name: Symbol, value: &Value) -> (Vec<usize>, Option<usize>) {
        let mut holding = Vec::new();
        // The code whose lexical parent the walk looks for.
        let mut inner = self.current_code;
        for (index, frame) in self.call_frames.iter().enumerate().rev() {
            let in_frame = frame.saved_env.overlay_get_sym(name).is_some();
            if frame.caller_code == 0 {
                holding.extend(in_frame.then_some(index));
                continue;
            }
            // SAFETY: `caller_code` is the address of the calling frame's
            // `CompiledCode`, which waits for the call this frame records.
            let caller = unsafe { &*(frame.caller_code as *const CompiledCode) };
            let encloses = frame.caller_code == inner || caller.encloses_chunk(inner);
            if caller.local_slots_of(name).is_empty() {
                if encloses {
                    inner = frame.caller_code;
                }
                // The env of a routine called from here may still show the
                // value of an outer tier it was made over.
                let sees = |env: &crate::env::Env| {
                    env.get_sym(name)
                        .is_some_and(|seen| seen.same_binding(value))
                };
                if in_frame || sees(&frame.saved_env) {
                    holding.push(index);
                }
                continue;
            }
            // A variable of `caller` itself. Unless the running code is known
            // to be written inside `caller`, the value has to agree. The slot
            // has it: the env may lack a value no by-name reader needs.
            let agrees = || {
                self.slot_of_frame(index, name)
                    .and_then(|slot| self.locals.absolute_slot(slot))
                    .or_else(|| frame.saved_env.overlay_get_sym(name))
                    .is_some_and(|entry| entry.same_binding(value))
            };
            if encloses || (agrees() && !self.is_written_outside(inner, caller, index)) {
                holding.push(index);
                return (holding, Some(index));
            }
        }
        (holding, None)
    }

    /// The one slot, from the start of the slot stack, that the code at
    /// `depth` keeps `name` in: the caller of the frame at `call_frames[depth]`,
    /// or the running code when `depth` is the number of frames.
    // Cost: O(1).
    fn slot_of_frame(&self, depth: usize, name: Symbol) -> Option<usize> {
        let (code, base) = match self.call_frames.get(depth) {
            Some(frame) => (frame.caller_code, frame.saved_locals_base.as_ref()?.base()),
            None => (self.current_code, self.locals.base()),
        };
        if code == 0 {
            return None;
        }
        // SAFETY: the running code, or the code of a frame that waits for a
        // call: alive either way.
        let code = unsafe { &*(code as *const CompiledCode) };
        let &[slot] = code.local_slots_of(name) else {
            return None;
        };
        let slot = base + slot as usize;
        self.locals.absolute_slot(slot).is_some().then_some(slot)
    }

    /// Make the slot at `slot` hold `cell`, if it holds a plain value or that
    /// cell already. `false` when it holds another container.
    // Cost: O(1).
    fn seat_cell_in_slot(&mut self, slot: usize, cell: &Value) -> bool {
        let Some(current) = self.locals.absolute_slot(slot) else {
            return false;
        };
        match current.view() {
            ValueView::ContainerRef(_) => current.same_binding(cell),
            ValueView::HashEntryRef { .. } | ValueView::Proxy { .. } => false,
            _ => {
                *self.locals.absolute_slot_mut(slot) = cell.clone();
                true
            }
        }
    }

    /// Make the slot of the frame that declares `name` hold `cell`, which that
    /// frame's env has for it already.
    // Cost: O(f); O(f * n) when no env has the cell, as in
    // `frames_holding_variable`.
    fn seat_cell_in_owner(&mut self, name: Symbol, cell: &Value) {
        let has_cell = |env: &crate::env::Env| {
            env.overlay_get_sym(name)
                .is_some_and(|entry| entry.same_binding(cell))
        };
        let slot = (0..=self.call_frames.len()).rev().find_map(|depth| {
            let env = match self.call_frames.get(depth) {
                Some(frame) => &frame.saved_env,
                None => self.env(),
            };
            self.slot_of_frame(depth, name).filter(|_| has_cell(env))
        });
        if let Some(slot) = slot {
            self.seat_cell_in_slot(slot, cell);
            return;
        }
        // A closure captured the variable in a cell its routine's frame has
        // not taken over yet.
        let value = cell.deref_container();
        if let (_, Some(owner)) = self.frames_holding_variable(name, &value)
            && let Some(slot) = self.slot_of_frame(owner, name)
            && self
                .locals
                .absolute_slot(slot)
                .is_some_and(|current| current.same_binding(&value))
            && self.seat_cell_in_slot(slot, cell)
            && let Some(frame) = self.call_frames.get_mut(owner)
        {
            frame.saved_env.insert_sym(name, cell.clone());
        }
    }

    /// Whether the variable the running code knows as `name` is a cell that
    /// the frame declaring it holds in its slot: a write reaches that frame
    /// through the cell, and nothing has to be carried back by name.
    // Cost: O(f), f = live call frames.
    pub(crate) fn owner_slot_shares_cell(&self, name: Symbol) -> bool {
        let Some(cell) = self.env().get_sym(name).filter(|v| v.is_container_ref()) else {
            return false;
        };
        (0..=self.call_frames.len()).rev().any(|depth| {
            self.slot_of_frame(depth, name)
                .and_then(|slot| self.locals.absolute_slot(slot))
                .is_some_and(|value| value.same_binding(cell))
        })
    }

    /// Whether the chunk at `inner` is known to be written outside `caller`,
    /// the code that made the call of the frame at `index`: both are routines
    /// of a unit, or an outer frame's code holds `inner`.
    // Cost: O(f * n), as in `frames_holding_variable`.
    fn is_written_outside(&self, inner: usize, caller: &CompiledCode, index: usize) -> bool {
        if inner == 0 {
            return false;
        }
        // SAFETY: `inner` is the running code or the code of a frame that
        // waits for a call, alive either way.
        let inner_code = unsafe { &*(inner as *const CompiledCode) };
        if inner_code.outer_is_unit && caller.outer_is_unit {
            return true;
        }
        // A block's code hangs on the chunk it is written in, and `caller`
        // does not have it. One made by an EVAL'd unit hangs on that unit.
        if !inner_code.is_routine && !inner_code.unit_mainline && !inner_code.eval_mainline_closure
        {
            return true;
        }
        self.call_frames[..index].iter().any(|frame| {
            // SAFETY: as in `frames_holding_variable`.
            frame.caller_code != 0
                && unsafe { &*(frame.caller_code as *const CompiledCode) }.encloses_chunk(inner)
        })
    }

    // Cost: O(1) amortized, one hash probe through the chunk's name index (built
    // once per chunk, O(L)); a `position` scan here made every bare call in a
    // frame with L locals cost O(L) (#9170).
    /// The first local slot named `$_` (a `sub f ($_)` parameter, a `my $_`,
    /// a `for` topic), by symbol: [`Self::find_local_slot`] for `"_"` without
    /// the per-call string lookup of the name.
    // Cost: O(1) amortized (one hash probe of the chunk's slot index).
    pub(super) fn find_topic_local_slot(&self, code: &CompiledCode) -> Option<usize> {
        code.local_slots_of(crate::symbol::wk::topic())
            .first()
            .map(|&slot| slot as usize)
    }

    pub(super) fn find_local_slot(&self, code: &CompiledCode, name: &str) -> Option<usize> {
        let slot = *code.local_slots_named(name).first()?;
        code.local_sym(slot as usize)
            .is_none_or(|sym| self.local_in_scope(code, sym))
            .then_some(slot as usize)
    }

    /// The slot a value written to the env as `name` belongs to. Of two
    /// variables of that name it is the one that already shows the value
    /// (`-> $e is rw { { my $e; $e.push(4) } }`), else the first.
    // Cost: O(1); O(s) for a name with s > 1 slots.
    pub(super) fn slot_of_written_name(&self, code: &CompiledCode, name: &str) -> Option<usize> {
        let slots = code.local_slots_named(name);
        if slots.len() > 1
            && let Some(written) = self.env().get(name)
            && let Some(&shown) = slots.iter().find(|&&slot| {
                self.locals.get(slot as usize).is_some_and(|held| {
                    crate::value::identity::container_identity_identical(held, written)
                })
            })
        {
            return Some(shown as usize);
        }
        self.find_local_slot(code, name)
    }

    pub(crate) fn update_local_if_exists(&mut self, code: &CompiledCode, name: &str, val: &Value) {
        if let Some(slot) = self.find_local_slot(code, name) {
            self.update_local_at_slot(code, slot, name, val);
        }
    }

    /// [`Self::update_local_if_exists`] for an op that carries the slot the
    /// compiler resolved the name to: the search by name finds the outer one of
    /// two variables of that name (`my $e; { my $e; $e<a>++ }`).
    // Cost: O(1).
    pub(crate) fn update_resolved_local(
        &mut self,
        code: &CompiledCode,
        slot: Option<u32>,
        name: &str,
        val: &Value,
    ) {
        match slot {
            Some(slot) => self.update_local_at_slot(code, slot as usize, name, val),
            None if Self::names_outer_variable(code, name) => {}
            None => self.update_local_if_exists(code, name, val),
        }
    }

    /// What the variable `name` holds in this frame's slots; `slot` as for
    /// [`Self::update_resolved_local`].
    // Cost: O(1).
    pub(crate) fn resolved_local(
        &self,
        code: &CompiledCode,
        slot: Option<u32>,
        name: &str,
    ) -> Option<Value> {
        match slot {
            Some(slot) => self.locals.get(slot as usize).cloned(),
            None if Self::names_outer_variable(code, name) => None,
            None => self.locals_get_by_name(code, name),
        }
    }

    pub(crate) fn update_local_at_slot(
        &mut self,
        code: &CompiledCode,
        slot: usize,
        name: &str,
        val: &Value,
    ) {
        if slot < self.locals.len() {
            // A slot that holds the very cell `name` resolves to already shows
            // the value the caller just stored through that cell; replacing it
            // with the bare value would leave the env naming a container the
            // slot no longer holds (ADR-0097 §15).
            if let ValueView::ContainerRef(slot_cell) = self.locals[slot].view()
                && !val.is_container_ref()
                && matches!(
                    self.env().get(name).map(Value::view),
                    Some(ValueView::ContainerRef(env_cell))
                        if crate::gc::Gc::ptr_eq(&slot_cell, &env_cell)
                )
            {
                return;
            }
            self.locals[slot] = val.clone();
            self.adopt_overlay_container(code, slot);
        }
    }

    /// Slot index of a `(B)`-gate-authoritative local, or `None`, preferring a
    /// compile-time-baked slot over the by-name search (§1.5) — the by-name
    /// form is ambiguous once a name occupies several `code.locals` entries (a
    /// shadowing `my` in a bare block).
    ///
    /// Only an `is_plain_local` scalar qualifies — the only variables whose env
    /// mirror the per-store env-write skips, making the slot the authoritative
    /// half. Aggregates (`@a`/`%h`) always take the unconditional
    /// `set_env_with_main_alias` writer (vm_var_assign_set_local.rs), so their
    /// env stays fresh while their slot may hold a stale early snapshot.
    ///
    /// A private aggregate attribute slot qualifies too: the op's prologue
    /// refreshed it from the instance's cell (ADR-18356 D2), so it holds the
    /// attribute's live container and the env holds at most a stale copy.
    pub(super) fn gate_local_slot_at(
        &self,
        code: &CompiledCode,
        slot: Option<u32>,
        name: &str,
    ) -> Option<usize> {
        let slot = self.resolve_local_slot(code, slot, name)?;
        if !code.is_plain_local(slot) && !code.is_private_aggregate_attr_slot(slot) {
            return None;
        }
        Some(slot)
    }

    /// This frame's live local slot value for `name` under the (B) per-store
    /// env-write, when the slot holds a real (non-Nil) value; `None` sends the
    /// caller to the env read.
    pub(super) fn gate_local_slot_value_at(
        &self,
        code: &CompiledCode,
        slot: Option<u32>,
        name: &str,
    ) -> Option<Value> {
        let slot = self.gate_local_slot_at(code, slot, name)?;
        let val = self.locals.get(slot)?;
        if val.is_nil() {
            None
        } else {
            Some(val.clone())
        }
    }

    /// Resolve a local slot for `name`, preferring the compile-time-baked `slot`
    /// (scope-correct even once a name occupies several `code.locals` slots) and
    /// falling back to the by-name search when the caller has no baked slot.
    /// §1.5 helper — see docs/archive/lexical-scope-slot-campaign.md.
    pub(super) fn resolve_local_slot(
        &self,
        code: &CompiledCode,
        slot: Option<u32>,
        name: &str,
    ) -> Option<usize> {
        match slot {
            Some(s) if (s as usize) < self.locals.len() => Some(s as usize),
            // A baked slot that is out of range for this frame is treated as
            // "not a local here" (do not fall back to a by-name match, which
            // could pick a different variable's slot).
            Some(_) => None,
            None if Self::names_outer_variable(code, name) => None,
            None => self.find_local_slot(code, name),
        }
    }

    /// Whether `name`, which the compiler resolved to no slot of `code`, is a
    /// variable of an enclosing scope beside one of `code`'s own nested blocks
    /// (`{ if 1 { my $f = 7 }; $f[0]++ }`): a search by name would find the
    /// nested one.
    // Cost: O(1) for a name without a slot, else O(f), f = free names of `code`.
    pub(super) fn names_outer_variable(code: &CompiledCode, name: &str) -> bool {
        code.local_slots_named(name).first().is_some_and(|&slot| {
            code.local_sym(slot as usize).is_some_and(|sym| {
                code.free_var_syms.contains(&sym) || code.forced_free_var_syms.contains(&sym)
            })
        })
    }

    /// Read the local resolved by [`Self::resolve_local_slot`] when it exists.
    /// §1.5 slot-preferring mirror of [`Self::locals_get_by_name`].
    pub(super) fn read_local_slot_or_name(
        &self,
        code: &CompiledCode,
        slot: Option<u32>,
        name: &str,
    ) -> Option<Value> {
        self.resolve_local_slot(code, slot, name)
            .map(|s| self.locals[s].clone())
    }

    /// Write `val` into the slot resolved by [`Self::resolve_local_slot`] when it
    /// exists (no-op otherwise). §1.5 slot-preferring mirror write.
    pub(super) fn write_local_slot_or_name(
        &mut self,
        code: &CompiledCode,
        slot: Option<u32>,
        name: &str,
        val: Value,
    ) {
        if let Some(s) = self.resolve_local_slot(code, slot, name) {
            self.locals[s] = val;
        }
    }

    /// Refresh the env mirror of a SCALAR-held container from its authoritative
    /// local slot when the mirror is stale, so a `Named` subscript handler
    /// (element assignment or `:delete`) operates on the live container.
    /// A `StorePlace::Slot` handler reads its authoritative slot directly and
    /// never needs this env seed (ADR-14632, #14701).
    ///
    /// A scalar-held container (`my $b = "hi".encode`, `my $m = %h.Map`,
    /// `my $h = {...}`) skips its env mirror, leaving it at the `my`-declaration
    /// seed (a type object) — an env read would see `Any` instead of the live
    /// Blob/Map/Hash, and the handler's closing env-to-slot sync would then write
    /// that `Any` back over the variable.
    ///
    /// Restricted to a scalar target (bare name, no `@`/`%` sigil): an aggregate
    /// keeps its container in env, whose representation may be more reified
    /// (lazy/range) than the slot's, so seeding from the slot would clobber it.
    /// Only fires when the slot holds a real value whose variant differs from the
    /// env mirror — the scalar decl seed is a type object, so it always differs
    /// from a live container.
    pub(super) fn seed_env_from_scalar_slot(
        &mut self,
        code: &CompiledCode,
        slot: Option<u32>,
        var_name: &str,
    ) {
        if var_name.starts_with('@') || var_name.starts_with('%') {
            return;
        }
        // §1.4: the compiler-baked slot is only consulted in the shadow build;
        // otherwise fall back to the by-name search (see `resolve_local_slot`).
        let slot = if crate::compiler::shadow_slots_active() {
            slot
        } else {
            None
        };
        let Some(slot) = self.resolve_local_slot(code, slot, var_name) else {
            return;
        };
        let slot_val = self.locals[slot].clone();
        if slot_val.is_nil() {
            return;
        }
        // A same-variant mirror is only current when it is the slot's own
        // container: a loop body's `my $h = %(...)` makes a fresh Hash each
        // iteration while the mirror still holds the previous iteration's.
        let stale = match self.env().get(var_name) {
            Some(mirror) => {
                !mirror.same_variant(&slot_val)
                    || (matches!(slot_val.view(), ValueView::Hash(_) | ValueView::Array(..))
                        && !crate::value::identity::values_identical(mirror, &slot_val))
            }
            None => true,
        };
        if stale {
            self.set_env_with_main_alias(var_name, slot_val);
        }
    }

    /// Whether the running code reads `name` as a free variable an enclosing
    /// routine declares (`CompiledCode::routine_scoped_free`) and reaches
    /// through its capture: a closure in a
    /// module routine naming the routine's `my $x` (or its loop parameter)
    /// means that binding, never the module's same-named file-scope or `our`
    /// variable (#17466).
    // Cost: O(f), f = |routine_scoped_free| of the running code (0 outside a
    // routine); plus a symbol lookup when `name_sym` is `None` and f > 0, and
    // the alias look-up for a name that is one of them.
    pub(crate) fn running_code_routine_scoped(&self, name: &str, name_sym: Option<Symbol>) -> bool {
        // A nested named sub reaches its declaring routine's lexicals through
        // those very stores (ADR-0024's captured cells, `lexsub_alias_*`), so
        // only a closure, whose capture is its `env`, skips them.
        self.running_code().is_some_and(|code| {
            !code.routine_scoped_free.is_empty()
                && !code.declared_in_routine
                && code.is_routine_scoped_free(
                    name_sym.unwrap_or_else(|| crate::qualified::known_symbol(name)),
                )
        })
            // A sub of an `EVAL` unit that is written in a routine captured
            // the routine's variable in the unit's bucket. What the sub
            // declares itself is not in it, for the `EVAL`s in the sub either.
            && (self.unit_hides_held(name)
                || self
                    .active_unit_lexical_entry()
                    .is_none_or(|(_, cells)| !cells.contains_key(name)))
            // The unit of an `EVAL` in a nested sub runs in the sub's frame,
            // and the sub holds the variable: the env can have that of a block
            // which called the sub.
            && self.lexsub_alias_slot_sym(name, name_sym).is_none()
    }

    /// Whether the running routine declares `name` and its frame binds it in
    /// its own env tiers, past which a by-name lookup would reach a
    /// compunit's file-scope variable.
    // Cost: O(l + d), l = the running code's locals, d = the frame's env
    // tiers.
    pub(super) fn frame_binds_own(&self, name: &str, name_sym: Option<Symbol>) -> bool {
        // The running code must declare the name too: a routine that runs in
        // its caller's env (no frame root of its own) would otherwise find
        // the caller's same-named variable here.
        self.running_code()
            .filter(|code| {
                (code.is_routine || code.lexically_in_routine)
                    && code.locals.iter().any(|local| local == name)
            })
            .is_some_and(|code| {
                let sym = name_sym.unwrap_or_else(|| Symbol::intern(name));
                self.env().get_sym_in_frame(sym).is_some() && self.local_in_scope(code, sym)
            })
    }

    pub(crate) fn locals_get_by_name(&self, code: &CompiledCode, name: &str) -> Option<Value> {
        self.find_local_slot(code, name)
            .map(|slot| self.locals[slot].clone())
    }

    pub(crate) fn locals_set_by_name(&mut self, code: &CompiledCode, name: &str, val: Value) {
        if let Some(slot) = self.find_local_slot(code, name) {
            self.locals[slot] = val;
        }
    }
}

fn twigil_dynamic_alias(name: &str) -> Option<String> {
    crate::runtime::utils::twigil_dynamic_alias(name)
}

fn main_unqualified_name(name: &str) -> Option<String> {
    // Sigils are single-byte ASCII, so `name[1..]` is a valid boundary once
    // the first char is one of them. Check the constant `Main::` prefix
    // directly instead of building `"{sigil}Main::"` for all four sigils on
    // every call -- this runs on the variable-access hot path.
    let sigil = name.chars().next()?;
    if !matches!(sigil, '$' | '@' | '%' | '&') {
        return None;
    }
    let rest = name[1..].strip_prefix("Main::")?;
    Some(format!("{sigil}{rest}"))
}

/// Reconstruct the package-qualified key for a bare free-variable name
/// referenced from inside one of `cur`'s named subs (where the compiler
/// leaves the name unqualified because the sub-body compile scope is a
/// mangled `Pkg::&sub/arity` name). e.g. `("X", "P")` -> `Some("P::X")`,
/// `("@a", "P")` -> `Some("@P::a")`. Returns `None` for names that are
/// already qualified, sigil-stripped twigils, or positional captures —
/// mirroring the `GetGlobal` bare-name read fallback so reads and writes
/// resolve to the same canonical store.
///
/// It runs on the container-read path: `our_package_var_entry` walks up to
/// four candidate packages' `::` chains on EVERY `@`/`%` read once a
/// program declares any `our` variable (#7571). Every question here is a
/// memoized property of the two symbols, so a call allocates nothing and
/// scans no text (#11507).
// Cost: O(1) amortized (flag-table reads and one memo probe).
pub(super) fn package_qualified_candidate(name: Symbol, cur: Symbol) -> Option<Symbol> {
    if !name_has_package_candidates(name)
        || crate::qualified::is_global_package(cur)
        || crate::qualified::is_routine_scoped_package(cur)
    {
        return None;
    }
    Some(crate::qualified::qualified_var(cur, name))
}

/// The half of [`package_qualified_candidate`] decided by the name
/// alone: whether ANY package could hold it as a package variable. An
/// already-qualified name, a twigil variable (`@!attr`, `$.attr`, `$*dyn`,
/// `$?FILE`, `$=pod`, `$/`), a `_`-led name or a positional capture never
/// is, whatever the package -- so a caller walking several packages asks
/// this once instead of once per package.
// Cost: O(1) (one flag-table read and the first char of the name).
pub(super) fn name_has_package_candidates(name: Symbol) -> bool {
    if crate::qualified::is_qualified(name) {
        return false;
    }
    let bare_first = name.as_str().trim_start_matches(['$', '@', '%', '&']);
    bare_first.chars().next().is_some_and(|first_ch| {
        !(matches!(first_ch, '_' | '/' | '!' | '?' | '*' | '.' | '=') || first_ch.is_ascii_digit())
    })
}

/// Look up a unit lexical through the running routine's package chain.
///
/// A package chain is also used for classes nested in the same compilation
/// unit, but it must not cross into a parent package's separate unit. For
/// example, `Test::Probe` must not see the private `$output` lexical owned
/// by the separately loaded `Test` unit. `owner` is the package registered
/// for the routine's defining unit; when present, the walk stops there.
// Cost: O(d) expected, d = `candidate`'s `::` depth; each step is a
// memoized parent symbol and two hash probes, with no interning.
pub(super) fn lookup_unit_lexical_chain<'a>(
    table: &'a crate::runtime::PackageLexicals,
    candidate: crate::symbol::Symbol,
    name: &str,
    owner: Option<crate::symbol::Symbol>,
) -> Option<&'a Value> {
    if !table.contains_name(name) {
        return None;
    }
    if candidate.as_str().is_empty() {
        return table.get("").and_then(|entries| entries.get(name));
    }
    for (depth, package) in crate::qualified::package_ancestors(candidate).enumerate() {
        if let Some(found) = table
            .get(package.as_str())
            .and_then(|entries| entries.get(name))
        {
            return Some(found);
        }
        if let Some(owner) = owner {
            // The walk stops at the owner, and never leaves `candidate`
            // at all unless the owner is one of its ancestors: asked
            // once, after the first miss, rather than up front on every
            // lookup.
            if package == owner
                || depth == 0 && !crate::qualified::package_ancestors(candidate).any(|p| p == owner)
            {
                return None;
            }
        }
    }
    None
}

/// A qualified unit-lexical name's package and bare scalar name. Only
/// scalars are in the store, keyed sigil-less, so a `@`/`%`/`&` name never
/// resolves here.
// Cost: O(1).
pub(super) fn unit_lexical_scalar_split(
    split: crate::qualified::QualifiedVar,
) -> Option<(&'static str, &'static str)> {
    matches!(split.sigil, "" | "$").then_some((split.pkg, split.bare))
}

/// Strip pseudo-package qualifiers (GLOBAL::, OUR::, MY::) from a
/// sigiled variable name, returning the bare variable name.
/// e.g. "$GLOBAL::x" → Some("x"), "$OUR::x" → Some("x")
pub(super) fn pseudo_package_unqualified_name(name: &str) -> Option<String> {
    // The pseudo-package prefixes are constants -- match them directly
    // rather than re-formatting `"{pkg}::"` on every variable access.
    const PSEUDO: [&str; 3] = ["GLOBAL::", "OUR::", "MY::"];
    let sigil = name.chars().next();
    if matches!(sigil, Some('$' | '@' | '%' | '&')) {
        // Sigils are single-byte ASCII, so `name[1..]` is a valid boundary.
        let rest = &name[1..];
        // PROCESS:: exposes the process-level dynamic variables: a
        // `$PROCESS::IN` is the dynamic `$*IN`, stored under the twigil env
        // key (`*IN` for scalars, `@*x`/`%*x` for array/hash). Map it there
        // so the plain global read/write path finds the same slot `$*` does.
        if let Some(bare) = rest.strip_prefix("PROCESS::") {
            return Some(match sigil.unwrap() {
                '@' => format!("@*{bare}"),
                '%' => format!("%*{bare}"),
                _ => format!("*{bare}"),
            });
        }
        for prefix in PSEUDO {
            if let Some(bare) = rest.strip_prefix(prefix) {
                return Some(format!("{}{bare}", sigil.unwrap()));
            }
        }
    }
    // Also handle unsigiled forms (e.g. "GLOBAL::x")
    if let Some(bare) = name.strip_prefix("PROCESS::") {
        return Some(format!("*{bare}"));
    }
    for prefix in PSEUDO {
        if let Some(bare) = name.strip_prefix(prefix) {
            return Some(bare.to_string());
        }
    }
    None
}

/// Whether `name` is a `PROCESS::`-qualified variable (`$PROCESS::OUT`,
/// `@PROCESS::x`, or the sigilless `PROCESS::x`).
// Cost: O(1).
fn is_process_qualified(name: &str) -> bool {
    let rest = match name.as_bytes().first() {
        Some(b'$' | b'@' | b'%' | b'&') => &name[1..],
        _ => name,
    };
    rest.starts_with("PROCESS::")
}

/// `$x` -> `$Main::x` (any sigil), `None` for a sigil-less or already
/// qualified name. The key is memoized per symbol pair, so the miss path
/// of every env read no longer allocates it.
// Cost: O(1) amortized.
fn main_qualified_name(name: &str, sym: Option<Symbol>) -> Option<Symbol> {
    if !name.starts_with(['$', '@', '%', '&']) {
        return None;
    }
    let name = sym.unwrap_or_else(|| Symbol::intern(name));
    if crate::qualified::is_qualified(name) {
        return None;
    }
    Some(crate::qualified::qualified_var(
        crate::symbol::wk::main_package(),
        name,
    ))
}

/// Check if a local name looks like a bare function parameter (no sigil).
/// These are stored by the compiler for function params like `$n` → `n`.
fn is_bare_param_name(name: &str, sym: Symbol) -> bool {
    !name.is_empty()
        && !name.starts_with('$')
        && !name.starts_with('@')
        && !name.starts_with('%')
        && !name.starts_with('&')
        && !name.starts_with('.')
        && !name.starts_with('!')
        && !name.starts_with('^')
        && name != "_"
        && !crate::qualified::is_qualified(sym)
        && !name.starts_with("__mutsu_")
}

impl crate::runtime::slot_coherence::SlotCoherence {
    /// Record a by-name caller-lexical env write that did NOT flow through
    /// `set_env_with_main_alias` (the single by-name writer that auto-logs). Some
    /// ops mutate a caller lexical with a direct `env_mut().insert` — e.g. the
    /// `$x ~~ s///` writeback to its LHS variable. For the reverse sync to stay
    /// precise *and* complete (Slice C', open-question #2), every such write must
    /// log into the active carrier set so the carrier-return
    /// `writeback_carrier_writes` reconciles the caller slot — without this, an
    /// EVAL/carrier that dropped its blanket net (a fully-reconciled bareword
    /// carrier, #3227/#3231) would silently lose the write. Call this right after
    /// the direct insert, for each caller-visible name written.
    pub(crate) fn note_caller_env_write(&mut self, name: &str) {
        if let Some(set) = self.carrier_writes.as_mut() {
            set.insert(name.to_string());
        }
    }

    /// Begin a carrier region: start logging by-name env writes. Returns the
    /// previously-active log (if a carrier was already running, e.g. nested
    /// EVAL) so the caller can restore + merge on `end_carrier`. See Slice B.
    pub(crate) fn begin_carrier(&mut self) -> Option<std::collections::HashSet<String>> {
        self.carrier_writes
            .replace(std::collections::HashSet::new())
    }

    /// End a carrier region: take this carrier's logged names and restore the
    /// outer carrier's log (merging this carrier's names into it so an enclosing
    /// carrier also reconciles any of its own frame's slots the inner carrier
    /// wrote). Returns the names this carrier wrote, for the caller to hand to
    /// `writeback_carrier_writes` — but only on the success path: if the carrier
    /// errored, the frame unwinds, so reconciling its slots is moot (yet the log
    /// state must still be restored here so a `Some` does not leak into a CATCH).
    pub(crate) fn end_carrier(
        &mut self,
        saved: Option<std::collections::HashSet<String>>,
    ) -> std::collections::HashSet<String> {
        let written = self.carrier_writes.take().unwrap_or_default();
        self.carrier_writes = saved.map(|mut s| {
            s.extend(written.iter().cloned());
            s
        });
        written
    }

    /// The values of the pending by-name caller writes (see
    /// [`Interpreter::propagate_pending_caller_writes`]) a dying METHOD frame holds in
    /// `current`, minus the names the method declared itself; the method return
    /// merge inserts them into the caller env, since its own filters never see
    /// a runtime-named write (`CALLER::LEXICAL::<$x> = v`).
    // Cost: O(w), w = pending runtime-name writes (empty for nearly every program).
    pub(super) fn carried_runtime_name_writes(
        &self,
        current: &crate::env::Env,
        is_local: &dyn Fn(&str) -> bool,
    ) -> Vec<(String, Value)> {
        self.pending_runtime_name_writes
            .iter()
            .filter(|name| !is_local(name))
            .filter_map(|name| {
                current
                    .get_through_callers(name)
                    .map(|v| (name.clone(), v.clone()))
            })
            .collect()
    }
}

impl crate::runtime::lexical_state::LexicalState {
    /// Whether the unit-lexical store can answer `name` at all: an
    /// unqualified name is looked up under its own spelling in some bucket
    /// (the mainline capture, a package-less file's bucket, or a package
    /// chain), so a name no bucket holds resolves to nothing there. Asked
    /// before the frame and package-chain work, which a free-variable read of
    /// an ordinary name (a `for` parameter, a closure's captured scalar) paid
    /// on every read in a module routine (#17429). A qualified name is looked
    /// up under its bare part, so it always may.
    // Cost: O(1) expected (one name-filter probe, rebuilt once after a
    // store mutation).
    pub(super) fn unit_lexicals_may_hold(&self, name: &str, name_sym: Option<Symbol>) -> bool {
        let qualified = match name_sym {
            Some(sym) => crate::qualified::is_qualified(sym),
            None => crate::qualified::is_qualified_str(name),
        };
        qualified || self.unit_lexicals.read().contains_name(name)
    }

    /// Whether local slot `i` (named `name`) is safe to publish into `env` by
    /// bare name right now. Only a *dynamic* (`*`-twigil) local needs the
    /// check: such a name can be shared, within one `CompiledCode`, by an
    /// OUTER occurrence that never gets a local slot at all (a top-level `my
    /// $*OUT = ...` compiles straight to `SetGlobal`) and an UNRELATED,
    /// textually-later, block-scoped occurrence that does (`{ my $*OUT = ...
    /// }` gets its own `SetLocalDecl` slot). Both share one flat name in
    /// `code.locals`, so a bare-name presence check alone (`env().contains_key
    /// (name)`) cannot tell them apart: it is satisfied as soon as the OUTER
    /// occurrence runs, even though the block-scoped slot's OWN declaration
    /// has not executed yet and still holds whatever `env` held for that name
    /// at this frame's entry (`run_inner`/`run_reuse` seed local slots from
    /// the ambient env). Publishing that stale seed clobbers the outer
    /// occurrence's fresh write (#8652).
    ///
    /// `self.block_declared_vars` (the currently OPEN block scopes of this
    /// call, see `exec_set_var_dynamic_op`'s "declared within this block
    /// scope" bookkeeping) is the precise signal: a dynamic local's own
    /// declaration inserts its symbol there when it runs, and the block exit
    /// that owns it pops the frame again. So this slot is live exactly when
    /// its symbol is still findable in one of those open frames.
    pub(super) fn dynamic_local_slot_is_live(
        &self,
        code: &CompiledCode,
        i: usize,
        name: &str,
    ) -> bool {
        if !name.starts_with('*') {
            return true;
        }
        let Some(sym) = code.locals_sym.get(i).copied() else {
            return true;
        };
        self.block_declared_vars
            .iter()
            .any(|set| set.contains(&sym))
    }
}
