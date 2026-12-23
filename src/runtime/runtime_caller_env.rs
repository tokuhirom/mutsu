use super::*;
use crate::value::ValueMap;

impl Interpreter {
    pub(crate) fn push_caller_env(&mut self) {
        self.push_caller_env_with_code(None);
    }

    /// Push caller env with an explicit code (Sub) value for the current frame.
    pub(crate) fn push_caller_env_with_code(&mut self, code: Option<Value>) {
        let frame = (self.current_code, self.locals.base());
        let flushed = if crate::opcode::caller_frame_read_possible() {
            self.flush_calling_frame_slots(frame.0, frame.1)
        } else {
            Vec::new()
        };
        self.push_caller_env_entry(code, flushed, frame, false);
    }

    /// [`Self::push_caller_env`] for a call whose callee frame is already open:
    /// the calling frame is the one `caller_code` / `caller_base` name (the
    /// callee's `VmCallFrame`), not the executing top of the slot stack.
    ///
    /// `callee_reads_caller` is the callee's `uses_callframe`: whether it reads
    /// its immediate caller's frame by name (`CALLER::`, `&CALLER::LEXICAL::`).
    /// When it does not, this entry is only ever a deeper frame to a reader,
    /// as a light call's is (`push_light_call_caller_frame`): unless some code
    /// reads deeper frames' lexicals by name, the calling frame's slot-only
    /// locals are not copied now, and `callframe(N)` copies them if it builds
    /// this frame's `.my` (#7565).
    // Cost: O(1) unless the copy runs; then O(k), k = the calling frame's
    // slot-only locals.
    pub(crate) fn push_caller_env_of_frame(
        &mut self,
        caller_code: usize,
        caller_base: usize,
        callee_reads_caller: bool,
    ) {
        let frame = (caller_code, caller_base);
        let (flushed, deferred) = self.caller_frame_copy(frame, callee_reads_caller);
        self.push_caller_env_entry(None, flushed, frame, deferred);
    }

    /// [`Self::push_caller_env_of_frame`] for the executing frame.
    // Cost: as `push_caller_env_of_frame`.
    pub(crate) fn push_caller_env_for_callee(&mut self, callee_reads_caller: bool) {
        let frame = (self.current_code, self.locals.base());
        let (flushed, deferred) = self.caller_frame_copy(frame, callee_reads_caller);
        self.push_caller_env_entry(None, flushed, frame, deferred);
    }

    /// The calling frame's slot-only locals a caller-frame entry needs now,
    /// and whether the copy was deferred to `callframe(N)` instead (see
    /// [`Self::push_caller_env_of_frame`]).
    // Cost: O(1), or O(k) when it copies.
    fn caller_frame_copy(
        &self,
        frame: (usize, usize),
        callee_reads_caller: bool,
    ) -> (Vec<(crate::symbol::Symbol, Value)>, bool) {
        if !crate::opcode::caller_frame_read_possible() {
            return (Vec::new(), false);
        }
        if callee_reads_caller
            || crate::opcode::deep_caller_read_possible()
            || crate::opcode::non_eval_reflective_possible()
        {
            (self.flush_calling_frame_slots(frame.0, frame.1), false)
        } else {
            (Vec::new(), true)
        }
    }

    pub(super) fn push_caller_env_entry(
        &mut self,
        code: Option<Value>,
        flushed: Vec<(crate::symbol::Symbol, Value)>,
        frame: (usize, usize),
        flush_deferred: bool,
    ) {
        let entry_env = crate::runtime::caller_frame_flush::caller_overlay_env(self.env.clone(), &flushed);
        // The entry describes the frame this call is being made *from*, so its
        // file is the file the currently-executing routine was defined in.
        let file = self
            .executing_source_file_sym()
            .unwrap_or_else(|| crate::sym!(""));
        let line = self.cur_source_line;
        // A method body pushes no code frame, so inside a method the top of
        // `block_stack` is an outer routine's: the entry carries no code, and
        // `callframe(N).code` is named from the method's routine frame (#21640).
        let in_method = self.routine_stack.last().is_some_and(|f| f.is_method);
        let code = code
            .map(CodeFrame::Ready)
            .or_else(|| {
                if in_method {
                    None
                } else {
                    self.block_stack.last().cloned()
                }
            });
        let package = self.current_package_sym();
        self.callframe_stack.push(CallFrameEntry {
            file,
            line,
            code,
            env: entry_env,
            package,
            routine: self.routine_stack.last().copied(),
            synthetic: false,
            eval_frame: false,
            routine_depth: self.routine_stack.len(),
            flushed_frame: (frame.0 != 0).then_some(frame),
            flushed,
            flush_deferred,
        });
    }

    /// The env each caller-frame entry recorded, oldest first. This is the
    /// `$CALLER::` / `$DYNAMIC::` chain: one env handle per entry, held by
    /// the `callframe_stack` entry itself (a separate `Vec<Env>` mirror cost
    /// a second `Env` clone and drop per call, #7565).
    // Cost: O(1) to build; iteration O(c), c = callframe_stack depth.
    pub(crate) fn caller_envs(
        &self,
    ) -> impl DoubleEndedIterator<Item = &Env> + ExactSizeIterator + Clone {
        self.callframe_stack.iter().map(|entry| &entry.env)
    }

    /// The env of the caller-frame entry at `index` (0 = oldest).
    // Cost: O(1).
    pub(crate) fn caller_env_at(&self, index: usize) -> Option<&Env> {
        self.callframe_stack.get(index).map(|entry| &entry.env)
    }

    /// The innermost caller-frame entry's env: the frame the running
    /// routine was called from.
    // Cost: O(1).
    pub(crate) fn last_caller_env(&self) -> Option<&Env> {
        self.callframe_stack.last().map(|entry| &entry.env)
    }

    /// [`Self::last_caller_env`], mutable.
    // Cost: O(1).
    pub(crate) fn last_caller_env_mut(&mut self) -> Option<&mut Env> {
        self.callframe_stack.last_mut().map(|entry| &mut entry.env)
    }

    /// Depth of the `callframe_stack`.
    // Cost: O(1).
    pub(crate) fn callframe_stack_len(&self) -> usize {
        self.callframe_stack.len()
    }

    /// Pop what [`Self::push_light_call_caller_frame`] pushed: a stub or a
    /// full entry.
    // Cost: O(1).
    pub(crate) fn pop_light_call_caller_frame(&mut self, pushed: LightCallerFrame) {
        match pushed {
            LightCallerFrame::None => {}
            LightCallerFrame::Entry => self.pop_caller_env(),
            LightCallerFrame::Stub => {
                if let Some(stub) = self.callframe_stack.light.pop() {
                    self.cur_source_line = stub.line;
                }
            }
        }
    }

    pub(crate) fn pop_caller_env(&mut self) {
        // Restore the caller's current line (recorded at push time). The
        // env-based `?LINE` got this for free from the `saved_env` restore;
        // the field must be rolled back explicitly.
        if let Some(entry) = self.callframe_stack.pop() {
            self.cur_source_line = entry.line;
        }
    }

    /// Current depth of the `callframe_stack` (whose entries carry the
    /// caller envs, [`Self::caller_envs`]),
    /// for panic-unwind recovery (`Interpreter::recover_call_frames_after_panic`).
    /// This is a SEPARATE push/pop stack from `call_frames` -- pushed by
    /// `push_caller_env`/`push_caller_env_with_code`, popped by
    /// `pop_caller_env`/`pop_caller_env_with_writeback` -- so a panic caught
    /// mid-call leaves it holding every entry pushed since the boundary too,
    /// for exactly the reason `call_frames` did before
    /// `recover_call_frames_after_panic` existed. See
    /// `todo/deep/panic-unwind-leaks-side-channel-call-state.md`.
    pub(crate) fn caller_env_stack_depth(&self) -> usize {
        self.callframe_stack.len()
    }

    /// `key`'s binding in the innermost caller frame that binds it in its
    /// own tiers, or `None`.
    // Cost: O(c * d), c = caller env entries, d = each frame's tiers.
    pub(crate) fn caller_frame_binding(&self, key: Symbol) -> Option<&Value> {
        self.caller_envs()
            .rev()
            .find_map(|env| env.get_sym_in_frame(key))
    }

    /// Truncate `callframe_stack` back to `depth` (see
    /// [`Self::caller_env_stack_depth`]). Deliberately a bare truncate (discard), NOT
    /// `pop_caller_env_with_writeback`'s dynamic-variable writeback: the env
    /// each discarded entry would have written into belongs to a callee frame
    /// that panic recovery has already discarded (via the `call_frames`
    /// pop-loop), so replaying those writes would write stale values into the
    /// now-restored caller env instead.
    ///
    /// The light-call stubs beside the entries (ADR-7565 D4) are discarded
    /// back to the same recovery point.
    pub(crate) fn truncate_caller_env_stack(
        &mut self,
        depth: crate::runtime::callframe_stack::CallFrameDepth,
    ) {
        self.callframe_stack.truncate_to(depth);
    }

    /// Both caller-frame stacks' depths, for panic-unwind recovery
    /// ([`Self::truncate_caller_env_stack`]).
    // Cost: O(1).
    pub(crate) fn caller_frame_depth(&self) -> crate::runtime::callframe_stack::CallFrameDepth {
        self.callframe_stack.depth()
    }

    /// Push the caller frames an `EVAL` inserts between the EVAL'd unit's
    /// mainline and the scope that invoked EVAL: the `EVAL` routine's own, and
    /// with `through_caller` that of the `.EVAL` method or `EVALFILE` that
    /// called it. They hold no user lexicals (lookups yield Nil), so from
    /// EVAL'd mainline code the invoking scope is `CALLER::CALLER::`, or
    /// `CALLER::CALLER::CALLER::` with `through_caller` (#23341). Push the
    /// invoking frame's env, then the empty frames.
    // Cost: as `push_caller_env`.
    pub(crate) fn push_eval_caller_frames(&mut self, through_caller: bool) {
        self.push_caller_env();
        if let Some(invoker) = self.callframe_stack.last_mut() {
            invoker.eval_frame = true;
        }
        let package = self.current_package_sym();
        for _ in 0..1 + usize::from(through_caller) {
            self.callframe_stack.push(CallFrameEntry {
                file: crate::sym!("EVAL"),
                line: 0,
                code: None,
                env: Env::new(),
                package,
                routine: None,
                synthetic: true,
                eval_frame: true,
                routine_depth: self.routine_stack.len(),
                flushed: Vec::new(),
                flushed_frame: None,
                flush_deferred: false,
            });
        }
    }

    /// Undo [`Self::push_eval_caller_frames`] of the same `through_caller`.
    // Cost: O(1).
    pub(crate) fn pop_eval_caller_frames(&mut self, through_caller: bool) {
        for _ in 0..2 + usize::from(through_caller) {
            self.pop_caller_env();
        }
    }

    /// Pop caller env and apply any dynamic variable writes back to the given env.
    /// Use this instead of `pop_caller_env()` at function return sites that restore `saved_env`.
    pub(crate) fn pop_caller_env_with_writeback(&mut self, restored_env: &mut Env) {
        let popped = self.callframe_stack.pop();
        if let Some(entry) = popped.as_ref()
            // The walk below writes back only keys `is_var_dynamic` answers
            // true for, and -- past the `$_`/`$/`/`$!` trio it skips first --
            // that is exactly the `is dynamic` flag table. With no such
            // declaration in the program the walk is a guaranteed no-op over
            // every key of the caller's env (a whole lexical scope per return
            // once a method dispatch has flattened it), so skip it outright.
            && !self.lexicals.var_dynamic_flags_is_empty()
        {
            // A key can be dynamic only by the `is dynamic` flag table or the
            // builtin `$*` list (`is_var_dynamic`). Every builtin and every
            // twigil name is a `*` key, which the symbol's memoized flags answer
            // without a string lookup; so unless some flagged name lacks the
            // twigil (`my $x is dynamic`), every other key is skipped before
            // the per-key string work. The walk is once per routine return,
            // over the caller's whole visible env.
            let plain_dynamic = crate::runtime::var_dynamic_scope::plain_var_dynamic_possible();
            for (key, value) in &entry.env {
                if !plain_dynamic && !key.is_dynamic_var_env_key() {
                    continue;
                }
                key.with_str(|key_str| {
                    // `$_`, `$/`, `$!` report as dynamic for `.VAR.dynamic` /
                    // CALLER:: purposes, but they are *not* propagated back to the
                    // caller on return: each routine gets its own topic/match/error
                    // and the caller's value is restored from `saved_env`. Writing
                    // the callee frame's stale copy back here clobbers the caller's
                    // live `$_` (e.g. a `block.($_)` call inside a `for` loop would
                    // revert the loop topic to the previous iteration's value).
                    let bare = crate::runtime::runtime_var_meta::normalize_var_meta_name(key_str);
                    if matches!(bare, "_" | "/" | "!") {
                        return;
                    }
                    if self.is_var_dynamic_in(&entry.env, key_str)
                        && restored_env.get_sym(*key) != Some(value)
                    {
                        restored_env.insert_sym(*key, value.clone());
                    }
                });
            }
        }
        if let Some(entry) = popped {
            self.cur_source_line = entry.line;
        }
    }

    pub(crate) fn get_caller_line(&self, depth: usize) -> Option<Value> {
        let stack_len = self.callframe_stack.len();
        if depth == 0 || depth > stack_len {
            return None;
        }
        self.callframe_stack
            .get(stack_len - depth)
            .map(|entry| Value::int(entry.line))
    }

    /// Look up a variable through the $CALLER:: chain.
    /// `depth` is the number of CALLER:: levels (1 for $CALLER::x, 2 for $CALLER::CALLER::x).
    /// `name` is the bare variable name without sigil (e.g. "a" for $a).
    pub(crate) fn get_caller_var(&self, name: &str, depth: usize) -> Result<Value, RuntimeError> {
        self.caller_var_lookup(name, depth, true)
    }

    /// [`Self::get_caller_var`]; `caller_topic_strict` says whether the
    /// caller's `$_` is refused as not dynamic (`CALLER::`, #18988) rather
    /// than read (`CALLERS::` reads it).
    // Cost: O(t), t = the frame's tiers.
    pub(super) fn caller_var_lookup(
        &self,
        name: &str,
        depth: usize,
        caller_topic_strict: bool,
    ) -> Result<Value, RuntimeError> {
        // A name the target frame does not have resolves to Nil quietly
        // (rakudo's runtime pad lookup misses; only a *present* non-dynamic
        // symbol throws X::Caller::NotDynamic). Walking past the top of the
        // call stack is not an error either.
        // Only the target frame's own pad: rakudo's `CALLER::` looks the
        // name up in that frame, not in the frames that called it or in its
        // lexical outers, so a dynamic of a frame further out reads Nil
        // (#21125).
        Ok(self
            .caller_frame_var(name, depth, caller_topic_strict, true)?
            .unwrap_or(Value::NIL))
    }

    /// [`Self::caller_var_lookup`], `None` when the frame at `depth` (or a
    /// frame there at all) does not have the name.
    // Cost: O(t), t = the frame's tiers.
    /// `own_frame` looks only in that frame's own tiers, not through the
    /// frames that called it (a cascading search visits those itself, and
    /// reads each one's flushed slots there).
    pub(super) fn caller_frame_var(
        &self,
        name: &str,
        depth: usize,
        caller_topic_strict: bool,
        own_frame: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        let stack_len = self.callframe_stack.len();
        if depth == 0 || depth > stack_len {
            return Ok(None);
        }
        // `CALLER::OUTER::x` / `CALLER::UNIT::x`: the caller's lexical scopes.
        if let Some(found) = self.caller_lexical_chain_var(name, depth) {
            return Ok(Some(found));
        }
        if self.eval_unit_lacks_name(stack_len - depth, name) {
            return Ok(None);
        }
        let env = &self.callframe_stack[stack_len - depth].env;
        // A sigil-less key is looked up as a term (a constant's term key,
        // #9962) first, then as itself (a lexical type), #17846.
        // A sigil-less key is reported as spelled, without a `$`.
        let reported = name;
        let lookup = |key: &str| {
            if own_frame {
                env.get_sym_in_frame(Symbol::intern(key))
            } else {
                env.get_through_callers(key)
            }
        };
        let (name, found) = match lookup(name) {
            Some(val) => (name, Some(val)),
            None => match name.strip_prefix(crate::runtime::term_names::TERM_PREFIX) {
                Some(bare) => (bare, lookup(bare)),
                None => (name, None),
            },
        };
        if let Some(val) = found {
            // Check that the variable is declared `is dynamic`
            if !self.is_var_dynamic_in(env, name)
                || (caller_topic_strict && self.caller_topic_is_not_dynamic(name))
            {
                return Err(crate::runtime::utils::caller_not_dynamic_error(reported));
            }
            Ok(Some(val.clone()))
        } else {
            Ok(None)
        }
    }

    /// Whether the caller-frame entry at `index` is an `EVAL`'d unit's own
    /// mainline and that unit does not declare `name`. The unit runs in the
    /// env of the scope that invoked `EVAL`, so the env alone answers with that
    /// scope's variables, which `CALLER::` does not see from there (#23341).
    // Cost: O(l), l = the unit's locals, only right above an `EVAL`'s frames.
    fn eval_unit_lacks_name(&self, index: usize, name: &str) -> bool {
        let entry = &self.callframe_stack[index];
        let Some(below) = index.checked_sub(1).map(|i| &self.callframe_stack[i]) else {
            return false;
        };
        // A light call out of the mainline leaves no entry of its own: the
        // routine depth tells the entry of a routine it reached apart.
        if !(below.eval_frame && below.synthetic)
            || entry.synthetic
            || entry.routine_depth != below.routine_depth
        {
            return false;
        }
        let Some(locals) = self.calling_frame_local_names(entry) else {
            return false;
        };
        let bare = name
            .strip_prefix(crate::runtime::term_names::TERM_PREFIX)
            .unwrap_or(name);
        let is_name = |sym: &Symbol| sym.with_str(|s| s == name || s == bare);
        !locals.iter().any(is_name) && !entry.flushed.iter().any(|(sym, _)| is_name(sym))
    }

    /// Snapshot the lexical names in one caller frame for `CALLER::LEXICAL::`.
    // Cost: O(v), v = visible entries in the selected caller environment.
    pub(crate) fn caller_lexical_stash_entries(&self, depth: usize) -> ValueMap {
        let stack_len = self.callframe_stack.len();
        let Some(env) = depth
            .checked_sub(1)
            .and_then(|offset| stack_len.checked_sub(1 + offset))
            .and_then(|index| self.caller_env_at(index))
        else {
            return ValueMap::default();
        };
        let merged = env.filtered_flat(&|_, _| true);
        let mut entries = ValueMap::default();
        let mut block_subs = Vec::new();
        for (key, value) in merged.iter() {
            let key = key.resolve();
            // A block-scoped `sub` lives in the frame's slot; the env holds
            // its escape-hatch copy under the block-sub prefix. The caller's
            // pad names it `&name`, as `MY::` does in that frame.
            if let Some(name) = key.strip_prefix(crate::env::BLOCK_LEXICAL_SUB_PREFIX) {
                block_subs.push((format!("&{name}"), value.clone()));
                continue;
            }
            if self.module.should_hide_from_my_global_stash(&key) {
                continue;
            }
            entries.insert(Self::add_sigil_prefix(&key), value.clone());
        }
        for (key, value) in block_subs {
            entries.entry(key).or_insert(value);
        }
        // The caller's file-scope and package routines are not in its env
        // snapshot (#17733).
        self.add_caller_scope_routines(&mut entries, depth);
        entries
    }

    /// Snapshot the names of one caller frame's compilation unit for
    /// `CALLER::UNIT::` (Data::Section::Simple reads its caller's
    /// `CALLER::UNIT::<$=finish>`): the flat scope the caller's env chain
    /// bottoms out at, plus the unit's routines.
    ///
    /// TODO: a caller whose env is already flat (a routine's frame) answers
    /// with its whole pad, its own locals included, where rakudo's `UNIT::`
    /// shows only the unit's names. `UNIT::` itself has the same limit;
    /// answering exactly needs a per-unit symbol table.
    // Cost: O(v), v = entries in the selected caller's unit scope.
    pub(crate) fn caller_unit_stash_entries(&self, depth: usize) -> ValueMap {
        let stack_len = self.callframe_stack.len();
        let Some(env) = depth
            .checked_sub(1)
            .and_then(|offset| stack_len.checked_sub(1 + offset))
            .and_then(|index| self.caller_env_at(index))
        else {
            return ValueMap::default();
        };
        let mut entries = ValueMap::default();
        for (key, value) in env.chain_tail().iter() {
            let key = key.resolve();
            if key.starts_with(crate::env::BLOCK_LEXICAL_SUB_PREFIX)
                || self.module.should_hide_from_my_global_stash(&key)
            {
                continue;
            }
            entries.insert(Self::add_sigil_prefix(&key), value.clone());
        }
        self.add_caller_scope_routines(&mut entries, depth);
        entries
    }

    /// Set a variable through the $CALLER:: chain.
    pub(crate) fn set_caller_var(
        &mut self,
        name: &str,
        depth: usize,
        value: Value,
    ) -> Result<(), RuntimeError> {
        let stack_len = self.callframe_stack.len();
        if depth > stack_len {
            return Err(RuntimeError::new(format!(
                "Cannot access caller variable '${name}' — not enough caller frames"
            )));
        }
        // A name the frame does not have reads Nil, which holds no container.
        if depth > 0
            && !matches!(name, "_" | "/" | "!")
            && matches!(self.caller_frame_var(name, depth, true, true), Ok(None))
            // A program that only writes through `CALLER::` leaves the frame's
            // slots out of its env.
            && !self
                .calling_frame_local_names(&self.callframe_stack[stack_len - depth])
                .is_some_and(|locals| locals.iter().any(|sym| sym.with_str(|s| s == name)))
        {
            return Err(RuntimeError::new("Cannot modify an immutable Nil value"));
        }
        if !self.is_var_dynamic_in(&self.callframe_stack[stack_len - depth].env, name)
            || self.caller_topic_is_not_dynamic(name)
        {
            return Err(crate::runtime::utils::caller_not_dynamic_error(name));
        }
        if name == "_" && depth == 1 {
            // `$CALLER::_ = v` / `$CALLER::_++`: the caller's topic, which
            // the return-time writeback deliberately skips (each routine has
            // its own `$_`), and which is not the callee's own `$_` either.
            self.write_caller_topic(value);
            return Ok(());
        }
        let idx = stack_len - depth;
        self.callframe_stack[idx].env.insert(name.to_string(), value.clone());
        // Also update current env if the variable exists there
        if self.env.contains_key(name) {
            self.env.insert(name.to_string(), value);
        }
        // Single-store coherence: this write targets a *caller frame's* lexical by
        // name (`callframe(d).my.<$x> = v` / `$CALLER::x = v`). `pop_caller_env_
        // with_writeback` propagates it into the restored caller env on return, but
        // the caller's local *slot* is not refreshed when blanket reconcile is off,
        // so the caller reads the stale slot. Record the bare name so the call site
        // drains `env[name]` into that slot. Uses the caller-var list (retain-on-
        // miss) rather than the rw list, so an intervening deeper call the writer
        // makes before returning does not consume it one frame too soon. No-op when
        // no such slot exists; the default build's blanket reconcile makes it
        // redundant = byte-identical.
        self.record_caller_var_writeback(name);
        Ok(())
    }

    /// `CALLER::LEXICAL::<$x> = v`: [`Self::set_caller_var`] without the
    /// dynamic-variable requirement (`LEXICAL::` reaches any lexical).
    // Cost: O(1).
    pub(crate) fn set_caller_lexical_var(
        &mut self,
        name: &str,
        depth: usize,
        value: Value,
    ) -> Result<(), RuntimeError> {
        // The caller envs omit light/inlined call paths while each CALLER
        // component counts a semantic routine frame, so validate against
        // `routine_stack` and let the runtime-name carrier cross the physical
        // frames (the same scheme as `CALLER::<$x> := v`, `bind_stash_key`).
        if depth == 0 || depth > self.routine_stack.len() {
            return Err(RuntimeError::new(format!(
                "Cannot access caller variable '${name}' - not enough caller frames"
            )));
        }
        if name == "_" {
            self.write_caller_topic(value);
        } else {
            self.env_mut().insert(name.to_string(), value);
            self.record_runtime_name_write(name);
        }
        Ok(())
    }

    /// Write `value` into the calling routine's topic `$_`. The topic is
    /// per-frame, so a general runtime-name write would replay the callee's
    /// topic through every intervening frame; this writes directly into the
    /// current call frame's saved caller env instead, and the caller-var drain
    /// updates the caller's authoritative local slot once when this frame
    /// returns.
    // Cost: O(1).
    fn write_caller_topic(&mut self, value: Value) {
        if let Some(frame) = self.call_frames.last_mut() {
            if let Some(ValueView::ContainerRef(cell)) =
                frame.saved_env.get("_").map(Value::view)
            {
                cell.store(value);
            } else {
                frame.saved_env.insert("_".to_string(), value);
            }
            self.record_caller_var_writeback("_");
        }
    }

    /// Record a by-name env write to a caller-frame lexical (retain-on-miss list).
    /// The owning local slot may live several frames up — the writer can make an
    /// intervening deeper call before returning to the owner — so the source is
    /// retained until a frame whose `code` actually has the slot drains it (see
    /// `apply_pending_caller_var_writeback`). Use this (not
    /// `pending_rw_writeback_sources`, which is drop-on-miss / single-frame) when
    /// the write happens inside a nested callee/closure (e.g. a Proxy STORE whose
    /// referent lexical is owned by the caller of the `$proxy = v` assignment).
    pub(crate) fn record_caller_var_writeback(&mut self, name: &str) {
        let sym = Symbol::intern(name);
        if !self.coherence.pending_caller_var_writeback.contains(&sym) {
            self.coherence.pending_caller_var_writeback.insert(sym);
        }
    }

    /// [`Self::record_caller_var_writeback`] for a write whose TARGET NAME was
    /// resolved at RUN TIME (`$::($n) = v`, `::('$x') = v`, an assignment inside an
    /// `EVAL`'d snippet). Such a name is invisible to the compiler, so on top of
    /// the slot refresh it also needs its VALUE carried across each frame exit
    /// between the writer and the frame that declares the lexical — see
    /// [`SlotCoherence::pending_runtime_name_writes`](crate::runtime::slot_coherence::SlotCoherence::pending_runtime_name_writes) and `propagate_pending_caller_writes`.
    ///
    /// Plain user lexicals qualify, and so do dynamics (`$*x`): a callee's
    /// rebind (`$*x := ...`) or by-name bind (`nqp::bindlexdyn`) of a dynamic
    /// its caller declared is carried the same way to the declaring frame
    /// (ADR-12529 §3, slice 40); the op sites record only a dynamic the running
    /// code does not declare itself. A system name (`&?BLOCK`, the topic, `$/`,
    /// `__mutsu_*`) is per-frame by construction and replaying it into a caller
    /// corrupts that caller's own binding.
    pub(crate) fn record_runtime_name_write(&mut self, name: &str) {
        if !crate::env::is_plain_user_lexical(name) && !crate::env::is_dynamic_var_env_key(name) {
            return;
        }
        self.record_caller_var_writeback(name);
        if !self.coherence.pending_runtime_name_writes.iter().any(|n| n == name) {
            self.coherence.pending_runtime_name_writes.push(name.to_string());
        }
    }

    /// Collect the dynamic variables (`$*x` / `@*x` / `%*x`) visible in the
    /// current dynamic scope — the whole caller chain plus the current frame —
    /// keyed by their full `$*name` spelling. Backs the `DYNAMIC::` pseudo-stash
    /// (`DYNAMIC::<$*x>`, `DYNAMIC::<$*x>:exists`, `DYNAMIC::.keys`), which must
    /// find a dynamic bound in ANY caller — including one `:=`-bound to a value
    /// with no Scalar container (roast pseudo-6c "Bound dynamics"). Innermost
    /// frame wins: the current env overlays older callers.
    pub(crate) fn dynamic_pseudo_stash_entries(&self) -> ValueMap {
        let mut entries: ValueMap = ValueMap::default();
        // oldest caller first, current env last, so the nearest binding wins.
        let frames = self
            .caller_envs()
            .chain(std::iter::once(&self.env));
        for env in frames {
            // Chain-aware: walk this frame's WHOLE overlay-parent chain
            // (outermost tier first, nearer tiers overwriting, tombstoned
            // keys suppressed) instead of `env.iter()`, which sees only the
            // top overlay tier. Any frame that runs under a scoped overlay
            // without pushing its own caller-env entry (every compiled
            // method body, and two latent sub-side shapes -- a sub with a
            // positional param, and a frameless overlay intermediate between
            // writer and reader) otherwise hides dynamics living in its
            // parent tiers from this walk even though `Env::get()` would
            // find them. See ADR-0035 Mechanism 1 (docs/adr/0035-method-calls-observe-caller-frames.md).
            let merged = env.filtered_flat(&|_, _| true);
            // The built-in dynamics live in the per-interpreter base tier, not
            // in any env's own map (ADR-0086), and `iter()` is map-only — so
            // ask for them explicitly, before the map's entries, which shadow
            // them. Without this, `DYNAMIC::<$*OUT>` / `PROCESS::<$OUT>` would
            // stop finding what the interpreter seeded.
            for (k, v) in merged
                .visible_base_dynamics()
                .iter()
                .map(|(k, v)| (k, v))
                .chain(merged.iter())
            {
                let key = k.resolve();
                let spelled = if let Some(n) = key.strip_prefix("@*") {
                    format!("@*{n}")
                } else if let Some(n) = key.strip_prefix("%*") {
                    format!("%*{n}")
                } else if let Some(n) = key.strip_prefix('*') {
                    format!("$*{n}")
                } else {
                    continue;
                };
                entries.insert(spelled, v.clone().into_deref());
            }
        }
        entries
    }

    /// The `PROCESS::` stash's entries: the process-level dynamics, keyed by
    /// their stash spelling (`$OUT`, `@ARGS`, `%ENV`). That is the
    /// interpreter-seeded base tier, every binding a caller frame made without
    /// declaring it lexically (`$*OUT = $fh`), and the durable
    /// `PROCESS::<$name> = ...` installs -- but never a frame's own
    /// `my $*OUT`, which shadows the process value only for `$*OUT` lookups
    /// (Tee reads `PROCESS::<$OUT>` while a caller holds `my $*OUT`).
    // Cost: O(f * e), f = caller frames, e = entries of a frame's env chain.
    pub(crate) fn process_stash_entries(&self) -> ValueMap {
        fn stash_key(env_key: &str) -> Option<String> {
            if let Some(n) = env_key.strip_prefix("@*") {
                Some(format!("@{n}"))
            } else if let Some(n) = env_key.strip_prefix("%*") {
                Some(format!("%{n}"))
            } else if let Some(n) = env_key.strip_prefix("&*") {
                Some(format!("&{n}"))
            } else {
                env_key.strip_prefix('*').map(|n| format!("${n}"))
            }
        }
        let mut entries: ValueMap = ValueMap::default();
        if let Some(base) = self.env.dyn_base() {
            for (k, v) in base.iter() {
                if let Some(key) = stash_key(k.as_str()) {
                    entries.insert(key, v.clone().into_deref());
                }
            }
        }
        let frames = self
            .caller_envs()
            .chain(std::iter::once(&self.env));
        for env in frames {
            let merged = env.filtered_flat(&|_, _| true);
            for (k, v) in merged.iter() {
                let env_key = k.resolve();
                let Some(key) = stash_key(&env_key) else {
                    continue;
                };
                if merged
                    .contains_key(crate::meta_ns::MetaNs::LexicalDynamic.str_key_for_str(&env_key))
                {
                    continue;
                }
                entries.insert(key, v.clone().into_deref());
            }
        }
        // The process-level routines rakudo installs (`&*chdir`).
        for name in crate::runtime::process_routines::PROCESS_ROUTINES {
            entries
                .entry(format!("&{name}"))
                .or_insert_with(|| self.resolve_code_var(&format!("*{name}")));
        }
        for (env_key, v) in self.lexicals.process_dynamics.entries() {
            if let Some(key) = stash_key(&env_key) {
                entries.insert(key, v.clone().into_deref());
            }
        }
        entries
    }

    /// The client of the running code: the code that called into it, as
    /// `CLIENT::` names it. `own_file` is the running code's own unit. A
    /// light call pushes no routine frame, so the frames of that unit, the
    /// running routine's included when it has one, are skipped by their
    /// declaring file; the first frame declared elsewhere is the client, and
    /// its unit's language revision is what `CORE-SETTING-REV` reports. With
    /// no such frame the client is the mainline (`GLOBAL`, the revision of
    /// the file that made the outermost call). Returns the client's package
    /// and revision letter.
    /// The fallback of `client_code` (`vm_client_code`), for code with no
    /// recorded package or a call chain that ends before the client.
    // Cost: O(f), f = routine frames, plus one revision-table probe.
    pub(crate) fn client_frame(&self, own_file: Option<Symbol>) -> (Symbol, char) {
        let frames: &[crate::runtime::RoutineFrame] = &self.routine_stack;
        let revision_of = Self::unit_revision_letter;
        let declared_in = |frame: &crate::runtime::RoutineFrame| frame.def_file.or(frame.file);
        match frames
            .iter()
            .rev()
            .find(|frame| own_file.is_none_or(|own| declared_in(frame) != Some(own)))
        {
            Some(client) => (
                client.package,
                revision_of(declared_in(client)).unwrap_or_else(|| self.running_revision_letter()),
            ),
            None => (
                crate::symbol::wk::global_package(),
                revision_of(frames.first().and_then(|frame| frame.file).or(own_file))
                    .unwrap_or_else(|| self.running_revision_letter()),
            ),
        }
    }

    /// The letter of the language revision the unit `file` is compiled
    /// under (`d` for `6.d`), when it recorded one.
    // Cost: O(1), one revision-table probe.
    pub(crate) fn unit_revision_letter(file: Option<Symbol>) -> Option<char> {
        file.and_then(crate::parser::unit_revisions::unit_language_revision)
            .and_then(|version| {
                version
                    .as_str()
                    .strip_prefix("6.")
                    .and_then(|r| r.chars().next())
            })
    }

    /// The letter of the language revision the running code is under.
    // Cost: O(1).
    pub(crate) fn running_revision_letter(&self) -> char {
        ['e', 'd', 'c']
            .into_iter()
            .find(|r| crate::parser::current_language_version_starts_with(&format!("6.{r}")))
            .unwrap_or('d')
    }

    /// The `GLOBAL::<$x> = ...` stores of the dynamic chain, keyed as the
    /// `$*x` they are a 6.e fallback for: such a store keeps the qualified
    /// spelling in the scope that ran it, which may be any frame of the chain.
    // Cost: O(f * e), f = caller frames, e = entries of a frame's env chain.
    pub(crate) fn global_qualified_dynamics(&self) -> Vec<(String, Value)> {
        let mut qualified: Vec<(String, Value)> = Vec::new();
        let frames = self
            .caller_envs()
            .chain(std::iter::once(&self.env));
        for env in frames {
            for (key, value) in env.flattened().iter() {
                let key = key.resolve();
                let (sigil, rest) = match key.chars().next() {
                    Some(c @ ('@' | '%')) => (c, &key[1..]),
                    _ => ('$', key.as_str()),
                };
                if let Some(bare) = rest.strip_prefix("GLOBAL::")
                    && bare.starts_with(|c: char| c.is_alphabetic() || c == '_')
                    && !crate::qualified::is_qualified_str(bare)
                {
                    qualified.push((format!("{sigil}*{bare}"), value.clone()));
                }
            }
        }
        qualified
    }

    /// Store `value` under the qualified env key `key` (`GLOBAL::x`) in the
    /// nearest frame of the dynamic chain that holds it, as the store that
    /// put it there did. Returns whether some frame held it.
    // Cost: O(f), f = caller frames, one env probe each.
    pub(crate) fn set_in_holding_frame(&mut self, key: &str, value: Value) -> bool {
        if self.env.contains_key(key) {
            self.env.insert(key.to_string(), value);
            return true;
        }
        for env in self.callframe_stack.iter_mut().map(|e| &mut e.env).rev() {
            if env.contains_key(key) {
                env.insert(key.to_string(), value);
                return true;
            }
        }
        false
    }

    /// Look up a variable through $DYNAMIC:: — searches the entire caller stack.
    pub(crate) fn get_dynamic_var(&self, name: &str) -> Result<Value, RuntimeError> {
        // Search from the most recent caller to the oldest
        for env in self.caller_envs().rev() {
            if let Some(val) = env.get(name)
                && self.is_var_dynamic_in(env, name)
            {
                return Ok(val.deref_container());
            }
        }
        // Also check current env
        if let Some(val) = self.env.get(name)
            && self.is_var_dynamic_in(&self.env, name)
        {
            return Ok(val.deref_container());
        }
        Err(RuntimeError::new(format!(
            "Cannot find dynamic variable '${name}'"
        )))
    }

    /// Bind a caller variable to a local variable ($CALLER::target := $source).
    /// This creates an alias so that future reads/writes of target go through source.
    pub(crate) fn bind_caller_var(
        &mut self,
        target_name: &str,
        source_name: &str,
        depth: usize,
    ) -> Result<(), RuntimeError> {
        let stack_len = self.callframe_stack.len();
        if depth > stack_len {
            return Err(RuntimeError::new(format!(
                "Cannot access caller variable '${target_name}' — not enough caller frames"
            )));
        }
        // The caller's own `$_` is not dynamic, but a bind reaches it
        // (`$CALLER::_ := $v`), as `CALLER::<$_> := $v` does (#18988).
        if target_name == "_" && depth == 1 {
            let source_val = self.env.get(source_name).cloned().unwrap_or(Value::NIL);
            self.bind_caller_implicit_lexical("_", source_val);
            return Ok(());
        }
        let target_env = match depth {
            0 => &self.env,
            _ => &self.callframe_stack[stack_len - depth].env,
        };
        if !self.is_var_dynamic_in(target_env, target_name) {
            return Err(RuntimeError::new(format!(
                "Cannot access '${target_name}' through CALLER, because it is not declared as dynamic"
            )));
        }
        // Copy the current value to the caller env and set up the binding alias
        let source_val = self.env.get(source_name).cloned().unwrap_or(Value::NIL);
        let idx = stack_len - depth;
        self.callframe_stack[idx].env.insert(target_name.to_string(), source_val.clone());
        // Set up binding alias so reads of target_name resolve to source_name
        // (latched process-wide: the Tier B inline GetLocal fast path relies
        // on a zero counter to skip resolve_binding — see CALLER_VAR_BINDS).
        crate::vm::vm_jit::note_caller_var_binding();
        self.lexicals
            .var_bindings
            .insert(target_name.to_string(), source_name.to_string());
        // Also update current env
        self.env.insert(target_name.to_string(), source_val);
        Ok(())
    }



}

impl crate::runtime::lexical_state::LexicalState {
    /// Save and clear var_bindings, returning the saved state.
    pub(crate) fn take_var_bindings(&mut self) -> HashMap<String, String> {
        std::mem::take(&mut self.var_bindings)
    }

    /// Restore previously saved var_bindings.
    pub(crate) fn restore_var_bindings(&mut self, bindings: HashMap<String, String>) {
        self.var_bindings = bindings;
    }
}

impl crate::runtime::lexical_state::LexicalState {
    /// Resolve a variable name through bindings (follow aliases).
    pub(crate) fn resolve_binding(&self, name: &str) -> Option<&str> {
        // Empty-map fast exit: this runs on every GetLocal, and the common
        // program never creates a `$CALLER::x := ...` binding.
        if self.var_bindings.is_empty() {
            return None;
        }
        self.var_bindings.get(name).map(|s| s.as_str())
    }
}
