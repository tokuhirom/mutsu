use super::*;
use crate::symbol::Symbol;

// The for-loop spec now lives in `opcode.rs` (the `OpCode::ForLoop` payload is
// `Box<ForLoopSpec>`, so the VM borrows it directly instead of cloning fields).
pub(super) use crate::opcode::ForLoopSpec;

pub(super) struct WhileLoopSpec {
    pub(super) cond_end: u32,
    pub(super) body_end: u32,
    pub(super) label: Option<String>,
    pub(super) collect: bool,
    pub(super) isolate_topic: bool,
    pub(super) fresh_state: bool,
}

pub(super) struct CStyleLoopSpec {
    pub(super) cond_end: u32,
    pub(super) step_start: u32,
    pub(super) body_end: u32,
    pub(super) label: Option<String>,
    pub(super) collect: bool,
}

impl Interpreter {
    fn control_signal_topic_value(signal: &RuntimeError) -> Option<Value> {
        // User-defined classes doing X::Control carry their original
        // exception instance. Surface it directly so CONTROL blocks see the
        // real type rather than a generic CX::Done wrapper.
        if signal.is_done()
            && let Some(ex) = signal.exception.as_ref()
        {
            return Some((**ex).clone());
        }
        let class_name = if signal.is_last() {
            Some("CX::Last")
        } else if signal.is_next() {
            Some("CX::Next")
        } else if signal.is_redo() {
            Some("CX::Redo")
        } else if signal.is_proceed() {
            Some("CX::Proceed")
        } else if signal.is_any_succeed() {
            Some("CX::Succeed")
        } else if signal.is_warn() {
            Some("CX::Warn")
        } else if signal.is_take() {
            Some("CX::Take")
        } else if signal.is_emit() {
            Some("CX::Emit")
        } else if signal.is_done() || signal.is_react_done() {
            Some("CX::Done")
        } else if signal.is_return() || signal.is_fail() {
            Some("CX::Return")
        } else {
            None
        }?;

        let mut attrs = std::collections::HashMap::new();
        // `warn` appends a "\n  in ..." (sub, method or block) location annotation to its
        // message for the default uncaught-warn printer. When a CONTROL
        // block observes the CX::Warn, `.message` should be just the user
        // text without the location, so strip the appended suffix.
        let message_text = if signal.is_warn() {
            signal
                .message
                .rsplit_once("\n  in ")
                .map(|(user, _)| user.to_string())
                .unwrap_or_else(|| signal.message.to_string())
        } else {
            // `<next control exception>`: the signal's own text is what it says
            // when nothing consumes it (`take without gather`).
            crate::value::exception_message::control_text(class_name).unwrap_or_default()
        };
        attrs.insert("message".to_string(), Value::str(message_text));
        if let Some(label) = signal.label.as_ref() {
            attrs.insert("label".to_string(), Value::str(label.clone()));
        }
        Some(Value::make_instance(Symbol::intern(class_name), attrs))
    }

    /// The topic a `CONTROL` handler gets for `signal`, with its backtrace
    /// (#24273).
    // Cost: O(1) amortized; the backtrace renders only when read.
    pub(crate) fn control_signal_topic(&self, signal: &RuntimeError) -> Option<Value> {
        let topic = Self::control_signal_topic_value(signal)?;
        let raised_by: &[&'static str] = if signal.is_done() && signal.exception.is_some() {
            // The user's own exception, which has the backtrace of its `.throw`.
            return Some(topic);
        } else if signal.is_warn() {
            &["warn"]
        } else if signal.is_take() {
            &["take"]
        } else if signal.is_emit() {
            &["emit"]
        } else if signal.is_done() || signal.is_react_done() {
            &["THROW-NIL", "done"]
        } else if signal.is_proceed() {
            &["THROW-NIL", "proceed"]
        } else if signal.is_any_succeed() {
            &["THROW", "succeed"]
        } else {
            // Rakudo records no frames for `next`, `last`, `redo`, `return`.
            Self::attach_empty_backtrace(&topic);
            return Some(topic);
        };
        // The frames of a signal that has unwound were noted as it was raised.
        let raised_at = (raised_by.len() > 1)
            .then(|| self.control.raised_at.clone())
            .flatten();
        Self::attach_capture_to_exception(&topic, raised_by, || {
            raised_at.unwrap_or_else(|| self.capture_backtrace())
        });
        Some(topic)
    }

    /// Pop the loop-body declaration scope pushed by `push_loop_local_scope` and
    /// restore the env entries for loop-body-local `my` names to the values they
    /// shadowed before the loop (or remove names that did not exist before). This
    /// stops a block-local `my $x` inside the loop body from leaking its
    /// last-iteration value into — or clobbering an enclosing same-named — outer
    /// binding (the name-keyed env half of the dual store). The compiler already
    /// gave a shadowing declaration a fresh slot, so the slot half is isolated;
    /// any outer slot sharing the name re-syncs from the restored env on next read.
    pub(super) fn pop_loop_local_scope(&mut self, code: &CompiledCode) {
        self.pop_loop_local_scope_impl(code, true);
    }

    /// Drop the loop-body declaration scope because a gather coroutine is
    /// SUSPENDING inside the loop, not leaving it. The loop op is re-entered on
    /// resume, so the body-local `my` names must keep their current values: the
    /// scope's saved "shadowed" values are the previous iteration's own
    /// bindings, and restoring them here rolled `my $k = 0; ... $k++` of an
    /// inner loop back to a stale value (#17019).
    /// `loop_ip` is the loop's op.
    // Cost: O(d), d = the names the scope declared.
    pub(super) fn suspend_loop_local_scope(&mut self, code: &CompiledCode, loop_ip: usize) {
        self.keep_loop_scope_dynamics(code, loop_ip);
        self.pop_loop_local_scope_impl(code, false);
    }

    /// Leave a scope that declared the names of `prior_marks`: each is as
    /// readonly as it was before the scope declared it, and a slot of the scope
    /// that still holds a readonly binding (`my $x := 3`) keeps the value alone,
    /// for a `LAST` of the loop, so a later write of an enclosing frame's `$x`
    /// is not checked against it.
    /// A slot that `is_enclosing` is of a variable the scope hid, which keeps
    /// its binding (`my \e = Any; { my \e = $x }; e<a> = 9`).
    /// A scope that only suspends (`leaves` false) goes on with its slots.
    // Cost: O(m) calls of `is_enclosing`, m = the names (each has one slot,
    // almost always).
    pub(super) fn restore_prior_marks(
        &mut self,
        code: &CompiledCode,
        prior_marks: &[(Symbol, Option<crate::ast::ReadonlyKind>)],
        leaves: bool,
        is_enclosing: impl Fn(Symbol, u32) -> bool,
    ) {
        for &(sym, kind) in prior_marks {
            match kind {
                Some(kind) => self.lexicals.mark_readonly_sym_with(sym, kind),
                None => {
                    self.lexicals.unmark_readonly_sym(sym);
                    let slots = if leaves {
                        code.local_slots_of(sym)
                    } else {
                        &[]
                    };
                    for &slot in slots {
                        if !is_enclosing(sym, slot)
                            && let Some(binding) = self.locals.get_mut(slot as usize)
                            && matches!(
                                binding.view(),
                                ValueView::ContainerRef(cell)
                                    if matches!(cell.binding_decision(), Some(Some(_)))
                            )
                        {
                            *binding = binding.deref_container();
                        }
                    }
                }
            }
        }
    }

    fn pop_loop_local_scope_impl(&mut self, code: &CompiledCode, restore: bool) {
        // `readonly_vars` is keyed by bare name: a `my $x := value` in the
        // body marked that name readonly, which must not outlive the body and
        // refuse a later assignment to an enclosing `my $x`. A bare block
        // drops the marks of its declarations the same way
        // (`exec_block_scope_op`); a name the enclosing scope already had
        // readonly gets its mark back (`LoopLocals::prior_marks`).
        let mut shadowed_slots = Vec::new();
        if let Some(declared) = self.topic_state.loop_local_vars.last_mut() {
            let prior_marks = std::mem::take(&mut declared.prior_marks);
            shadowed_slots = std::mem::take(&mut declared.shadowed_slots);
            // The hidden variable's slot and those of variables further out
            // come before the scope's own.
            self.restore_prior_marks(code, &prior_marks, restore, |sym, slot| {
                shadowed_slots.iter().any(|&(name, hidden)| {
                    name == sym
                        && hidden != crate::runtime::topic_state::LoopLocals::NO_SLOT
                        && slot <= hidden
                })
            });
        }
        let mut hides_since = None;
        let mut uncovers = Vec::new();
        if let Some(scope) = self.topic_state.loop_local_vars.pop() {
            self.topic_state.loop_cond_active = scope.opened_in_condition;
            hides_since = scope.hides_since;
            uncovers = scope.uncovers;
        }
        self.topic_state.active_loop_param_names.pop();
        self.topic_state.active_loop_rw_param_names.pop();
        if let Some(saved) = self.topic_state.loop_local_saved_env.pop() {
            if !restore {
                return;
            }
            for (name_sym, val) in saved {
                // A `None` entry is a body-local `my` that shadowed NOTHING: the
                // name did not exist before the loop, so the block's exit must
                // take it away again rather than leave the last iteration's value
                // behind as an enclosing-scope env key. There is no outer slot to
                // restore in that case (the compiler gave the declaration its own
                // slot, which the next entry to the block re-initialises), so the
                // slot pass below is skipped too.
                // A dynamic (`my $*OUT`) lives under two spellings (`*OUT` and
                // `$*OUT`) that `say` / `put` and `$*OUT` reads pick between,
                // and a declaration writes both: the restore must take both
                // back, or the body's value outlives it (#16193).
                let twin = crate::runtime::utils::twigil_dynamic_alias(name_sym.as_str());
                let Some(mut val) = val else {
                    if uncovers.contains(&name_sym) {
                        self.env_mut().remove_overlay_sym(name_sym);
                        continue;
                    }
                    self.env_mut().remove_sym(name_sym);
                    if let Some(twin) = twin {
                        self.env_mut().remove(&twin);
                    }
                    continue;
                };
                // The scope's declaration says which enclosing variable it
                // shadows when it has a slot here; the name's other slots are
                // further enclosing variables, that `$OUTER::OUTER::x` reads.
                let shadowed = shadowed_slots
                    .iter()
                    .find(|(name, _)| *name == name_sym)
                    .map(|(_, slot)| slot);
                let slots = match shadowed {
                    Some(slot) => std::slice::from_ref(slot),
                    None => code.local_slots_of(name_sym),
                };
                // A `CATCH` or `CONTROL` that ran while this scope was open wrote
                // the hidden variable straight into its slot.
                if let Some(since) = hides_since
                    && let Some(&slot) = slots
                        .iter()
                        .find(|&&slot| self.handler_wrote_slot_since(slot as usize, since))
                {
                    val = self.locals[slot as usize].clone();
                }
                if let Some(twin) = twin {
                    self.env_mut().insert(twin, val.clone());
                }
                // `Some` means the name shadowed an existing outer binding
                // (recorded in exec_set_local_op), so restoring the captured value
                // re-exposes the outer `$x` clobbered by the loop body's `my $x`.
                // The key existed when it was saved, so `note_env_key` has
                // already latched it.
                self.env_mut().insert_sym(name_sym, val.clone());
                // An env entry without a value: the variable has its value in
                // its slot only, which the scope did not touch (#25706).
                if val.is_nil() {
                    continue;
                }
                // Restore the local slot too: loop bodies mark every local
                // `needs_env_sync`, so the shadowing `my` wrote the outer var's
                // shared slot. `GetLocal`'s fast path returns a non-Nil slot value
                // without consulting env, so an env-only restore would still read
                // the stale last-iteration value. Mirror the restored value into
                // every slot carrying this name.
                for &slot in slots {
                    // A `state` variable's slot is no other variable's.
                    if code
                        .state_locals
                        .iter()
                        .any(|(state, _)| *state == slot as usize)
                    {
                        continue;
                    }
                    if let Some(local) = self.locals.get_mut(slot as usize) {
                        *local = val.clone();
                    }
                }
            }
        }
    }

    /// Run an `if`/`unless`/`else` branch body that declares a block-local `my`
    /// under the loop bodies' shadow-only restore (see `push_loop_local_scope` /
    /// `pop_loop_local_scope`). This fixes the body-local `my` *clobber*
    /// (`my $x=99; if c { my $x=5 }; say $x` must print `99`, not `5`) without
    /// the full env restore of `BlockScope` — which would also revert a `:=`
    /// binding the branch makes to an *outer* variable (the regression that sent
    /// the if/else case to Slice 3b). The branch runs once, so reusing the
    /// per-iteration `owned_captures`/box-on-capture machinery is harmless and
    /// keeps closure capture of the branch-local correct.
    // Cost: O(w + d) per execution plus the body, w = names the branch wrote by
    // name (its block tier), d = names it declared (the branch's declaration
    // facts are computed once per chunk, `block_range_facts`).
    pub(super) fn exec_block_local_scope_op(
        &mut self,
        code: &CompiledCode,
        body_end: u32,
        succeed_boundary: bool,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let body_start = *ip + 1;
        let body_end = body_end as usize;
        // The slots the branch's own declarations own (see the matching
        // comment in `exec_block_scope_op`), and its `state` slots. A `state`
        // declaration inside this branch is NOT a block-local `my`: its storage
        // (the state store's shared cell) outlives the block, and the
        // frame-exit `sync_state_locals` persists the slot/env value back
        // through that cell. Treating it as a fresh block-local wiped it — the
        // exit cleanup below removed the env entry and Nil'd the slot, so the
        // sync wrote Nil THROUGH the shared cell and every iteration of
        // `{ state $n = 0; $n = $n + 1 } for 1..3` restarted from Nil (1 1 1
        // instead of 1 2 3). Exclude state slots from both cleanups. Both sets
        // are computed once per chunk, not scanned per entry (#9170).
        let facts = code.block_range_facts(*ip, body_end);
        let owned_slots = &facts.owned_slots;
        let state_slots = &facts.state_slots;
        // A suspended lazy-gather pull re-enters the branch where it stopped,
        // as it does a bare block (`exec_block_scope_op`).
        let resume_ip = self.async_state.take_try_catch_gather_resume(code, *ip);
        // A branch is a block, so a `sub` it declares is lexical to it: take
        // the routine registry back on exit, as `OpCode::BlockScope` and
        // `DoBlockExpr`'s `scope_routines` do, and raise `block_scope_depth`
        // so a closure escaping the branch still reaches the routine (#21848).
        let routine_snapshot = facts
            .declares_routines
            .then(|| self.open_routine_region(code, *ip, resume_ip.is_some()));
        if routine_snapshot.is_some() {
            self.push_block_scope_depth();
        }
        // Snapshot the env keys present before the branch runs so that on exit
        // we can tell a *fresh* block-local `my` (no outer binding of that name)
        // apart from one that merely *shadows* an existing outer binding (which
        // `pop_loop_local_scope` already restores). Cheap relative to a full
        // `BlockScope` env restore and only paid when the branch declares a
        // block-local. The env is Symbol-keyed, so the snapshot is a set of
        // `Copy` u32s — no per-key String allocation.
        //
        // We do NOT snapshot the whole `locals` vec: a fresh (non-shadow) block
        // declaration gets its own shadow slot, and that slot's pre-branch value
        // is provably `Nil` (`locals` is initialised to `Value::NIL` and nothing
        // but this declaration ever writes its unique slot — so the reset below
        // that Nils it on exit keeps the pre-branch value Nil by induction across
        // repeated runs / loop iterations). Resetting to `Nil` is therefore
        // identical to restoring a snapshotted pre-branch value, at O(declared)
        // instead of an O(locals) clone. This is the lexical-slot endgame's
        // targeted-reset technique (docs/archive/lexical-scope-slot-campaign.md §1.3).
        //
        // That snapshot is no longer a copy of every visible key (O(v), #9170):
        // the branch runs over a block tier of its own, so "had before" is asked
        // of the untouched entry env for just the names the branch declared.
        let block_tier = self.open_block_env_tier();
        let stack_base = self.stack.len();
        let saved_when_matched = self.topic_state.when_matched();
        self.topic_state
            .push_loop_local_scope(Default::default(), Default::default());
        // Track `my` declarations made directly in this branch.
        self.lexicals
            .block_declared_vars
            .push(crate::runtime::NameSet::default());
        let res = match resume_ip {
            Some(at) => {
                self.reenter_suspended_block(code, &facts);
                self.as_resumable_construct(|vm| vm.run_range(code, at, body_end, compiled_fns))
            }
            None => self.as_resumable_construct(|vm| {
                vm.run_range(code, body_start, body_end, compiled_fns)
            }),
        };
        let suspension = match &res {
            Err(e) => self.block_suspension(e, code, stack_base, &facts),
            Ok(()) => None,
        };
        // A `when`/`default` succeed exits its innermost enclosing block — this
        // one, when the `when` sits in a bare block / branch body rather than
        // directly in a `given` (`given 5 { { when Int {...} }; say "after" }`
        // prints "after" in raku). Statement position: absorb without leaving a
        // value on the stack.
        //
        // Only when this scope is itself the boundary, though. Wrapping a
        // `when`/`default`/`given` *body* (which happens as soon as the body
        // declares a `my`) must let the signal through: it carries the value the
        // enclosing `When`/`Default`/`Given` op yields, and swallowing it here
        // silently turned `when 'x' { my $d = ...; ...; when Int { 'A' } }` into
        // Nil.
        let res = match res {
            Err(e) if succeed_boundary && e.is_succeed() => {
                self.stack.truncate(stack_base);
                // Reset the match flag too: an enclosing `given` breaks its body
                // on it after every op (see `exec_do_block_expr_op`'s twin).
                loan_env!(self, topic_state.set_when_matched(saved_when_matched));
                Ok(())
            }
            other => other,
        };
        let block_declared = self.lexicals.block_declared_vars.pop().unwrap_or_default();
        // Fold the branch's writes back into the enclosing env. Everything the
        // branch wrote by name stays (this scope only takes back fresh `my`s,
        // below), and a removal of an enclosing binding is a removal there too.
        let closed = self.close_block_env_tier(block_tier);
        let env_had_before: crate::runtime::NameSet = block_declared
            .iter()
            .copied()
            // The entry env's own map, as the `keys()` snapshot this replaces
            // saw it: a name only a base tier binds does not count.
            .filter(|sym| closed.base.overlay_get_sym(*sym).is_some())
            .collect();
        // The ones a tier below the entry env's own map binds, such as an
        // enclosing variable this routine captured: that binding shows again
        // once the branch's own entry goes (#23440).
        let lower_binds = |sym: Symbol| closed.base.get_sym(sym).is_some();
        let shadowed_below: Vec<(Symbol, bool)> = block_declared
            .iter()
            .filter(|sym| !env_had_before.contains(sym) && lower_binds(**sym))
            .map(|&sym| {
                let record = crate::runtime::runtime_var_meta::type_meta_key_for_sym(sym);
                (sym, lower_binds(record))
            })
            .collect();
        match closed.writes {
            super::vm_block_env::BlockWrites::Tier(overlay) => {
                let mut env = closed.base;
                // A name the branch declared owns its type record for the
                // branch only: the declaration's write (`my Int $x`) or
                // removal (an untyped `my $x`) of `__mutsu_type::x` must not
                // reach an enclosing same-named variable (#21717).
                // The readonly marker of a term the branch declared goes with
                // it in the same way (#25627).
                let marks_terms = crate::env::sigilless_readonly_keys_possible();
                let declared_record = |k: &Symbol| {
                    k.shadow_meta_subject().is_some_and(|subject| {
                        block_declared.contains(&subject)
                            && crate::runtime::runtime_var_meta::type_meta_key_for_sym(subject)
                                == *k
                    }) || marks_terms
                        && k.with_str(|key| {
                            key.strip_prefix(crate::meta_ns::MetaNs::SigillessReadonly.prefix())
                                .is_some_and(|term| block_declared.contains(&Symbol::intern(term)))
                        })
                };
                for (k, v) in overlay.iter() {
                    if !declared_record(k) {
                        env.insert_sym(*k, v.clone());
                    }
                }
                for k in closed.removed.iter().flatten() {
                    if !declared_record(k) {
                        env.remove_sym(*k);
                    }
                }
                *self.env_mut() = env;
            }
            // The body replaced the env wholesale (or no tier was opened): it is
            // the result, exactly as before tiers existed.
            super::vm_block_env::BlockWrites::Whole(current) => {
                *self.env_mut() = current;
            }
        }
        // Capture any active `given`/`with` pointy-topic parameter's final
        // value from its own owned slot, BEFORE any scope-exit restoration
        // below can touch it — `pop_loop_local_scope` right below restores a
        // SHADOWED outer binding's value into the very same slot when the
        // pointy param's name collides with an outer variable, which would
        // otherwise overwrite the value this reads. See
        // `given_pointy_capture_slots`'s doc comment for why this is unconditional
        // (not gated on `block_declared`/`env_had_before`/`state_slots`
        // below, which decide RESET behavior, not whether a read is safe) and
        // keyed by exact slot rather than by name.
        if !self.topic_state.given_pointy_capture_slots.is_empty() {
            for &slot in owned_slots {
                if let Some(pos) = self
                    .topic_state
                    .given_pointy_capture_slots
                    .iter()
                    .position(|&s| s == slot)
                    && let Some(entry) = self.topic_state.given_pointy_captured.get_mut(pos)
                {
                    *entry = Some(self.locals[slot].clone().into_deref());
                }
            }
        }
        // Restore shadowed outer bindings on every exit path (including errors
        // such as `next`/`last`/`return`/exceptions) so the scope stays balanced.
        self.pop_loop_local_scope(code);
        if let Some(snapshot) = routine_snapshot {
            self.pop_block_scope_depth();
            self.close_routine_region(code, *ip, snapshot, suspension.is_some());
        }
        // A branch is its own lexical scope: a `my $x` declared inside it that
        // does NOT shadow an outer binding must not leak out (Raku semantics).
        // `pop_loop_local_scope` only restores names that shadowed an existing
        // outer binding, so remove the fresh declarations here, resetting their
        // env entry and frame slot to the pre-branch state.
        for sym in &block_declared {
            // `our`/dynamic/package-qualified names have their own scoping and
            // must persist; only plain lexicals were recorded as block-local.
            if env_had_before.contains(sym) {
                continue;
            }
            // A `state` variable's env/slot mirror the shared state cell; see
            // the `state_slots` comment above.
            if !state_slots.is_empty()
                && state_slots
                    .iter()
                    .any(|&idx| code.local_sym(idx) == Some(*sym))
            {
                continue;
            }
            let below = shadowed_below.iter().find(|(name, _)| name == sym);
            if below.is_some() {
                self.env_mut().unshadow_sym(*sym);
            } else {
                self.env_mut().remove_sym(*sym);
            }
            // ADR-0042 slice 1 step 4: also strip the env-scoped
            // type-constraint metadata key (`__mutsu_type::<name>`; a key
            // type travels on the hash itself, #21148) so a block-local typed
            // declaration — now including `@`/`%` containers, since slice 1
            // step 3 stopped excluding them from the scoped opcode — does not
            // leak its constraint onto a same-named variable read after this
            // branch exits. Mirrors the prefix-stripping restore
            // `exec_block_scope_op` already does for genuine `{ ... }`
            // blocks.
            let record = crate::runtime::runtime_var_meta::type_meta_key_for_sym(*sym);
            if below.is_some_and(|&(_, record_below)| record_below) {
                self.env_mut().unshadow_sym(record);
            } else {
                self.env_mut().remove_sym(record);
            }
            for &idx in owned_slots {
                if idx < self.locals.len() && code.local_sym(idx) == Some(*sym) {
                    self.locals[idx] = Value::NIL;
                }
            }
        }
        if let Err(e) = res {
            return Err(match suspension {
                Some(suspension) => {
                    self.suspend_block(code, *ip, body_end, e, suspension, &block_declared)
                }
                None => e,
            });
        }
        *ip = body_end;
        Ok(())
    }

    /// Run a block body that lexically contains a top-level `when`/`default`,
    /// absorbing the succeed signal a matched `when` raises (see
    /// `OpCode::SucceedBarrier`). Raku unwinds such a succeed only as far as the
    /// innermost block that *contains* the `when` statement, so an `if` branch, a
    /// bare block or a loop body around it resumes right after that block instead
    /// of terminating the enclosing `given`/`with`.
    ///
    /// Deliberately does no scoping of its own: it wraps the body the ordinary
    /// compile path already emitted (including whatever `BlockScope` /
    /// `BlockLocalScope` that path chose), so it costs one dispatch and no env
    /// bookkeeping.
    pub(super) fn exec_succeed_barrier_op(
        &mut self,
        code: &CompiledCode,
        body_end: u32,
        has_value: bool,
        reach: crate::opcode::SucceedReach,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        use crate::opcode::SucceedReach;
        // No unit read so far can raise a `succeed` outside of a clause: the
        // body runs in this dispatch loop, as if the op were not there.
        if matches!(reach, SucceedReach::CallsOnly | SucceedReach::CallsOfBody)
            && !crate::parser::succeed_latch::succeed_observed()
        {
            *ip += 1;
            return Ok(());
        }
        let barrier_ip = *ip;
        let body_end = body_end as usize;
        let stack_base = self.stack.len();
        let saved_when_matched = self.topic_state.when_matched();
        // A lazy-gather pull that suspended inside the body re-enters here and
        // continues where it stopped.
        let body_start = self
            .clause_gather_resume(code, barrier_ip)
            .unwrap_or(barrier_ip + 1);
        let result = {
            let _taker = (reach != SucceedReach::Clause)
                .then(crate::runtime::when_clause_depth::SucceedTakerGuard::new);
            self.as_resumable_construct(|vm| vm.run_range(code, body_start, body_end, compiled_fns))
        };
        match result {
            Err(e) if crate::vm::vm_try_catch_gather::is_suspension(&e) => {
                return Err(
                    match self.park_clause_gather_suspend(code, barrier_ip, body_end, e, stack_base)
                    {
                        Ok(e) | Err(e) => e,
                    },
                );
            }
            Err(e) if reach == SucceedReach::CallsOfBody => {
                return Err(if e.is_succeed_call() {
                    e.into_clause_succeed()
                } else {
                    e
                });
            }
            Err(mut e)
                if e.is_succeed()
                    || (matches!(reach, SucceedReach::Calls | SucceedReach::CallsOnly)
                        && e.is_succeed_call()) =>
            {
                // Drop whatever the aborted body had pushed; the clause's value
                // takes its place where the block's value is wanted.
                self.stack.truncate(stack_base);
                if has_value {
                    let value = self.take_succeed_value(&mut e, code);
                    self.stack.push(value.unwrap_or(Value::NIL));
                }
                // Reset the match flag too — an enclosing `given` breaks its body
                // on it after every op, which would skip the rest of the given
                // (the same reset `exec_do_block_expr_op` does).
                loan_env!(self, topic_state.set_when_matched(saved_when_matched));
            }
            other => other?,
        }
        *ip = body_end;
        Ok(())
    }

    /// Pop a loop condition's value and test it (ADR-8819 D2). The
    /// condition is a boolean context like `if`'s: a user `Bool` method
    /// decides it (`while self`), and a Failure tested there is handled. A
    /// plain `True` / `False`, which every comparison op leaves, is neither,
    /// so it is answered by its word alone.
    // Cost: O(1) for a plain Bool; otherwise as `eval_truthy`.
    #[inline]
    pub(super) fn pop_loop_condition(&mut self) -> bool {
        let word = self.stack.last().map(Value::nanbox_bits);
        if word == Some(Value::TRUE.nanbox_bits()) || word == Some(Value::FALSE.nanbox_bits()) {
            self.stack.pop();
            return word == Some(Value::TRUE.nanbox_bits());
        }
        Self::mark_failure_handled_on_stack(&mut self.stack);
        let cond_val = self.stack.pop().unwrap();
        self.eval_truthy(&cond_val)
    }

    pub(super) fn exec_while_loop_op(
        &mut self,
        code: &CompiledCode,
        spec: &WhileLoopSpec,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        // Condition-driven loop: a lazy-pull take limit defers its suspension
        // to this loop's iteration boundary (see `lazy_take_boundary_defer`).
        // Only the condition keeps that defer: a `take` in the body suspends
        // at the take and resumes right after it (#21421), under whatever
        // defer the enclosing construct set.
        let saved_defer = std::mem::replace(&mut self.async_state.lazy_take_boundary_defer, true);
        let mut resumed = None;
        let r = loop {
            let defer = (saved_defer, resumed);
            match self.exec_while_loop_op_inner(code, spec, ip, compiled_fns, defer) {
                // A compiled run of the loop stopped (`vm_spec_osr`): the
                // frame goes on from its parked state.
                Ok(Some(wait)) => resumed = Some(wait),
                Ok(None) => break Ok(()),
                Err(e) => break Err(e),
            }
        };
        self.async_state.lazy_take_boundary_defer = saved_defer;
        r
    }

    fn exec_while_loop_op_inner(
        &mut self,
        code: &CompiledCode,
        spec: &WhileLoopSpec,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
        (body_defer, resumed): (bool, Option<u32>),
    ) -> Result<Option<u32>, RuntimeError> {
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler =
            crate::runtime::loop_handler_depth::LoopHandlerGuard::labeled(&spec.label);
        let cond_start = *ip + 1;
        let body_start = spec.cond_end as usize;
        let loop_end = spec.body_end as usize;
        // ADR-0052 Slice 1: own a stack base and truncate to it at the end of
        // every iteration, collecting or not (see `vm_for_loop_body.rs`).
        let stack_base = self.stack.len();
        let mut collected = if spec.collect { Some(Vec::new()) } else { None };

        // When resuming a gather coroutine that suspended inside this loop, the
        // marker is consumed here; the loop's state lives in locals/env so
        // re-entering from the top (cond re-check) continues correctly.
        let mut resume_in_body = false;
        // Where the resumed iteration's body re-enters: the nested loop op the
        // suspension came from, not the top of the body (see
        // [`Interpreter::nested_loop_entry`]).
        let mut body_entry: Option<usize> = None;
        // Where the resumed condition goes on, its operands restored; its end
        // when only the test is left.
        let mut cond_entry: Option<usize> = None;
        if matches!(
            self.async_state.gather_for_loop_resume,
            Some(crate::value::ForLoopResumeState::CStyleLoop { .. })
        ) {
            // Restore the chained inner state (a loop nested in this body)
            // into the slot so the next loop op encountered resumes too.
            if let Some(crate::value::ForLoopResumeState::CStyleLoop {
                inner,
                in_body,
                site,
                resume_body_ip,
                body_stack,
            }) = self.async_state.gather_for_loop_resume.take()
            {
                resume_in_body = in_body;
                self.async_state.gather_for_loop_resume = inner.map(|b| *b);
                body_entry =
                    self.async_state
                        .nested_loop_entry(code, resume_in_body, body_start, loop_end);
                if let Some(body_ip) = self.cond_loop_resume_entry(
                    code,
                    cond_start - 1,
                    site,
                    resume_body_ip,
                    body_stack,
                ) {
                    // Inside the condition (a specialized body that stopped
                    // there), or in the body.
                    if in_body {
                        body_entry = Some(body_ip);
                    } else {
                        cond_entry = Some(body_ip);
                    }
                }
            }
        } else if spec.fresh_state && code.has_block_state() {
            // Fresh entry to the loop statement: state variables declared in
            // the body re-initialize (fresh block clone per statement
            // execution — see `reset_state_locals_in_range`). Those of the
            // condition belong to the block around the loop.
            self.reset_state_locals_in_range(code, body_start, loop_end);
        }

        // Track loop-body declarations for per-iteration closure capture
        // (owned_captures, incl. `while my $x = ...` condition declarations).
        // Balanced by pop on every exit path.
        self.topic_state
            .push_loop_local_scope(Default::default(), Default::default());
        self.resume_loop_scope_dynamics(code, cond_start - 1);
        // A DESTROY exists: the body's scalars die at each iteration end
        // (`vm_loop_body_release`), which a native kernel would skip. The
        // condition's own declarations are enclosing-scoped and stay.
        let release =
            crate::vm::vm_loop_body_release::loop_body_release_slots(code, body_start, loop_end);

        // ADR-19288 D5: a loop of closed Int/Num arithmetic runs natively from
        // this iteration boundary on; a bail reruns its iteration from here.
        #[cfg(feature = "jit")]
        let mut kernel_at: Option<u32> = release.is_none().then_some(0);
        #[cfg(feature = "jit")]
        let mut iterations: u32 = 0;
        // ADR-8819 D1: the condition and the body run natively together,
        // iteration after iteration, when nothing per iteration needs this
        // loop (the same declines as the loop kernel's, plus `collect`).
        #[cfg(feature = "jit")]
        let mut driver = super::vm_jit_while_driver::WhileDriver::new(
            release.is_none()
                && !self.in_task_root_frame(code)
                && !spec.collect
                && !spec.isolate_topic
                && code.state_locals.is_empty(),
        );
        // A kernel starts at an iteration's boundary, not where one resumes.
        #[cfg(feature = "jit")]
        if cond_entry.is_some() && kernel_at.is_some() {
            kernel_at = Some(1);
        }
        #[cfg(feature = "jit")]
        if let Some(wait) = resumed {
            kernel_at = kernel_at.and(Some(wait));
        }
        #[cfg(not(feature = "jit"))]
        let _ = resumed;
        'while_loop: loop {
            #[cfg(feature = "jit")]
            if kernel_at == Some(iterations)
                && !resume_in_body
                && body_entry.is_none()
                && !spec.collect
                && !spec.isolate_topic
            {
                let hot = iterations > 0;
                kernel_at = (!hot).then(super::vm_loop_kernel::hot_iterations);
                let shape = super::vm_loop_kernel_types::LoopShape::While {
                    cond: (cond_start, body_start),
                    body_end: loop_end,
                };
                match self.try_loop_kernel(
                    code,
                    cond_start - 1,
                    shape,
                    None,
                    (hot, !hot),
                    compiled_fns,
                ) {
                    Ok(super::vm_loop_kernel::LoopOutcome::Declined) => {
                        let range = (cond_start - 1, loop_end);
                        match self.try_loop_osr(code, range, hot, compiled_fns) {
                            Ok(super::vm_spec_osr::Osr::Declined) => {}
                            Ok(super::vm_spec_osr::Osr::Done) => break 'while_loop,
                            Ok(super::vm_spec_osr::Osr::Again { wait }) => {
                                self.pop_loop_local_scope(code);
                                return Ok(Some(wait));
                            }
                            Err(e) => {
                                self.pop_loop_local_scope(code);
                                return Err(e);
                            }
                        }
                    }
                    Ok(super::vm_loop_kernel::LoopOutcome::Done(_)) => break 'while_loop,
                    Ok(super::vm_loop_kernel::LoopOutcome::Bailed(_, wait)) => {
                        kernel_at = iterations.checked_add(1 + wait);
                    }
                    Err(e) => {
                        self.pop_loop_local_scope(code);
                        return Err(e);
                    }
                }
            }
            #[cfg(feature = "jit")]
            {
                iterations = iterations.saturating_add(1);
            }
            // Deferred lazy-pull suspension (see `gather_suspend_pending`):
            // an iteration boundary is the exact point where re-entering from
            // the condition on resume continues correctly.
            if self.gather_suspend_boundary_reached() {
                self.async_state.gather_suspend_pending = false;
                let nested = self.async_state.gather_for_loop_resume.take();
                self.async_state.gather_for_loop_resume =
                    Some(crate::value::ForLoopResumeState::CStyleLoop {
                        inner: nested.map(Box::new),
                        in_body: false,
                        site: (code.ops.as_ptr() as usize, cond_start - 1),
                        resume_body_ip: None,
                        body_stack: Vec::new(),
                    });
                self.suspend_loop_local_scope(code, cond_start - 1);
                return Err(RuntimeError::new(
                    crate::runtime::Interpreter::LAZY_GATHER_TAKE_LIMIT_SIGNAL,
                ));
            }
            // An iteration the native driver left on: its condition's or
            // its body's outcome, handled below as if it ran here.
            let mut driven_cond: Option<Result<(), RuntimeError>> = None;
            let mut driven_body: Option<Result<(), RuntimeError>> = None;
            #[cfg(feature = "jit")]
            if !resume_in_body && body_entry.is_none() && cond_entry.is_none() {
                use super::vm_jit_while_driver::Driven;
                let ranges = (cond_start, body_start, loop_end);
                let tally = (&mut iterations, kernel_at);
                let frame = (stack_base, body_defer);
                match self.drive_while(&mut driver, code, ranges, frame, tally, compiled_fns) {
                    Driven::Interpreted => {}
                    Driven::Done => break 'while_loop,
                    Driven::Yield if self.control.is_halted() => break 'while_loop,
                    Driven::Yield => continue 'while_loop,
                    Driven::Cond(r) => driven_cond = Some(r),
                    // A `while` has no step.
                    Driven::Body(r) | Driven::Step(r) => driven_body = Some(r),
                }
            }
            if std::mem::take(&mut resume_in_body) || driven_body.is_some() {
                // Resuming part-way through an iteration, or the driver ran
                // this iteration's body: its condition was already checked.
            } else {
                let cond_res = match driven_cond.take() {
                    Some(r) => r,
                    None => {
                        self.topic_state.loop_cond_active = true;
                        let start = cond_entry.take().unwrap_or(cond_start);
                        let r = self.run_range_unpolled(code, start, body_start, compiled_fns);
                        self.topic_state.loop_cond_active = false;
                        r
                    }
                };
                if let Err(e) = cond_res {
                    self.pop_loop_local_scope(code);
                    return Err(e);
                }
                if !self.pop_loop_condition() {
                    break;
                }
            }
            let topic_before_body = if spec.isolate_topic {
                Some(self.env().get("_").cloned())
            } else {
                None
            };
            'body_redo: loop {
                let body_res = match driven_body.take() {
                    Some(r) => r,
                    None => {
                        self.async_state.lazy_take_boundary_defer = body_defer;
                        let start = body_entry.take().unwrap_or(body_start);
                        let r = self.run_cond_loop_body(
                            code,
                            start..loop_end,
                            spec.collect,
                            compiled_fns,
                        );
                        self.async_state.lazy_take_boundary_defer = true;
                        r
                    }
                };
                // Sync state variables modified in this iteration so the next
                // iteration's StateVarInit sees updated values. State mutations
                // persist on every exit path (`next`/`redo`/`last`/exception),
                // not just normal completion — a `next if ++$count > 1` must
                // not roll back the increment.
                if !code.state_locals.is_empty() {
                    self.sync_state_locals_in_range(code, body_start, loop_end);
                }
                match body_res {
                    Ok(()) => {
                        if let Some(saved_topic) = &topic_before_body {
                            if let Some(v) = saved_topic.clone() {
                                self.env_mut().insert("_".to_string(), v);
                            } else {
                                self.env_mut().remove("_");
                            }
                        }
                        if let Some(ref mut coll) = collected
                            && self.stack.len() > stack_base
                        {
                            collect_loop_value(coll, self.stack.pop().unwrap());
                        }
                        self.stack.truncate(stack_base);
                        // Process pending DESTROY submethods at loop iteration boundaries,
                        // mimicking GC-like behavior so DESTROY fires during execution.
                        if let Err(e) = loan_env!(self, run_pending_instance_destroys()) {
                            self.pop_loop_local_scope(code);
                            return Err(e);
                        }
                        break 'body_redo;
                    }
                    Err(e) if e.is_succeed() => {
                        // A matched `when` abandons the body mid-range; drop what
                        // it had pushed (ADR-0052 Slice 1). The clause's value
                        // travels in the signal and IS this iteration's value.
                        self.stack.truncate(stack_base);
                        if let Some(ref mut coll) = collected
                            && let Some(v) = e.return_value.clone()
                        {
                            collect_loop_value(coll, v);
                        }
                        if let Some(saved_topic) = &topic_before_body {
                            if let Some(v) = saved_topic.clone() {
                                self.env_mut().insert("_".to_string(), v);
                            } else {
                                self.env_mut().remove("_");
                            }
                        }
                        break 'body_redo;
                    }
                    Err(e)
                        if e.is_redo()
                            && crate::vm::vm_helpers_lazy::label_matches(&e.label, &spec.label) =>
                    {
                        self.stack.truncate(stack_base);
                        if let Some(saved_topic) = &topic_before_body {
                            if let Some(v) = saved_topic.clone() {
                                self.env_mut().insert("_".to_string(), v);
                            } else {
                                self.env_mut().remove("_");
                            }
                        }
                        continue 'body_redo;
                    }
                    Err(e)
                        if e.is_leave
                            && e.leave_callable_id().is_none()
                            && e.leave_routine().is_none()
                            && crate::vm::vm_helpers_lazy::label_matches(&e.label, &spec.label) =>
                    {
                        self.stack.truncate(stack_base);
                        if let Some(v) = e.return_value {
                            if let Some(ref mut coll) = collected {
                                collect_loop_value(coll, v);
                            } else {
                                self.env_mut().insert("_".to_string(), v);
                            }
                        }
                        break 'while_loop;
                    }
                    Err(e)
                        if e.is_last()
                            && crate::vm::vm_helpers_lazy::label_matches(&e.label, &spec.label) =>
                    {
                        self.stack.truncate(stack_base);
                        collect_loop_control_value(&mut collected, e.return_value);
                        break 'while_loop;
                    }
                    Err(e)
                        if e.is_next()
                            && crate::vm::vm_helpers_lazy::label_matches(&e.label, &spec.label) =>
                    {
                        self.stack.truncate(stack_base);
                        collect_loop_control_value(&mut collected, e.return_value);
                        if let Some(saved_topic) = &topic_before_body {
                            if let Some(v) = saved_topic.clone() {
                                self.env_mut().insert("_".to_string(), v);
                            } else {
                                self.env_mut().remove("_");
                            }
                        }
                        break 'body_redo;
                    }
                    Err(e) if crate::vm::vm_try_catch_gather::is_suspension(&e) => {
                        // Gather coroutine suspend inside a `while`/`until` loop.
                        // Park a marker so the outer forcer keeps `*ip` on this
                        // loop opcode (it stays unchanged on this Err path),
                        // letting us re-enter and continue from locals/env state.
                        let mut e = e;
                        let (resume_body_ip, body_stack) = self
                            .cond_loop_take_resume(&mut e, code, stack_base, body_start, loop_end);
                        let nested = self.async_state.gather_for_loop_resume.take();
                        let in_body = nested.is_some() || resume_body_ip.is_some();
                        self.async_state.gather_for_loop_resume =
                            Some(crate::value::ForLoopResumeState::CStyleLoop {
                                inner: nested.map(Box::new),
                                in_body,
                                site: (code.ops.as_ptr() as usize, cond_start - 1),
                                resume_body_ip,
                                body_stack,
                            });
                        self.suspend_loop_local_scope(code, cond_start - 1);
                        return Err(e);
                    }
                    Err(e) => {
                        self.pop_loop_local_scope(code);
                        return Err(e);
                    }
                }
            }
            self.release_loop_body_slots(release.as_deref());
            if self.control.is_halted() {
                break;
            }
        }
        self.pop_loop_local_scope(code);
        if let Some(coll) = collected {
            self.stack.push(Value::array(coll));
        }
        *ip = loop_end;
        Ok(None)
    }
}

/// Add the value of one pass of a collecting loop. A Slip gives its elements,
/// also when a variable holds it (`my $x = slip(1, 2); $x`).
// Cost: O(1) (O(k) for a Slip, k = its elements).
pub(super) fn collect_loop_value(coll: &mut Vec<Value>, value: Value) {
    match value.view() {
        ValueView::Slip(items) => coll.extend(items.iter().cloned()),
        ValueView::ContainerRef(cell)
            if cell
                .lock()
                .is_ok_and(|held| matches!(held.view(), ValueView::Slip(_))) =>
        {
            collect_loop_value(coll, value.deref_container());
        }
        // An element that does not exist yet: a container that the first write
        // creates, as the items of `(%h<z>, 1)` are.
        _ if value.is_hash_entry_ref_value() => coll.push(value.into_container_ref()),
        _ => coll.push(value),
    }
}

/// The value a caught `last` / `next` signal carries (v6.e's
/// `last VALUE` / `next VALUE`, `return_value`): the iteration's
/// contribution to a collecting loop's result. A plain `last` / `next`
/// carries none and contributes nothing.
// Cost: O(1) (O(k) for a Slip value, k = its elements).
pub(super) fn collect_loop_control_value(collected: &mut Option<Vec<Value>>, value: Option<Value>) {
    if let (Some(coll), Some(value)) = (collected.as_mut(), value) {
        collect_loop_value(coll, value);
    }
}

/// `for` over a non-itemized Blob/Buf iterates its bytes (raku: a `Blob`
/// value, a `Blob:D`-typed param, or a `:=`-bound Blob yields its bytes).
/// Returns the byte items when `iterable` is such a Blob, else `None` (so
/// the caller falls back to `value_to_list`).
///
/// Two shapes reach this point:
/// - a bare Blob value (`for Blob.new(...)`), possibly behind a
///   `ContainerRef`;
/// - the compiler's `for $scalar` → `[$scalar]` wrap, a single-element
///   `List`-kind array whose lone element is a Blob (this is how a Blob
///   *param* — the MIME::Base64 case — arrives).
///
/// mutsu has no itemization marker for Blobs, so an *itemized* Blob
/// (`my $b = Blob.new(...)`, `($blob,)`) is indistinguishable from a
/// non-itemized one and also expands here — a divergence from raku (should
/// be one item) that no roast Buf/Blob test exercises.
pub(super) fn for_blob_byte_items(iterable: &Value) -> Option<Vec<Value>> {
    let deref = iterable.deref_container();
    if let Some(bytes) = crate::runtime::Interpreter::buf_as_byte_items(&deref) {
        return Some(bytes);
    }
    if let ValueView::Array(items, ArrayKind::List) = deref.view()
        && items.len() == 1
    {
        let elem = items[0].deref_container();
        return crate::runtime::Interpreter::buf_as_byte_items(&elem);
    }
    None
}

/// Expand a plain (non-itemized) `Hash` into the `Pair` items a `for %h`
/// loop iterates, but with each pair's value bound to an *eager*
/// `HashEntryRef` into the shared hash node (rather than a decontainerized
/// snapshot). Raku's hash-iteration pairs are live: a `%h{$p.key} = X` in
/// the loop body is observable through `$p.value` on a later read (zef's
/// `Zef::Config::parse-file` chains `%config{k} = $node.value.subst(...)`
/// this way). The ref reads the current node value on each access; hash
/// element writes mutate the same `Gc` node in place, so the read tracks
/// them. Falls back to the plain snapshot pairs (`typed_pair`) for an
/// itemized hash, which iterates as a single element.
pub(super) fn hash_live_pairs(
    gc: &crate::gc::Gc<crate::value::HashData>,
    itemized: bool,
) -> Vec<Value> {
    if itemized {
        return vec![Value::hash_with_data_itemized(gc.clone(), true)];
    }
    // A bare-valued Hash (slurpy `*%_`, Match captures) and an immutable
    // Map hold their values without Scalar containers, so the iteration
    // Pair's value is the stored value itself, exactly as rakudo's
    // `nqp::iterval` hands it out. A live `HashEntryRef` there reads as a
    // container: `for %_ { for .value { ... } }` then iterated a Hash
    // value once as an item instead of over its pairs (#19814). A slot
    // that does hold a `:=`-bound cell keeps it, as it is a container.
    if gc.bare_values || gc.declared_type.as_deref() == Some("Map") {
        return gc
            .iter()
            .map(|(k, v)| Value::value_pair(gc.typed_key(k), v.clone().without_readonly_cell()))
            .collect();
    }
    // ADR-0021 I2: data-minted pairs default positional.
    gc.keys()
        .map(|k| {
            let vref = Value::hash_entry_ref_eager(
                crate::value::EntryRoot::Hash(gc.clone()),
                vec![crate::value::EntryStep::Key(k.clone())],
            );
            Value::value_pair(gc.typed_key(k), vref)
        })
        .collect()
}

impl crate::runtime::async_state::AsyncState {
    /// The ip a resumed loop iteration re-enters its body at. A suspension from
    /// a loop nested in the body leaves that loop's resume state chained, and
    /// the nested loop op is where execution stopped: replaying the body from
    /// its first statement would run the statements before it a second time
    /// (`my $d = @q.shift; for ... { take ... }` shifted again on every
    /// resume). `None` when the iteration was not part-way through, or the
    /// chained state has no loop op in this body to jump to.
    // Cost: O(1).
    pub(super) fn nested_loop_entry(
        &self,
        code: &CompiledCode,
        in_body: bool,
        body_start: usize,
        loop_end: usize,
    ) -> Option<usize> {
        if !in_body {
            return None;
        }
        let (code_id, op_ip) = self.gather_for_loop_resume.as_ref()?.resume_op_site();
        (code_id == code.ops.as_ptr() as usize && (body_start..loop_end).contains(&op_ip))
            .then_some(op_ip)
    }
}

impl crate::runtime::topic_state::TopicState {
    /// Push a fresh loop-body declaration scope so `my` declarations inside the
    /// body register as loop-local (see `Interpreter::loop_local_vars`). A closure created
    /// in the body marks such free variables as `owned_captures`, giving Raku's
    /// per-iteration binding semantics. Must be balanced by `pop_loop_local_scope`
    /// on every exit path.
    ///
    /// `param_names` (ADR-0023) are the bare names this loop currently binds as
    /// fresh per-iteration for-loop parameters — empty for loop forms with no
    /// parameter (`while`/`until`/C-style/`repeat`) and for the branch-body
    /// reuse of this scope mechanism. Consulted by `block_captured_scalars` to
    /// keep such names off the cross-thread bare-name lane regardless of their
    /// value's type.
    ///
    /// `rw_param_names` are the bare names this loop binds as genuinely **rw**
    /// parameters — the ones that alias the source element rather than copying
    /// it. Consulted by `freeze_readonly_owned_captures`; see
    /// [`TopicState::active_loop_rw_param_names`](crate::runtime::topic_state::TopicState::active_loop_rw_param_names).
    pub(super) fn push_loop_local_scope(
        &mut self,
        param_names: rustc_hash::FxHashSet<Symbol>,
        rw_param_names: rustc_hash::FxHashSet<String>,
    ) {
        let mut scope = crate::runtime::topic_state::LoopLocals::default();
        scope.opened_in_condition = std::mem::take(&mut self.loop_cond_active);
        self.loop_local_vars.push(scope);
        self.loop_local_saved_env
            .push(rustc_hash::FxHashMap::default());
        self.active_loop_param_names.push(param_names);
        self.active_loop_rw_param_names.push(rw_param_names);
    }
}
