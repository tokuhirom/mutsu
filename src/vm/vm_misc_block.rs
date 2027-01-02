use super::*;

impl Interpreter {
    /// Execute the CheckPhaser opcode: pop TOS, throw X::Phaser::PrePost if falsy.
    /// `condition` is the phaser condition's source text (e.g. `0`) when known.
    pub(super) fn exec_check_phaser_op(
        &mut self,
        is_pre: bool,
        condition: Option<String>,
    ) -> Result<(), RuntimeError> {
        let val = self.stack.pop().unwrap_or(Value::NIL);
        if !val.truthy() {
            return Err(crate::runtime::phaser_prepost_error(
                is_pre,
                &condition.unwrap_or_default(),
            ));
        }
        Ok(())
    }

    /// `BEGIN <expr>` that stayed inside a routine (see `compile_expr_phaser`).
    /// Same memo mechanism as `once`, but keyed by the compile-time site id
    /// alone: a BEGIN is one value shared by every clone of the enclosing code,
    /// not one per clone.
    pub(super) fn exec_begin_once_expr_op(
        &mut self,
        code: &CompiledCode,
        body_end: u32,
        site_id: u64,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let cache_key = crate::runtime::once_store::OnceKey::Begin(site_id);
        let store = std::sync::Arc::clone(self.control.once_store());
        // A precompiled module's own BEGIN may be replayed from its log, or
        // recorded into it (ADR-18012 S1, `runtime::begin_replay`).
        let mut recording_wanted = false;
        match crate::runtime::begin_replay::site_action(code, site_id) {
            crate::runtime::begin_replay::SiteAction::Replay {
                value,
                locals,
                inputs,
            } if self.begin_inputs_match(&inputs) => {
                crate::runtime::begin_replay::trace(&format!("replayed BEGIN {site_id}"));
                if let crate::runtime::once_store::OnceClaim::Claimed = store.claim(cache_key) {
                    store.fulfill(cache_key, value.clone());
                }
                self.bind_replayed_locals(code, locals);
                self.stack.push(value);
                *ip = body_end as usize;
                return Ok(());
            }
            crate::runtime::begin_replay::SiteAction::Replay { .. } => {
                crate::runtime::begin_replay::trace(&format!(
                    "BEGIN {site_id} runs: its inputs differ from the recorded ones"
                ));
            }
            crate::runtime::begin_replay::SiteAction::Record => recording_wanted = true,
            crate::runtime::begin_replay::SiteAction::Run => {}
        }
        match store.claim(cache_key) {
            crate::runtime::once_store::OnceClaim::Cached(value) => {
                if recording_wanted {
                    crate::runtime::begin_replay::note_site_missed(site_id);
                }
                self.stack.push(value);
                *ip = body_end as usize;
                Ok(())
            }
            crate::runtime::once_store::OnceClaim::Claimed => {
                let body_start = *ip + 1;
                let end = body_end as usize;
                let stack_base = self.stack.len();
                // ADR-0041 §9: a value-position `BEGIN` is as much BEGIN time
                // as the statement form, so its body sees only the sub
                // declarations the program has textually reached. (Unlike
                // `CheckPhaserStart` this does NOT raise `check_phaser_depth`:
                // whether a throw here should surface as `X::Comp::BeginTime`
                // is a separate question this opcode has always answered "no".)
                let recording = recording_wanted
                    .then(|| self.begin_recording(code, body_start, end))
                    .flatten();
                self.begin_time_enter();
                let ran = self.run_range(code, body_start, end, compiled_fns);
                self.begin_time_leave();
                match ran {
                    Ok(()) => {
                        let value = if self.stack.len() > stack_base {
                            self.stack.pop().unwrap_or(Value::NIL)
                        } else {
                            Value::NIL
                        };
                        if let Some(recording) = recording {
                            self.finish_begin_recording(recording, site_id, &value);
                        }
                        store.fulfill(cache_key, value.clone());
                        self.stack.push(value);
                        *ip = end;
                        Ok(())
                    }
                    Err(e) => {
                        store.abandon(cache_key);
                        Err(e)
                    }
                }
            }
        }
    }

    pub(super) fn exec_once_expr_op(
        &mut self,
        code: &CompiledCode,
        body_end: u32,
        candidate: u64,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        // The op's own bytecode position is the deterministic per-site id (stable
        // across recompiles); the scope prefix is the enclosing code-object clone.
        let cache_key = loan_env!(self, once_scope_key(*ip, candidate, code.single_clone));
        let store = std::sync::Arc::clone(self.control.once_store());
        // Claim the site: get the cached result, or take ownership to run the body
        // (blocking until a peer thread that owns the claim publishes its result).
        match store.claim(cache_key) {
            crate::runtime::once_store::OnceClaim::Cached(value) => {
                self.stack.push(value);
                *ip = body_end as usize;
                Ok(())
            }
            crate::runtime::once_store::OnceClaim::Claimed => {
                let body_start = *ip + 1;
                let end = body_end as usize;
                let stack_base = self.stack.len();
                match self.run_range(code, body_start, end, compiled_fns) {
                    Ok(()) => {
                        let value = if self.stack.len() > stack_base {
                            self.stack.pop().unwrap_or(Value::NIL)
                        } else {
                            Value::NIL
                        };
                        store.fulfill(cache_key, value.clone());
                        self.stack.push(value);
                        *ip = end;
                        Ok(())
                    }
                    Err(e) => {
                        // The body threw: release the claim so a retry or a waiting
                        // peer can run it, then propagate the error.
                        store.abandon(cache_key);
                        Err(e)
                    }
                }
            }
        }
    }

    /// Run a `once` of an inlined block, or give the value it had
    /// ([`OpCode::BlockOnceExpr`]).
    // Cost: O(1) plus the body, which runs once per entry of the block.
    pub(super) fn exec_block_once_expr_op(
        &mut self,
        code: &CompiledCode,
        body_end: u32,
        slot: u32,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let end = body_end as usize;
        let ran = match self.locals[slot as usize].view() {
            ValueView::Array(items, _) => items.first().cloned(),
            _ => None,
        };
        let value = match ran {
            Some(value) => value,
            None => {
                let stack_base = self.stack.len();
                self.run_range(code, *ip + 1, end, compiled_fns)?;
                let value = if self.stack.len() > stack_base {
                    self.stack.pop().unwrap_or(Value::NIL)
                } else {
                    Value::NIL
                };
                self.locals[slot as usize] = Value::array(vec![value.clone()]);
                value
            }
        };
        self.stack.push(value);
        *ip = end;
        Ok(())
    }

    // Cost: O(1) for a `$` variable; O(e) for an `@`/`%` variable,
    // e = the container's elements (one-level `snapshot_container_for_temp`).
    pub(super) fn exec_let_save_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        is_temp: bool,
        slot: Option<u32>,
    ) -> Result<(), RuntimeError> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        // `temp $M::s` of a `my module M` saves the variable of that module,
        // which has a key of its own.
        let name = match slot {
            None => self
                .lexical_package_key(&name)
                .map_or(name, |key| key.as_str().to_string()),
            Some(_) => name,
        };
        // A free scalar a package or compunit store owns (a module's `my
        // $x` read by its exported sub) lives in that store's cell, which is
        // what the sub's reads and writes reach (`outer_store_lexical_cell`,
        // #10372); this call's env entry is only a copy. Bind the name to the
        // cell for the rest of the call, so the save below snapshots the
        // variable's value and the restore writes it back through the cell
        // (#20696). So does the variable of a block that an `our sub` of the
        // block outlives.
        if slot.is_none()
            && (!name.starts_with(['@', '%', '&', '!', '.', '*', '$'])
                || name.starts_with('&') && crate::env::is_plain_user_lexical(&name))
            && let Some(cell) = self.escaping_our_write_cell(code, &name).or_else(|| {
                self.outer_store_lexical_cell(code, crate::symbol::Symbol::intern(&name))
            })
        {
            self.env_mut().insert(name.clone(), cell);
        } else if slot.is_none() {
            self.show_root_variable(&name);
        }
        // §1.4/§1.5: when the compiler baked THIS frame's slot for `name`, read the
        // pre-scope value straight from the live slot rather than from `env` by
        // name. The slot is always current; `env` is only a mirror and can be stale
        // under the (B) per-store env-write — a plain-lexical assignment
        // `$x = ...` before this `temp`/`let` may not have mirrored into `env`, so
        // an env-first read would snapshot the decl-seed `Any` instead of the real
        // value. The matching restore side (`restore_let_value`) already prefers the
        // baked slot.
        // An ATTRIBUTE is the one name whose source of truth is neither of those:
        // it lives in `self`'s shared attribute cell, which `exec_get_local_op`
        // re-reads on every `$!x`, and which the restore side writes back
        // (`restore_let_value`). Reading the slot or `env` for one can snapshot a
        // value the attribute never held — `temp $!logger.level` emits a `LetSave`
        // naming `!logger`, and in a method body that has not otherwise touched it
        // both the slot and `env` are empty, so the snapshot was `Nil` and the
        // restore wrote that `Nil` over a live object. Save and restore have to
        // read and write the same store.
        // The slot of a dynamic variable that a block already left (`{ my $*A = 1
        // }; { temp $*A = 2 }`) holds nothing: the variable meant is the one in
        // scope by name.
        let slot = slot.filter(|&s| {
            !name
                .trim_start_matches(['$', '@', '%', '&'])
                .starts_with('*')
                || self
                    .locals
                    .get(s as usize)
                    .is_some_and(|held| !matches!(held.view(), ValueView::Nil))
        });
        let old_val = match crate::value::attr_twigil_base(&name)
            .and_then(|_| self.read_self_attr_cell(&name))
        {
            Some(attr_val) => attr_val,
            None => match slot {
                Some(s) if (s as usize) < self.locals.len() => self.locals[s as usize].clone(),
                _ => self
                    .get_env_with_main_alias(&name)
                    .or_else(|| {
                        code.locals
                            .iter()
                            .position(|n| n == &name)
                            .map(|i| self.locals[i].clone())
                    })
                    .unwrap_or(Value::NIL),
            },
        };
        // `temp %h.AT-KEY("k")` of a key the hash does not have, and `temp s`
        // of an `s` bound to one.
        let old_val = match old_val.view() {
            ValueView::ContainerRef(cell) if cell.load().is_hash_entry_ref_value() => cell.load(),
            _ => old_val,
        };
        if old_val.is_hash_entry_ref_value() {
            let mut held = old_val.deref_container();
            held.read_missing_element();
            self.control
                .let_saves_push_elem(old_val, Value::NIL, held, is_temp);
            return Ok(());
        }
        if (!name.starts_with(['@', '%', '&', '!', '.', '*', '$'])
            && self.holds_no_container(&name, &old_val))
            || (name.starts_with(['@', '%']) && stores_no_list(&old_val))
            || (name.starts_with('&')
                && !old_val.is_container_ref()
                && self.name_is_readonly_binding_for(&name, None))
        {
            return Err(RuntimeError::localizer_no_container(if is_temp {
                "temp"
            } else {
                "let"
            }));
        }
        // A variable a closure bound to another one (`{ $q := $x }()`) holds a
        // binding cell: what is saved is the container it is bound to now.
        // So does the temporary that `temp e` of a term is compiled with.
        if !name.starts_with(['@', '%', '&', '!', '.', '*', '$'])
            && (Self::binding_cell_of(&old_val).is_some()
                || name.starts_with("__mutsu_call_result_") && old_val.is_container_ref())
        {
            let bound = Self::bound_container(old_val);
            let mut held = bound.deref_container();
            held.read_missing_element();
            self.control
                .let_saves_push_elem(bound, Value::NIL, held, is_temp);
            return Ok(());
        }
        // A boxed (shared-cell) scalar saves its INNER value, decoupled from the
        // cell: otherwise the snapshot would be the same Arc that the dynamic-scope
        // write mutates, so the restore would see the modified value, not the
        // original (named-sub captured-outer boxing — see
        // docs/captured-outer-cell-sharing.md). The matching write-through restore
        // is in `restore_let_value`. Gated on the same toggle as the boxing it
        // supports, so the default build is byte-identical to before.
        let old_val = match old_val.view() {
            // A rebound `@`/`%` variable has a binding cell in front.
            ValueView::ContainerRef(_) if name.starts_with(['@', '%']) => {
                old_val.clone().into_deref()
            }
            ValueView::ContainerRef(arc) => arc.load(),
            _ => old_val.clone(),
        };
        // What a Proxy fetches is saved, and stored back through it.
        if old_val.is_proxy_value() {
            return self.save_referenced_elements(&old_val, is_temp);
        }
        // Copy an Array/Hash one level deep so the snapshot is independent of
        // future element writes: those go through the shared backing node
        // (container identity §3), so sharing it would observe every later
        // `@a[i] = v` / `%h<k> = v` and the restore would be a no-op. `let`
        // needs this as much as `temp` (it restores on block failure).
        //
        // A plain `$` variable is not copied at all: its snapshot is the value
        // it held -- the same Array/Hash object, so `temp $s; $s[0] = 7` keeps
        // the element write after the restore, exactly as in raku. Only the
        // `@`/`%` container itself is snapshot as a fresh node. An element temp
        // saves just that element (`exec_let_save_elem_op`).
        // The temporary that stands for a sigilless name (`temp a = 5, 6`) may
        // hold the aggregate itself.
        let (save_val, aggregate) = if name.starts_with(['@', '%'])
            || (crate::ast::call_result::is_call_result_name(&name)
                && self.names_aggregate_itself(slot))
        {
            (snapshot_container_for_temp(&old_val), Some(old_val))
        } else {
            (old_val, None)
        };
        // A variable of a loaded file or of a package stays in its container,
        // which the restore refills. By name it would reach the variable of
        // the spelling that the env shows, the caller's.
        let name = match &aggregate {
            Some(held)
                if slot.is_none()
                    && (self.env_lacks_container(&name, held)
                        || self.names_package_container(&name, held)) =>
            {
                String::new()
            }
            _ => name,
        };
        self.control
            .let_saves_push(name, save_val, is_temp, slot, aggregate);
        Ok(())
    }

    /// Whether `held` is an Array or a Hash that the env does not show under
    /// `name`.
    // Cost: O(1).
    fn env_lacks_container(&self, name: &str, held: &Value) -> bool {
        matches!(held.view(), ValueView::Array(..) | ValueView::Hash(_))
            && self
                .env()
                .get(name)
                .is_none_or(|shown| !shown.deref_container().same_binding(held))
    }

    /// Whether `held` is an Array or a Hash of a package around the running
    /// code, or another one than the file's `our` variable `name`: stored by
    /// name, it would end up in the variable of the program.
    // Cost: O(d), d = nesting depth of the package.
    fn names_package_container(&self, name: &str, held: &Value) -> bool {
        matches!(held.view(), ValueView::Array(..) | ValueView::Hash(_))
            && (self.our_package_container_key(name).is_some()
                || self
                    .get_our_var(name)
                    .is_some_and(|root| !root.deref_container().same_binding(held)))
    }

    /// Whether the local `slot` is bound to an Array or a Hash, not to a Scalar
    /// that holds one.
    // Cost: O(c), c = binding cells in front of the aggregate.
    fn names_aggregate_itself(&self, slot: Option<u32>) -> bool {
        let Some(slot) = slot else {
            return false;
        };
        Self::is_sigilless_assignable_aggregate(&self.bound_call_result(slot).into_deref())
    }

    /// Whether the scalar `name`, which holds `held`, is bound to a value, so
    /// that `temp` / `let` has nothing to save. A read-only parameter is not:
    /// the assignment refuses it.
    // Cost: O(1).
    fn holds_no_container(&self, name: &str, held: &Value) -> bool {
        use crate::ast::ReadonlyKind;
        if held.is_proxy_value() {
            return false;
        }
        if let ValueView::ContainerRef(cell) = held.view() {
            return matches!(
                Self::binding_chain_readonly_kind(held),
                Some(Some(kind)) if kind != ReadonlyKind::Alias
            ) && !matches!(
                cell.load().into_deref().view(),
                ValueView::Array(..) | ValueView::Hash(_)
            );
        }
        if matches!(held.view(), ValueView::Array(..) | ValueView::Hash(_)) {
            return false;
        }
        if crate::ast::call_result::is_call_result_name(name) {
            return true;
        }
        let name_sym = crate::symbol::Symbol::intern(name);
        !matches!(
            self.lexicals.readonly_kind_sym(name_sym),
            None | Some(ReadonlyKind::Alias)
        ) && !self.readonly_mark_is_a_callers(name, name_sym)
    }

    pub(super) fn exec_let_block_op(
        &mut self,
        code: &CompiledCode,
        body_end: u32,
        value_on_stack: bool,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let mark = self.control.let_saves_len();
        let stack_base = self.stack.len();
        let end = body_end as usize;
        // A suspended lazy-gather pull goes on where the body stopped, with
        // what it had saved.
        let start = match self.async_state.take_try_catch_gather_resume(code, *ip) {
            Some(at) => {
                self.resume_region_saves();
                self.resume_body_stack();
                at
            }
            None => *ip + 1,
        };
        match self.as_resumable_construct(|vm| vm.run_range(code, start, end, compiled_fns)) {
            Ok(()) => {
                // A value-position block left its value on the stack for the
                // enclosing expression; peek it rather than reading the topic,
                // which it never wrote (see `OpCode::LetBlock`).
                let result = if value_on_stack {
                    self.stack.last().cloned().unwrap_or(Value::NIL)
                } else {
                    self.env().get("_").cloned().unwrap_or(Value::NIL)
                };
                let success = crate::vm::vm_exec_dispatch::is_let_success(&result);
                loan_env!(self, resolve_let_saves_on_success(mark, success));
                // `let`/`temp` restore writes the saved value back into `env` only;
                // the matching local slot still holds the in-block value. The restore
                // recorded each restored name precisely (`restore_let_value`); drain
                // it so the frame's slots refresh.
                self.apply_pending_rw_writeback(code);
            }
            // The block has not ended: its variables keep their values.
            Err(e) if crate::vm::vm_try_catch_gather::is_suspension(&e) => {
                let body_stack = self.suspended_body_stack(&e, code, stack_base);
                return Err(self.park_saving_region(code, *ip..end, e, body_stack, mark));
            }
            Err(e) => {
                loan_env!(self, restore_let_saves(mark));
                self.apply_pending_rw_writeback(code);
                return Err(e);
            }
        }
        *ip = end;
        Ok(())
    }
}

pub(crate) fn is_exceptional_block_exit(err: &RuntimeError) -> bool {
    if err.is_fail() {
        return true;
    }
    if err.return_value.is_some() {
        return false;
    }
    !(err.is_last()
        || err.is_next()
        || err.is_redo()
        || err.is_goto()
        || err.is_proceed()
        || err.is_any_succeed()
        || err.is_leave
        || err.is_resume()
        || err.is_react_done())
}

/// KEEP/UNDO (and LEAVE's success/failure queue split) are decided by the
/// trailing value's DEFINEDNESS, not its truthiness: `{ 0 }` / `{ False }`
/// / `{ "" }` / `{ () }` all still run KEEP in real Raku (they are
/// falsy-but-defined), while `{ Any }` / `{ Nil }` / a phaser-only block
/// with no value statement at all (implicit `Nil`) run UNDO. An
/// exceptional exit (an exception, `fail`, or an interrupted loop control
/// flow like `last`/`next`/`redo`, whose `return_value` is `None` and so
/// reads as undefined `Nil`) also runs UNDO. See
/// `todo/tickets/keep-undo-decided-by-value-truthiness-not-completion.md`.
pub(super) fn should_run_success_queue(
    body_result: &Result<(), RuntimeError>,
    current_value: Option<Value>,
) -> bool {
    match body_result {
        // A block that yields its tail's container (`do { ...; $x }`)
        // keeps it on the stack through these sections: its value decides.
        Ok(()) => runtime::types::value_is_defined(
            &current_value.map_or(Value::NIL, |v| v.deref_container()),
        ),
        // A `take` or `emit` that nothing collects: its value is not the
        // block's.
        Err(e) if e.is_take() || e.is_emit() => false,
        Err(e) if !is_exceptional_block_exit(e) => {
            runtime::types::value_is_defined(&e.return_value.clone().unwrap_or(Value::NIL))
        }
        Err(_) => false,
    }
}

/// Whether `value`, bound to an `@` or `%` variable, is no Array or Hash: a
/// List, a Map, a QuantHash or a Buf (`temp @a` after `my @a := (1, 2)`).
// Cost: O(1).
fn stores_no_list(value: &Value) -> bool {
    let value = value.deref_container();
    match value.view() {
        ValueView::Array(_, kind) => !kind.is_real_array(),
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => true,
        ValueView::Hash(_) => value.is_immutable_map(),
        _ => crate::runtime::buf_elements::is_buffer_with_elements(&value),
    }
}

/// Snapshot an Array/Hash for `temp`/`let`: a fresh backing node holding
/// the container's element CONTAINERS as they are, and preserving its
/// embedded metadata (type parameters, defaults, shape, object-hash keys)
/// so a restored `my %h{Pair}` / `my @a is default(...)` keeps its identity.
/// Nested containers are shared, not copied (`temp @a; @a[0][0] = 99`
/// survives the restore in raku too).
///
/// A bound element (`@a[0] := $x`) stays bound in the snapshot, while the
/// LIVE container is decontainerized in place: inside the scope `@a[0] = 5`
/// must not reach `$x`, and after it the restore puts the bound element
/// back, so `$x` and `@a[0]` are one container again -- both as in raku
/// (#9435).
pub(crate) fn snapshot_container_for_temp(val: &Value) -> Value {
    fn decont(v: &mut Value) {
        let inner = match v.view() {
            ValueView::ContainerRef(arc) => match arc.lock() {
                Ok(guard) => guard.clone(),
                Err(poisoned) => poisoned.into_inner().clone(),
            },
            _ => return,
        };
        *v = inner;
    }
    match val.view() {
        ValueView::Array(arc_vec, kind) => {
            let snapshot = Value::array_with_kind(crate::gc::Gc::new((**arc_vec).clone()), kind);
            // SAFETY: aliased in-place element edit of the live array (see
            // `gc_contents_mut`); `decont` never re-enters the interpreter.
            unsafe { crate::value::gc_contents_mut(&arc_vec) }
                .rewrite_items_raw(|_, item| decont(item));
            snapshot
        }
        ValueView::Hash(arc_map) => {
            let snapshot = Value::hash_with_data(crate::gc::Gc::new((**arc_map).clone()));
            // SAFETY: as above, for the live hash's values.
            unsafe { crate::value::gc_contents_mut(&arc_map) }
                .map
                .values_mut()
                .for_each(decont);
            snapshot
        }
        _ => val.clone(),
    }
}
