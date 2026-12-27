use super::vm_control_ops::ForLoopSpec;
use super::vm_for_loop_body::LoopItemSink;
use super::*;

impl Interpreter {
    /// Fast path for iterating over integer ranges (e.g., `for ^N`, `for 0..N`).
    /// Avoids materializing the entire range as a `Vec<Value>` by using a counter.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_for_loop_int_range(
        &mut self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        start: i64,
        end_val: i64,
        inclusive: bool,
        body_start: usize,
        loop_end: usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler =
            crate::runtime::loop_handler_depth::LoopHandlerGuard::labeled(&spec.label);
        let param_name = spec.param_idx.map(|idx| code.const_sym(idx).as_str());
        let saved_topic = self.env().get("_").cloned();
        // The topic's local slot, when this frame has one (see
        // `save_loop_topic_local`): the loop must mirror each item into it.
        let saved_topic_local = self.save_loop_topic_local(spec);
        let topic_local = saved_topic_local.as_ref().map(|saved| saved.slot);
        let chunk_mode = LoopItemSink::of(spec);
        let saved_topic_source = self.topic_state.take_topic_source();
        let was_topic_readonly = self.lexicals.is_readonly("_");
        // ADR-0052 Slice 1: this fast path only ever runs in sink position
        // (`!spec.collect`, see `vm_for_loop_dispatch.rs`), so it used to
        // establish no stack base at all and an iteration that abandoned its
        // body mid-range leaked whatever it had pushed. Own a base and return
        // to it at the end of every iteration.
        let stack_base = self.stack.len();

        // Save the single named loop param (`for ... -> $x`) prior binding so it
        // does not leak past the loop into the enclosing scope. Without this, a
        // closure created in the body and called *after* the loop would read the
        // leaked final value from the call-site env (which shadows its correctly
        // frozen captured value via the don't-overwrite merge) instead of its own
        // per-iteration binding. Mirrors `exec_for_loop_body`'s `saved_param`:
        // restored after the loop's LAST/post phasers via the `RestoreForParam`
        // opcode (the compiler emits it for any single named param), so the push
        // below must balance that pop on normal completion.
        let saved_param = param_name
            .as_ref()
            .map(|name| self.save_for_param(name, spec.param_local));

        // Track loop-body declarations so closures created in the body capture
        // them per-iteration (owned_captures). Balanced by pop on every exit.
        //
        // ADR-0023: the loop param name is a fresh, readonly, per-iteration
        // binding (int-range items happen to already be "plain", but the
        // invariant should hold by construction, not by type coincidence).
        // Gate on `is_rw`: an `<->` rw param writes back to the source, so
        // keep it on its pre-ADR path.
        let loop_param_names: rustc_hash::FxHashSet<Symbol> = if spec.is_rw {
            Default::default()
        } else {
            param_name
                .filter(|n| !n.starts_with(['@', '%', '&']))
                .map(Symbol::intern)
                .into_iter()
                .collect()
        };
        self.topic_state
            .push_loop_local_scope(loop_param_names, Default::default());
        self.resume_loop_scope_dynamics(code, body_start - 1);

        // When resuming a gather coroutine, start from the saved position and
        // restore the chained inner state (a loop nested in this body) into
        // the slot so the next loop op encountered resumes too. A state with a
        // different `loop_ip` belongs to a different loop op — leave it there.
        let mut i = start;
        let this_code_id = code.ops.as_ptr() as usize;
        if self
            .async_state
            .gather_for_loop_resume
            .as_ref()
            .is_some_and(|s| {
                s.code_id() == Some(this_code_id) && s.loop_ip() == Some(body_start - 1)
            })
            && let Some(crate::value::ForLoopResumeState::IntRange {
                current,
                resume_body_ip,
                body_stack,
                inner,
                ..
            }) = self.async_state.gather_for_loop_resume.take()
        {
            i = current;
            self.async_state.gather_for_loop_resume = inner.map(|b| *b);
            self.async_state.gather_resume_body_ip = resume_body_ip;
            self.async_state.gather_resume_body_stack = body_stack;
        }
        // Nested-resume entry: when the slot holds a state for a loop nested
        // INSIDE this body (its loop_ip lies in the body range), the resumed
        // iteration's first body run starts AT that loop op — re-running the
        // ops before it would replay completed sibling loops / side effects.
        let mut nested_entry: Option<usize> =
            self.async_state.gather_resume_body_ip.take().or_else(|| {
                self.async_state
                    .gather_for_loop_resume
                    .as_ref()
                    .and_then(|s| s.nested_loop_site(this_code_id))
                    .filter(|lip| *lip > body_start && *lip < loop_end)
            });
        // A parked `await` resuming in this body gets the body's operand stack
        // back before its first iteration re-enters (ADR-19820 §2).
        if nested_entry.is_some() {
            self.resume_body_stack();
        }

        // Pre-mark readonly before the loop to avoid per-iteration HashSet
        // insertions. The for loop parameter is readonly for the duration.
        // Skip @-sigil and %-sigil params (mutable containers).
        if !spec.is_rw {
            if let Some(name) = param_name {
                if !name.starts_with('@') && !name.starts_with('%') {
                    self.lexicals.mark_readonly(name);
                }
            } else {
                // The topic aliases the item directly (no container of its own).
                self.lexicals
                    .mark_readonly_with("_", crate::ast::ReadonlyKind::Immutable);
            }
        }

        // A parameter whose type may refuse or coerce an `Int` item.
        let checked_param = param_name
            .zip(spec.param_type_constraint.as_deref())
            .filter(|(_, tc)| !takes_every_int(tc));

        // Check if we can skip the per-iteration env insert. When the loop
        // has a local slot for the parameter AND the body doesn't reference
        // the parameter from the env (closures, etc.), we can use just the
        // local slot for much better performance in tight loops.
        let use_local_only = spec.param_local.is_some() && param_name.is_none();

        // Pre-intern the per-iteration env keys once (J4d): `Env::insert` is
        // `note_env_key` + `Symbol::intern` + `insert_sym`, and interning the
        // same key (plus a `String` alloc for it) on every iteration profiled
        // at ~3% of a hot numeric loop. The careted-placeholder alias pair is
        // resolved here too, so the loop body is one or two `insert_sym`s.
        // A loop that owns its topic slot (`ForLoopSpec::topic_slot_only`)
        // binds only the slot: its body never reads `_` by name.
        let topic_sym = (!use_local_only
            && param_name.is_none()
            && !matches!(chunk_mode, LoopItemSink::TopicSlot(_)))
        .then(|| {
            crate::env::note_env_key("_");
            crate::sym!("_")
        });
        let param_sym = param_name.map(|name| {
            crate::env::note_env_key(name);
            crate::symbol::Symbol::intern(name)
        });
        let caret_alias_sym = param_name.and_then(|name| {
            let alias = if let Some(bare) = name.strip_prefix("&^") {
                format!("&{}", bare)
            } else {
                let bare = name.strip_prefix('^')?;
                bare.to_string()
            };
            crate::env::note_env_key(&alias);
            Some(crate::symbol::Symbol::intern(&alias))
        });

        // ADR-19288 D5: a body of closed Int/Num arithmetic runs the rest of
        // the range as one native loop, tried at the first iteration and,
        // once declined, again after 16 (by then a sub the body calls has
        // been called, so the call cache can name its kernel) and after 256.
        // A kernel found at 16 saves compiling the body on its own. A bail hands
        // back the iteration to rerun generically; a decline changes nothing.
        // A DESTROY exists: the body's scalars die at each iteration end
        // (`vm_loop_body_release`), which a native kernel would skip.
        let release =
            crate::vm::vm_loop_body_release::loop_body_release_slots(code, body_start, loop_end);
        #[cfg(feature = "jit")]
        let kernel_shape = nested_entry
            .is_none()
            .then(|| range_kernel_shape(spec, param_name.is_none(), topic_local))
            .flatten()
            .filter(|_| release.is_none())
            .map(|shape| shape(body_start, loop_end));
        #[cfg(feature = "jit")]
        let mut kernel_try_at = Some(i);
        // The body's native entry, looked up once rather than per iteration.
        let mut body_entry = super::vm_loop_body_entry::LoopBodyEntry::new(
            body_start,
            loop_end,
            self.in_task_root_frame(code),
        );
        // Only a loop with source variables writes its item back.
        let writes_back = !spec.source_var_names.is_empty();
        // A loop whose parameter lives only in its slot, with nothing else to
        // do per iteration, runs its hot body as a native driver body
        // (`vm_jit_loop_driver`): the loop itself runs natively.
        #[cfg(feature = "jit")]
        let mut driver = super::vm_jit_loop_driver::DriverSlot::new(
            // A parkable `start` body's own loops stay interpreted (ADR-19820).
            !self.in_task_root_frame(code)
                && spec.param_slot_only
                && !spec.is_rw
                && checked_param.is_none()
                && param_name.is_some()
                && code.state_locals.is_empty()
                && release.is_none()
                && !writes_back,
            spec.param_local,
        );
        // Use <= for inclusive ranges instead of end_val + 1 to avoid overflow
        // when end_val is i64::MAX
        'for_loop: while if inclusive { i <= end_val } else { i < end_val } {
            #[cfg(feature = "jit")]
            if kernel_try_at == Some(i)
                && let Some(shape) = kernel_shape
            {
                let trips = if inclusive {
                    end_val.saturating_sub(i).saturating_add(1)
                } else {
                    end_val.saturating_sub(i)
                };
                let first = i == start;
                match self.try_loop_kernel(
                    code,
                    body_start - 1,
                    shape,
                    Some(super::vm_loop_kernel::KernelRange {
                        start: i,
                        end: end_val,
                        inclusive,
                        list: None,
                        items: None,
                    }),
                    (trips >= 16 || !first, first),
                    compiled_fns,
                ) {
                    Ok(super::vm_loop_kernel::LoopOutcome::Declined) => {
                        kernel_try_at = match i.wrapping_sub(start) {
                            0 => i.checked_add(16),
                            16 => i.checked_add(240),
                            _ => None,
                        };
                    }
                    Ok(super::vm_loop_kernel::LoopOutcome::Done(_)) => break 'for_loop,
                    Ok(super::vm_loop_kernel::LoopOutcome::Bailed(at, wait)) => {
                        kernel_try_at = at.checked_add(1 + i64::from(wait));
                        i = at;
                        continue 'for_loop;
                    }
                    Err(e) => {
                        if !spec.is_rw
                            && let Some(name) = param_name
                        {
                            self.lexicals.unmark_readonly(name);
                        }
                        if !was_topic_readonly {
                            self.lexicals.unmark_readonly("_");
                        }
                        self.restore_loop_topic(spec, saved_topic, saved_topic_local, chunk_mode);
                        self.pop_loop_local_scope(code);
                        return Err(e);
                    }
                }
            }
            crate::alloc_scope_named!(_sc_for_bind, "op:ForLoop:iter-bind");
            let item = match checked_param {
                Some((name, tc)) => match self.bind_typed_loop_item(name, tc, Value::int(i)) {
                    Ok(item) => item,
                    Err(e) => {
                        if !spec.is_rw
                            && let Some(name) = param_name
                        {
                            self.lexicals.unmark_readonly(name);
                        }
                        if !was_topic_readonly {
                            self.lexicals.unmark_readonly("_");
                        }
                        self.restore_loop_topic(spec, saved_topic, saved_topic_local, chunk_mode);
                        self.pop_loop_local_scope(code);
                        return Err(e);
                    }
                },
                None => Value::int(i),
            };
            self.topic_state.topic_source_var = None;

            // `rebind_sym`: from the second iteration on, the key is already
            // in the overlay, so this is an overwrite rather than an insert.
            if let Some(sym) = topic_sym {
                self.env_mut().rebind_sym(sym, item.clone());
            }
            // The topic's own local slot (a `sub f ($_) {…}` parameter), which
            // the body reads via `GetLocal` — see `save_loop_topic_local`. This
            // is NOT `spec.param_local` (that is the *named* loop parameter's
            // slot); an implicit-topic loop has none.
            if param_name.is_none()
                && let Some(slot) = topic_local
            {
                self.locals[slot] = item.clone();
            }
            if let Some(sym) = param_sym.filter(|_| !spec.param_slot_only) {
                self.env_mut().rebind_sym(sym, item.clone());
                if let Some(alias) = caret_alias_sym {
                    self.env_mut().rebind_sym(alias, item.clone());
                }
            }
            if let Some(slot) = spec.param_local {
                self.locals[slot as usize] = item.clone();
            }
            crate::alloc_scope_end!(_sc_for_bind);
            'body_redo: loop {
                let run_start = nested_entry.take().unwrap_or(body_start);
                crate::alloc_scope_named!(_sc_for_body, "op:ForLoop:iter-body");
                #[cfg(feature = "jit")]
                #[cfg(feature = "jit")]
                let last = if inclusive { end_val } else { end_val - 1 };
                #[cfg(feature = "jit")]
                let ahead = last.abs_diff(i);
                #[cfg(feature = "jit")]
                let mut body_res =
                    match driver.entry(self, code, run_start, (body_start, loop_end), ahead) {
                        Some(drv) => {
                            let span = (body_start, loop_end);
                            let range = (&mut i, last, kernel_try_at);
                            self.run_driver_body(code, drv, range, stack_base, span, compiled_fns)
                        }
                        None => self.run_for_body(code, &mut body_entry, run_start, compiled_fns),
                    };
                #[cfg(not(feature = "jit"))]
                let mut body_res =
                    self.run_for_body(code, &mut body_entry, run_start, compiled_fns);
                crate::alloc_scope_end!(_sc_for_body);
                // State mutations persist on every exit path (`next`/`redo`/
                // `last`/exception), not just normal completion.
                if !code.state_locals.is_empty() {
                    self.sync_state_locals_in_range(code, body_start, loop_end);
                }
                crate::alloc_scope_named!(_sc_for_post, "op:ForLoop:iter-post");
                'iter_outcome: loop {
                    match body_res {
                        Ok(()) => {
                            if writes_back {
                                self.write_back_to_source_var(
                                    code,
                                    &spec.source_var_names,
                                    &spec.source_var_locals,
                                    param_name,
                                    (i - start) as usize,
                                );
                            }
                            if self.stack.len() > stack_base {
                                self.stack.truncate(stack_base);
                            }
                            // A take in a called routine parked a suspension: the end
                            // of this iteration is where it is sound (#20844).
                            if let Some(signal) = self.for_iteration_take_suspend() {
                                body_res = Err(signal);
                                continue 'iter_outcome;
                            }
                            break 'body_redo;
                        }
                        Err(e) if e.is_succeed() => {
                            self.stack.truncate(stack_base);
                            break 'body_redo;
                        }
                        Err(e)
                            if e.is_redo()
                                && crate::vm::vm_helpers_lazy::label_matches(
                                    &e.label,
                                    &spec.label,
                                ) =>
                        {
                            self.stack.truncate(stack_base);
                            if param_name.is_none() {
                                self.set_loop_topic(topic_local, chunk_mode, item.clone());
                            }
                            if let Some(name) = param_sym
                                && !spec.param_slot_only
                            {
                                self.env_mut().insert_sym(name, item.clone());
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
                            self.stack.truncate(stack_base);
                            if let Some(v) = e.return_value {
                                self.set_loop_topic(topic_local, chunk_mode, v.clone());
                                self.stack.push(v);
                            }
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
                            // overwriting it.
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
                            self.async_state.gather_for_loop_resume =
                                Some(crate::value::ForLoopResumeState::IntRange {
                                    current: if nested.is_some() || resume_body_ip.is_some() {
                                        i
                                    } else {
                                        i.saturating_add(1)
                                    },
                                    end_val,
                                    inclusive,
                                    code_id,
                                    loop_ip: body_start - 1,
                                    resume_body_ip,
                                    body_stack,
                                    inner: nested.map(Box::new),
                                });
                            if !spec.is_rw
                                && let Some(name) = param_name
                            {
                                self.lexicals.unmark_readonly(name);
                            }
                            if !was_topic_readonly {
                                self.lexicals.unmark_readonly("_");
                            }
                            self.topic_state.restore_topic_source(saved_topic_source);
                            self.restore_loop_topic(
                                spec,
                                saved_topic,
                                saved_topic_local,
                                chunk_mode,
                            );
                            // Gather suspend: pop (body resumes and re-pushes).
                            self.suspend_loop_local_scope(code, body_start - 1);
                            return Err(e);
                        }
                        Err(e) => {
                            if !spec.is_rw
                                && let Some(name) = param_name
                            {
                                self.lexicals.unmark_readonly(name);
                            }
                            if !was_topic_readonly {
                                self.lexicals.unmark_readonly("_");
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
            // Use checked_add to avoid overflow when i is i64::MAX
            match i.checked_add(1) {
                Some(next) => i = next,
                None => break, // i was i64::MAX, no more values possible
            }
        }
        // Unmark readonly params after loop completion
        if !spec.is_rw
            && let Some(name) = param_name
        {
            self.lexicals.unmark_readonly(name);
        }
        if !was_topic_readonly {
            self.lexicals.unmark_readonly("_");
        }
        self.topic_state.restore_topic_source(saved_topic_source);
        self.restore_loop_topic(spec, saved_topic, saved_topic_local, chunk_mode);
        // Defer restoring the named loop param's prior binding to the paired
        // `RestoreForParam` opcode (after the post/LAST phasers), matching
        // `exec_for_loop_body`. Only reached on normal completion / `last` /
        // `leave` (the early `return Err(...)` paths above skip this, so the
        // push/pop stay balanced as the frame unwinds past `RestoreForParam`).
        if let Some(entry) = saved_param {
            self.topic_state.for_param_restore_stack.push(entry);
        }
        self.pop_loop_local_scope(code);
        Ok(())
    }
}

/// The loop-kernel shape of an int-range `for` whose spec a kernel can
/// serve: one plain readonly scalar parameter (or the topic), nothing the
/// driver must do per iteration beyond binding it. The returned closure
/// takes the body's `[start, end)`.
#[cfg(feature = "jit")]
fn range_kernel_shape(
    spec: &ForLoopSpec,
    implicit_topic: bool,
    topic_local: Option<usize>,
) -> Option<impl Fn(usize, usize) -> super::vm_loop_kernel_types::LoopShape> {
    use super::vm_loop_kernel_types::{LoopShape, LoopVar, plain_range_spec};
    if !plain_range_spec(spec) {
        return None;
    }
    let var = match (implicit_topic, spec.param_local, topic_local) {
        (false, Some(slot), _) => LoopVar::Slot(slot),
        (true, _, Some(slot)) => LoopVar::Slot(slot as u32),
        (true, _, None) => LoopVar::Topic,
        _ => return None,
    };
    Some(move |start, end| LoopShape::Range {
        body: (start, end),
        var,
        list: super::vm_loop_kernel_types::ListKind::No,
    })
}

/// Whether the declared type `tc` takes every machine-sized `Int` as it is.
// Cost: O(1).
fn takes_every_int(tc: &str) -> bool {
    matches!(
        tc.strip_suffix(":D")
            .or(tc.strip_suffix(":_"))
            .unwrap_or(tc),
        "Int" | "int" | "int64" | "Any" | "Mu" | "Cool" | "Real" | "Numeric"
    )
}
