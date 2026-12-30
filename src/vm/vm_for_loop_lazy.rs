use super::vm_control_ops::ForLoopSpec;
use super::vm_for_loop_body::LoopItemSink;
use super::*;

impl Interpreter {
    /// Iterate lazily over a gather-based LazyList.
    /// Pulls items one at a time via `force_lazy_list_vm_n`, avoiding
    /// full materialization of potentially infinite sequences.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_for_loop_lazy_gather(
        &mut self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        ll: &crate::gc::Gc<crate::value::LazyList>,
        body_start: usize,
        loop_end: usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        self.in_lazy_loop_scope(code, spec, body_start - 1, |vm| {
            vm.exec_for_loop_lazy_gather_from(code, spec, ll, 0, body_start, loop_end, compiled_fns)
        })
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_for_loop_lazy_gather_from(
        &mut self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        ll: &crate::gc::Gc<crate::value::LazyList>,
        start_idx: usize,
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
        // The caller holds the `Gc<LazyList>` handle; clone it directly. (Pre-GC
        // this reconstructed an `Arc<LazyList>` from a `&LazyList` via
        // `Arc::from_raw` — unsound now that the value lives inside a `GcBox`.)
        let ll_arc = ll.clone();
        // The parameter's name, pre-interned with the chunk's constants: a
        // suspended loop re-enters here on every pull of its `gather`, so the
        // per-entry setup below works by `Symbol`, not by a fresh `String`.
        let param_sym = spec.param_idx.map(|idx| code.const_sym(idx));
        let param_name = param_sym.map(|sym| sym.as_str());
        // The loop parameter's prior binding, restored when the loop is done
        // (`RestoreForParam`, or at once on an abnormal exit), exactly as the
        // eager path does (`exec_for_loop_body_from`). Left bound, the last
        // item leaked out through the frame merge into a CALLER that has a
        // same-named binding (`for self.children -> $child` over a `gather`
        // clobbered the calling method's `$child`; Selkie, #15208).
        let saved_param = param_sym.map(|sym| self.save_for_param_sym(sym, spec.param_local));
        let topic_sym = crate::symbol::wk::topic();
        let saved_topic = self.env().get_sym(topic_sym).cloned();
        // The topic's local slot, when this frame has one (see
        // `save_loop_topic_local`): the loop must mirror each item into it.
        let saved_topic_local = self.save_loop_topic_local(spec);
        let topic_local = saved_topic_local.as_ref().map(|saved| saved.slot);
        let chunk_mode = LoopItemSink::of(spec);
        let mp_syms = super::vm_for_loop_slot_bind::multi_param_syms(spec, code);
        let saved_topic_source = self.topic_state.take_topic_source();
        let saved_topic_readonly = self.lexicals.readonly_kind_sym(topic_sym);

        // A multi-param loop binds through `$_`; the body's bind statements
        // must stay writable, so `$_` is not the read-only topic there.
        // Otherwise the topic is read-only PER ITEM (decided in the loop): it
        // usually aliases the item directly, with no container of its own, so
        // `$_ = ...` is rakudo's "Cannot assign to an immutable value" -- but an
        // item that IS a live container (a `take-rw`'d cell in a `gather`
        // sequence) must stay assignable, and the write goes through the cell
        // to the original variable/element.
        let topic_readonly_per_item =
            !spec.is_rw && param_name.is_none() && spec.multi_param_names.is_empty();
        if !spec.is_rw
            && let (Some(sym), Some(name)) = (param_sym, param_name)
            && !name.starts_with('@')
            && !name.starts_with('%')
        {
            self.lexicals.mark_readonly_sym(sym);
        }

        // `for $lazy -> $a, $b, $c` consumes `arity` elements per iteration and binds
        // them as one chunk, exactly as the eager path does.
        let arity = spec.arity.max(1) as usize;
        // Collecting form (`my @a = do for $lazy { ... }`): mirror the eager
        // path's protocol — each iteration's body value is popped off the
        // stack into `collected`, and the loop pushes one array at the end.
        // Without this, every iteration's value piled up on the VM stack and
        // whatever consumed the loop's result saw only the top one
        // (t/do-for-lazy-gather-collect.t; the historical symptom was "the
        // first iteration's value is dropped").
        // ADR-0052 Slice 1: the base is owned unconditionally and every
        // iteration truncates back to it, collecting or not.
        let stack_base = self.stack.len();
        let mut collected = if spec.collect { Some(Vec::new()) } else { None };
        let mut idx: usize = start_idx;
        // Nested-resume entry: when the slot holds a state for a loop nested
        // INSIDE this body (its loop_ip lies in the body range), the resumed
        // iteration's first body run starts AT that loop op — re-running the
        // ops before it would replay completed sibling loops / side effects.
        let this_code_id = code.ops.as_ptr() as usize;
        let mut nested_entry: Option<usize> =
            self.async_state.gather_resume_body_ip.take().or_else(|| {
                self.async_state
                    .gather_for_loop_resume
                    .as_ref()
                    .and_then(|s| s.nested_loop_site(this_code_id))
                    .filter(|lip| *lip > body_start && *lip < loop_end)
            });
        // Set once the `IterationEnd` sentinel was reached (#9809): it ends
        // iteration like the end of the list, after a partial final chunk.
        let mut reached_iteration_end = false;
        // Each pull reads only the window the loop is about to consume
        // (`force_lazy_list_vm_window`), never the whole reified prefix:
        // copying the prefix on every iteration made the loop quadratic
        // (#10780). `window` holds elements `window_start..` of the list.
        //
        // A sequence spec (`1, 2 ... *`, an unbounded Range's `.succ` steps)
        // runs no user code, so producing its elements ahead is unobservable:
        // force it in doubling batches. Anything else (a gather, a `.map`
        // pipe) is forced one iteration's chunk at a time so its side effects
        // interleave with the body as in Rakudo.
        let pure_source = ll.sequence_spec.is_some();
        let mut window: Vec<Value> = Vec::new();
        let mut window_start: usize = idx;
        'for_loop: loop {
            if reached_iteration_end {
                break;
            }
            // Force enough elements for one iteration's chunk
            if idx < window_start || idx + arity > window_start + window.len() {
                let want = if pure_source {
                    (idx + arity).max(idx * 2).max(64)
                } else {
                    idx + arity
                };
                window = self.force_lazy_list_vm_window(ll, idx, want)?;
                window_start = idx;
            }
            let local = idx - window_start;
            if local >= window.len() {
                break; // No more elements
            }
            let mut end = (local + arity).min(window.len());
            if let Some(pos) = window[local..end].iter().position(Value::is_iteration_end) {
                if pos == 0 {
                    break;
                }
                end = local + pos;
                reached_iteration_end = true;
            }
            let item = if spec.chunks_items() {
                Value::array(window[local..end].to_vec())
            } else {
                window[local].clone()
            };
            idx += arity;

            // Item binding for a plain `$` loop param — see the matching
            // itemization in `vm_for_loop_body.rs` (the eager loop).
            let item = match param_name {
                Some(name)
                    if !name.starts_with(['@', '%', '&', '\\'])
                        && !spec.do_writeback
                        && !spec.param_sigilless
                        && !spec.param_raw =>
                {
                    Self::itemize_loop_param(name, item)
                }
                _ => item,
            };
            // (A Junction threads over a typed parameter.)
            let (item, type_error) = match (param_name, spec.param_type_constraint.as_deref()) {
                (Some(name), Some(of)) if !item.deref_container().is_junction_value() => {
                    match self.bind_typed_loop_item(name, of, item.clone()) {
                        Ok(bound) => (bound, None),
                        Err(refused) => (item, Some(refused)),
                    }
                }
                (None, _) => {
                    let refused = self.check_loop_chunk_types(spec, &item).err();
                    (item, refused)
                }
                _ => (item, None),
            };
            self.topic_state.topic_source_var = None;
            let fatal_error = spec
                .fatal_items
                .then(|| self.element_failure_error(&item))
                .flatten();
            let mut bind_error = if fatal_error.is_some() {
                fatal_error
            } else if type_error.is_some() {
                type_error
            } else if param_name.is_none() {
                self.set_loop_item(&mp_syms, topic_local, chunk_mode, item.clone())
                    .err()
            } else {
                None
            };
            if bind_error.is_none() {
                bind_error = self.check_lazy_loop_item(spec, param_sym, &item).err();
            }
            if topic_readonly_per_item {
                if item.is_container_ref() {
                    self.lexicals.unmark_readonly_sym(topic_sym);
                } else {
                    self.lexicals
                        .mark_readonly_sym_with(topic_sym, crate::ast::ReadonlyKind::Immutable);
                }
            }
            if let Some(sym) = param_sym {
                self.env_mut().insert_sym_noting(sym, item.clone());
            }
            if let Some(slot) = spec.param_local {
                self.locals[slot as usize] = item.clone();
            }
            // The body of a multi-param loop starts with bind statements that assign
            // into the params, so they must not stay read-only from an outer scope.
            for mp_name in &spec.multi_param_names {
                self.lexicals.unmark_readonly(mp_name);
                let key = crate::runtime::sigilless_readonly_key(mp_name);
                self.env_mut().insert_sym_noting(key, Value::FALSE);
            }
            'body_redo: loop {
                let run_start = nested_entry.take().unwrap_or(body_start);
                let mut body_res = match bind_error.take() {
                    Some(e) => Err(e),
                    None => self.run_range(code, run_start, loop_end, compiled_fns),
                };
                // State mutations persist on every exit path (`next`/`redo`/
                // `last`/exception), not just normal completion.
                if !code.state_locals.is_empty() {
                    self.sync_state_locals_in_range(code, body_start, loop_end);
                }
                'iter_outcome: loop {
                    match body_res {
                        Ok(()) => {
                            if let Some(ref mut coll) = collected
                                && self.stack.len() > stack_base
                            {
                                crate::vm::vm_control_ops::collect_loop_value(
                                    coll,
                                    self.stack.pop().unwrap(),
                                );
                            }
                            // Drain any extra values pushed during this iteration.
                            self.stack.truncate(stack_base);
                            // A take in a called routine parked a suspension: the end
                            // of this iteration is where it is sound (#20844).
                            if let Some(signal) = self.for_iteration_take_suspend() {
                                body_res = Err(signal);
                                continue 'iter_outcome;
                            }
                            break 'body_redo;
                        }
                        Err(e) if e.is_succeed() => {
                            // A matched `when` abandons the body mid-range: the
                            // clause's value IS this iteration's value (ADR-0052),
                            // so a collecting loop must take it from the signal —
                            // `do for 1..3 { when 2 { "hit" }; "plain" }` is
                            // ("plain", "hit", "plain") in raku. Drop the abandoned
                            // body's own stack residue first.
                            self.stack.truncate(stack_base);
                            if let Some(ref mut coll) = collected
                                && let Some(v) = e.return_value
                            {
                                crate::vm::vm_control_ops::collect_loop_value(coll, v);
                            }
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
                                self.set_loop_item(
                                    &mp_syms,
                                    topic_local,
                                    chunk_mode,
                                    item.clone(),
                                )?;
                            }
                            if let Some(sym) = param_sym {
                                self.env_mut().insert_sym_noting(sym, item.clone());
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
                            // `LABEL.leave($v)`: the leave value joins the
                            // collection (mirrors the eager path).
                            self.stack.truncate(stack_base);
                            if let Some(v) = e.return_value {
                                if let Some(ref mut coll) = collected {
                                    crate::vm::vm_control_ops::collect_loop_value(coll, v);
                                } else {
                                    self.set_loop_topic(topic_local, chunk_mode, v.clone());
                                    self.stack.push(v);
                                }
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
                            crate::vm::vm_control_ops::collect_loop_control_value(
                                &mut collected,
                                e.return_value,
                            );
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
                            crate::vm::vm_control_ops::collect_loop_control_value(
                                &mut collected,
                                e.return_value,
                            );
                            break 'body_redo;
                        }
                        Err(e)
                            if e.message
                                == crate::runtime::Interpreter::LAZY_GATHER_TAKE_LIMIT_SIGNAL =>
                        {
                            // Save lazy-gather for-loop state for coroutine resumption.
                            // A state already in the slot belongs to a loop nested
                            // inside this body: chain it (and re-enter the CURRENT
                            // chunk, which starts at idx - arity, so that loop can
                            // continue) instead of overwriting it.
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
                            let resume_body_ip = take_site.map(|(_, t)| t + 1);
                            self.async_state.gather_for_loop_resume =
                                Some(crate::value::ForLoopResumeState::LazyGather {
                                    lazy_list: ll_arc,
                                    next_index: if nested.is_some() || resume_body_ip.is_some() {
                                        idx.saturating_sub(arity)
                                    } else {
                                        idx
                                    },
                                    code_id,
                                    loop_ip: body_start - 1,
                                    resume_body_ip,
                                    inner: nested.map(Box::new),
                                });
                            if !spec.is_rw
                                && let Some(sym) = param_sym
                            {
                                self.lexicals.unmark_readonly_sym(sym);
                            }
                            self.lexicals.restore_topic_readonly(saved_topic_readonly);
                            self.topic_state.restore_topic_source(saved_topic_source);
                            self.restore_loop_topic(
                                spec,
                                saved_topic,
                                saved_topic_local,
                                chunk_mode,
                            );
                            if let Some(entry) = saved_param {
                                self.restore_saved_for_param(entry);
                            }
                            return Err(e);
                        }
                        Err(e) => {
                            if !spec.is_rw
                                && let Some(sym) = param_sym
                            {
                                self.lexicals.unmark_readonly_sym(sym);
                            }
                            self.lexicals.restore_topic_readonly(saved_topic_readonly);
                            self.restore_loop_topic(
                                spec,
                                saved_topic,
                                saved_topic_local,
                                chunk_mode,
                            );
                            if let Some(entry) = saved_param {
                                self.restore_saved_for_param(entry);
                            }
                            return Err(e);
                        }
                    }
                }
            }
            if self.control.is_halted() {
                break;
            }
        }

        if !spec.is_rw
            && let Some(sym) = param_sym
        {
            self.lexicals.unmark_readonly_sym(sym);
        }
        self.lexicals.restore_topic_readonly(saved_topic_readonly);
        self.topic_state.restore_topic_source(saved_topic_source);
        self.restore_loop_topic(spec, saved_topic, saved_topic_local, chunk_mode);
        if let Some(entry) = saved_param {
            self.topic_state.for_param_restore_stack.push(entry);
        }
        if let Some(coll) = collected {
            self.stack.push(Value::array(coll));
        }
        Ok(())
    }

    /// Iterate lazily over IO lines from a file handle.
    /// Reads one line at a time so that $fh.tell reflects the current position.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_for_loop_lazy_io_lines(
        &mut self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        handle: &Value,
        kv: bool,
        words: bool,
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
        let param_name = spec
            .param_idx
            .map(|idx| match code.constants[idx as usize].view() {
                ValueView::Str(s) => s.to_string(),
                _ => unreachable!("ForLoop param must be a string constant"),
            });

        let arity = spec.arity.max(1) as usize;
        let _writes_back_topic =
            spec.param_idx.is_none() && spec.param_local.is_none() && spec.arity <= 1;
        let saved_topic = self.env().get("_").cloned();
        // The topic's local slot, when this frame has one (see
        // `save_loop_topic_local`): the loop must mirror each item into it.
        let saved_topic_local = self.save_loop_topic_local(spec);
        let topic_local = saved_topic_local.as_ref().map(|saved| saved.slot);
        let chunk_mode = LoopItemSink::of(spec);
        let mp_syms = super::vm_for_loop_slot_bind::multi_param_syms(spec, code);
        let saved_topic_source = self.topic_state.take_topic_source();
        let mut collected = if spec.collect { Some(Vec::new()) } else { None };
        // ADR-0052 Slice 1: unconditional base, truncated after every iteration.
        let stack_base = self.stack.len();

        let mut line_index: i64 = 0;

        'for_loop: loop {
            // Read the next record (word or line) from the handle
            let line = if words {
                self.read_word_from_handle_value(handle)?
            } else {
                loan_env!(self, read_line_from_handle_value(handle))?
            };
            let Some(line_str) = line else {
                break 'for_loop; // EOF
            };
            let line_val = Value::str(line_str);

            // Build the item for this iteration
            let item = if kv {
                // .kv mode: produce [index, value] pairs.
                // With arity 2, chunk into pairs for `-> \k, \v`.
                if arity >= 2 {
                    // The for-loop expects individual items that get chunked.
                    // We produce two items per line: index and value.
                    // Run the body once with the pair as an array.
                    let pair = Value::array(vec![Value::int(line_index), line_val]);
                    line_index += 1;
                    pair
                } else {
                    // arity 1: interleave index and value as separate iterations
                    // This is unusual for .kv in a for loop but handle it.
                    // We'd need to run the body twice per line, once for index
                    // and once for value. For now, produce a flat pair.
                    let pair = Value::array(vec![Value::int(line_index), line_val]);
                    line_index += 1;
                    pair
                }
            } else {
                line_index += 1;
                line_val
            };

            // Item binding for a plain `$` loop param — see the matching
            // itemization in `vm_for_loop_body.rs` (the eager loop).
            let item = match param_name.as_deref() {
                Some(name)
                    if !name.starts_with(['@', '%', '&', '\\'])
                        && !spec.do_writeback
                        && !spec.param_sigilless
                        && !spec.param_raw =>
                {
                    Self::itemize_loop_param(name, item)
                }
                _ => item,
            };
            // Set up parameters
            let mut bind_error = if param_name.is_none() {
                self.set_loop_item(&mp_syms, topic_local, chunk_mode, item.clone())
                    .err()
            } else {
                None
            };
            if let Some(ref name) = param_name {
                self.env_mut().insert(name.clone(), item.clone());
                if let Some(bare) = name.strip_prefix("&^") {
                    self.env_mut().insert(format!("&{}", bare), item.clone());
                } else if let Some(bare) = name.strip_prefix('^') {
                    self.env_mut().insert(bare.to_string(), item.clone());
                }
            }
            if let Some(slot) = spec.param_local {
                self.locals[slot as usize] = item.clone();
            }
            if !spec.is_rw
                && let Some(ref name) = param_name
            {
                self.lexicals.mark_readonly(name);
            }
            if bind_error.is_none() {
                let param = param_name.as_deref().map(Symbol::intern);
                bind_error = self.check_lazy_loop_item(spec, param, &item).err();
            }

            'body_redo: loop {
                let body_res = match bind_error.take() {
                    Some(e) => Err(e),
                    None => self.run_range(code, body_start, loop_end, compiled_fns),
                };
                // State mutations persist on every exit path (`next`/`redo`/
                // `last`/exception), not just normal completion.
                if !code.state_locals.is_empty() {
                    self.sync_state_locals_in_range(code, body_start, loop_end);
                }
                match body_res {
                    Ok(()) => {
                        if let Some(ref mut coll) = collected
                            && self.stack.len() > stack_base
                        {
                            let val = self.stack.pop().unwrap();
                            crate::vm::vm_control_ops::collect_loop_value(coll, val);
                        }
                        self.stack.truncate(stack_base);
                        break 'body_redo;
                    }
                    Err(e) if e.is_succeed() => {
                        // A matched `when` abandons the body mid-range: the
                        // clause's value IS this iteration's value (ADR-0052),
                        // so a collecting loop must take it from the signal —
                        // `do for 1..3 { when 2 { "hit" }; "plain" }` is
                        // ("plain", "hit", "plain") in raku. Drop the abandoned
                        // body's own stack residue first.
                        self.stack.truncate(stack_base);
                        if let Some(ref mut coll) = collected
                            && let Some(v) = e.return_value
                        {
                            crate::vm::vm_control_ops::collect_loop_value(coll, v);
                        }
                        break 'body_redo;
                    }
                    Err(e)
                        if e.is_redo()
                            && crate::vm::vm_helpers_lazy::label_matches(&e.label, &spec.label) =>
                    {
                        self.stack.truncate(stack_base);
                        if param_name.is_none() {
                            self.set_loop_item(&mp_syms, topic_local, chunk_mode, item.clone())?;
                        }
                        if let Some(ref name) = param_name {
                            self.env_mut().insert(name.clone(), item.clone());
                        }
                        if let Some(slot) = spec.param_local {
                            self.locals[slot as usize] = item.clone();
                        }
                        continue 'body_redo;
                    }
                    Err(e)
                        if e.is_last()
                            && crate::vm::vm_helpers_lazy::label_matches(&e.label, &spec.label) =>
                    {
                        self.stack.truncate(stack_base);
                        crate::vm::vm_control_ops::collect_loop_control_value(
                            &mut collected,
                            e.return_value,
                        );
                        break 'for_loop;
                    }
                    Err(e)
                        if e.is_next()
                            && crate::vm::vm_helpers_lazy::label_matches(&e.label, &spec.label) =>
                    {
                        self.stack.truncate(stack_base);
                        crate::vm::vm_control_ops::collect_loop_control_value(
                            &mut collected,
                            e.return_value,
                        );
                        break 'body_redo;
                    }
                    Err(e) => {
                        if !spec.is_rw
                            && let Some(ref name) = param_name
                        {
                            self.lexicals.unmark_readonly(name);
                        }
                        self.restore_loop_topic(spec, saved_topic, saved_topic_local, chunk_mode);
                        return Err(e);
                    }
                }
            }
            if self.control.is_halted() {
                break;
            }
        }

        // Cleanup
        if !spec.is_rw
            && let Some(ref name) = param_name
        {
            self.lexicals.unmark_readonly(name);
        }
        self.topic_state.restore_topic_source(saved_topic_source);
        self.restore_loop_topic(spec, saved_topic, saved_topic_local, chunk_mode);
        if let Some(coll) = collected {
            self.stack.push(Value::array(coll));
        }
        Ok(())
    }
}
