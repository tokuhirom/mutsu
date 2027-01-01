use super::*;
use crate::runtime::map_grep_plan::{InlineLoopKind, MapGrepPlanSlot};
use crate::runtime::resolution_grep_loop::LoopSource;
use crate::runtime::resolution_map_grep::{bind_loop_topic, check_rw_loop_param};
use crate::value::{PullOut, ValueView};
use crate::core_ext::MapGrepPlanSlotMapGrepPlanExt;

impl Interpreter {
    /// Maps `src` into `out` (see `eval_map_over_items_into`),
    /// recording in `wrote_back` whether an element was actually written back
    /// (Raku's rw binding of `$_` / an `is rw` param), also when the callback
    /// dies part way: a deferred rw `.map` then publishes the elements written
    /// so far, keeps what was produced and resumes after the failing element
    /// (#12401).
    ///
    /// The caller must only refresh the source array when that flag is set: a
    /// read-only block leaves the source untouched, and rebuilding it anyway
    /// would drop the container's per-slot metadata — most visibly the
    /// `initialized` bitmap, so a `:delete`d slot stopped reading as a hole and
    /// a later trailing-element `:delete` could no longer truncate the array
    /// (roast/S32-array/delete.t).
    ///
    /// `slot` keeps the callback's loop plan across calls: a deferred `.map`
    /// pulled a chunk at a time reuses it on every pull
    /// (`runtime/map_grep_plan.rs`).
    // Cost: one callback call per element (per `arity` elements for a
    // multi-parameter block).
    pub(crate) fn eval_map_over_items_rw_into(
        &mut self,
        func: Option<Value>,
        src: &mut LoopSource<'_>,
        elements: Option<(Value, usize)>,
        slot: &mut MapGrepPlanSlot,
        out: &mut PullOut,
        wrote_back: &std::cell::Cell<bool>,
    ) -> Result<(), RuntimeError> {
        let consumed_base = out.consumed;
        let produced_base = out.produced.len();
        src.reads_values = out.reads_values;
        // This construct handles `next`/`last`/`redo`, so a loop-control
        // statement raised anywhere in its dynamic extent has somewhere to go
        // (`runtime/loop_handler_depth.rs`). Without the guard the raise site
        // would convert the signal into a thrown `X::ControlFlow` and silently
        // break this loop.
        let _loop_handler = crate::runtime::loop_handler_depth::LoopHandlerGuard::calling(func.as_ref());
        let topic_key = crate::symbol::wk::rw_map_topic();
        if let Some(func_ref) = func.as_ref()
            && let ValueView::Sub(data) = func_ref.view()
        {
            // Nothing to iterate: the block is never invoked, so no element can
            // be produced and nothing can be written back. Both branches below
            // reach exactly this value for an empty input — returning here just
            // skips the setup they would do first (block compile lookup, the
            // env save/restore of every key the block captured, the
            // nested-register frame). `@!resources.map(*.flat)` over an empty
            // attribute array is the shape a `TWEAK` body uses, and paying that
            // setup per construction was the single largest component of
            // bench-ctor. It also stops an inner empty map from removing the
            // enclosing map's `topic_key` mid-iteration.
            if !src.has(1) {
                return Ok(());
            }
            let data = data.clone();
            // A plan in `slot` means an earlier chunk of this same Seq already
            // classified the callback as inline-loop material: the checks
            // below are a pure function of the callback.
            let cached_plan = self.cached_inline_loop_plan(&data, InlineLoopKind::MapRw, slot);
            let needs_call_path = cached_plan.is_none() && {
                let requires_full_binding = data.param_defs.iter().any(|pd| {
                    pd.named
                        || pd.slurpy
                        || pd.sigilless
                        || pd.optional_marker
                        || pd.default.is_some()
                        || pd.type_constraint.is_some()
                        || pd.where_constraint.is_some()
                        || pd.sub_signature.is_some()
                        || pd.outer_sub_signature.is_some()
                        // The binder refuses an element that is no code value.
                        || pd.name.starts_with('&')
                        || pd.code_signature.is_some()
                        || pd.shape_constraints.is_some()
                        || pd.traits.iter().any(|t| t == "copy")
                });
                // A routine callback must run through the real call path so a
                // `return` in its body ends THAT call with the returned value
                // (routine semantics) — see the same gate in `eval_map_over_items`.
                let is_routine_callback = (!data.is_bare_block
                    && data.compiled_code.as_ref().is_some_and(|cc| cc.is_routine)
                    && !super::resolution_map_grep::sub_is_whatever_code(&data)
                    // A placeholder block (`{ $^x.value }`) is a Block, not a
                    // Routine, even though its compile path currently flags
                    // is_routine (it compiles as a named-anon-sub body). It must
                    // stay on the fast path: the general call machinery binds a
                    // Pair element as a NAMED argument, leaving the placeholder
                    // positional unbound (t/map-native-pairs.t).
                    && crate::ast::collect_placeholders_shallow(&data.body).is_empty())
                    // A body-less routine Sub (plan-derived, ADR-0019 C6e-3) must
                    // take the real call path — see `eval_map_over_items`.
                    || (data.body.is_empty() && data.compiled_routine.is_some());
                requires_full_binding
                    || is_routine_callback
                    || super::resolution_map_grep::sub_is_call_carrier(&data)
                    || super::callback_containers::hands_out_capture(&data)
                    || super::resolution_map_grep::sub_reads_block_var(&data)
                    || super::resolution_map_grep::sub_declares_named_routines(&data)
                    || super::resolution_map_grep::sub_declares_return(&data)
            };
            if needs_call_path {
                // Fall through to call_sub_value path for complex cases
                let keeps_outer_topic = super::resolution_map_grep::block_keeps_outer_topic(&data);
                let arity = self.sub_group(&data);
                // An explicit `is rw`/`is raw` scalar block param (`-> Int $x
                // is rw { $x++ }`) rw-aliases the source element's container,
                // same as a `$_`-mutating block via `topic_key` below -- but a
                // NAMED param never mirrors into `topic_key` (that mirror only
                // ever tracks `$_`/`_` writes), so it needs its own writable
                // cell, the same transient-`ContainerRef` pattern
                // `deepmap_leaf_call` uses. Only a single, non-assumed param
                // qualifies -- a multi-arity block has no one element to alias.
                let rw_param = (arity == 1)
                    .then(|| data.param_defs.get(data.assumed_positional.len()))
                    .flatten()
                    .filter(|pd| pd.traits.iter().any(|t| t == "rw" || t == "raw"));
                let chunk_at = |items: &[Value], i: usize| items[i..(i + arity).min(items.len())].to_vec();
                let mut i = 0usize;
                if crate::vm::signature_block_runs_light(&data) {
                    match self.light_map_front(&data, arity, src, slot, out, None)? {
                        Some(at) => i = at,
                        None => return Ok(()),
                    }
                }
                // The callback's `FIRST` runs in its own body, on the first call of
                // this clone (#17945); the slot only records that the loop started.
                slot.take_first_phaser(src.has(1));
                let mut by_last = false;
                while !src.satisfied(&mut out.produced, produced_base) && src.has(i + 1) {
                    src.has(i + arity);
                    slot.last_call_args = Some(chunk_at(&src.buf, i));
                    out.consumed = consumed_base + (i + arity).min(src.buf.len());
                    let called: Result<Value, RuntimeError> = (|| -> Result<Value, RuntimeError> { Ok(if let Some(pd) = rw_param {
                        check_rw_loop_param(pd, &src.buf[i], false)?;
                        let element = match src.buf[i].view() {
                            ValueView::ContainerRef(element) => Some(element.clone()),
                            _ => None,
                        };
                        let own = element.is_some();
                        let cell = element.unwrap_or_else(|| {
                            crate::gc::Gc::new(crate::value::ContainerCell::new(src.buf[i].clone()))
                        });
                        let res = self.call_sub_value(
                            Value::sub_value(data.clone()),
                            vec![Value::container_ref(cell.clone())])?;
                        if !own {
                            src.buf[i] = cell.load();
                            wrote_back.set(true);
                        }
                        res.deref_container()
                    } else {
                        // A short final chunk (fewer than `arity` elements
                        // remain) is not an error here — an optional trailing
                        // parameter (`-> $a, $b? {...}`) binds its missing
                        // slot to the default/`Any` via the normal call
                        // machinery below, the same way the List sibling's
                        // batch loop (`eval_map_over_items`) already handles
                        // it. A block whose trailing params are all mandatory
                        // still raises "Too few positionals" from that same
                        // call, matching raku.
                        let chunk: Vec<Value> = if arity == 1 {
                            vec![src.buf[i].clone()]
                        } else {
                            src.buf[i..(i + arity).min(src.buf.len())].to_vec()
                        };
                        // A block with its own parameters binds the element to
                        // them, never to `$_`, so nothing is read back from it.
                        // Any other block's `$_` is the element's container.
                        let callable = Value::sub_value(data.clone());
                        if keeps_outer_topic {
                            let v = self.vm_call_on_value(callable.clone(), chunk, None)?;
                            super::callback_containers::kept_result(&callable, v)
                        } else if arity == 1 {
                            let (v, written) =
                                self.call_block_on_element(callable, src.buf[i].clone());
                            if let Some(written) = written {
                                src.buf[i] = written;
                                wrote_back.set(true);
                            }
                            v?
                        } else {
                            self.call_sub_value(callable, chunk)?
                        }
                    }) })();
                    // `next`/`last` in a signature-bearing block (`-> (:$key, :$value)
                    // { next if ... }`) end the item / the map, as the inline loop
                    // below does; `next VALUE` / `last VALUE` contribute the value.
                    let value = match called {
                        Ok(value) => value,
                        Err(e) if e.is_own_redo() => continue,
                        Err(e) if e.is_own_next() => {
                            if let Some(val) = e.return_value {
                                super::resolution_map_grep::push_map_value(&mut out.produced, val);
                            }
                            i += arity;
                            continue;
                        }
                        Err(e) if e.is_own_last() => {
                            self.async_state.map_grep_last_depth =
                                Some(crate::runtime::loop_handler_depth::loop_handler_depth());
                            if let Some(val) = e.return_value {
                                super::resolution_map_grep::push_map_value(&mut out.produced, val);
                            }
                            by_last = true;
                            break;
                        }
                        Err(e) => return Err(e),
                    };
                    let value = self.reify_finite_pipe_value(value)?;
                    super::resolution_map_grep::push_map_value(&mut out.produced, value);
                    i += arity;
                }
                self.env.remove_sym(topic_key);
                if slot.last_call_args.is_some()
                    && slot.take_last_phaser(by_last || src.ran_out(&mut out.produced, produced_base, i))
                    && let Some(last) = slot.last_call_args.take()
                {
                    self.call_block_loop_phasers(&data, crate::ast::PhaserKind::Last, last)?;
                }
                return Ok(());
            }

            let arity = crate::runtime::map_grep_plan::inline_loop_arity(&data);
            // See the rw_param comment on the call_sub_value branch above --
            // same shape check, for the untyped/unconstrained param that took
            // this env-insert fast path instead.
            let rw_param = (arity == 1)
                .then(|| data.param_defs.get(data.assumed_positional.len()))
                .flatten()
                .filter(|pd| pd.traits.iter().any(|t| t == "rw" || t == "raw"));
            let front = self.light_map_front(&data, arity, src, slot, out, elements.as_ref())?;
            let Some(start) = front else {
                return Ok(());
            };
            let PullOut {
                produced: result,
                consumed,
                ..
            } = &mut *out;

            // Compile once, reuse VM for every iteration (and reuse a cached
            // compile across repeated calls to this same closure literal —
            // see `compile_loop_block_cached`). Without the cache every single
            // `@a.map(...)` call re-ran the whole compiler on the block's AST:
            // `@!resources.map(*.flat)` inside a TWEAK cost ~19us per
            // construction on an EMPTY array, which was the largest single
            // component of bench-ctor. The plan also holds the capture merge's
            // classification, so a deferred map pulled one element at a time
            // (a `for` loop, #9936) pays none of this per element
            // (`runtime/map_grep_plan.rs`).
            //
            // ADR-0058 §9.4: same capture-priority rule as the plain loop, and
            // for the same reason — this loop is no longer run inside the
            // frame that created the block. Once `@a.map` deferred, the pull
            // happens wherever the Seq is consumed, so a same-named lexical
            // live in THAT frame silently shadowed the block's own free
            // variable (`sub p($f) { my $c = C.new($f); @data.map: { $c.use }
            // }` read the unit's `$c` — caught by the bundled-library gate on
            // `Text::CSV`'s `66_formula.t`).
            let plan = match cached_plan {
                Some(plan) => plan,
                None => self.inline_loop_plan(&data, InlineLoopKind::MapRw, slot),
            };
            let (code, compiled_fns) = (&plan.code, &plan.fns);
            let declares_routines =
                crate::compiler::Compiler::stmts_declare_routines(&data.body);
            // A body that reads its single topic from its slot only and
            // captures nothing touches no env binding: nothing to install
            // or to save and restore around the loop (#22833).
            let env_untouched = arity == 1
                && rw_param.is_none()
                && plan.topic_env_free
                && plan.topic_unobservable
                && (plan.captures.is_empty() || plan.copied_pair_topic)
                && data.fixtures.is_none()
                && super::resolution_map_grep::implicit_topic_block(&data)
                && !data
                    .body
                    .iter()
                    .any(|s| matches!(s, crate::ast::Stmt::Phaser { .. }))
                && crate::vm::vm_jit::USER_INFIX_DECLS.load(std::sync::atomic::Ordering::Relaxed)
                    == 0;
            let saved = (!env_untouched).then(|| self.enter_inline_loop_env(&data, &plan));
            let block_frame = (env_untouched && plan.has_block_frame)
                .then(|| self.enter_loop_block_frame());

            // A `$_`-referencing WhateverCode (`@a.map(* eq $_)`) binds the
            // element to its `*` placeholder, so `$_` must keep referring to the
            // CALLER's topic — only a bare block topicalizes `$_` to the element.
            // The List sibling (`eval_map_over_items`) and the grep loop below
            // both route their topic bind through `bind_loop_topic` for this;
            // this loop used to insert the element unconditionally, so
            // `@a.map(* eq $_)` compared each element against itself
            // (t/whatever-code-topic.t). When the topic is the caller's it is
            // NOT an alias for the element either, so it must not write back.
            let keeps_outer_topic = plan.keeps_outer_topic;
            let outer_topic = self.env.get_sym(crate::symbol::wk::topic()).cloned();
            // See `CompiledCode::immutable_topic` / `set_loop_topic_readonly`.
            let immutable_topic = plan.immutable_topic;
            let topic_per_element = plan.topic_per_element;
            // A single-topic body that cannot observe its topic's container
            // (`plan.topic_unobservable`: it cannot write, bind or capture
            // `$_`, call user code, or reach the source by another name) can
            // write nothing back, so this loop runs it as the plain map loop
            // does (#19360, #19387): the element's value is the topic, seeded
            // into the body's topic slot, with no write-back key to clear or
            // read and no readonly scope. `* * 2` and `{ $_ * 2 }` over an
            // `Array` take this.
            let lean_topic = arity == 1
                && rw_param.is_none()
                && plan.topic_unobservable
                && super::resolution_map_grep::implicit_topic_block(&data);
            let topic_slot = plan.topic_slot.filter(|_| lean_topic);
            let topic_env_free = topic_slot.is_some()
                && plan.topic_env_free
                && crate::vm::vm_jit::USER_INFIX_DECLS.load(std::sync::atomic::Ordering::Relaxed) == 0;

            // CP-3 collapse: run the rw map loop with fresh execution registers
            // (replaces the `mem::take(self)` + `VM::new` sub-VM). The closure
            // returns the loop's Result; `with_nested_registers` restores the
            // outer registers and flags env_dirty. The `saved`/`topic_key` env
            // restore is hoisted to after the call (ran on every old exit).
            // Runtime transitive vouching: see `frame_authoritative_set`.
            let block_authoritative = &plan.block_authoritative;
            // ADR-0027: see the matching comment in `eval_map_over_items`
            // (`resolution_map_grep.rs`).
            let block_owned = &data.owned_captures;
            let loop_result: Result<(), RuntimeError> = self.with_nested_registers(|vm| {
                // Scope `state` variables to the closure instance — the body was
                // re-compiled fresh, so two distinct blocks share compile-time
                // state keys (see the same line in `eval_map_over_items`).
                vm.lexicals.state_scope_id.set(Some(vm.callable_state_scope(&data)));
                // The callback's `FIRST` runs in its own body, on the first call of
                // this clone (#17945); the slot only records that the loop started.
                vm.topic_state.topic_owner = slot.topic_owner.clone();
                vm.topic_state.copied_pair_body = if slot.pair_values_copied {
                    std::ptr::from_ref::<CompiledCode>(code) as usize
                } else {
                    0
                };
                slot.take_first_phaser(src.has(1));
                // A `NEXT` phaser fires after every iteration, including one
                // ended by `next` (not by `last`).
                let has_next_phaser = data.body.iter().any(|s| {
                    matches!(s, crate::ast::Stmt::Phaser { kind: crate::ast::PhaserKind::Next, .. })
                });
                // A closed integer body runs natively for a plain `Int`
                // element (`vm_map_kernel`); anything else runs the body.
                let mut kernel = topic_slot
                    .filter(|_| topic_env_free && !has_next_phaser)
                    .and_then(|slot| {
                        crate::vm::vm_map_kernel::MapKernel::for_callback(code, slot, src.buf.len(), false)
                    });
                let mut i = start;
                let mut array_topic = crate::vm::vm_element_operand_name::ArrayTopic::default();
                let mut by_last = false;
                // B1 (ADR-22833 Amendment 2): an env-untouched body takes the
                // lean per-item loop, which shares this loop's item arms.
                if let Some(topic_slot) = topic_slot.filter(|_| {
                    env_untouched && plan.param_slots.is_none() && !has_next_phaser
                }) {
                    let run = super::map_lean_item_loop::LeanMapRun {
                        elements: elements.as_ref(),
                        code,
                        compiled_fns,
                        declares_routines,
                        topic_slot,
                        start,
                        consumed_base,
                        produced_base,
                        authoritative: block_authoritative,
                        owned: block_owned,
                    };
                    (i, by_last) = vm.run_lean_map_items(
                        &run,
                        src,
                        result,
                        consumed,
                        kernel.take(),
                    )?;
                }
                let mut light = (topic_slot.is_none() && rw_param.is_none() && !has_next_phaser)
                    .then(|| vm.light_item_block(&data, code, arity))
                    .flatten();
                while !by_last && !src.satisfied(result, produced_base) && src.has(i + 1) {
                    if arity > 1 && !src.has(i + arity) {
                        return Err(RuntimeError::too_few_elements(arity, src.buf.len() - i));
                    }
                    // The elements taken, this one included: if the callback
                    // dies, the Seq resumes after it (#12401).
                    *consumed = consumed_base + i + arity;
                    own_shared_elements(&mut src.buf[i..i + arity], elements.as_ref(), i);
                    array_topic.bind(vm, elements.as_ref().map(|(a, start)| (a, start + i)), &src.buf[i]);
                    if let Some(k) = kernel.as_mut()
                        && let Some(val) = k.call(&super::resolution_map_grep::unobservable_topic(
                            &src.buf[i],
                        ))
                    {
                        super::resolution_map_grep::push_map_value(result, val);
                        i += arity;
                        continue;
                    }
                    if let Some(block) = light.as_mut()
                        && let Some(last) =
                            vm.light_map_item(block, &src.buf[i..i + arity], result)
                    {
                        by_last = last?;
                        if by_last {
                            break;
                        }
                        i += arity;
                        continue;
                    }
                    vm.frame_authoritative = block_authoritative.clone();
                    vm.frame_owned = block_owned.clone();
                    // Set when `rw_param` is active: the transient cell this
                    // iteration's param is bound to, read back after the call
                    // instead of `topic_key` (which never mirrors a NAMED
                    // param write, only `$_`/`_`).
                    let mut rw_cell: Option<crate::gc::Gc<crate::value::ContainerCell>> = None;
                    let mut seed_topic: Option<Value> = None;
                    // The element this iteration bound to `$_` by value, to
                    // tell whether a callee's rw writeback re-seated it.
                    let mut bound_topic: Option<Value> = None;
                    if lean_topic {
                        let topic = super::resolution_map_grep::unobservable_topic(&src.buf[i]);
                        if !topic_env_free {
                            if let Some(&p) = plan.param_syms.first() {
                                vm.env_mut().insert_sym_noting(p, topic.clone());
                            }
                            bind_loop_topic(vm.env_mut(), &topic, false, &outer_topic);
                        }
                        // The body reads its topic slot, if it has one.
                        seed_topic = topic_slot.map(|_| topic);
                    } else {
                        let assumed_count = data.assumed_positional.len();
                        for (idx, val) in data.assumed_positional.iter().enumerate() {
                            if let Some(&p) = plan.param_syms.get(idx) {
                                vm.env_mut().insert_sym_noting(p, val.clone());
                            }
                        }
                        // Clear the topic tracker before each iteration
                        vm.env_mut().remove_sym(topic_key);
                        if arity == 1 {
                            let item = src.buf[i].clone();
                            if let Some(&p) = plan.param_syms.get(assumed_count) {
                                if let Some(pd) = rw_param {
                                    check_rw_loop_param(pd, &item, false)?;
                                    // The param is a plain scalar of its own: an
                                    // enclosing `\x`'s readonly marker (same bare
                                    // name) does not apply to it (#11700).
                                    if crate::env::sigilless_readonly_keys_possible() {
                                        vm.env_mut().remove_sym(
                                            crate::runtime::sigilless_readonly_key(
                                                &rw_param
                                                    .map(|pd| pd.name.clone())
                                                    .unwrap_or_default(),
                                            ),
                                        );
                                    }
                                    let cell = match item.view() {
                                        ValueView::ContainerRef(element) => element.clone(),
                                        _ => crate::gc::Gc::new(
                                            crate::value::ContainerCell::new(item.clone()),
                                        ),
                                    };
                                    vm.env_mut()
                                        .insert_sym_noting(p, Value::container_ref(cell.clone()));
                                    rw_cell = Some(cell);
                                } else {
                                    let bound =
                                        vm.loop_param_value(&data, assumed_count, item.clone());
                                    vm.env_mut().insert_sym_noting(p, bound);
                                }
                            }
                            // A raw/rw param named `_` (a WhateverCode `* += 1`)
                            // IS the topic: re-binding `_` by value here would
                            // replace the container bound above.
                            if !rw_param.is_some_and(|pd| pd.name == "_") {
                                bind_loop_topic(
                                    vm.env_mut(),
                                    &item,
                                    keeps_outer_topic,
                                    &outer_topic,
                                );
                                if !keeps_outer_topic && rw_param.is_none() {
                                    bound_topic = Some(item.clone());
                                    vm.seat_topic_element(
                                        elements
                                            .as_ref()
                                            .filter(|_| !immutable_topic)
                                            .map(|(array, first)| (array, first + i)),
                                        code,
                                    );
                                }
                            }
                        } else {
                            // The topic is the first element; a `$_` parameter among the
                            // block's own is bound after it and wins.
                            bind_loop_topic(
                                vm.env_mut(),
                                &src.buf[i],
                                keeps_outer_topic,
                                &outer_topic,
                            );
                            for (idx, &p) in plan.param_syms.iter().skip(assumed_count).enumerate()
                            {
                                if i + idx < src.buf.len() {
                                    if let Some(pd) = data.param_defs.get(assumed_count + idx) {
                                        check_rw_loop_param(pd, &src.buf[i + idx], false)?;
                                    }
                                    let bound = vm.loop_param_value(
                                        &data,
                                        assumed_count + idx,
                                        src.buf[i + idx].clone(),
                                    );
                                    vm.env_mut().insert_sym_noting(p, bound);
                                }
                            }
                        }
                    }
                    let writeback = |list_items: &mut [Value], vm: &Interpreter| {
                        if arity != 1 || lean_topic || list_items[i].is_container_ref() {
                            // An element bound as its own container has had
                            // every write already.
                            return;
                        }
                        let element = elements.as_ref().map(|(array, first)| (array, first + i));
                        if bound_topic.is_some()
                            && let Some(cell) = vm.captured_topic_cell(element)
                        {
                            // The body captured the topic, which made the
                            // element a cell; a later write-back keeps it.
                            list_items[i] = cell;
                            return;
                        }
                        if let Some(cell) = &rw_cell {
                            // An explicit `is rw` param aliases the element
                            // regardless of where `$_` points.
                            list_items[i] = cell.load();
                            wrote_back.set(true);
                        } else if !keeps_outer_topic
                            && let Some(mutated) = vm.env().get_sym(topic_key).cloned()
                        {
                            // Only a block that topicalizes `$_` to the element
                            // rw-aliases it; when `$_` is the caller's topic a
                            // write to it must not reach the source array.
                            list_items[i] = mutated;
                            wrote_back.set(true);
                        } else if let Some(bound) = &bound_topic
                            && let Some(now) = vm.env().get_sym(crate::symbol::wk::topic())
                            // `$_ := v` took the topic off the element.
                            && (elements.is_none() || vm.topic_state.topic_element.is_some())
                            && !crate::runtime::values_identical(now, bound)
                        {
                            // A call that bound `$_` to an `is rw` / `is raw`
                            // / sigilless parameter (`r($_)`) wrote it back
                            // into the block's `_` by name, which the
                            // assignment mirror above never sees: the element
                            // is the block's topic, so its write reaches the
                            // source too (#20826).
                            list_items[i] = now.deref_container();
                            wrote_back.set(true);
                        }
                    };
                    let saved_when_matched = vm.topic_state.when_matched();
                    // This loop binds the block's param directly into `env`
                    // (above) instead of going through the normal call machinery
                    // (`bind_function_args_values`/`push_call_frame`), so
                    // `readonly_frames` is never incremented here. A compiled
                    // body that marks itself readonly at runtime -- e.g. a
                    // single-param pointy block's `Stmt::MarkReadonly` prologue
                    // (`compiler/expr_closure.rs`) -- would otherwise mark
                    // `readonly_vars` with `readonly_frames == 0`, which skips
                    // the undo journal entirely (see `mark_readonly_sym_with`)
                    // and leaks the mark PERMANENTLY into every later,
                    // unrelated same-named lexical in the program. Opening a
                    // proper (panic-safe) readonly scope per iteration — the
                    // same guard a real call frame uses — gives this body the
                    // same isolation `call_compiled_closure_with_topic` does.
                    //
                    // A lean-topic body marks nothing, so it opens no scope.
                    let _readonly_guard = (!lean_topic).then(|| {
                        let guard = crate::vm::vm_call_state_guard::ReadonlyFrameGuard::new(vm);
                        vm.lexicals.enter_loop_params(&data.params, &plan.param_syms);
                        super::resolution_map_grep::set_loop_topic_readonly(
                            vm,
                            immutable_topic,
                            topic_per_element,
                        );
                        guard
                    });
                    let seed = topic_slot.zip(seed_topic.clone());
                    let mut param_seeds = Vec::new();
                    vm.param_seeds_from_env(&plan, &mut param_seeds);
                    let outcome = vm.run_loop_body_seeded(
                        code,
                        compiled_fns,
                        declares_routines,
                        seed,
                        &mut param_seeds,
                    );
                    let flow = vm.settle_map_item(
                        outcome,
                        seed_topic.as_ref(),
                        saved_when_matched,
                        result,
                        |vm| writeback(&mut src.buf, vm),
                    )?;
                    match flow {
                        super::map_lean_item_loop::MapItemFlow::Continue => {}
                        super::map_lean_item_loop::MapItemFlow::Redo => continue,
                        super::map_lean_item_loop::MapItemFlow::Last => {
                            by_last = true;
                            break;
                        }
                    }
                    drop(_readonly_guard);
                    if has_next_phaser {
                        match vm.run_block_loop_phasers(&data, crate::ast::PhaserKind::Next) {
                            Err(e) if e.is_own_last() => {
                                vm.async_state.map_grep_last_depth =
                                    Some(crate::runtime::loop_handler_depth::loop_handler_depth());
                                by_last = true;
                                break;
                            }
                            run => run?,
                        }
                    }
                    i += arity;
                }
                // A map block's LAST runs once the loop ends (naturally or by
                // `last`), best-effort as in `eval_map_over_items_into`.
                if i > 0 {
                    slot.last_call_args = Some(src.buf[i.saturating_sub(arity)..i].to_vec());
                }
                if slot.take_last_phaser(by_last || src.ran_out(result, produced_base, i)) {
                    match slot.last_call_args.take() {
                        Some(args) if i == 0 => {
                            let _ = vm.call_block_loop_phasers(
                                &data,
                                crate::ast::PhaserKind::Last,
                                args,
                            );
                        }
                        _ => {
                            let _ = vm.run_block_loop_phasers(&data, crate::ast::PhaserKind::Last);
                        }
                    }
                }

                Ok(())
            });

            self.leave_loop_block_frame(block_frame);
            if let Some(saved) = saved {
                self.leave_inline_loop_env(saved, None);
                self.env.remove_sym(topic_key);
            }
            return loop_result;
        }
        // Non-Sub func: delegate to regular map (which never writes back)
        let rest = std::mem::replace(src, LoopSource::list(Vec::new()));
        self.eval_map_loop(func, rest, &mut MapGrepPlanSlot::default(), out)
    }
}

/// Give each of `items` that shares an Array or a Hash with a variable
/// (`@b[0] = @a`) the container of its element, which the block writes: the
/// item's own cell is the variable's. `elements`: the array the items were read
/// from and the index its first item has there; `at`: where `items` start.
// Cost: O(k), k = items of one call.
fn own_shared_elements(items: &mut [Value], elements: Option<&(Value, usize)>, at: usize) {
    for (offset, item) in items.iter_mut().enumerate() {
        if !item.is_element_share_word() {
            continue;
        }
        *item = elements
            .filter(|(array, first)| {
                Interpreter::promotable_array_len(array).is_some_and(|len| first + at + offset < len)
            })
            .and_then(|(array, first)| array.array_slot_ref(first + at + offset, true))
            .unwrap_or_else(|| {
                Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
                    item.clone(),
                )))
            });
    }
}
