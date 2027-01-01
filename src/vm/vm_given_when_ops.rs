use super::*;
use crate::opcode::WhenMatcherKind;

impl Interpreter {
    #[allow(clippy::too_many_arguments)] // Mirrors the Given opcode operands.
    pub(super) fn exec_given_op(
        &mut self,
        code: &CompiledCode,
        body_end: u32,
        topic_readonly: bool,
        pointy_param_idx: Option<u32>,
        restore_outer_topic: bool,
        has_pointy_topic_binding: bool,
        pointy_rw: bool,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let topic = self.stack.pop().unwrap();
        // A topic expression the compiler cannot see is an lvalue (a method
        // call) may still hand back a container -- `@a.tail`, an `is rw`
        // accessor -- and then the topic aliases it rw, as in raku.
        // An `is rw` routine's deferred hash-entry token or Proxy is such a
        // location too (`without slot(4) { $_ = 5 }`, `with lv() { $_ = 'a' }`,
        // #20087).
        let topic_readonly = topic_readonly
            && !matches!(
                topic.view(),
                ValueView::ContainerRef(_) | ValueView::HashEntryRef { .. }
            )
            && !topic.is_proxy_value();
        // For a pointy block (`given @a -> @p { ... }`), the writeback reads the
        // bound parameter's final value rather than `$_` (Raku binds `@p` to the
        // topic but leaves `$_` undefined). `is copy` is not recorded here, so it
        // copies and does not write back.
        let pointy_param: Option<String> = pointy_param_idx.map(|idx| {
            let constant = &code.constants[idx as usize];
            match constant.view() {
                ValueView::Str(s) => s.to_string(),
                _ => constant.to_string_value(),
            }
        });
        let body_start = *ip + 1;
        let end = body_end as usize;
        let stack_base = self.stack.len();
        // A scalar pointy param's entry value. A param still holding it at
        // block exit was never written, so there is nothing to write back --
        // and writing it anyway would undo a `:=` rebind of the source made
        // inside the block (`given $!line -> $l { $!line := Str }`).
        let pointy_entry_value = pointy_param
            .as_ref()
            .filter(|p| !p.starts_with(['@', '%']))
            .map(|_| topic.clone());

        // Arm capture of the pointy param's final value: its own `VarDecl`
        // makes `exec_block_local_scope_op` treat it as an ordinary vanishing
        // `my`, so that pass captures the slot's live value right before
        // Nil-resetting it, for this op's writeback below to read. Found by
        // peeking the compiled body for the first `SetLocalDecl` — always
        // this param's own synthetic declaration, since `pointy_topic_bind`
        // inserts it as the body's very first statement, ahead of any nested
        // construct's own declarations. See `given_pointy_capture_slots`'s doc
        // comment for why slot identity (not name) is what disambiguates.
        let pointy_capture_slot = pointy_param.as_ref().and_then(|_| {
            code.ops[body_start..end].iter().find_map(|op| match op {
                OpCode::SetLocalDecl { slot, .. } => Some(*slot as usize),
                _ => None,
            })
        });
        if let Some(slot) = pointy_capture_slot {
            self.topic_state.given_pointy_capture_slots.push(slot);
            self.topic_state.given_pointy_captured.push(None);
        }

        self.capture_tagged_topic_element(code, &topic);
        let saved_topic = self.env().get_sym(crate::symbol::wk::topic()).cloned();
        // The body's `$_` is a fresh, untyped lexical: an enclosing routine's
        // typed `$_` parameter (`method load(IO() $_)`) must not coerce or
        // check what the body assigns to it.
        // A block with a written parameter has none: its `$_` is the outer one.
        let saved_topic_type = (!restore_outer_topic)
            .then(|| self.var_type_constraint_sym(crate::symbol::wk::topic()))
            .flatten();
        if saved_topic_type.is_some() {
            self.set_var_type_constraint("_", None);
        }
        let saved_when = self.topic_state.when_matched();
        let saved_topic_source = self.topic_state.take_topic_source();
        let saved_topic_rebound =
            std::mem::replace(&mut self.topic_state.given_topic_rebound, false);
        self.topic_state.given_topic_depth += 1;
        let saved_container_source = self.topic_state.topic_container_source.take();
        let saved_element_source = self.topic_state.element_source.take();
        // A writable `given`/`with` topic must override an inherited readonly
        // mark on `$_`. An outer `for 1..N` marks its bare-value topic
        // immutable, but `with $x { $_ = ... }` aliases the mutable `$x` and
        // is writable in raku. Keep the outer mark's full kind so nested
        // scopes restore it after this topicalizer exits.
        let container_binding_full = self.take_container_ref_for(code);
        let container_source_slot = container_binding_full.as_ref().and_then(|(_, s)| *s);
        let container_binding = container_binding_full.map(|(n, _)| n);
        // An element-source topic (`given %h<k>` / `given @a[i]`) aliases an
        // lvalue element: the final `$_` is written back to that element below,
        // so `$_ = ...` (whole reassign) AND `.push` both propagate. Don't set
        // `topic_source_var` (that is for whole-variable writeback).
        let element_source = saved_element_source;
        self.note_element_topic(&topic, element_source.as_ref());
        // A topic that is the element's own container needs no writeback.
        let element_cell = self.topic_state.element_topic_cell.take();
        // A sigilless lexical is parsed as a bareword, so the compiler cannot
        // know whether its runtime binding is a writable container or a value.
        // Only a successfully captured source cell makes its topic writable.
        let sigilless_source = container_binding
            .as_deref()
            .is_some_and(|name| crate::runtime::term_names::term_spelling(name).is_some());
        let alias_cell = self.given_topic_alias_cell(
            code,
            &topic,
            container_binding.as_deref(),
            container_source_slot,
            (has_pointy_topic_binding && !pointy_rw)
                || element_source.is_some()
                || (topic_readonly && !sigilless_source),
        );
        if container_binding.as_deref() == Some("_")
            && let Some(cell) = &alias_cell
        {
            self.type_outer_topic_cell(cell, saved_topic_type.as_ref());
        }
        // A bare scalar source may itself be a read-only parameter. The
        // compiler recognizes its variable shape, but only this binding
        // lookup can tell whether its topic is writable (#19597).
        let source_readonly_kind = container_binding.as_deref().and_then(|source| {
            self.name_is_readonly_binding_for(source, crate::symbol::Symbol::lookup(source))
                .then(|| {
                    self.lexicals
                        .readonly_kind(source)
                        .unwrap_or(crate::ast::ReadonlyKind::Alias)
                })
        });
        // A sigilless name bound to a value (`-> \v` over a list's items) has no
        // container to alias: the topic is that value (#24544).
        let source_readonly_kind = source_readonly_kind.map(|kind| {
            let is_value = kind == crate::ast::ReadonlyKind::Alias
                && sigilless_source
                && container_source_slot
                    .is_some_and(|slot| self.term_slot_has_no_container(code, slot));
            if is_value {
                crate::ast::ReadonlyKind::Immutable
            } else {
                kind
            }
        });
        let source_readonly = source_readonly_kind.is_some();
        let topic_readonly =
            source_readonly || (topic_readonly && !(sigilless_source && alias_cell.is_some()));
        let entry_topic_kind = self.lexicals.readonly_kind_sym(crate::symbol::wk::topic());
        let clears_inherited_topic_readonly =
            !topic_readonly && pointy_param.is_none() && !restore_outer_topic;
        let saved_topic_readonly = clears_inherited_topic_readonly.then(|| {
            let saved = self.lexicals.readonly_kind_sym(crate::symbol::wk::topic());
            self.lexicals
                .unmark_readonly_sym(crate::symbol::wk::topic());
            saved
        });
        // A sigilless source's captured cell IS the topic: every write through
        // `$_` lands in it, as on the slot-topic path, which records no source
        // name either. A by-name write-back would instead replace the
        // parameter's slot cell with the bare value once the parameter has no
        // env mirror (`sigilless_given_tag.rs`), so a second `with o` saw a
        // value topic.
        if element_source.is_none() && !(sigilless_source && alias_cell.is_some()) {
            self.topic_state.topic_source_var = container_binding.clone();
        }
        // A whole-container topic (`given @a` / `with %h`): `$_` aliases the whole
        // container, so a `.=` metaop on the topic (TopicDotAssign) writes the
        // reassigned value straight through to the `@`/`%` source. Record it so the
        // `.=`-on-`$_` opcode can do that (an element loop never sets this).
        if element_source.is_none()
            && let Some(src) = &container_binding
            && (src.starts_with('@') || src.starts_with('%'))
        {
            self.topic_state.topic_container_source = Some(src.clone());
        }
        // The value the topic was bound to on entry. For an element-source topic
        // (`given $x<k>` / `given @a[i]`), the writeback below re-stores `$_` into
        // that element; if the body never changed `$_`, that writeback is a no-op
        // that must be skipped — re-storing into a *read-only* aggregate (a grammar
        // Match subcapture, `given $cc<scheme>`) would otherwise autovivify and
        // clobber the whole `$cc`. Keep the entry value to detect "unchanged".
        let element_orig = if element_source.is_some() {
            Some(topic.clone())
        } else {
            None
        };
        let topic = element_cell.clone().unwrap_or(topic);
        // When `$_` already occupies a local slot (a `sub f ($_) {...}` parameter
        // or a `my $_`), the body reads and writes that slot — it is the
        // authoritative half under the (B) per-store env-write gate, and the env
        // mirror alone is not seen. Mirror the topic into the slot on entry (and
        // restore it on exit) so `with $x { $_ }` inside such a sub reads the
        // topic, not the stale outer `$_`. `code.locals` positions never move
        // within a frame, so the slot index stays valid across the body.
        let topic_local_slot = self.find_topic_local_slot(code);
        let saved_local_topic = topic_local_slot.map(|s| self.locals[s].clone());
        // A `for` body is compiled through an implicit `given $_` and carries
        // `TagContainerRef("_")`.  When the loop item is an element cell,
        // keep that cell as the body's topic binding instead of installing its
        // decontainerized value.  Otherwise a call in the body can replace
        // `env["_"]` with a plain value; a following assignment then misses
        // the loop element's cell and the wrapper restores the old value on
        // exit (for example `$_ = lookup($_) when Str`).
        let body_topic = if container_binding.as_deref() == Some("_")
            && matches!(
                saved_topic.as_ref().map(Value::view),
                Some(ValueView::ContainerRef(_))
            )
            // A loop that keeps its item in a slot leaves an older `$_` here.
            && saved_topic
                .as_ref()
                .is_some_and(|outer| super::vm_given_topic_alias::given_source_holds(outer, &topic))
        {
            saved_topic.clone().unwrap_or(topic)
        } else if let Some(cell) = alias_cell {
            // `given $x { ... }` binds `$_` to `$x`'s container, as rakudo
            // does: every write through `$_` -- an assignment, a sigilless
            // parameter it is passed to, a closure or thread that captured
            // it -- lands in `$x` itself (#19585).
            cell
        } else {
            topic
        };
        let given_pointy_topic_value_depth = self.topic_state.given_pointy_topic_values.len();
        // An `@` pointy parameter is a signature parameter: a Seq topic binds
        // to it through `PositionalBindFailover` (`.cache`), as a routine's
        // `@` parameter does (`with $seq -> @l`, `given (1,2).Seq -> @l`).
        // The parameter then holds the cached List, not the topic itself, so
        // there is nothing to alias and no writeback (`$seq` keeps its Seq).
        let mut bound_through_failover = false;
        // `given $x -> $v is rw`: the parameter is the topic's container, so a
        // write through either name is seen through the other at once.
        // A variable bound to a value (`my $r := 1..3`) has none, whatever cell
        // it is kept in.
        let holds_value = source_readonly_kind == Some(crate::ast::ReadonlyKind::Immutable);
        let pointy_container = Self::pointy_topic_container(pointy_rw && !holds_value, &body_topic);
        let bound_to_container = pointy_container.is_some();
        if has_pointy_topic_binding {
            let mut pointy_value =
                pointy_container.unwrap_or_else(|| Self::pointy_topic_value(&body_topic));
            if pointy_param.as_deref().is_some_and(|p| p.starts_with('@'))
                && let ValueView::Seq(body) = pointy_value.view()
            {
                body.mark_cache_requested();
                pointy_value = Value::seq_list_view(&body);
                bound_through_failover = true;
            }
            self.topic_state
                .given_pointy_topic_values
                .push(pointy_value);
        }
        if restore_outer_topic {
            // The block's parameter takes the topic; `$_` in the block is the
            // one around it, and so is what that stands for (#24094).
            self.topic_state
                .restore_topic_source(saved_topic_source.clone());
        } else {
            if let Some(slot) = topic_local_slot {
                self.locals[slot] = body_topic.clone();
            }
            self.env_mut()
                .insert_sym(crate::symbol::wk::topic(), body_topic);
        }
        loan_env!(self, topic_state.set_when_matched(false));
        // A read-only topic (`given @a` / `given 42` / `given expr()`) forbids
        // `$_ = ...`; container *mutation* (`.push`) is still allowed and is
        // written back to the source below. A bare scalar var (`given $x`) is rw,
        // and an element source (handled above) is rw too.
        //
        // A pointy block (`given @a -> @p`) leaves `$_` undefined in Raku and
        // makes `@p` a fully-writable alias of the source (`@p = (...)`,
        // `@p[0]=v`, and `@p.push` all propagate). So when a pointy param is
        // present, don't mark `$_` read-only: that would propagate read-only to
        // `@p` through its synthetic bound declaration and block element
        // assignment.
        let mark_ro = topic_readonly
            && pointy_param.is_none()
            && !restore_outer_topic
            && !self.lexicals.is_readonly_sym(crate::symbol::wk::topic());
        if mark_ro {
            // `given 42 { $_ = 1 }`: the topic aliases the value itself, with no
            // container behind it.
            self.lexicals.mark_readonly_sym_with(
                crate::symbol::wk::topic(),
                source_readonly_kind.unwrap_or(crate::ast::ReadonlyKind::Immutable),
            );
        }

        // Depth of the pointy-topic scope stack at body entry. A `when`-succeed (or
        // other control break) inside a `given`-body `if EXPR -> $_ { ... }` unwinds
        // past that if's `ExitPointyTopic`, leaving its `(saved $_, saved source)`
        // on the stack — so `$_` would still hold the pointy value and the given's
        // element writeback below would flush THAT (not the real topic) back to the
        // source. Drain any such leftover scopes here, restoring `$_` and
        // `topic_source_var` to the given's own topic before the writeback reads it.
        let saved_pointy_depth = self.topic_state.topic_source_save_stack.len();
        let slot_scope_depth = self.topic_state.inline_given_scopes.len();
        // A named `is copy` pointy param (`with $h<k> -> $v is copy`) is a
        // detached copy: it records no param name above, and `$_` is back at the
        // enclosing topic by now, so a writeback would store that unrelated
        // value into the source element.
        let detached_pointy_copy = (restore_outer_topic && pointy_param.is_none())
            || bound_through_failover
            || bound_to_container;
        // `given $_ { $_ = 7 }`: the topic is the outer one's own container.
        let topic_is_outer = !topic_readonly
            && !has_pointy_topic_binding
            && element_source.is_none()
            && container_binding.as_deref() == Some("_");
        let restore = move |this: &mut Self, write_back: bool| {
            // The value of a parameter is written back, whatever `$_` names now.
            let write_back = write_back
                && !detached_pointy_copy
                && (pointy_param.is_some() || !this.topic_state.given_topic_rebound);
            let keeps_topic =
                restore_outer_topic || topic_is_outer && !this.topic_state.given_topic_rebound;
            // `$_ := v` in the body decided the mark anew.
            let rebound = std::mem::replace(
                &mut this.topic_state.given_topic_rebound,
                saved_topic_rebound,
            );
            this.topic_state.given_topic_depth -= 1;
            // Body execution (including any nested `BlockLocalScope`) has
            // finished, so both stacks are safe to pop — pushed above in
            // strict LIFO order with body execution, so this always matches
            // that push. `captured` is the pointy param's final value,
            // filled in by `exec_block_local_scope_op` right before it
            // Nil-reset the param's own slot.
            let captured = if pointy_capture_slot.is_some() {
                this.topic_state.given_pointy_capture_slots.pop();
                this.topic_state.given_pointy_captured.pop().flatten()
            } else {
                None
            };
            this.leave_open_pointy_topics(saved_pointy_depth, topic_local_slot);
            this.topic_state
                .given_pointy_topic_values
                .truncate(given_pointy_topic_value_depth);
            if mark_ro {
                this.lexicals
                    .unmark_readonly_sym(crate::symbol::wk::topic());
            }
            if let Some(saved) = saved_topic_readonly {
                this.lexicals.restore_topic_readonly(saved);
            } else if rebound && !keeps_topic {
                this.lexicals.restore_topic_readonly(entry_topic_kind);
            }
            let mut written = Ok(());
            if write_back {
                if let Some(cell) = &element_cell {
                    if pointy_param.is_some() {
                        written = this.write_back_element_cell(
                            cell,
                            captured,
                            pointy_entry_value.as_ref(),
                        );
                    }
                } else if let Some(src) = &element_source {
                    this.write_back_element_source(
                        code,
                        src,
                        &pointy_param,
                        element_orig.as_ref(),
                        captured,
                        (src.0 == "_").then_some(saved_topic.as_ref()).flatten(),
                    );
                } else {
                    written = this.write_back_given_topic(
                        code,
                        &container_binding,
                        container_source_slot,
                        &pointy_param,
                        captured,
                        pointy_entry_value.as_ref(),
                    );
                }
            }
            this.topic_state.set_when_matched(saved_when);
            // A block with a written parameter has no `$_` of its own: what the
            // body assigned to `$_` is the outer one's value now (#24094). `given $_ { }` binds
            // `$_` to itself.
            if !keeps_topic {
                if let Some(v) = saved_topic.clone() {
                    this.env_mut().insert_sym(crate::symbol::wk::topic(), v);
                } else {
                    this.env_mut().remove_sym(crate::symbol::wk::topic());
                }
            }
            if let Some(tc) = &saved_topic_type {
                this.set_var_type_constraint("_", Some(tc.clone()));
            }
            // Restore the outer `$_` local slot (the sub `$_` param / `my $_`
            // shadowed by this given/with) to its entry value.
            if let Some(slot) = topic_local_slot.filter(|_| !keeps_topic) {
                this.locals[slot] = saved_local_topic.clone().unwrap_or(Value::NIL);
            }
            // A pointy parameter (`-> @p`) is block-scoped in Raku, but its
            // runtime alias/bound markers would otherwise leak past this block.
            // Clear them so a later block reusing
            // the name (e.g. `given @c -> @p is copy { ... }`, a plain assign that
            // would otherwise follow the stale `__mutsu_sigilless_alias::@p` and
            // corrupt `$_`) starts clean. Done after the writeback above, which
            // still reads the parameter's final value.
            if let Some(p) = &pointy_param {
                this.env_mut()
                    .remove_sym(crate::runtime::sigilless_alias_key(p));
                this.env_mut()
                    .remove_sym(crate::runtime::sigilless_readonly_key(p));
                this.lexicals.unmark_readonly(p);
                // A pointy param (`-> @p`) is block-scoped: its aliased container
                // value must NOT linger in `@p`'s env/local slot past the block.
                // If it does, a later block reusing the name — especially an
                // `is copy` copy-assign (`given @c -> @p is copy {...}`) — would
                // find the previous block's source container still sitting in the
                // slot and, under whole-container in-place reassignment (§3),
                // clobber that unrelated source. Clearing the value (the alias
                // markers alone are not enough) keeps the next reuse clean. Done
                // after the writeback above, which already read `@p`'s final
                // value. A scalar pointy param needs no such reset here: its
                // exact-slot Nil-reset already happened inside
                // `exec_block_local_scope_op` (see `given_pointy_capture_slots`'s doc
                // comment) — repeating it here by name would risk hitting a
                // same-named outer variable the pointy param shadows instead.
                if p.starts_with('@') || p.starts_with('%') {
                    this.env_mut().remove(p.as_str());
                    this.update_local_if_exists(code, p, &Value::NIL);
                }
            }
            this.topic_state
                .restore_topic_source(saved_topic_source.clone());
            this.topic_state.topic_container_source = saved_container_source.clone();
            // `element_source` is a one-shot signal set by `TagElementSource`
            // immediately before this `Given`, so consuming it must clear it (not
            // restore the just-set value). Re-setting `saved_element_source` here
            // leaked the element source to the next `given`, which then routed its
            // whole-container writeback through `write_back_element_source` and
            // dropped the mutation (a non-element `given @a -> @p` after a
            // `given %h<k>` would not propagate `@p.push`).
            this.topic_state.element_source = None;
            written
        };

        // A lazy-gather pull that suspended inside the body re-enters here
        // and continues where it stopped (#20566).
        let given_ip = *ip;
        let mut inner_ip = self
            .clause_gather_resume(code, given_ip)
            .unwrap_or(body_start);
        let polls = crate::vm::vm_poll::DispatchPolls::enter(code);
        let given_base = self.topic_state.inline_given_scopes.len();
        while inner_ip < end {
            let op_ip = inner_ip;
            let step =
                self.exec_one_ladder_polled(code, &mut inner_ip, compiled_fns, polls, given_base);
            if let Err(e) = step {
                if let Some(target) = self.resumed_ladder_catch(code, op_ip, end, &e) {
                    inner_ip = target;
                    continue;
                }
                if e.is_succeed() {
                    self.unwind_inline_given_scopes(slot_scope_depth);
                    self.stack.truncate(stack_base);
                    // A statement `given` always yields exactly one stack value
                    // (mirroring `exec_do_given_expr_op`), so statement-position
                    // compilers can pair it with an unconditional `Pop`.
                    self.stack.push(e.return_value.unwrap_or(Value::NIL));
                    restore(self, true)?;
                    *ip = end;
                    return Ok(());
                }
                let e = if crate::vm::vm_try_catch_gather::is_suspension(&e) {
                    // The topic as the body left it, read before `restore`
                    // puts the outer one back.
                    let topic = topic_local_slot
                        .map(|s| self.locals[s].clone())
                        .or_else(|| self.env().get_sym(crate::symbol::wk::topic()).cloned())
                        .unwrap_or(Value::NIL);
                    match self.park_clause_gather_suspend(code, given_ip, end, e, stack_base) {
                        Ok(e) => {
                            restore(self, false)?;
                            // The re-entered op pops its topic again: give it
                            // back the one the suspended body was using. A
                            // parked frame's operands are its call site's copy.
                            match self.async_state.task_park.parked_stack.as_mut() {
                                Some(parked) if Self::is_await_park(&e) => parked.push(topic),
                                _ => self.stack.push(topic),
                            }
                            return Err(e);
                        }
                        Err(e) => e,
                    }
                } else {
                    e
                };
                // An inner `given` with a slot of its own, left by an
                // exception, put its `$_` into the env where names are read at
                // run time. Undone after this block's own topic, it would
                // bring that topic back.
                self.unwind_inline_given_scopes(slot_scope_depth);
                restore(self, false)?;
                return Err(e);
            }
            if self.topic_state.when_matched() || self.control.is_halted() {
                break;
            }
        }
        // Always net exactly +1 stack value (Nil when the body left none), so
        // the compiler's statement-position `Pop` never eats an unrelated value.
        let last = if self.stack.len() > stack_base {
            self.stack.pop().unwrap_or(Value::NIL)
        } else {
            Value::NIL
        };
        self.stack.truncate(stack_base);
        self.stack.push(last);

        restore(self, true)?;
        *ip = end;
        Ok(())
    }

    /// Leave the pointy-topic scopes above `depth` that a body left open -- it
    /// ended between an `EnterPointyTopic` and its `ExitPointyTopic` -- and put
    /// the `$_` each of them saved back.
    // Cost: O(s), s = scopes left open (0 on a normal exit).
    fn leave_open_pointy_topics(&mut self, depth: usize, topic_slot: Option<usize>) {
        while self.topic_state.topic_source_save_stack.len() > depth {
            let Some((topic, source)) = self.topic_state.topic_source_save_stack.pop() else {
                return;
            };
            if let Some(slot) = topic_slot {
                self.locals[slot] = topic.clone();
            }
            self.env_mut().insert_sym(crate::symbol::wk::topic(), topic);
            self.topic_state.restore_topic_source(source);
        }
    }

    /// `$_ := value` in a `given` body, for the `$_` slot that another block of
    /// the frame has (`-> $_ is rw`): a store by name looks there first, and
    /// would find the topic's former container.
    // Cost: O(1).
    pub(super) fn show_rebound_topic_in_slot(&mut self, code: &CompiledCode, value: &Value) {
        if let Some(slot) = self.find_topic_local_slot(code) {
            self.locals[slot] = value.clone();
        }
    }

    /// Put the `$_` around a topicalizing block back, by name and in its slot.
    // Cost: O(1).
    fn restore_outer_topic_value(&mut self, topic: Option<Value>, slot: Option<(usize, Value)>) {
        if let Some(v) = topic {
            self.env_mut().insert_sym(crate::symbol::wk::topic(), v);
        } else {
            self.env_mut().remove_sym(crate::symbol::wk::topic());
        }
        if let Some((slot, value)) = slot {
            self.locals[slot] = value;
        }
    }

    // Cost: O(1) plus the body (`find_local_slot("_")` is one probe of the chunk's name index).
    pub(super) fn exec_do_given_expr_op(
        &mut self,
        code: &CompiledCode,
        body_end: u32,
        restore_outer_topic: bool,
        pointy_rw: bool,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let topic = self.stack.pop().unwrap_or(Value::NIL);
        // The read-only mark of a pointy block's parameter ends with the block.
        let _readonly_guard = restore_outer_topic
            .then(|| crate::vm::vm_call_state_guard::ReadonlyFrameGuard::new(self));
        let body_start = match self.topic_state.given_starts_at.take() {
            Some((at, from)) if at == *ip => from,
            _ => *ip + 1,
        };
        let end = body_end as usize;

        self.capture_tagged_topic_element(code, &topic);
        let saved_topic = self.env().get_sym(crate::symbol::wk::topic()).cloned();
        // A prior lexical `$_` declaration (for example, from
        // `given ... -> $_ is copy`) gives topic reads a local slot. Keep that
        // slot synchronized with the expression-form topic just as `Given`
        // does, otherwise a following `S/// with EXPR` reads the stale lexical
        // value instead of EXPR.
        let topic_local_slot = self.find_topic_local_slot(code);
        let saved_local_topic = topic_local_slot.map(|s| self.locals[s].clone());
        let saved_when = self.topic_state.when_matched();
        // An element-source topic (`do given @a[i]` — what `.=Int with @a[i]`
        // desugars to, see modifier.rs) aliases an lvalue element: `$_`'s final
        // value is written back to that element below, matching the
        // statement-position `Given`'s handling (`exec_given_op`). This is a
        // one-shot signal set by `TagElementSource` immediately before this op,
        // so it is cleared (not restored) once consumed.
        let element_source = self.topic_state.element_source.take();
        let element_orig = element_source.is_some().then(|| topic.clone());
        let element_cell = self.topic_state.element_topic_cell.take();
        let binds_element = element_cell.is_some();
        // Consume the topic's `TagContainerRef` signal (emitted right before this
        // op by `do given @c`). It must NOT survive into the body: a nested
        // `for @c[$slice] { }` — whose slice iterable emits no source tag of its
        // own — would otherwise pick up this stale `container_ref_var` and write
        // its loop values back into `@c` at the wrong (0-based) indices, shifting
        // the array (`do given @l { for @l[1..2] -> $e {} }` corrupted `@l`).
        // Whole-container topic writeback is not done by the expression form
        // (in-place `$_[0]=…`/`.push` propagate through the shared container), so
        // dropping the signal is sufficient; it only scopes topic-source tags to
        // the body and is restored afterwards.
        let saved_container_ref = self.take_container_ref_for(code);
        let saved_topic_source = self.topic_state.take_topic_source();
        let saved_topic_rebound =
            std::mem::replace(&mut self.topic_state.given_topic_rebound, false);
        self.topic_state.given_topic_depth += 1;
        self.note_element_topic(&topic, element_source.as_ref());
        let saved_container_source = self.topic_state.topic_container_source.take();
        if let Some((src, _)) = &saved_container_ref
            && element_source.is_none()
        {
            self.topic_state.topic_source_var = Some(src.clone());
            if src.starts_with('@') || src.starts_with('%') {
                self.topic_state.topic_container_source = Some(src.clone());
            }
        }
        let saved_pointy_depth = self.topic_state.topic_source_save_stack.len();
        let slot_scope_depth = self.topic_state.inline_given_scopes.len();
        // `do given $x { ... }` binds `$_` to `$x`'s container, as the
        // statement form does (#19585).
        let topic = if element_source.is_none() && (!restore_outer_topic || pointy_rw) {
            let source = saved_container_ref.as_ref().map(|(n, s)| (n.as_str(), *s));
            self.given_topic_alias_cell(
                code,
                &topic,
                source.map(|(n, _)| n),
                source.and_then(|(_, s)| s),
                false,
            )
            .unwrap_or(topic)
        } else {
            topic
        };
        let topic = element_cell.unwrap_or(topic);
        // The read-only mark of an outer topic (`for ^2 { ... }`) says nothing
        // about a topic that is a container, as in `exec_given_op`; one that
        // is a bare value gets a mark of its own. An aggregate or a scalar
        // that could not be captured is judged by its name.
        let source = saved_container_ref.as_ref().map(|(name, _)| name.as_str());
        // A sigilless name is writable when it is bound to a container.
        let sigilless =
            source.is_some_and(|name| crate::runtime::term_names::term_spelling(name).is_some());
        let topic_kind = if restore_outer_topic {
            None
        } else if let ValueView::ContainerRef(cell) = topic.view() {
            let writable = cell.readonly_kind().is_none()
                && (sigilless
                    || !source.is_some_and(|name| {
                        self.name_is_readonly_binding_for(name, Symbol::lookup(name))
                    }));
            writable.then_some(None)
        } else {
            (element_source.is_none()
                && (source.is_none() || sigilless)
                && !matches!(topic.view(), ValueView::HashEntryRef { .. })
                && !topic.is_proxy_value())
            .then_some(Some(crate::ast::ReadonlyKind::Immutable))
        };
        let saved_topic_readonly = topic_kind.map(|kind| {
            let topic = crate::symbol::wk::topic();
            let saved = self.lexicals.readonly_kind_sym(topic);
            match kind {
                Some(kind) => self.lexicals.mark_readonly_sym_with(topic, kind),
                None => {
                    self.lexicals.unmark_readonly_sym(topic);
                }
            }
            saved
        });
        // A pointy block (`do given X -> $p { ... }`) reads the topic once for
        // its synthetic parameter declaration via `GetGivenPointyTopic`, same
        // as the statement-position `Given` (which pushes it when the body
        // binds one). Pushing unconditionally is O(1) and harmless otherwise.
        let pointy_value = Self::pointy_topic_container(pointy_rw, &topic)
            .unwrap_or_else(|| Self::pointy_topic_value(&topic));
        let given_pointy_topic_value_depth = self.topic_state.given_pointy_topic_values.len();
        self.topic_state
            .given_pointy_topic_values
            .push(pointy_value);
        if restore_outer_topic {
            // The block's parameter takes the topic (see `exec_given_op`).
            self.topic_state
                .restore_topic_source(saved_topic_source.clone());
        } else {
            if let Some(slot) = topic_local_slot {
                self.locals[slot] = topic.clone();
            }
            self.env_mut().insert_sym(crate::symbol::wk::topic(), topic);
        }
        loan_env!(self, topic_state.set_when_matched(false));

        let mut last = Value::NIL;
        let stack_base = self.stack.len();
        let body_result = self.run_range(code, body_start, end, compiled_fns);
        self.topic_state
            .given_pointy_topic_values
            .truncate(given_pointy_topic_value_depth);
        // Ahead of this block's own topic, as in `exec_given_op`.
        if !body_result
            .as_ref()
            .is_err_and(crate::vm::vm_try_catch_gather::is_suspension)
        {
            self.unwind_inline_given_scopes(slot_scope_depth);
        }
        self.leave_open_pointy_topics(saved_pointy_depth, topic_local_slot);
        if let Some(saved) = saved_topic_readonly {
            self.lexicals.restore_topic_readonly(saved);
        }
        match body_result {
            Ok(()) => {
                if self.stack.len() > stack_base {
                    last = self.stack.pop().unwrap_or(Value::NIL);
                }
                self.stack.truncate(stack_base);
            }
            Err(mut e) if e.is_succeed() => {
                if let Some(v) = self.take_succeed_value(&mut e, code) {
                    last = v;
                }
                self.stack.truncate(stack_base);
                loan_env!(self, topic_state.set_when_matched(true));
            }
            Err(e) => {
                loan_env!(self, topic_state.set_when_matched(saved_when));
                if !restore_outer_topic {
                    self.restore_outer_topic_value(
                        saved_topic,
                        topic_local_slot.zip(saved_local_topic),
                    );
                }
                self.topic_state.restore_topic_source(saved_topic_source);
                self.topic_state.topic_container_source = saved_container_source;
                self.topic_state.element_source = None;
                self.topic_state.given_topic_rebound = saved_topic_rebound;
                self.topic_state.given_topic_depth -= 1;
                return Err(e);
            }
        }

        if let Some(src) = &element_source
            && !binds_element
            && !self.topic_state.given_topic_rebound
        {
            self.write_back_element_source(
                code,
                src,
                &None,
                element_orig.as_ref(),
                None,
                (src.0 == "_").then_some(saved_topic.as_ref()).flatten(),
            );
        }
        loan_env!(self, topic_state.set_when_matched(saved_when));
        // A block with a written parameter has no `$_` of its own (#24094).
        if !restore_outer_topic {
            self.restore_outer_topic_value(saved_topic, topic_local_slot.zip(saved_local_topic));
        }
        self.topic_state.restore_topic_source(saved_topic_source);
        self.topic_state.topic_container_source = saved_container_source;
        self.topic_state.element_source = None;
        self.topic_state.given_topic_rebound = saved_topic_rebound;
        self.topic_state.given_topic_depth -= 1;
        self.stack.push(last);
        *ip = end;
        Ok(())
    }

    pub(super) fn exec_when_op(
        &mut self,
        code: &CompiledCode,
        body_end: u32,
        statement_modifier: bool,
        matcher_kind: WhenMatcherKind,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let when_ip = *ip;
        let body_start = when_ip + 1;
        let end = body_end as usize;
        // A lazy-gather pull that suspended inside the matched body re-enters
        // here: the clause already matched, so continue the body (#20566).
        if let Some(run_start) = self.async_state.take_try_catch_gather_resume(code, when_ip) {
            return self.exec_when_body(code, run_start, end, statement_modifier, ip, compiled_fns);
        }
        let cond_val = self.stack.pop().unwrap();
        // A condition that is already a Bool (`when $n < 0`) decides the
        // clause by itself: `Bool.ACCEPTS` answers the Bool, so no smartmatch
        // runs. The topic is still read, as rakudo reads it once per clause: a
        // `Proxy` topic's FETCH runs.
        let matches = match cond_val.view() {
            ValueView::Bool(b) => {
                let topic = self.when_topic(code);
                if topic.is_proxy_value() {
                    self.fetch_proxy_operand(topic)?;
                }
                b
            }
            _ => self.when_condition_matches(code, &cond_val, matcher_kind)?,
        };

        if matches {
            return self.exec_when_body(
                code,
                body_start,
                end,
                statement_modifier,
                ip,
                compiled_fns,
            );
        } else {
            // A failed `when` evaluates to the falsy result of its test
            // (control.rakudoc: "the block is not abandoned since the
            // comparison is false"), and that value travels on the ordinary
            // value stack like every other statement's (ADR-0052 §2.1).
            //
            // Except for the postfix `STMT when COND` spelling, which is not a
            // `when` clause at all: Rakudo lowers it to a plain conditional, so
            // a false one yields `Empty` (measured: `("a" when 0).raku` is
            // `Empty`, a `Slip`), not the clause falsy value.
            let v = if statement_modifier {
                Value::slip(Vec::new())
            } else {
                when_falsy_value(matcher_kind, &cond_val)
            };
            self.stack.push(v);
        }
        *ip = end;
        Ok(())
    }

    pub(super) fn exec_default_op(
        &mut self,
        code: &CompiledCode,
        body_end: u32,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let body_start = *ip + 1;
        let end = body_end as usize;
        // See `exec_when_op`: the body's value is taken from its own stack
        // range, never peeked off whatever the enclosing frame left below it.
        let stack_base = self.stack.len();
        // A lazy-gather pull that suspended inside the body re-enters here
        // and continues where it stopped (#20566).
        let default_ip = *ip;
        let run_start = self
            .clause_gather_resume(code, default_ip)
            .unwrap_or(body_start);
        let clause = crate::runtime::when_clause_depth::WhenClauseGuard::new();
        let run =
            self.as_resumable_construct(|vm| vm.run_range(code, run_start, end, compiled_fns));
        drop(clause);
        match run {
            Ok(()) => {}
            Err(e) if crate::vm::vm_try_catch_gather::is_suspension(&e) => {
                return Err(self
                    .park_clause_gather_suspend(code, default_ip, end, e, stack_base)
                    .unwrap_or_else(|e| e));
            }
            // `proceed` inside a `default` falls through WITHOUT the default
            // matching: suppress the succeed signal and continue past the block
            // (a `default` has no further candidate), so the enclosing `given`
            // ends normally and execution resumes after it. Mirrors the
            // `is_proceed` handling in `exec_when_op`.
            Err(e) if e.is_proceed() => {
                self.stack.truncate(stack_base);
                self.stack.push(Value::NIL);
                *ip = end;
                return Ok(());
            }
            Err(e) if e.is_any_succeed() => {
                loan_env!(self, topic_state.set_when_matched(true));
                return Err(e.into_clause_succeed());
            }
            Err(e) => return Err(e),
        }
        loan_env!(self, topic_state.set_when_matched(true));
        let last = if self.stack.len() > stack_base {
            self.stack.pop().unwrap_or(Value::NIL)
        } else {
            Value::NIL
        };
        self.stack.truncate(stack_base);
        let mut sig = RuntimeError::succeed_signal();
        sig.return_value = Some(last);
        sig.set_container_ref(self.take_container_ref_for(code));
        *ip = end;
        Err(sig)
    }

    /// The value of the clause that `e`, a succeed, ends, for the block it
    /// ends in `code`. A clause that ends in a variable hands out its
    /// container, so the pending container tag moves over with the value.
    // Cost: O(1).
    pub(super) fn take_succeed_value(
        &mut self,
        e: &mut RuntimeError,
        code: &CompiledCode,
    ) -> Option<Value> {
        // The slot was resolved in the frame that raised the signal; keep it
        // only where it names the same variable here.
        let frame = self.container_tag_frame(code);
        self.topic_state.container_ref_var = e.take_container_ref().map(|(n, slot)| {
            let slot = slot.filter(|&s| code.locals.get(s as usize) == Some(&n));
            (Symbol::intern(&n), slot, frame)
        });
        e.return_value.take()
    }
}

/// The value a *non-matching* `when` clause evaluates to. Rakudo's answer
/// is an artifact of the lowering it picked for the matcher's *syntax*, not
/// of the comparison's runtime result — see [`WhenMatcherKind`] for the
/// measured table this reproduces.
// Cost: O(1).
pub(super) fn when_falsy_value(matcher_kind: WhenMatcherKind, matcher: &Value) -> Value {
    let is_type_object = |v: &Value| !crate::runtime::types::value_is_defined(v);
    // A regex answers its failed match.
    if Interpreter::is_regex_like_value(matcher) {
        return Value::NIL;
    }
    let zero = match matcher_kind {
        // `when Str` / `when Foo`: a type-object matcher lowers to an
        // `nqp::istype` test whose native-int 0 boxes as `Int`. A bare name
        // that resolved to a *value* (a named `constant`) does not.
        WhenMatcherKind::BareName | WhenMatcherKind::Literal => is_type_object(matcher),
        WhenMatcherKind::Computed => false,
    };
    if zero { Value::int(0) } else { Value::FALSE }
}
