use super::*;
use crate::meta_ns::MetaNs;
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
        body_ranged: bool,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let topic = self.stack.pop().unwrap();
        // A topic expression the compiler cannot see is an lvalue (a method
        // call) may still hand back a container -- `@a.tail`, an `is rw`
        // accessor -- and then the topic aliases it rw, as in raku.
        let topic_readonly = topic_readonly && !matches!(topic.view(), ValueView::ContainerRef(_));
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

        let saved_topic = self.env().get_sym(crate::symbol::wk::topic()).cloned();
        // The body's `$_` is a fresh, untyped lexical: an enclosing routine's
        // typed `$_` parameter (`method load(IO() $_)`) must not coerce or
        // check what the body assigns to it.
        let saved_topic_type = self.var_type_constraint_sym(crate::symbol::wk::topic());
        if saved_topic_type.is_some() {
            self.set_var_type_constraint("_", None);
        }
        let saved_when = self.when_matched();
        let saved_topic_source = self.topic_state.topic_source_var.take();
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
            has_pointy_topic_binding
                || element_source.is_some()
                || (topic_readonly && !sigilless_source),
        );
        // A bare scalar source may itself be a read-only parameter. The
        // compiler recognizes its variable shape, but only this binding
        // lookup can tell whether its topic is writable (#19597).
        let source_readonly_kind = container_binding.as_deref().and_then(|source| {
            self.name_is_readonly_binding_for(source, crate::symbol::Symbol::lookup(source))
                .then(|| {
                    self.readonly_kind(source)
                        .unwrap_or(crate::ast::ReadonlyKind::Alias)
                })
        });
        let source_readonly = source_readonly_kind.is_some();
        let topic_readonly =
            source_readonly || (topic_readonly && !(sigilless_source && alias_cell.is_some()));
        let clears_inherited_topic_readonly = !topic_readonly && pointy_param.is_none();
        let saved_topic_readonly = clears_inherited_topic_readonly.then(|| {
            let saved = self.readonly_kind_sym(crate::symbol::wk::topic());
            self.unmark_readonly_sym(crate::symbol::wk::topic());
            saved
        });
        if element_source.is_none() {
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
        // When `$_` already occupies a local slot (a `sub f ($_) {...}` parameter
        // or a `my $_`), the body reads and writes that slot — it is the
        // authoritative half under the (B) per-store env-write gate, and the env
        // mirror alone is not seen. Mirror the topic into the slot on entry (and
        // restore it on exit) so `with $x { $_ }` inside such a sub reads the
        // topic, not the stale outer `$_`. `code.locals` positions never move
        // within a frame, so the slot index stays valid across the body.
        let topic_local_slot = self.find_local_slot(code, "_");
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
            ) {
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
        if has_pointy_topic_binding {
            let mut pointy_value = body_topic.clone().into_deref();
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
        if let Some(slot) = topic_local_slot {
            self.locals[slot] = body_topic.clone();
        }
        self.env_mut()
            .insert_sym(crate::symbol::wk::topic(), body_topic);
        loan_env!(self, set_when_matched(false));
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
            && !self.is_readonly_sym(crate::symbol::wk::topic());
        if mark_ro {
            // `given 42 { $_ = 1 }`: the topic aliases the value itself, with no
            // container behind it.
            self.mark_readonly_sym_with(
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
        // A named pointy parameter reads the new topic once, for its synthetic
        // declaration, then leaves `$_` and its source at the enclosing values.
        // The generated declaration closes this save immediately after binding;
        // if binding exits early (for example, a type check fails), this restore
        // closure owns it instead.
        let saved_pointy_depth = self.topic_state.topic_source_save_stack.len();
        if restore_outer_topic {
            self.topic_state.topic_source_save_stack.push((
                saved_topic.clone().unwrap_or(Value::NIL),
                saved_topic_source.clone(),
            ));
        }
        // A named `is copy` pointy param (`with $h<k> -> $v is copy`) is a
        // detached copy: it records no param name above, and `$_` is back at the
        // enclosing topic by now, so a writeback would store that unrelated
        // value into the source element.
        let detached_pointy_copy =
            (restore_outer_topic && pointy_param.is_none()) || bound_through_failover;
        let restore = move |this: &mut Self, write_back: bool| {
            let write_back =
                write_back && !detached_pointy_copy && !this.topic_state.given_topic_rebound;
            this.topic_state.given_topic_rebound = saved_topic_rebound;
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
            while this.topic_state.topic_source_save_stack.len() > saved_pointy_depth {
                let (saved_topic, saved_source) =
                    this.topic_state.topic_source_save_stack.pop().unwrap();
                this.env_mut()
                    .insert_sym(crate::symbol::wk::topic(), saved_topic);
                this.topic_state.topic_source_var = saved_source;
            }
            this.topic_state
                .given_pointy_topic_values
                .truncate(given_pointy_topic_value_depth);
            if mark_ro {
                this.unmark_readonly_sym(crate::symbol::wk::topic());
            }
            if let Some(saved) = saved_topic_readonly {
                this.restore_topic_readonly(saved);
            }
            if write_back {
                if let Some(src) = &element_source {
                    this.write_back_element_source(
                        code,
                        src,
                        &pointy_param,
                        element_orig.as_ref(),
                        captured,
                        (src.0 == "_").then_some(saved_topic.as_ref()).flatten(),
                    );
                } else {
                    this.write_back_given_topic(
                        code,
                        &container_binding,
                        container_source_slot,
                        &pointy_param,
                        captured,
                        pointy_entry_value.as_ref(),
                    );
                }
            }
            this.set_when_matched(saved_when);
            if let Some(v) = saved_topic.clone() {
                this.env_mut().insert_sym(crate::symbol::wk::topic(), v);
            } else {
                this.env_mut().remove_sym(crate::symbol::wk::topic());
            }
            if let Some(tc) = &saved_topic_type {
                this.set_var_type_constraint("_", Some(tc.clone()));
            }
            // Restore the outer `$_` local slot (the sub `$_` param / `my $_`
            // shadowed by this given/with) to its entry value.
            if let Some(slot) = topic_local_slot {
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
                this.env_mut()
                    .remove_sym(MetaNs::BoundDecont.key_for_str(p));
                this.unmark_readonly(p);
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
            this.topic_state.topic_source_var = saved_topic_source.clone();
            this.topic_state.topic_container_source = saved_container_source.clone();
            // `element_source` is a one-shot signal set by `TagElementSource`
            // immediately before this `Given`, so consuming it must clear it (not
            // restore the just-set value). Re-setting `saved_element_source` here
            // leaked the element source to the next `given`, which then routed its
            // whole-container writeback through `write_back_element_source` and
            // dropped the mutation (a non-element `given @a -> @p` after a
            // `given %h<k>` would not propagate `@p.push`).
            this.topic_state.element_source = None;
        };

        // A body that cannot set `when_matched` in this frame (the compiler's
        // `body_ranged`) has no reason to re-read the flag after every op:
        // run it as a range, which a hot `with`/`given` body (JSON::Fast's
        // `jsonify`) then runs natively. Its errors -- a `succeed` raised by a
        // called routine's `when` included -- arrive exactly as from the loop.
        let mut inner_ip = if body_ranged { end } else { body_start };
        if body_ranged && let Err(e) = self.run_range(code, body_start, end, compiled_fns) {
            if e.is_succeed() {
                self.stack.truncate(stack_base);
                self.stack.push(e.return_value.unwrap_or(Value::NIL));
                restore(self, true);
                *ip = end;
                return Ok(());
            }
            restore(self, false);
            return Err(e);
        }
        let polls = crate::vm::vm_poll::DispatchPolls::enter(code);
        while inner_ip < end {
            if let Err(e) = self.exec_one_backedge_polled(code, &mut inner_ip, compiled_fns, polls)
            {
                if e.is_succeed() {
                    self.stack.truncate(stack_base);
                    // A statement `given` always yields exactly one stack value
                    // (mirroring `exec_do_given_expr_op`), so statement-position
                    // compilers can pair it with an unconditional `Pop`.
                    self.stack.push(e.return_value.unwrap_or(Value::NIL));
                    restore(self, true);
                    *ip = end;
                    return Ok(());
                }
                restore(self, false);
                return Err(e);
            }
            if self.when_matched() || self.is_halted() {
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

        restore(self, true);
        *ip = end;
        Ok(())
    }

    // Cost: O(1) plus the body (`find_local_slot("_")` is one probe of the chunk's name index).
    pub(super) fn exec_do_given_expr_op(
        &mut self,
        code: &CompiledCode,
        body_end: u32,
        restore_outer_topic: bool,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let topic = self.stack.pop().unwrap_or(Value::NIL);
        let body_start = *ip + 1;
        let end = body_end as usize;

        let saved_topic = self.env().get_sym(crate::symbol::wk::topic()).cloned();
        // A prior lexical `$_` declaration (for example, from
        // `given ... -> $_ is copy`) gives topic reads a local slot. Keep that
        // slot synchronized with the expression-form topic just as `Given`
        // does, otherwise a following `S/// with EXPR` reads the stale lexical
        // value instead of EXPR.
        let topic_local_slot = self.find_local_slot(code, "_");
        let saved_local_topic = topic_local_slot.map(|s| self.locals[s].clone());
        let saved_when = self.when_matched();
        // An element-source topic (`do given @a[i]` — what `.=Int with @a[i]`
        // desugars to, see modifier.rs) aliases an lvalue element: `$_`'s final
        // value is written back to that element below, matching the
        // statement-position `Given`'s handling (`exec_given_op`). This is a
        // one-shot signal set by `TagElementSource` immediately before this op,
        // so it is cleared (not restored) once consumed.
        let element_source = self.topic_state.element_source.take();
        let element_orig = element_source.is_some().then(|| topic.clone());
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
        let saved_topic_source = self.topic_state.topic_source_var.take();
        let saved_topic_rebound =
            std::mem::replace(&mut self.topic_state.given_topic_rebound, false);
        self.topic_state.given_topic_depth += 1;
        let saved_source_for_restore = saved_topic_source.clone();
        let saved_container_source = self.topic_state.topic_container_source.take();
        if let Some((src, _)) = &saved_container_ref
            && element_source.is_none()
        {
            self.topic_state.topic_source_var = Some(src.clone());
            if src.starts_with('@') || src.starts_with('%') {
                self.topic_state.topic_container_source = Some(src.clone());
            }
        }
        // A pointy block (`do given X -> $p { ... }`) reads the topic once for
        // its synthetic parameter declaration via `GetGivenPointyTopic`, same
        // as the statement-position `Given` (which pushes it when the body
        // binds one). Pushing unconditionally is O(1) and harmless otherwise.
        let given_pointy_topic_value_depth = self.topic_state.given_pointy_topic_values.len();
        self.topic_state
            .given_pointy_topic_values
            .push(topic.clone().into_deref());
        // The generated declaration closes this save right after binding
        // (`ExitPointyTopic`); drained below if the body exits early.
        let saved_pointy_depth = self.topic_state.topic_source_save_stack.len();
        if restore_outer_topic {
            self.topic_state.topic_source_save_stack.push((
                saved_topic.clone().unwrap_or(Value::NIL),
                saved_source_for_restore.clone(),
            ));
        }
        // `do given $x { ... }` binds `$_` to `$x`'s container, as the
        // statement form does (#19585).
        let topic = if element_source.is_none() && !restore_outer_topic {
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
        if let Some(slot) = topic_local_slot {
            self.locals[slot] = topic.clone();
        }
        self.env_mut().insert_sym(crate::symbol::wk::topic(), topic);
        loan_env!(self, set_when_matched(false));

        let mut last = Value::NIL;
        let stack_base = self.stack.len();
        let body_result = self.run_range(code, body_start, end, compiled_fns);
        self.topic_state
            .given_pointy_topic_values
            .truncate(given_pointy_topic_value_depth);
        while self.topic_state.topic_source_save_stack.len() > saved_pointy_depth {
            self.topic_state.topic_source_save_stack.pop();
        }
        match body_result {
            Ok(()) => {
                if self.stack.len() > stack_base {
                    last = self.stack.pop().unwrap_or(Value::NIL);
                }
                self.stack.truncate(stack_base);
            }
            Err(mut e) if e.is_succeed() => {
                // Take the container name before moving `return_value` out (a
                // method borrow of `e` cannot coexist with a partial move).
                // The slot was resolved in the frame that raised the signal;
                // keep it only where it names the same variable here.
                self.topic_state.container_ref_var = e.take_container_ref().map(|(n, slot)| {
                    let slot = slot.filter(|&s| code.locals.get(s as usize) == Some(&n));
                    (Symbol::intern(&n), slot, Self::resume_code_fp(code))
                });
                if let Some(v) = e.return_value {
                    last = v;
                }
                self.stack.truncate(stack_base);
                loan_env!(self, set_when_matched(true));
            }
            Err(e) => {
                loan_env!(self, set_when_matched(saved_when));
                if let Some(v) = saved_topic {
                    self.env_mut().insert_sym(crate::symbol::wk::topic(), v);
                } else {
                    self.env_mut().remove_sym(crate::symbol::wk::topic());
                }
                if let Some(slot) = topic_local_slot {
                    self.locals[slot] = saved_local_topic.unwrap_or(Value::NIL);
                }
                self.topic_state.topic_source_var = saved_topic_source;
                self.topic_state.topic_container_source = saved_container_source;
                self.topic_state.element_source = None;
                self.topic_state.given_topic_rebound = saved_topic_rebound;
                self.topic_state.given_topic_depth -= 1;
                return Err(e);
            }
        }

        if let Some(src) = &element_source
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
        loan_env!(self, set_when_matched(saved_when));
        if let Some(v) = saved_topic {
            self.env_mut().insert_sym(crate::symbol::wk::topic(), v);
        } else {
            self.env_mut().remove_sym(crate::symbol::wk::topic());
        }
        if let Some(slot) = topic_local_slot {
            self.locals[slot] = saved_local_topic.unwrap_or(Value::NIL);
        }
        self.topic_state.topic_source_var = saved_topic_source;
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
        let cond_val = self.stack.pop().unwrap();
        let body_start = *ip + 1;
        let end = body_end as usize;
        let topic_snapshot = self
            .find_local_slot(code, "_")
            .map(|slot| self.locals[slot].clone())
            .or_else(|| self.env().get_sym(crate::symbol::wk::topic()).cloned())
            .unwrap_or(Value::NIL);
        // A `given $x` topic is `$x`'s cell (#19585); `when` matches the value.
        let topic_snapshot = if topic_snapshot.is_container_ref() {
            topic_snapshot.deref_container()
        } else {
            topic_snapshot
        };

        // `when 2` numifies the topic as `~~ 2` does (#16750); `when *` arrives
        // as `Num(Inf)` and is not a literal number.
        if matcher_kind == WhenMatcherKind::Literal
            && match cond_val.view() {
                ValueView::Int(_) | ValueView::BigInt(_) => true,
                ValueView::Num(n) => n.is_finite(),
                _ => false,
            }
        {
            self.numeric_literal_topic_check(&topic_snapshot)?;
        }
        // Num(Inf) represents Whatever (*) which always matches in `when *`
        let matches = if matches!(cond_val.view(), ValueView::Num(v) if v.is_infinite() && v.is_sign_positive())
        {
            true
        } else {
            // A `for` loop keeps its topic in a local slot on the optimized
            // path, while the shared env's `_` may still contain the caller's
            // topic. Postfix `when` must match the current loop element (for
            // example `$_ = lookup($_) when Str`), so prefer the compiled
            // topic slot when one is present.
            // A `Proxy` topic (a block parameter bound to an `is rw` result) is
            // read by value, as the plain `~~` operator reads it.
            let topic = self.fetch_proxy_operand(topic_snapshot)?;
            match cond_val.view() {
                ValueView::Sub(_) | ValueView::Routine { .. } => {
                    let (_params, param_defs) = self.callable_signature(&cond_val);
                    if !param_defs.is_empty() {
                        let mut positional_required = 0usize;
                        let mut positional_total = 0usize;
                        for pd in &param_defs {
                            if pd.named || pd.is_invocant {
                                continue;
                            }
                            if pd.slurpy || pd.double_slurpy || pd.onearg {
                                positional_total = positional_total.max(1);
                                continue;
                            }
                            positional_total += 1;
                            if pd.required || (!pd.optional_marker && pd.default.is_none()) {
                                positional_required += 1;
                            }
                        }
                        if positional_required > 1 {
                            return Err(RuntimeError::new(
                                "when condition Callable with arity > 1 is not allowed",
                            ));
                        }
                        let call_args = if positional_total == 0 {
                            vec![]
                        } else {
                            vec![topic.clone()]
                        };
                        self.vm_call_sub_value(cond_val.clone(), call_args)
                            .map(|v| v.truthy())?
                    } else {
                        // Builtin/proto callables without explicit signature metadata:
                        // keep smartmatch behavior.
                        self.vm_try_smart_match(&topic, &cond_val)?
                    }
                }
                _ => self.vm_try_smart_match(&topic, &cond_val)?,
            }
        };
        if matches {
            let mut did_proceed = false;
            // ADR-0052 §2.1: the clause's value lives in exactly one place. The
            // body's own stack range starts here, so the value is taken (not
            // peeked) from above this base and the range is drained — a body
            // whose tail statement produced nothing must NOT hand the enclosing
            // frame's stack top out as the clause's value, which the old
            // `stack.last()` peek did (`say "A: ", (given 2 { when 2 { my $x =
            // 5 } })` answered `"A: "`).
            let stack_base = self.stack.len();
            match self.run_range(code, body_start, end, compiled_fns) {
                Ok(()) => {}
                // A postfix `STMT when COND` is not a `when` clause (Rakudo
                // lowers it to a plain conditional), so it must NOT consume a
                // `proceed`: the signal keeps unwinding to the nearest real
                // `when` clause. Record the match first, exactly as the
                // catch-all arm below does for any other control signal.
                Err(e) if e.is_proceed() && statement_modifier => {
                    loan_env!(self, set_when_matched(true));
                    return Err(e);
                }
                Err(e) if e.is_proceed() => {
                    did_proceed = true;
                }
                Err(e) if e.is_succeed() => {
                    loan_env!(self, set_when_matched(true));
                    return Err(e);
                }
                // The `when` matched, so record the match before propagating any
                // other control signal (e.g. an is_return produced by `done`
                // inside the block). Otherwise a `when` body that exits via a
                // control flow signal would lose the fact that it matched.
                Err(e) => {
                    loan_env!(self, set_when_matched(true));
                    return Err(e);
                }
            }
            if !did_proceed {
                if statement_modifier {
                    // `STMT when COND` is a plain conditional, not a
                    // `when` clause. A matching body completes normally; it
                    // must not raise the succeed signal that unwinds a real
                    // `when` clause. Preserve the body's value on the normal
                    // expression stack, just as an ordinary conditional does.
                    let last = if self.stack.len() > stack_base {
                        self.stack.pop().unwrap_or(Value::NIL)
                    } else {
                        Value::NIL
                    };
                    self.stack.truncate(stack_base);
                    self.stack.push(last);
                } else {
                    loan_env!(self, set_when_matched(true));
                    let last = if self.stack.len() > stack_base {
                        self.stack.pop().unwrap_or(Value::NIL)
                    } else {
                        Value::NIL
                    };
                    self.stack.truncate(stack_base);
                    let mut sig = RuntimeError::succeed_signal();
                    sig.return_value = Some(last);
                    sig.set_container_ref(self.take_container_ref_for(code));
                    return Err(sig);
                }
            } else {
                // `proceed`: the clause did not produce a value, so fall through
                // to the next statement without one. The barrier that catches
                // the ensuing control flow already truncates, but drain here too
                // so the ordinary (non-`proceed`) path stays the only one that
                // pushes.
                self.stack.truncate(stack_base);
                self.stack.push(Value::NIL);
            }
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
                Self::when_falsy_value(
                    matcher_kind,
                    &cond_val,
                    self.env().get_sym(crate::symbol::wk::topic()),
                )
            };
            self.stack.push(v);
        }
        *ip = end;
        Ok(())
    }

    /// The value a *non-matching* `when` clause evaluates to. Rakudo's answer
    /// is an artifact of the lowering it picked for the matcher's *syntax*, not
    /// of the comparison's runtime result — see [`WhenMatcherKind`] for the
    /// measured table this reproduces.
    fn when_falsy_value(
        matcher_kind: WhenMatcherKind,
        matcher: &Value,
        topic: Option<&Value>,
    ) -> Value {
        let is_type_object = |v: &Value| !crate::runtime::types::value_is_defined(v);
        let zero = match matcher_kind {
            // `when Str` / `when Foo`: a type-object matcher lowers to an
            // `nqp::istype` test whose native-int 0 boxes as `Int`. A bare name
            // that resolved to a *value* (a named `constant`) does not.
            WhenMatcherKind::BareName => is_type_object(matcher),
            // `when 2`: the same boxing happens when the topic is undefined.
            WhenMatcherKind::Literal => is_type_object(matcher) || topic.is_none_or(is_type_object),
            WhenMatcherKind::Computed => false,
        };
        if zero { Value::int(0) } else { Value::FALSE }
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
        match self.run_range(code, body_start, end, compiled_fns) {
            Ok(()) => {}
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
            Err(e) if e.is_succeed() => {
                loan_env!(self, set_when_matched(true));
                return Err(e);
            }
            Err(e) => return Err(e),
        }
        loan_env!(self, set_when_matched(true));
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
}
