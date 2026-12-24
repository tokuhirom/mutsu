//! A slot-closed `given` / `with` body (ADR-19613): the body reads `$_` only
//! from a local slot the compiler gave it, so the op stores the topic there and
//! binds nothing by name. No env insert (which in a light call frame is the
//! write that allocates the env overlay), no save and restore of the outer
//! `$_`, and no by-name writeback: a write through `$_` reaches the source
//! through the cell the slot holds (#19612).

use super::*;

impl Interpreter {
    /// `OpCode::Given` / `OpCode::DoGivenExpr` with a `topic_slot`. Pops the
    /// topic, binds it in `slot` (as the source's shared cell when the topic is
    /// a plain writable scalar, see [`Self::given_topic_alias_cell`]), runs the
    /// body `ip+1 .. body_end` and pushes its value (the value a `succeed`
    /// carried, else the body's last value, else `Nil`).
    ///
    /// The compiler proved the body has no `when`, `default`, `succeed` or
    /// by-name `$_` reader (`compiler::given_topic_slot`), so only the
    /// `when`-matched flag and the topic-source bookkeeping an enclosing
    /// topicalizer left are saved. The slot is cleared on exit, so it does not
    /// keep the topic alive past the block (a `DESTROY` runs when the env
    /// binding would have dropped it).
    // Cost: O(1) plus the body.
    pub(super) fn exec_given_slot_op(
        &mut self,
        code: &CompiledCode,
        body_end: u32,
        slot: u32,
        topic_readonly: bool,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let scope_depth = self.topic_state.inline_given_scopes.len();
        self.exec_inline_given_enter(code, slot, topic_readonly, None);
        let result = self.run_range(code, *ip + 1, body_end as usize, compiled_fns);
        match result {
            Ok(()) => self.exec_inline_given_leave(),
            Err(e) if e.is_succeed() => {
                self.unwind_inline_given_scopes(scope_depth);
                self.stack.push(e.return_value.unwrap_or(Value::NIL));
            }
            Err(e) => {
                self.unwind_inline_given_scopes(scope_depth);
                return Err(e);
            }
        }
        *ip = body_end as usize;
        Ok(())
    }

    // Cost: O(1) amortized, one scope record and one slot store.
    pub(super) fn exec_inline_given_enter(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        topic_readonly: bool,
        ladder_ip: Option<u32>,
    ) {
        let topic = self.stack.pop().unwrap_or(Value::NIL);
        let source = self.take_container_ref_for(code);
        // The element-source tag is a one-shot signal for the next
        // topicalizer, as `exec_given_op` consumes it: left set, it would make
        // a later env-path `given` write its topic into that element.
        self.topic_state.element_source = None;
        let element_cell = self.topic_state.element_topic_cell.take();
        // As the env path (`exec_given_op`): a sigilless source's binding is
        // a writable container or a value, which only the captured source
        // cell tells, so a read-only verdict does not exclude it. The slot
        // then holds the caller's cell, and a bare `$_` argument (compiled as
        // the slot's content) writes through it.
        let topic = match &source {
            Some((name, source_slot)) => {
                let sigilless_source = crate::runtime::term_names::term_spelling(name).is_some();
                self.given_topic_alias_cell(
                    code,
                    &topic,
                    Some(name),
                    *source_slot,
                    topic_readonly && !sigilless_source,
                )
                .unwrap_or(topic)
            }
            None => topic,
        };
        let topic = element_cell.unwrap_or(topic);
        let slot = slot as usize;
        // A program that reads a frame's lexicals by a run-time name
        // (`CALLERS::('$_')`, `EVAL`, `::('$_')`) may name this `$_` from a
        // callee the compiler could not see: mirror it into the env as the
        // env path binds it. Both latches are monotonic and program-wide, so
        // an ordinary program never pays for this.
        let mirror = (crate::opcode::reflective_name_access_possible()
            || crate::opcode::caller_frame_read_possible())
        .then(|| {
            let saved = self.env().get_sym(crate::symbol::wk::topic()).cloned();
            self.env_mut()
                .insert_sym(crate::symbol::wk::topic(), topic.clone());
            saved
        });
        self.locals[slot] = topic;
        // An enclosing topicalizer's source must not be the target of a
        // `$_` argument capture in this body: its `$_` is this slot.
        let saved_topic_source = self.topic_state.take_topic_source();
        let saved_container_source = self.topic_state.topic_container_source.take();
        let saved_when = self.topic_state.when_matched();
        if saved_when {
            loan_env!(self, topic_state.set_when_matched(false));
        }
        self.topic_state
            .inline_given_scopes
            .push(crate::value::InlineGivenScope {
                slot,
                stack_base: self.stack.len(),
                saved_topic_source,
                saved_container_source,
                saved_when,
                mirror,
                ladder_ip,
            });
    }

    // Cost: O(1) amortized, one scope record and one slot clear.
    pub(super) fn exec_inline_given_leave(&mut self) {
        let scope = self
            .topic_state
            .inline_given_scopes
            .pop()
            .expect("given scope");
        let value = if self.stack.len() > scope.stack_base {
            self.stack.pop().unwrap_or(Value::NIL)
        } else {
            Value::NIL
        };
        self.restore_inline_given_scope(scope);
        self.stack.push(value);
    }

    // Cost: O(1) amortized, one scope record and one slot clear.
    fn restore_inline_given_scope(&mut self, scope: crate::value::InlineGivenScope) {
        self.stack.truncate(scope.stack_base);
        self.locals[scope.slot] = Value::NIL;
        if let Some(saved) = scope.mirror {
            match saved {
                Some(v) => {
                    self.env_mut().insert_sym(crate::symbol::wk::topic(), v);
                }
                None => {
                    self.env_mut().remove_sym(crate::symbol::wk::topic());
                }
            }
        }
        self.topic_state
            .restore_topic_source(scope.saved_topic_source);
        self.topic_state.topic_container_source = scope.saved_container_source;
        if self.topic_state.when_matched() != scope.saved_when {
            loan_env!(self, topic_state.set_when_matched(scope.saved_when));
        }
    }

    /// Restore every inline given scope opened after `depth`, newest first.
    // Cost: O(s), s = scopes exited by the control signal or exception.
    pub(super) fn unwind_inline_given_scopes(&mut self, depth: usize) {
        while self.topic_state.inline_given_scopes.len() > depth {
            let scope = self.topic_state.inline_given_scopes.pop().unwrap();
            self.restore_inline_given_scope(scope);
        }
    }

    /// Where the interpreter loop running `code` resumes after `e`, a
    /// `succeed` or `proceed` that left the op at `op_ip`, when a catching
    /// ladder this loop opened (a scope record above `base`) takes it
    /// (ADR-22515 D4): a `succeed` at the innermost such ladder's
    /// `GivenLeave`, with its value as the clause value; a `proceed` at the
    /// next clause's test of the innermost ladder with a clause body holding
    /// `op_ip`. The records above the catching one are restored, and the
    /// operand stack is cut back to the catching ladder's entry height.
    /// `None` leaves `e` to propagate as before.
    // Cost: O(1) unless a succeed/proceed arrives; then O(s + c), s = scope
    // records above `base`, c = clauses of the ladders searched.
    #[inline]
    pub(crate) fn ladder_catch(
        &mut self,
        code: &CompiledCode,
        base: usize,
        op_ip: usize,
        e: &RuntimeError,
    ) -> Option<usize> {
        if !(e.is_any_succeed() || e.is_proceed())
            || self.topic_state.inline_given_scopes.len() <= base
        {
            return None;
        }
        self.ladder_catch_slow(code, base, op_ip, e)
    }

    #[cold]
    fn ladder_catch_slow(
        &mut self,
        code: &CompiledCode,
        base: usize,
        op_ip: usize,
        e: &RuntimeError,
    ) -> Option<usize> {
        let succeed = e.is_any_succeed();
        let op_ip = op_ip as u32;
        let scopes = &self.topic_state.inline_given_scopes;
        let (depth, target) = (base..scopes.len()).rev().find_map(|i| {
            let gip = scopes[i].ladder_ip?;
            let OpCode::GivenEnter {
                catch: Some(catch), ..
            } = code.ops.get(gip as usize)?
            else {
                return None;
            };
            let target = if succeed {
                catch.end
            } else {
                catch
                    .clauses
                    .iter()
                    .find(|c| (c.body_start..c.body_end).contains(&op_ip))?
                    .next
            };
            Some((i, target))
        })?;
        self.unwind_inline_given_scopes(depth + 1);
        let stack_base = self.topic_state.inline_given_scopes[depth].stack_base;
        self.stack.truncate(stack_base);
        if succeed {
            self.stack
                .push(e.return_value.clone().unwrap_or(Value::NIL));
        }
        Some(target as usize)
    }
}
