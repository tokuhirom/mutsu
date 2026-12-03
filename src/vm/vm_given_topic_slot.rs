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
        let topic = self.stack.pop().unwrap_or(Value::NIL);
        let source = self.take_container_ref_for(code);
        // The element-source tag is a one-shot signal for the next
        // topicalizer, as `exec_given_op` consumes it: left set, it would make
        // a later env-path `given` write its topic into that element.
        self.topic_state.element_source = None;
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
        let saved_topic_source = self.topic_state.topic_source_var.take();
        let saved_container_source = self.topic_state.topic_container_source.take();
        let saved_when = self.when_matched();
        if saved_when {
            loan_env!(self, set_when_matched(false));
        }
        let stack_base = self.stack.len();
        let result = self.run_range(code, *ip + 1, body_end as usize, compiled_fns);
        let value = match result {
            Ok(()) => {
                let last = if self.stack.len() > stack_base {
                    self.stack.pop().unwrap_or(Value::NIL)
                } else {
                    Value::NIL
                };
                Ok(last)
            }
            Err(e) if e.is_succeed() => Ok(e.return_value.unwrap_or(Value::NIL)),
            Err(e) => Err(e),
        };
        self.stack.truncate(stack_base);
        self.locals[slot] = Value::NIL;
        if let Some(saved) = mirror {
            match saved {
                Some(v) => {
                    self.env_mut().insert_sym(crate::symbol::wk::topic(), v);
                }
                None => {
                    self.env_mut().remove_sym(crate::symbol::wk::topic());
                }
            }
        }
        self.topic_state.topic_source_var = saved_topic_source;
        self.topic_state.topic_container_source = saved_container_source;
        if self.when_matched() != saved_when {
            loan_env!(self, set_when_matched(saved_when));
        }
        self.stack.push(value?);
        *ip = body_end as usize;
        Ok(())
    }
}
