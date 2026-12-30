//! `OpCode::OwnMatchVar`: the `$/` a block of 6.e has of its own (#24984).
//!
//! Before 6.e a block uses the `$/` of the routine it is written in
//! (`mutsu_core::env::routine_owned`). In 6.e its `$/` starts as the one around
//! it, or as the `$_` in force when that is a `Match`, and ends with the block.

use super::*;

/// What [`Interpreter::open_own_match_var`] put aside.
struct OuterMatchVar {
    /// The frame's `$/` slots (a `$/` parameter, a `my $/`).
    slots: Vec<(usize, Value)>,
    /// The entry the env's own tier held.
    env: Option<Value>,
    readonly: Option<crate::ast::ReadonlyKind>,
}

impl Interpreter {
    /// Run `*ip + 1 .. body_end` with a `$/` of its own. Every way out of the
    /// block is an `Err` of `run_range`, so none of them passes the restore by.
    // Cost: O(c) plus the body, c = capture-shaped symbols interned so far.
    pub(super) fn exec_own_match_var_op(
        &mut self,
        code: &CompiledCode,
        (body_end, topic): (u32, bool),
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let (op_ip, body_end) = (*ip, body_end as usize);
        let resume_ip = self.async_state.take_try_catch_gather_resume(code, op_ip);
        let topic = if topic && resume_ip.is_none() {
            self.stack.pop()
        } else {
            None
        };
        let outer = self.open_own_match_var(code, topic);
        if resume_ip.is_some() {
            self.reenter_do_block();
        }
        let start = resume_ip.unwrap_or(op_ip + 1);
        let stack_base = self.stack.len();
        let result =
            self.as_resumable_construct(|vm| vm.run_range(code, start, body_end, compiled_fns));
        let kept = match &result {
            Err(e) if super::vm_try_catch_gather::is_suspension(e) => Some((
                self.suspended_body_stack(e, code, stack_base),
                self.own_match_bindings(&outer),
            )),
            _ => None,
        };
        self.close_own_match_var(outer);
        match (result, kept) {
            (Err(e), Some((stack, bindings))) => {
                let e = self.park_try_catch_gather_suspend(code, op_ip, body_end, e, stack);
                self.keep_do_block_bindings(code, op_ip, bindings);
                Err(e)
            }
            (Err(e), None) => Err(e),
            (Ok(()), _) => {
                *ip = body_end;
                Ok(())
            }
        }
    }

    // Cost: O(c + s), c = capture-shaped symbols interned, s = `$/` slots.
    fn open_own_match_var(&mut self, code: &CompiledCode, topic: Option<Value>) -> OuterMatchVar {
        let name = crate::symbol::wk::match_var();
        let own = topic
            .map(|topic| topic.deref_container())
            .filter(Value::is_match_instance);
        let from_topic = own.is_some();
        let own = own
            .or_else(|| self.frame_match_topic(code))
            .unwrap_or(Value::NIL);
        let slots = code
            .local_slots_of(name)
            .iter()
            .map(|&slot| {
                let slot = slot as usize;
                (slot, std::mem::replace(&mut self.locals[slot], own.clone()))
            })
            .collect();
        let readonly = self.lexicals.readonly_kind_sym(name);
        if readonly.is_some() {
            self.lexicals.unmark_readonly_sym(name);
        }
        let env = self.env_mut().begin_own_match_var(own);
        if from_topic {
            self.forget_capture_views();
        }
        OuterMatchVar {
            slots,
            env,
            readonly,
        }
    }

    // Cost: as `open_own_match_var`.
    fn close_own_match_var(&mut self, outer: OuterMatchVar) {
        for (slot, value) in outer.slots {
            self.locals[slot] = value;
        }
        self.env_mut().end_own_match_var(outer.env);
        self.forget_capture_views();
        if let Some(kind) = outer.readonly {
            self.lexicals
                .mark_readonly_sym_with(crate::symbol::wk::match_var(), kind);
        }
    }

    /// The block's `$/` as it is now, for a suspended block to go on with.
    // Cost: O(s + d), s = `$/` slots, d = env tiers to the binding.
    fn own_match_bindings(&self, outer: &OuterMatchVar) -> crate::value::KeptBindings {
        let name = crate::symbol::wk::match_var();
        crate::value::KeptBindings {
            slots: outer
                .slots
                .iter()
                .map(|&(slot, _)| (slot, self.locals[slot].clone()))
                .collect(),
            env: self
                .env()
                .get_sym(name)
                .map(|value| (name, value.clone()))
                .into_iter()
                .collect(),
            let_saves: Vec::new(),
        }
    }

    /// Drop the `$0` / `$<name>` entries that a match left in the env: without
    /// one, such a variable is read from the `$/` in force.
    // Cost: O(c), c = capture-shaped symbols interned so far.
    fn forget_capture_views(&mut self) {
        let mut held = Vec::new();
        crate::symbol::for_each_capture_shaped_symbol(|key| {
            if self.env().contains_key_sym(key) {
                held.push(key);
            }
        });
        for key in held {
            self.env_mut().remove_sym(key);
        }
    }
}
