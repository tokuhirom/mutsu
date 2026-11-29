//! Building the Pairs of a call site's out-of-band named arguments.
//!
//! A `CallFuncNamed` site and a `CallMethodMut` site with a
//! `named_spec_idx` (`compiler::method_named_args`) leave the bare VALUES of
//! their literal named arguments on the stack, with `(position, key)` in a
//! [`NamedArgsSpec`](crate::opcode::NamedArgsSpec). A lane that reads the
//! arguments by key consumes them there; every other route builds the Pairs
//! in place first, the same named-flavour Pairs a `MakeNamedArg` would have
//! built, and runs unchanged.

use super::*;

impl Interpreter {
    /// Replace each out-of-band named value of `spec` among the top `arity`
    /// stack values with its Pair. The key is the spec's `Str` constant,
    /// shared with the Pair (`Value::pair_str_key`), not a copy. A
    /// `VarRef`-tagged value (a `CallFuncNamed` variable argument) is the
    /// call site's provenance, not the Pair's value: an already-resolved
    /// container inside it is kept, as the old in-band form kept it.
    // Cost: O(n), n = named arguments of the spec; one Pair allocation each.
    pub(super) fn materialize_named_args(
        &mut self,
        code: &CompiledCode,
        spec: &crate::opcode::NamedArgsSpec,
        arity: usize,
    ) {
        let Some(base) = self.stack.len().checked_sub(arity) else {
            return;
        };
        for e in &spec.entries {
            let idx = base + e.pos as usize;
            let Some(slot) = self.stack.get_mut(idx) else {
                continue;
            };
            let mut val = std::mem::replace(slot, Value::NIL);
            // A plain variable's `WrapVarRef` was left to the Pair-building
            // route (`Compiler::take_named_value_tail`): apply it now, in the
            // caller's frame, as the op would have.
            if let Some((name_idx, var_slot)) = e.wrap {
                self.stack.push(val);
                self.exec_wrap_var_ref_op(code, name_idx, var_slot, false, false);
                val = self.stack.pop().unwrap_or(Value::NIL);
            }
            let val = if val.is_varref() {
                crate::runtime::types::unwrap_varref_value(val)
            } else {
                val
            };
            self.stack[idx] = Value::pair_str_key(&code.constants[e.key_idx as usize], val);
        }
    }

    /// The method-call site at `ip`: build its out-of-band named arguments'
    /// Pairs before anything reads its arguments.
    // Cost: O(1) for a site without out-of-band named arguments; otherwise
    // see `materialize_named_args`.
    #[inline]
    pub(super) fn materialize_method_site_named_args(&mut self, code: &CompiledCode, ip: usize) {
        if let OpCode::CallMethodMut {
            arity,
            named_spec_idx: Some(spec_idx),
            ..
        } = code.ops[ip]
        {
            let spec = &code.named_arg_specs[spec_idx as usize];
            self.materialize_named_args(code, spec, arity as usize);
        }
    }

    /// `Class.new(k => v, ...)` at a `CallMethodMut` site whose every
    /// argument travels out-of-band: answered by the construction lane from
    /// the spec's keys and the values where they lie on the stack
    /// (`try_ctor_lane_kv`), so no Pair is built or dropped. `None`, with
    /// nothing changed, when the shape does not fit or the lane declines;
    /// the site then builds the Pairs and runs as before.
    ///
    /// A successful lane call is the whole call: it runs no user code, so
    /// of the site's surroundings (`call_method_mut_site_around`) only the
    /// source line, the `use fatal` argument check and the exit bookkeeping
    /// apply, as for the site cache's kernel lane
    /// (`try_method_site_ic_kernel`).
    // Cost: O(a + n), a = arguments, n = the class's attributes (the
    // construction kernel); O(1) when the shape does not fit.
    pub(super) fn try_method_site_named_ctor(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Option<Result<(), RuntimeError>> {
        let OpCode::CallMethodMut {
            name_idx,
            arity,
            target_slot,
            modifier_idx: None,
            quoted: false,
            named_spec_idx: Some(spec_idx),
            ..
        } = code.ops[ip]
        else {
            return None;
        };
        let arity = arity as usize;
        let spec = &code.named_arg_specs[spec_idx as usize];
        if spec.keys.len() != arity
            || code.const_sym(name_idx) != crate::symbol::wk::new_method()
            || target_slot.is_some_and(|slot| code.local_attr_key(slot as usize).is_some())
        {
            return None;
        }
        let target_idx = self.stack.len().checked_sub(arity + 1)?;
        let ValueView::Package(class_sym) = self.stack[target_idx].view() else {
            return None;
        };
        self.sync_source_line(code, ip);
        if let Err(e) = self.explode_if_fatal_failure_in_call_args("", arity) {
            return Some(Err(e));
        }
        // The lane reads the values where they lie: the stack is lent out
        // for the attempt (the construction kernel neither pushes nor pops;
        // it runs no user code) and put back before anything else runs.
        let stack = std::mem::take(&mut self.stack);
        let answer = self.try_ctor_lane_kv(class_sym, &spec.keys, &stack[target_idx + 1..]);
        debug_assert!(
            self.stack.is_empty(),
            "the construction lane touched the stack"
        );
        self.stack = stack;
        let value = match answer? {
            Ok(value) => value,
            Err(e) => {
                self.record_call_resume_point(code, ip, &e);
                return Some(Err(e));
            }
        };
        self.stack.truncate(target_idx);
        self.stack.push(value);
        // The site's exit, as the kernel lane leaves it.
        self.discard_pending_call_arg_sources();
        self.pending_call_arg_source_slots.clear();
        self.pending_skip_constraint_recheck = false;
        self.pending_rw_writeback_sources.clear();
        self.apply_pending_rw_writeback(code);
        self.drain_pending_local_updates_after_call(code);
        Some(Ok(()))
    }
}
