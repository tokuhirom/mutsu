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
}
