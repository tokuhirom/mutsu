//! `OpCode::StrEqLocalConst`: `$local eq 'literal'` fused (ADR-18357 D1).
//!
//! A tokenizer predicate is a chain of `$ch eq ' '`. Unfused, each one is
//! three ops: `GetLocal` clones the slot's `Str` onto the stack, `LoadConst`
//! clones the literal, and `StrEq` pops both, compares them and drops them.
//! The comparison itself is a length test and a `memcmp`; the clones, the
//! drops and the two extra dispatches cost more.
//!
//! The fused op borrows both operands where they live. It takes the narrow
//! arm only when reading the slot is exactly what `GetLocal`'s own fast path
//! would push, the slot holds a plain `Str`, and no user candidate of the
//! operator is in scope. In every other case it runs the three ops it
//! replaces, through their own handlers (ADR-18357 D3).

use super::vm_operator_values::StrCmp;
use super::*;

impl Interpreter {
    // Cost: O(p), p = common prefix; O(1) when the lengths differ.
    pub(super) fn exec_str_eq_local_const_op(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        const_idx: u32,
        negate: bool,
        ip: usize,
    ) -> Result<(), RuntimeError> {
        if self.str_eq_local_const_narrow_push(code, slot, const_idx, negate) {
            return Ok(());
        }
        let kind = if negate { StrCmp::Ne } else { StrCmp::Eq };
        self.exec_get_local_op(code, slot)?;
        self.stack.push(code.constants[const_idx as usize].clone());
        self.with_named_operands_site(code, ip, |vm| vm.exec_str_cmp_op(kind))
    }

    /// The narrow arm alone: push the answer and return true, or leave the
    /// stack untouched and return false when it does not apply. The JIT shim
    /// (`vm_jit_str_eq_step`) calls it before falling back to `step`.
    // Cost: O(p), p = common prefix; O(1) when it declines.
    #[inline]
    pub(super) fn str_eq_local_const_narrow_push(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        const_idx: u32,
        negate: bool,
    ) -> bool {
        let kind = if negate { StrCmp::Ne } else { StrCmp::Eq };
        match self.str_eq_local_const_narrow(code, slot as usize, const_idx, kind) {
            Some(equal) => {
                self.stack.push(Value::truth(equal != negate));
                true
            }
            None => false,
        }
    }

    /// Whether the slot's plain `Str` equals the constant, or `None` when the
    /// narrow arm does not apply (see the module doc).
    // Cost: O(p), p = common prefix; O(1) when it declines.
    #[inline]
    fn str_eq_local_const_narrow(
        &self,
        code: &CompiledCode,
        slot: usize,
        const_idx: u32,
        kind: StrCmp,
    ) -> Option<bool> {
        if !crate::opcode_native_int_step::narrow_ops_enabled()
            || self.rw_return_context
            || !crate::vm::vm_jit::local_read_unspoiled()
            || !code.local_read_plain(slot)
        {
            return None;
        }
        let local = self.locals.get(slot)?.as_str()?;
        let literal = code.constants.get(const_idx as usize)?.as_str()?;
        if self.plain_infix_override(kind.infix_name()) {
            return None;
        }
        Some(crate::builtins::str_prim::str_eq(local, literal))
    }

    // Cost: O(p), p = common prefix of the two strings.
    pub(super) fn exec_str_cmp_locals_op(
        &mut self,
        code: &CompiledCode,
        left: u32,
        right: u32,
        kind: u8,
        ip: usize,
    ) -> Result<(), RuntimeError> {
        if self.str_cmp_locals_narrow_push(code, left, right, kind) {
            return Ok(());
        }
        let cmp = StrCmp::from_u8(kind).ok_or_else(|| {
            RuntimeError::new(format!("StrCmpLocals: bad comparison kind {kind}"))
        })?;
        self.exec_get_local_op(code, left)?;
        self.exec_get_local_op(code, right)?;
        self.with_named_operands_site(code, ip, |vm| vm.exec_str_cmp_op(cmp))
    }

    /// `StrCmpLocals`' narrow arm: both slots hold plain `Str`s that
    /// `GetLocal` would push as they are, and no user candidate of the
    /// operator is in scope. Pushes the answer and returns true, or leaves the
    /// stack untouched and returns false.
    // Cost: O(p), p = common prefix; O(1) when it declines.
    #[inline]
    pub(super) fn str_cmp_locals_narrow_push(
        &mut self,
        code: &CompiledCode,
        left: u32,
        right: u32,
        kind: u8,
    ) -> bool {
        match self.str_cmp_locals_narrow(code, left as usize, right as usize, kind) {
            Some(holds) => {
                self.stack.push(Value::truth(holds));
                true
            }
            None => false,
        }
    }

    // Cost: O(p), p = common prefix; O(1) when it declines.
    #[inline]
    fn str_cmp_locals_narrow(
        &self,
        code: &CompiledCode,
        left: usize,
        right: usize,
        kind: u8,
    ) -> Option<bool> {
        let cmp = StrCmp::from_u8(kind)?;
        if !crate::opcode_native_int_step::narrow_ops_enabled()
            || self.rw_return_context
            || !crate::vm::vm_jit::local_read_unspoiled()
            || !code.local_read_plain(left)
            || !code.local_read_plain(right)
        {
            return None;
        }
        let a = self.locals.get(left)?.as_str()?;
        let b = self.locals.get(right)?.as_str()?;
        if self.plain_infix_override(cmp.infix_name()) {
            return None;
        }
        Some(match cmp {
            StrCmp::Eq => crate::builtins::str_prim::str_eq(a, b),
            StrCmp::Ne => !crate::builtins::str_prim::str_eq(a, b),
            _ => cmp.holds(crate::builtins::str_prim::str_order(a, b)),
        })
    }
}
