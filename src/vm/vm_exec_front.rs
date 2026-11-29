//! The frameless front of the bytecode dispatcher.
//!
//! [`Interpreter::exec_one_dispatch`]'s full `match` inlines most of the
//! opcode groups, so its frame is large and every executed op paid its
//! prologue and epilogue: six callee-saved pushes and pops, a frame
//! adjustment and the argument shuffles -- ~20 instructions, a fifth of the
//! dispatcher's whole self cost on `bench-json-fast-encode`, where ~300k ops
//! per workload run interpreted.
//!
//! Most of those ops are thin: their arm calls one out-of-line handler. This
//! front answers them before the full dispatcher is entered, each as a tail
//! call to a handler that decodes its own operands from `code.ops[*ip]`, so
//! the front needs no frame and the handler returns straight to `exec_one`.
//! Every other op continues into [`Interpreter::exec_one_dispatch_full`].

use super::*;

impl Interpreter {
    /// The full dispatcher: the opcode groups behind the router.
    // Cost: as the op's arm (see `route_op`).
    #[inline(never)]
    pub(super) fn exec_one_dispatch_full(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        self.route_op(code, ip, compiled_fns)
    }

    // Cost: as `GetLexFree`'s arm.
    #[inline(never)]
    pub(super) fn exec_get_lex_free_at(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
    ) -> Result<(), RuntimeError> {
        let OpCode::GetLexFree {
            slot,
            name_idx,
            kind,
        } = &code.ops[*ip]
        else {
            unreachable!("exec_get_lex_free_at on another opcode")
        };
        self.exec_get_lex_free_op(code, *slot, *name_idx, *kind, ip)
    }

    // Cost: as `NqpIsTypeC`'s arm.
    #[inline(never)]
    pub(super) fn exec_nqp_istype_c_at(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
    ) -> Result<(), RuntimeError> {
        let OpCode::NqpIsTypeC(site) = &code.ops[*ip] else {
            unreachable!("exec_nqp_istype_c_at on another opcode")
        };
        self.exec_nqp_istype_site(code, *ip, site)?;
        *ip += 1;
        Ok(())
    }

    // Cost: as `JumpIfFalse`'s arm.
    #[inline(never)]
    pub(super) fn exec_jump_if_false_at(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
    ) -> Result<(), RuntimeError> {
        let OpCode::JumpIfFalse(target) = code.ops[*ip] else {
            unreachable!("exec_jump_if_false_at on another opcode")
        };
        *ip = if self.try_jump_if_false_taken()? {
            target as usize
        } else {
            *ip + 1
        };
        Ok(())
    }

    // Cost: as `GetLocal`'s arm.
    #[inline(never)]
    pub(super) fn exec_get_local_at(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
    ) -> Result<(), RuntimeError> {
        let OpCode::GetLocal(idx) = code.ops[*ip] else {
            unreachable!("exec_get_local_at on another opcode")
        };
        self.exec_get_local_op(code, idx)?;
        *ip += 1;
        Ok(())
    }

    // Cost: as `LoadConst`'s arm.
    #[inline(never)]
    pub(super) fn exec_load_const_at(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
    ) -> Result<(), RuntimeError> {
        let OpCode::LoadConst(idx) = code.ops[*ip] else {
            unreachable!("exec_load_const_at on another opcode")
        };
        self.stack.push(code.constants[idx as usize].clone());
        *ip += 1;
        Ok(())
    }

    // Cost: as the `SinkPop` family's arm.
    #[inline(never)]
    pub(super) fn exec_sink_pop_at(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
    ) -> Result<(), RuntimeError> {
        if self
            .stack
            .last()
            .is_some_and(|v| v.is_payload_free_word() || v.is_builtin_scalar())
        {
            self.sync_source_line(code, *ip);
            self.stack.pop();
            *ip += 1;
            Ok(())
        } else {
            self.exec_sink_pop_op(code, ip)
        }
    }
}
