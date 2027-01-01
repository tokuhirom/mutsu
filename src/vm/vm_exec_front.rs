//! The frameless front of the bytecode dispatcher.
//!
//! The full dispatcher ([`Interpreter::exec_one_dispatch_full`]) inlines most
//! of the opcode groups, so its frame is large, and when every op entered it
//! every op paid its prologue and epilogue: six callee-saved pushes and pops,
//! a frame adjustment and the argument shuffles. On `bench-json-fast-encode`,
//! where ~300k ops per workload run interpreted, that was a large share of the
//! dispatcher's self cost.
//!
//! Most of those ops are thin: their whole arm is one call to an out-of-line
//! handler. [`Interpreter::exec_one_front`] answers them first, each as a tail
//! call to its handler with every argument in a register, so the front needs
//! no frame and the handler returns straight to `exec_one`.
//! Every other op continues into the full dispatcher.
//!
//! These arms are the opcodes' only implementation: the groups behind the
//! router have none for them (`scripts/gen-exec-route.py` reads this file and
//! routes them to an internal-error arm that is never reached). Keep the front thin -- an arm that needs a
//! frame of its own would give one to every op that passes through.

use super::*;

impl Interpreter {
    /// Answer a thin op, or enter [`Self::exec_one_dispatch_full`].
    // Cost: O(1) plus the op's arm.
    #[inline(always)]
    pub(super) fn exec_one_front(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        // Track the currently-executing frame's code so the lazy-force
        // machinery can reconcile this (caller) frame's local slots from env
        // after a reify that mutated a captured-outer lexical (Slice F). See
        // `current_code`.
        self.current_code = code as *const CompiledCode as usize;
        match &code.ops[*ip] {
            // Cost: O(d) on a hit, d = env tiers walked (overlay -> parent chain -> base);
            // a miss runs the fallback chain, O(d + p*|name|), p = enclosing packages probed.
            // A routine-nested sub's free variable this call already resolved is
            // O(c + l), c = cached bindings (at most 16), l = running `for` parameter names.
            OpCode::GetGlobal(name_idx, _) => self.exec_get_global_op(code, *name_idx, ip),
            // Cost: as `GetLexFree` of a scalar.
            OpCode::GetLexFreeDeferred { slot, name_idx } => {
                let at = *ip;
                let scalar = crate::opcode::LexFreeKind::Scalar;
                self.exec_get_lex_free_op(code, *slot, *name_idx, scalar, ip)?;
                self.root_deferred_element_at_top(code, *name_idx, None, at);
                Ok(())
            }
            // Cost: O(1) for a filled upvalue, as `GetUpvalue`.
            OpCode::GetUpvalueDeferred { index, name_idx } => {
                let at = *ip;
                self.exec_get_upvalue_op(code, *index, *name_idx, ip)?;
                self.root_deferred_element_at_top(code, *name_idx, Some(*index), at);
                Ok(())
            }
            // Cost: as `GetGlobal`.
            OpCode::GetGlobalDeferred(name_idx, _) => {
                let at = *ip;
                self.exec_get_global_op(code, *name_idx, ip)?;
                self.root_deferred_element_at_top(code, *name_idx, None, at);
                Ok(())
            }
            // Cost: O(l) on a filled slot, l = names of the running `for` parameters;
            // otherwise the by-name read `kind` names (see `vm_lexsub_free_slot.rs`).
            // Starting a `push_s` of a string onto a `str` array, O(1) amortized
            // for the whole run (`vm_push_s_lexfree.rs`).
            OpCode::GetLexFree { .. } => self.exec_get_lex_free_at(code, ip, true),
            // Cost: O(1) on a site hit (with a `JumpIfFalse` after it, for both:
            // src/vm/vm_istype_branch.rs); otherwise the general `nqp::istype`
            // op's cost (src/vm/vm_nqp_istype_site.rs).
            OpCode::NqpIsTypeC(site) => self.exec_nqp_istype_c_at(code, site, ip, true),
            // Cost: O(1) (a user `Bool` method costs its call).
            OpCode::JumpIfFalse(target) => self.exec_jump_if_false_at(*target, ip),
            // Cost: O(1); at a borrowable call shape holding an instance,
            // O(a) plus the borrowed call's lane, a = operands (ADR-19599 D1).
            OpCode::GetLocal(idx) => self.exec_get_local_at(code, *idx, ip),
            OpCode::GetLocalAsPassValue { slot, name_idx } => {
                if !self.hand_out_pass_value(code, *slot, *name_idx, ip) {
                    return self.exec_get_local_at(code, *slot, ip);
                }
                Ok(())
            }
            // Cost: O(1), plus O(b) for b inlined-block frames above the
            // routine's own (see `routine_result_value_only`).
            OpCode::ReadonlyParamCell => self.exec_readonly_param_cell_at(code, ip),
            // Cost: as `GetLocal` plus `ReadonlyParamCell`.
            OpCode::ReadonlyParamLocal(slot) => self.exec_readonly_param_local_at(code, *slot, ip),
            // Cost: O(1).
            OpCode::LoadConst(idx) => self.exec_load_const_at(code, *idx, ip),
            // Cost: O(1) for a payload-free word or a built-in scalar; otherwise as
            // [`Interpreter::exec_sink_pop_op`] (O(k) for a drained lazy list or
            // Seq, k = elements; O(d) for a `user_sink` instance, d = MRO depth,
            // plus a user `sink` method's call).
            OpCode::SinkPop(..) | OpCode::SinkPopCall(_) | OpCode::SinkPopKeepProxy(..) => {
                self.exec_sink_pop_at(code, ip)
            }
            // Cost: O(1).
            OpCode::Jump(target) => {
                *ip = *target as usize;
                Ok(())
            }
            _ => self.exec_one_dispatch_full(code, ip, compiled_fns),
        }
    }

    /// The full dispatcher: the opcode groups behind the router.
    // Cost: as the op's arm (see `route_op`).
    #[inline(never)]
    pub(super) fn exec_one_dispatch_full(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let at = *ip;
        let done = self.route_op(code, ip, compiled_fns);
        self.settle_failures_of_op(code, at, done)
    }

    /// `GetLexFree`, its operands read back from `code.ops[*ip]`: passed
    /// from the front they would be a seventh argument, which travels on the
    /// stack and would give the front a frame.
    // Cost: as `GetLexFree`'s arm in `exec_one_front`.
    ///
    /// `fuse`: whether the arm may answer the run of ops after it
    /// (`vm_push_s_lexfree.rs`); false from [`Self::exec_one_single`].
    #[inline(never)]
    pub(super) fn exec_get_lex_free_at(
        &mut self,
        code: &CompiledCode,
        ip: &mut usize,
        fuse: bool,
    ) -> Result<(), RuntimeError> {
        let &OpCode::GetLexFree {
            slot,
            name_idx,
            kind,
        } = &code.ops[*ip]
        else {
            return Err(RuntimeError::new(
                "internal: exec_get_lex_free_at reached on another opcode",
            ));
        };
        // `nqp::push_s(@out, ...)` onto a captured `str` array in one step
        // (`vm_push_s_lexfree.rs`).
        if fuse
            && kind == crate::opcode::LexFreeKind::Array
            && matches!(code.ops.get(*ip + 2), Some(OpCode::NqpOp { .. }))
            && let Some(next) = self.try_push_s_lexfree(code, slot, name_idx, *ip)
        {
            *ip = next;
            return Ok(());
        }
        self.exec_get_lex_free_op(code, slot, name_idx, kind, ip)
    }

    /// `NqpIsTypeC`, then the step past it.
    ///
    /// `fuse`: whether the arm may answer a `JumpIfFalse` after it too
    /// (`vm_istype_branch.rs`); false from [`Self::exec_one_single`].
    // Cost: as `NqpIsTypeC`'s arm in `exec_one_front`.
    #[inline(never)]
    pub(super) fn exec_nqp_istype_c_at(
        &mut self,
        code: &CompiledCode,
        site: &crate::nqp_istype_site::NqpIsTypeSite,
        ip: &mut usize,
        fuse: bool,
    ) -> Result<(), RuntimeError> {
        if fuse
            && let Some(&OpCode::JumpIfFalse(target)) = code.ops.get(*ip + 1)
            && let Some(next) = self.try_istype_branch(site, *ip, target)
        {
            *ip = next;
            return Ok(());
        }
        self.exec_nqp_istype_site(code, *ip, site)?;
        *ip += 1;
        Ok(())
    }

    /// `JumpIfFalse` to `target`.
    // Cost: as `JumpIfFalse`'s arm in `exec_one_front`.
    #[inline(never)]
    fn exec_jump_if_false_at(&mut self, target: i32, ip: &mut usize) -> Result<(), RuntimeError> {
        *ip = if self.try_jump_if_false_taken()? {
            target as usize
        } else {
            *ip + 1
        };
        Ok(())
    }

    /// `GetLocal` of slot `idx`, then the step past it.
    // Cost: as `GetLocal`'s arm in `exec_one_front`.
    #[inline(never)]
    fn exec_get_local_at(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        ip: &mut usize,
    ) -> Result<(), RuntimeError> {
        // The receiver read of a borrowable method call holding an instance
        // runs the call on the borrowed slots (ADR-19599 D1).
        if let Some(next) = self.try_borrowed_call(code, *ip, idx) {
            *ip = next;
            return Ok(());
        }
        // #20170: the scalar fast path of `exec_get_local_op_inner`, asked
        // here so a plain read does not pay that large function's prologue
        // and epilogue (~40 of its ~80 instructions per read). The same
        // conditions as `get_local_fast_slot`, with the slot-only arms in
        // front of that path folded into the chunk's memo
        // (`local_read_front_plain`); a cell or any other arm falls through
        // to the full op.
        if code.local_read_front_plain(idx as usize)
            && crate::local_read_names::slot_is_whole(&code.locals, idx as usize)
            && let Some(val) = self.locals.get(idx as usize)
            && val.is_plain_local_read()
        {
            let val = val.clone();
            self.debug_assert_get_local_fast_path(code, idx as usize);
            self.stack.push(val);
            *ip += 1;
            return Ok(());
        }
        self.exec_get_local_op(code, idx)?;
        *ip += 1;
        Ok(())
    }

    /// `LoadConst` of constant `idx`, then the step past it.
    // Cost: as `LoadConst`'s arm in `exec_one_front`.
    #[inline(never)]
    fn exec_load_const_at(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        ip: &mut usize,
    ) -> Result<(), RuntimeError> {
        self.stack.push(code.constants[idx as usize].clone());
        *ip += 1;
        Ok(())
    }

    /// The `SinkPop` family.
    ///
    /// A payload-free word (`$i++;`, a sunk comparison) or a built-in scalar
    /// (`Int`/`Num`/`Str`/`Bool`/`Rat`/`FatRat`/`Complex`: a sunk
    /// string-building call) has nothing to sink: it is no Proxy, mixin,
    /// instance, lazy list, Seq, Failure or Proc, so no case of the full sink
    /// applies, and `SinkPopCall`'s user-`sink` probe answers false for a
    /// non-instance. Answered here, it skips [`Self::exec_sink_pop_op`] and its
    /// probes (most sunk statements are one).
    // Cost: as the `SinkPop` arm in `exec_one_front`.
    #[inline(never)]
    fn exec_sink_pop_at(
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
