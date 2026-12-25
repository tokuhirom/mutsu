//! Tier B conditional-branch emission (`JumpIfFalse` / `JumpIfTrue` Bool
//! fast paths) — the control-flow half of `vm_jit_tier_b.rs`, split out
//! purely by file size. See that module's header for the fast-path
//! correctness contract.

use super::vm_jit_tier_b::TierB;
use crate::value::jit_words as w;
use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{InstBuilder, types};
use cranelift_frontend::FunctionBuilder;

impl TierB {
    /// `JumpIfFalse` with a Bool-word fast path: True pops and falls through,
    /// False pops, mirrors the interpreter's post-pop Failure marking, polls
    /// the safepoint on a backedge and jumps; every other word goes through
    /// the Tier A cond shim. Leaves the builder in the fall-through block.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn emit_jump_if_false(
        &self,
        b: &mut FunctionBuilder,
        target: cranelift_codegen::ir::Block,
        backedge: bool,
        site: u32,
        safepoint_fn: usize,
        mark_fn: usize,
        cond_fn: usize,
    ) {
        let ptr = self.stack_ptr(b);
        let len = self.stack_len(b);
        let top_addr = self.slot_addr(b, ptr, len, 1);
        let wt = b.ins().load(types::I64, Self::mf(), top_addr, 0);

        let pop_fall = b.create_block();
        let chk_false = b.create_block();
        let pop_take = b.create_block();
        let slow = b.create_block();
        let fall = b.create_block();

        let is_true = b.ins().icmp_imm_s(IntCC::Equal, wt, w::TRUE_BITS as i64);
        b.ins().brif(is_true, pop_fall, &[], chk_false, &[]);

        b.switch_to_block(pop_fall);
        self.adjust_len(b, len, -1);
        b.ins().jump(fall, &[]);

        b.switch_to_block(chk_false);
        let is_false = b.ins().icmp_imm_s(IntCC::Equal, wt, w::FALSE_BITS as i64);
        b.ins().brif(is_false, pop_take, &[], slow, &[]);

        b.switch_to_block(pop_take);
        self.adjust_len(b, len, -1);
        // The interpreter arm marks a Failure at the new stack top when the
        // branch is taken; the shim is a cheap top-of-stack check.
        self.call_v1(b, mark_fn);
        if backedge {
            self.call_safepoint(b, safepoint_fn, site);
        }
        b.ins().jump(target, &[]);

        b.switch_to_block(slow);
        let callee = b.ins().iconst(self.ptr_ty, cond_fn as i64);
        let call = b.ins().call_indirect(self.s1, callee, &[self.interp]);
        let status = b.inst_results(call)[0];
        let poll = backedge.then(|| b.create_block());
        branch_on_cond_status(b, status, poll.unwrap_or(target), fall);
        if let Some(poll) = poll {
            b.switch_to_block(poll);
            self.call_safepoint(b, safepoint_fn, site);
            b.ins().jump(target, &[]);
        }

        b.switch_to_block(fall);
    }

    /// `JumpIfTrue` (peek semantics — the tested word stays on the stack on
    /// both paths) with a Bool-word fast path. Leaves the builder in the
    /// fall-through block.
    pub(super) fn emit_jump_if_true(
        &self,
        b: &mut FunctionBuilder,
        target: cranelift_codegen::ir::Block,
        backedge: bool,
        site: u32,
        safepoint_fn: usize,
        cond_fn: usize,
    ) {
        let ptr = self.stack_ptr(b);
        let len = self.stack_len(b);
        let top_addr = self.slot_addr(b, ptr, len, 1);
        let wt = b.ins().load(types::I64, Self::mf(), top_addr, 0);

        let take = b.create_block();
        let chk_false = b.create_block();
        let slow = b.create_block();
        let fall = b.create_block();

        let is_true = b.ins().icmp_imm_s(IntCC::Equal, wt, w::TRUE_BITS as i64);
        b.ins().brif(is_true, take, &[], chk_false, &[]);

        b.switch_to_block(take);
        if backedge {
            self.call_safepoint(b, safepoint_fn, site);
        }
        b.ins().jump(target, &[]);

        b.switch_to_block(chk_false);
        let is_false = b.ins().icmp_imm_s(IntCC::Equal, wt, w::FALSE_BITS as i64);
        b.ins().brif(is_false, fall, &[], slow, &[]);

        b.switch_to_block(slow);
        let callee = b.ins().iconst(self.ptr_ty, cond_fn as i64);
        let call = b.ins().call_indirect(self.s1, callee, &[self.interp]);
        let status = b.inst_results(call)[0];
        let poll = backedge.then(|| b.create_block());
        branch_on_cond_status(b, status, poll.unwrap_or(target), fall);
        if let Some(poll) = poll {
            b.switch_to_block(poll);
            self.call_safepoint(b, safepoint_fn, site);
            b.ins().jump(target, &[]);
        }

        b.switch_to_block(fall);
    }
}

/// Branch on the answer of a condition shim: to `taken` on
/// [`JIT_STATUS_TAKEN`](super::vm_jit::JIT_STATUS_TAKEN), to `fall` on
/// `JIT_STATUS_OK`; any other answer is the status of an error the tested
/// value's `Bool` raised, which the generated function returns.
// Cost: O(1).
pub(super) fn branch_on_cond_status(
    b: &mut FunctionBuilder,
    status: cranelift_codegen::ir::Value,
    taken: cranelift_codegen::ir::Block,
    fall: cranelift_codegen::ir::Block,
) {
    let is_taken = b
        .ins()
        .icmp_imm_u(IntCC::Equal, status, super::vm_jit::JIT_STATUS_TAKEN as i64);
    let not_taken = b.create_block();
    let raised = b.create_block();
    b.ins().brif(is_taken, taken, &[], not_taken, &[]);
    b.switch_to_block(not_taken);
    b.ins().brif(status, raised, &[], fall, &[]);
    b.switch_to_block(raised);
    b.ins().return_(&[status]);
}
