//! A `do { ... }` in value position, in a compiled body (ADR-22739 S3): the
//! block's ops run in the region loop that a `try` uses (`vm_spec_try`),
//! between the entry and exit steps of the frame's `DoBlockExpr` op
//! (`vm_do_block`) that a run can observe: the side frame a backtrace shows,
//! and the `leave` and `succeed` signals that end the block.
//!
//! The block's own `my` scalars live in slots of their own. A body that
//! declares one of them twice is not compiled, and an outer variable the block
//! shadows is read by name, which no compiled body does. So the exit has no
//! binding to revert. For the same reason a frame that continues in the block
//! may find them in its slots before it enters the block again.

use super::vm_spec_body::MAX_SPEC_LOCALS;
use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_loop_run::LoopRun;
use super::vm_spec_run::SpecStores;
use super::vm_spec_try::{SpecTry, TryEnd, simple_region_op};
use super::*;
use crate::opcode::DoBlockIsolation;

/// The region of the `DoBlockExpr` op at body op `at`, with `depth` values on
/// the stack: an unlabelled block that declares no routine and nothing but
/// plain untyped scalars, holding no compound op and no `return`.
// Cost: O(n), n = ops of the block.
pub(super) fn do_shape(body: &CompiledCode, at: usize, depth: usize) -> Option<SpecTry> {
    let OpCode::DoBlockExpr {
        body_end,
        label: None,
        isolation: DoBlockIsolation::Lexical | DoBlockIsolation::None,
        scope_routines: false,
        ..
    } = body.ops.get(at)?
    else {
        return None;
    };
    let end = *body_end as usize;
    let admitted = |op: &OpCode| match op {
        OpCode::SetVarDynamic {
            type_follows: false,
            local_slot: Some(slot),
            ..
        } => body
            .locals
            .get(*slot as usize)
            .is_some_and(|name| super::vm_spec_body_shape::plain_scalar_name(name)),
        OpCode::SetVarDynamic { .. } => false,
        op => simple_region_op(op),
    };
    body.ops
        .get(at + 1..end)?
        .iter()
        .all(admitted)
        .then(|| SpecTry::block(at, end, depth))
}

impl Interpreter {
    /// Run the `do` region of `run` whose `Try` op is `pc`, and go on after it
    /// with its value on the stack.
    // Cost: O(n) plus the calls made, n = ops of the block.
    // Out of line: `spec_one_op` is on the stack of every nested call, and this
    // frame would be part of it.
    #[inline(never)]
    pub(super) fn spec_do(
        &mut self,
        run: &SpecRun<'_>,
        (region, pc): (SpecTry, usize),
        (stack, locals): (&mut SpecStack, &mut [Value; MAX_SPEC_LOCALS]),
        stores: &mut SpecStores,
        effected: &mut bool,
        lr: &mut LoopRun,
    ) -> Option<Step> {
        self.sync_source_line(run.body, region.at);
        let isolates = matches!(
            run.body.ops.get(region.at),
            Some(OpCode::DoBlockExpr {
                isolation: DoBlockIsolation::Lexical,
                ..
            })
        );
        let side = isolates.then(|| {
            let depth = self.routine_stack_len();
            let line = self.current_source_line();
            let file = self.executing_source_file_sym();
            let package = self.current_package_sym();
            self.routine_stack_side_mut()
                .enter_block(depth, package, line, file)
        });
        let saved_when = self.topic_state.when_matched();
        let ended = self.spec_region_ops(
            run,
            ((pc + 1, usize::from(region.end_pc)), false),
            (&mut *stack, &mut *locals),
            stores,
            effected,
            lr,
        );
        if let Some(saved) = side {
            self.routine_stack_side_mut().leave(saved);
        }
        let value = match ended {
            Ok(TryEnd::Done) => return Some(Step::Jump(region.end_pc)),
            // (`do_shape` admits no `return`.)
            Ok(TryEnd::Ret(v)) => return Some(Step::Ret(v)),
            Ok(TryEnd::Stop { pc, drain }) => {
                super::vm_spec_try::report_stop(run, pc);
                return (*effected).then_some(Step::StopIn { pc, drain });
            }
            Err(e)
                if e.is_leave
                    && e.leave_callable_id().is_none()
                    && e.leave_routine().is_none()
                    && e.label.is_none() =>
            {
                e.return_value
                    .unwrap_or(Value::slip_arc(std::sync::Arc::new(vec![])))
            }
            Err(mut e) if e.is_succeed() => {
                let value = self.take_succeed_value(&mut e, run.body);
                loan_env!(self, topic_state.set_when_matched(saved_when));
                value.unwrap_or(Value::NIL)
            }
            Err(e) => return Some(Step::Err(e)),
        };
        stack.truncate(region.depth);
        stack.push(value)?;
        Some(Step::Jump(region.end_pc))
    }
}
