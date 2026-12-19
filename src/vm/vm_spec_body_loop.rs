//! `for ^$n -> $i { ... }` in a compiled body (ADR-22739 S3): the loop runs
//! in the body as a counter, and a frame continues it mid-iteration through
//! the for-loop resume state its own loop op already reads (D4).
//!
//! The compiled form of `UptoRange; ForLoop(spec); <body>; RestoreForParam`
//! is `ForStart; <body>; ForNext`. `ForStart` takes the range's end (an
//! `Int`) and binds the parameter's local to 0, or jumps past the loop when
//! the range is empty; `ForNext` steps the counter and jumps back to the
//! body's first op, or falls through. A frame that continues the body inside
//! the loop (`spec_resume`) gets `ForLoopResumeState::IntRange` with the
//! counter and the body ip, and runs from the `ForLoop` op, which resumes
//! the iteration where the body stopped: the parameter's env binding, the
//! readonly marks and the loop-control handler are the loop op's own.

use super::vm_method_frame_plan::LocalInit;
use super::*;

/// The most loops one compiled body holds.
pub(super) const MAX_SPEC_LOOPS: usize = 4;

/// One loop of a compiled body.
#[derive(Debug, Clone, Copy)]
pub(crate) struct SpecLoop {
    /// The `ForLoop` op's ip in the body code.
    pub(super) loop_ip: u32,
    /// The body code's ip of its `RestoreForParam` (the loop's end).
    pub(super) body_end: u32,
    /// The run-local index of the parameter's local.
    pub(super) param: u8,
    /// The value-stack depth the loop runs above.
    pub(super) depth: u8,
    /// The compiled op its body starts at, and its `ForNext`.
    pub(super) first: u16,
    pub(super) next: u16,
}

/// The `ForLoop` at `at + 1` of a body, when the range before it is
/// `UptoRange` and the loop binds one plain scalar parameter in a local
/// and nothing else: `(parameter local, RestoreForParam ip)`.
// Cost: O(1).
pub(super) fn for_loop_shape(body: &CompiledCode, at: usize) -> Option<(u32, usize)> {
    let (Some(OpCode::UptoRange), Some(OpCode::ForLoop(spec))) =
        (body.ops.get(at), body.ops.get(at + 1))
    else {
        return None;
    };
    let end = spec.body_end as usize;
    let simple = spec.param_idx.is_some()
        && spec.topic_local.is_none()
        && !spec.topic_slot_only
        && !spec.topic_slot_alias
        && spec.chunk_local.is_none()
        && spec.multi_param_slot_base.is_none()
        && spec.source_container_local.is_none()
        && spec.block_callable_local.is_none()
        && spec.label.is_none()
        && spec.arity == 1
        && !spec.collect
        && !spec.threaded
        && !spec.is_rw
        && !spec.do_writeback
        && spec.rw_param_names.is_empty()
        && !spec.kv_mode
        && spec.source_var_names.is_empty()
        && !spec.autothread_junctions
        && !spec.zero_positional_params
        && spec.multi_param_names.is_empty()
        && spec.param_type_constraint.is_none()
        && !spec.loop_var_wraps_element
        && !spec.values_mode
        && !spec.scalar_list_source
        && spec.single_array_source.is_none()
        && !spec.body_declares_routines
        && !spec.param_sigilless
        && !spec.param_raw
        && body.state_locals.is_empty()
        && matches!(body.ops.get(end), Some(OpCode::RestoreForParam));
    if !simple {
        return None;
    }
    let param = spec.param_local?;
    let name = body.locals.get(param as usize)?;
    name.chars()
        .next()
        .is_some_and(|c| c.is_alphabetic() || c == '_')
        .then_some((param, end))
}

/// Whether the parameter's local `slot` is one the frame plan seeds with
/// nothing a compiled body must know (it binds it each iteration).
// Cost: O(1).
pub(super) fn loop_param_local_ok(locals: &[LocalInit], slot: u32) -> bool {
    matches!(
        locals.get(slot as usize),
        Some(LocalInit::Declared | LocalInit::Nil | LocalInit::Outer)
    )
}

impl Interpreter {
    /// The for-loop resume state for a frame that continues the body at
    /// body op `ip`, when `ip` is inside a running loop of the body: the
    /// state, the `ForLoop` op's ip to continue from, and the value-stack
    /// depth the loop runs above (the rest is the iteration's own stack).
    // Cost: O(l), l = the body's loops.
    pub(super) fn spec_loop_resume(
        run_body: &CompiledCode,
        loops: &[SpecLoop],
        counters: &[(i64, i64); MAX_SPEC_LOOPS],
        active: &[u8],
        ip: usize,
    ) -> Option<(crate::value::ForLoopResumeState, usize, usize)> {
        // The innermost running loop around `ip`; an outer one around it
        // would have to resume too, which the state's `inner` chain does
        // not carry here: a body nests no loops (`SpecBody::compile`).
        let &l = active.last()?;
        let lp = loops.get(usize::from(l))?;
        if ip <= lp.loop_ip as usize || ip > lp.body_end as usize {
            return None;
        }
        let (current, end_val) = counters[usize::from(l)];
        Some((
            crate::value::ForLoopResumeState::IntRange {
                current,
                end_val,
                inclusive: false,
                code_id: run_body.ops.as_ptr() as usize,
                loop_ip: lp.loop_ip as usize,
                resume_body_ip: Some(ip),
                body_stack: Vec::new(),
                inner: None,
            },
            lp.loop_ip as usize,
            usize::from(lp.depth),
        ))
    }
}

/// The running state of a body's loops in one run.
pub(super) struct LoopRun {
    /// Per loop, its counter and the range's end.
    pub(super) counters: [(i64, i64); MAX_SPEC_LOOPS],
    /// The loop running now (a body nests none).
    pub(super) active: Option<u8>,
    /// While a loop runs, a `next`/`last` raised in a call it makes is a
    /// signal for it, as for the frame's loop (`loop_handler_depth`).
    guard: Option<crate::runtime::loop_handler_depth::LoopHandlerGuard>,
}

impl LoopRun {
    // Cost: O(1).
    pub(super) fn new() -> Self {
        Self {
            counters: [(0, 0); MAX_SPEC_LOOPS],
            active: None,
            guard: None,
        }
    }

    // Cost: O(1).
    fn enter(&mut self, l: u8, end: i64) {
        self.counters[usize::from(l)] = (0, end);
        self.active = Some(l);
        self.guard = Some(crate::runtime::loop_handler_depth::LoopHandlerGuard::new());
    }

    // Cost: O(1).
    fn leave(&mut self) {
        self.active = None;
        self.guard = None;
    }

    /// `ForNext` of loop `l`: the next pc.
    // Cost: O(1).
    pub(super) fn next(
        &mut self,
        spec: &super::vm_spec_body::SpecBody,
        (l, body, pc): (u8, u16, usize),
        locals: &mut [Value],
    ) -> Option<usize> {
        let lp = spec.loops.get(usize::from(l))?;
        let (cur, end) = self.counters.get_mut(usize::from(l))?;
        *cur += 1;
        if *cur < *end {
            *locals.get_mut(usize::from(lp.param))? = Value::int(*cur);
            return Some(usize::from(body));
        }
        self.leave();
        Some(pc + 1)
    }

    /// Where a running loop takes a `next`/`last` signal a call raised:
    /// its `ForNext`, or past it. `None` when no loop takes `e`.
    // Cost: O(1).
    pub(super) fn control(
        &mut self,
        spec: &super::vm_spec_body::SpecBody,
        e: &RuntimeError,
    ) -> Option<(usize, usize)> {
        let lp = spec.loops.get(usize::from(self.active?))?;
        if e.label.is_some() {
            return None;
        }
        if e.is_next() {
            return Some((usize::from(lp.next), usize::from(lp.depth)));
        }
        if e.is_last() {
            self.leave();
            return Some((usize::from(lp.next) + 1, usize::from(lp.depth)));
        }
        None
    }
}

impl Interpreter {
    /// `ForStart` of loop `l`: the range's end on top of the stack, an
    /// `Int`. The next pc; `None` (the stack as found) for any other end,
    /// or while a gather's loop resume is pending (a frame continuing this
    /// body would take that slot).
    // Cost: O(1).
    pub(super) fn spec_for_start(
        &self,
        spec: &super::vm_spec_body::SpecBody,
        lr: &mut LoopRun,
        (l, end_pc, pc): (u8, u16, usize),
        stack: &mut super::vm_spec_exec::SpecStack,
        locals: &mut [Value],
    ) -> Option<usize> {
        if self.async_state.gather_for_loop_resume.is_some() {
            return None;
        }
        let lp = spec.loops.get(usize::from(l))?;
        let end = stack.peek(0)?.as_int()?;
        stack.pop()?;
        if end <= 0 {
            return Some(usize::from(end_pc));
        }
        *locals.get_mut(usize::from(lp.param))? = Value::int(0);
        lr.enter(l, end);
        Some(pc + 1)
    }
}
