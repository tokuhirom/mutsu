//! `for ^$n -> $i { ... }` in a compiled body (ADR-22739 S3): the loop runs
//! in the body as a counter, and a frame continues it mid-iteration through
//! the for-loop resume state its own loop op already reads (D4).
//!
//! `for %h.keys -> $k { ... }` (`CallMethod keys; ForLoop`) runs the same
//! way over the Hash's keys, taken once when the loop starts as the frame's
//! loop takes them from the `Seq` (`mappy_snapshot`); a frame continues it
//! through `ForLoopResumeState::List`.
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
    /// What the loop runs over.
    pub(super) source: LoopSource,
}

/// What a compiled loop runs over.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum LoopSource {
    /// `^$n`: a counter.
    Range,
    /// `%h.keys`: the Hash's keys.
    Keys,
    /// `@l.reverse`: a plain List's or Array's values, last first.
    Reversed,
}

impl LoopSource {
    /// The loop runs over items taken when it starts (not a counter).
    // Cost: O(1).
    pub(super) fn items(self) -> bool {
        self != LoopSource::Range
    }
}

/// The `ForLoop` after op `at` of a body, when the source before it is
/// `UptoRange` or a plain `.keys` or `.reverse` call, and the loop binds one
/// plain scalar parameter in a local and nothing else: `(parameter local,
/// RestoreForParam ip, ForLoop ip, source)`.
// Cost: O(1).
pub(super) fn for_loop_shape(
    body: &CompiledCode,
    at: usize,
) -> Option<(u32, usize, usize, LoopSource)> {
    let source = match body.ops.get(at)? {
        OpCode::UptoRange => LoopSource::Range,
        OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        }
        | OpCode::CallMethodMut {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
            named_spec_idx: None,
            ..
        } => match body.const_sym(*name_idx) {
            m if m == crate::sym!("keys") => LoopSource::Keys,
            m if m == crate::sym!("reverse") => LoopSource::Reversed,
            _ => return None,
        },
        _ => return None,
    };
    // `@a.reverse` tags `@a` as the loop's source, for a parameter that
    // writes back to its elements; the shape below has none.
    let tagged = source == LoopSource::Reversed
        && matches!(
            body.ops.get(at + 1),
            Some(OpCode::TagContainerRefReversed(..))
        );
    let loop_at = at + 1 + usize::from(tagged);
    let Some(OpCode::ForLoop(spec)) = body.ops.get(loop_at) else {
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
        .then_some((param, end, loop_at, source))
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
        lr: &LoopRun,
        ip: usize,
    ) -> Option<(crate::value::ForLoopResumeState, usize, usize)> {
        // The innermost running loop around `ip`; an outer one around it
        // would have to resume too, which the state's `inner` chain does
        // not carry here: a body nests no loops (`SpecBody::compile`).
        let l = lr.active?;
        let lp = loops.get(usize::from(l))?;
        if ip <= lp.loop_ip as usize || ip > lp.body_end as usize {
            return None;
        }
        let (current, end_val) = lr.counters[usize::from(l)];
        let code_id = run_body.ops.as_ptr() as usize;
        let state = if lp.source.items() {
            // The iteration at `current` resumes (`next_index`), as the
            // frame's own loop records a body that stopped mid-iteration.
            crate::value::ForLoopResumeState::List {
                items: lr.items_of(l).to_vec(),
                next_index: usize::try_from(current).ok()?,
                container_binding: None,
                code_id,
                loop_ip: lp.loop_ip as usize,
                resume_body_ip: Some(ip),
                body_stack: Vec::new(),
                collected: Vec::new(),
                inner: None,
            }
        } else {
            crate::value::ForLoopResumeState::IntRange {
                current,
                end_val,
                inclusive: false,
                code_id,
                loop_ip: lp.loop_ip as usize,
                resume_body_ip: Some(ip),
                body_stack: Vec::new(),
                inner: None,
            }
        };
        Some((state, lp.loop_ip as usize, usize::from(lp.depth)))
    }
}

/// The running state of a body's loops in one run.
pub(super) struct LoopRun {
    /// Per loop, its counter and the range's end (the keys' count).
    pub(super) counters: [(i64, i64); MAX_SPEC_LOOPS],
    /// Per loop over items (keys, a reversed list), the items; allocated
    /// by the first such loop, so a run without one drops nothing here.
    items: Option<Box<[Vec<Value>; MAX_SPEC_LOOPS]>>,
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
            items: None,
            active: None,
            guard: None,
        }
    }

    /// The items loop `l` runs over (empty for a counting loop).
    // Cost: O(1).
    pub(super) fn items_of(&self, l: u8) -> &[Value] {
        self.items
            .as_deref()
            .and_then(|items| items.get(usize::from(l)))
            .map_or(&[], Vec::as_slice)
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
        let next = *cur + 1;
        if next < *end {
            let v = if lp.source.items() {
                loop_item(self.items.as_deref()?[usize::from(l)].get(usize::try_from(next).ok()?)?)?
            } else {
                Value::int(next)
            };
            // Counted only once the item is known to fit: a stop here
            // continues the frame in the iteration just finished.
            *cur = next;
            *locals.get_mut(usize::from(lp.param))? = v;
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
    /// `Int`, or the Hash whose keys it runs over (`spec_loop_keys`). The
    /// next pc; `None` (the stack as found) for any other source, or while a
    /// gather's loop resume is pending (a frame continuing this body would
    /// take that slot).
    // Cost: O(1) over `^$n`; O(k) over keys, k = keys.
    pub(super) fn spec_for_start(
        &mut self,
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
        let (first, end) = if lp.source.items() {
            let keys = match lp.source {
                super::vm_spec_body_loop::LoopSource::Keys => {
                    self.spec_loop_keys(stack.peek(0)?)?
                }
                _ => self.spec_loop_reversed(stack.peek(0)?)?,
            };
            let n = i64::try_from(keys.len()).ok()?;
            let first = match keys.first() {
                Some(item) => Some(loop_item(item)?),
                None => None,
            };
            lr.items
                .get_or_insert_with(|| Box::new(std::array::from_fn(|_| Vec::new())))
                [usize::from(l)] = keys;
            (first, n)
        } else {
            let end = stack.peek(0)?.as_int()?;
            (Some(Value::int(0)), end)
        };
        stack.pop()?;
        let Some(first) = first.filter(|_| end > 0) else {
            return Some(usize::from(end_pc));
        };
        *locals.get_mut(usize::from(lp.param))? = first;
        lr.enter(l, end);
        Some(pc + 1)
    }

    /// The keys `for %h.keys` runs over, as the built-in `Map.keys` hands
    /// them to the frame's loop: a plain Hash (no composed role, no typed
    /// keys) whose `keys` no user changed (no `^find_method`, no wrap, no
    /// override). `None` for anything else.
    // Cost: O(k), k = keys.
    fn spec_loop_keys(&mut self, hash: &Value) -> Option<Vec<Value>> {
        if crate::runtime::find_method_intercept::any_user_find_method() {
            return None;
        }
        let ValueView::Hash(map) = hash.view() else {
            return None;
        };
        if map.composition.is_composed() || map.has_typed_keys() {
            return None;
        }
        if self.types.wrap_chains_may_reach(hash)
            || self.native_lever_a_user_override_sym(hash, crate::sym!("keys"))
        {
            return None;
        }
        Some(crate::value::list_gen_mappy::mappy_snapshot(hash, false))
    }

    /// The items `for @l.reverse` runs over, as the built-in `reverse`
    /// hands them to the frame's loop: an Array's element containers, read
    /// when their iteration comes (a store the body makes is seen), or a
    /// List's plain values. Eager, no composed role, no shape, no hole, and
    /// a `reverse` no user changed; `None` for anything else.
    // Cost: O(k), k = items.
    fn spec_loop_reversed(&mut self, list: &Value) -> Option<Vec<Value>> {
        if crate::runtime::find_method_intercept::any_user_find_method() {
            return None;
        }
        let ValueView::Array(items, kind) = list.view() else {
            return None;
        };
        if kind.is_lazy()
            || items.is_lazy()
            || crate::value::shaped_array::is_shaped_array(list)
            || items.composition.is_composed()
        {
            return None;
        }
        if self.types.wrap_chains_may_reach(list)
            || self.native_lever_a_user_override_sym(list, crate::sym!("reverse"))
        {
            return None;
        }
        if let Some(mut cells) = Self::array_element_cells(list) {
            cells.reverse();
            return Some(cells);
        }
        if kind.is_real_array() || !items.iter().all(plain_loop_item) {
            return None;
        }
        Some(items.iter().rev().cloned().collect())
    }
}

/// Whether a loop's `$v` parameter can hold `v` as it is.
// Cost: O(1).
fn plain_loop_item(v: &Value) -> bool {
    (v.is_inert_scalar_store_payload() || v.is_inert_instance_store_payload()) && !v.is_nil()
}

/// What a loop's `$v` parameter gets from `item`, reading an element's
/// container now; `None` for a value it would not hold as it is.
// Cost: O(1).
fn loop_item(item: &Value) -> Option<Value> {
    if item.is_container_ref() {
        let v = item.deref_container();
        return plain_loop_item(&v).then_some(v);
    }
    Some(item.clone())
}
