//! Running the loops of a compiled body (`vm_spec_body_loop`): their state in
//! one run, the ops `ForStart` and `ForNext`, and the state a frame continues
//! a running loop from.

use super::vm_spec_body_loop::{LoopSource, MAX_SPEC_LOOPS, SpecLoop};
use super::*;

impl Interpreter {
    /// The for-loop resume state for a frame that continues the body at
    /// body op `ip` with the values `items`, when `ip` is inside a running
    /// loop of the body: the state, which takes the iteration's own values
    /// off `items`, and the `ForLoop` op's ip to continue from. A loop around
    /// that one resumes too, at the inner loop's op with its state inside.
    // Cost: O(l + i), l = the running loops, i = their items.
    pub(super) fn spec_loop_resume(
        run_body: &CompiledCode,
        loops: &[SpecLoop],
        (locals, lr): (&[Value], &LoopRun),
        ip: usize,
        items: &mut Vec<Value>,
    ) -> Option<(Option<crate::value::ForLoopResumeState>, usize)> {
        use crate::value::ForLoopResumeState as State;
        let mut l = lr.active?;
        let mut lp = loops.get(usize::from(l))?;
        if ip <= lp.loop_ip as usize
            || ip > lp.body_end as usize
            || usize::from(lp.depth) > items.len()
        {
            return None;
        }
        let mut at = ip;
        let mut nested: Option<Box<State>> = None;
        loop {
            let mut state =
                Self::spec_loop_state(run_body, (l, lp), (locals, lr), (at, items.len()));
            let own = items.split_off(usize::from(lp.depth).min(items.len()));
            if let Some(
                State::IntRange {
                    body_stack, inner, ..
                }
                | State::List {
                    body_stack, inner, ..
                }
                | State::CStyleLoop {
                    body_stack, inner, ..
                },
            ) = &mut state
            {
                *body_stack = own;
                *inner = nested.take();
            }
            at = lp.loop_ip as usize;
            let Some(outer) = lp.outer else {
                return Some((state, at));
            };
            nested = state.map(Box::new);
            l = outer;
            lp = loops.get(usize::from(l))?;
        }
    }

    /// The state the frame's loop op of loop `l` continues its running
    /// iteration from at body op `ip`, with `held` values on the stack.
    /// `None`: the op starts as on entry, with its condition.
    // Cost: O(i), i = the loop's items.
    fn spec_loop_state(
        run_body: &CompiledCode,
        (l, lp): (u8, &SpecLoop),
        (locals, lr): (&[Value], &LoopRun),
        (ip, held): (usize, usize),
    ) -> Option<crate::value::ForLoopResumeState> {
        let (current, end_val) = lr.counters[usize::from(l)];
        let code_id = run_body.ops.as_ptr() as usize;
        if let LoopSource::While { cond_end } = lp.source {
            // Past the body, the frame's loop starts with the condition. In
            // the condition, which may have made calls, it goes on where the
            // body stopped; the condition's test is its end, reached with
            // the value to test above the loop's own depth. The `True` of a
            // `loop { ... }` just runs again.
            let cond_end = cond_end as usize;
            let in_cond = ip < cond_end || (ip == cond_end && held > usize::from(lp.depth));
            let constant = matches!(
                run_body.ops.get(lp.loop_ip as usize),
                Some(OpCode::CStyleLoop { .. })
            );
            return (ip < lp.body_end as usize && !(in_cond && constant)).then(|| {
                crate::value::ForLoopResumeState::CStyleLoop {
                    inner: None,
                    in_body: !in_cond,
                    site: (code_id, lp.loop_ip as usize),
                    resume_body_ip: Some(ip),
                    body_stack: Vec::new(),
                }
            });
        }
        let state = if !lp.source.counts() {
            // The iteration at `current` resumes (`next_index`), as the
            // frame's own loop records a body that stopped mid-iteration. Its
            // item is what the parameter holds: the element may have been
            // stored into since.
            let at = usize::try_from(current).ok()?;
            let held = locals
                .get(usize::from(lp.param) + usize::from(lp.source == LoopSource::Kv))?
                .clone();
            let (items, live) = match lp.source {
                LoopSource::Array => {
                    let mut items = vec![Value::NIL; at];
                    items.push(held);
                    (items, Some(lr.array_now()?))
                }
                LoopSource::Kv => {
                    let mut items = Vec::with_capacity(2 * lr.items_of(l).len());
                    for (k, item) in (0i64..).zip(lr.items_of(l)) {
                        items.push(Value::int(k));
                        items.push(item.clone());
                    }
                    *items.get_mut(2 * at + 1)? = held;
                    (items, None)
                }
                _ => {
                    let mut items = lr.items_of(l).to_vec();
                    *items.get_mut(at)? = held;
                    (items, None)
                }
            };
            crate::value::ForLoopResumeState::List {
                items,
                live,
                next_index: at,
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
        Some(state)
    }
}

/// The running state of a body's loops in one run.
pub(super) struct LoopRun {
    /// Per loop, its counter and the range's end (the keys' count).
    pub(super) counters: [(i64, i64); MAX_SPEC_LOOPS],
    /// Per loop over items (keys, a reversed list, the values of a `.kv`),
    /// the items; allocated
    /// by the first such loop, so a run without one drops nothing here.
    items: Option<Box<[Vec<Value>; MAX_SPEC_LOOPS]>>,
    /// The innermost loop running now (`SpecLoop::outer` is around it).
    pub(super) active: Option<u8>,
    /// The Array the running `LoopSource::Array` loop reads, registered so
    /// that a wholesale assignment to it leaves the loop its elements.
    array: Option<(
        Value,
        Option<super::vm_for_source_detach::ForSourceRegistration>,
    )>,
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
            array: None,
            guard: None,
        }
    }

    /// The Array the running loop reads: the one it started over, or the node
    /// now holding that one's elements.
    // Cost: O(1) unless an array was assigned wholesale since the last call.
    fn array_now(&self) -> Option<Value> {
        let (array, registration) = self.array.as_ref()?;
        let detached = registration.as_ref().and_then(|r| r.take_detached());
        Some(detached.unwrap_or_else(|| array.clone()))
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
    pub(super) fn enter(&mut self, l: u8, counter: (i64, i64)) {
        self.counters[usize::from(l)] = counter;
        self.active = Some(l);
        self.guard
            .get_or_insert_with(crate::runtime::loop_handler_depth::LoopHandlerGuard::new);
    }

    /// The innermost running loop ends; the one around it goes on.
    // Cost: O(1).
    pub(super) fn leave(&mut self, spec: &super::vm_spec_body::SpecBody) {
        self.active = self
            .active
            .and_then(|l| spec.loops.get(usize::from(l)))
            .and_then(|lp| lp.outer);
        if self.active.is_none() {
            self.array = None;
            self.guard = None;
        }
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
        let (cur, end) = *self.counters.get(usize::from(l))?;
        let next = cur + 1;
        if matches!(lp.source, LoopSource::While { .. }) {
            self.counters.get_mut(usize::from(l))?.0 = next;
            return Some(usize::from(body));
        }
        let at = usize::from(lp.param);
        let item = if next >= end {
            None
        } else if lp.source.counts() {
            Some(Value::int(next))
        } else {
            let index = usize::try_from(next).ok()?;
            match lp.source {
                LoopSource::Array => {
                    let (array, registration) = self.array.as_mut()?;
                    if let Some(old) = registration.as_ref().and_then(|r| r.take_detached()) {
                        *array = old;
                    }
                    match super::vm_for_loop_items::for_live_array_item(array, index) {
                        Some(item) => Some(array_item(&item, lp.arrays & 1 != 0)?),
                        None => None,
                    }
                }
                LoopSource::Kv => {
                    let item = self.items_of(l).get(index)?;
                    let v = array_item(item, lp.arrays & 2 != 0)?;
                    *locals.get_mut(at + 1)? = v;
                    Some(Value::int(next))
                }
                _ => Some(loop_item(self.items_of(l).get(index)?)?),
            }
        };
        let Some(item) = item else {
            self.leave(spec);
            return Some(pc + 1);
        };
        // Counted only once the item is known to fit: a stop here continues
        // the frame in the iteration just finished.
        self.counters.get_mut(usize::from(l))?.0 = next;
        *locals.get_mut(at)? = item;
        Some(usize::from(body))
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
            self.leave(spec);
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
        let at = usize::from(lp.param);
        let top = stack.peek(0)?;
        let (first, counter) = match lp.source {
            LoopSource::While { .. } => return None,
            LoopSource::Upto => {
                let end = top.as_int()?;
                ((end > 0).then(|| Value::int(0)), (0, end))
            }
            LoopSource::Span { inclusive } => {
                let end = top.as_int()?;
                let end = if inclusive { end.checked_add(1)? } else { end };
                let start = stack.peek(1)?.as_int()?;
                ((start < end).then(|| Value::int(start)), (start, end))
            }
            LoopSource::Array => {
                if !plain_array_source(top) {
                    return None;
                }
                let first = match super::vm_for_loop_items::for_live_array_item(top, 0) {
                    Some(item) => Some(array_item(&item, lp.arrays & 1 != 0)?),
                    None => None,
                };
                if first.is_some() {
                    let array = top.clone();
                    let registration =
                        super::vm_for_source_detach::ForSourceRegistration::register(&array);
                    lr.array = Some((array, registration));
                }
                // The Array's length is read as the loop goes.
                (first, (0, i64::MAX))
            }
            LoopSource::Keys | LoopSource::Reversed | LoopSource::Kv => {
                let items = match lp.source {
                    LoopSource::Keys => self.spec_loop_keys(top)?,
                    LoopSource::Reversed => {
                        let mut items = self.spec_loop_values(top, crate::sym!("reverse"))?;
                        items.reverse();
                        items
                    }
                    _ => self.spec_loop_values(top, crate::sym!("kv"))?,
                };
                let n = i64::try_from(items.len()).ok()?;
                let first = match items.first() {
                    Some(item) if lp.source == LoopSource::Kv => {
                        *locals.get_mut(at + 1)? = array_item(item, lp.arrays & 2 != 0)?;
                        Some(Value::int(0))
                    }
                    Some(item) => Some(loop_item(item)?),
                    None => None,
                };
                lr.items
                    .get_or_insert_with(|| Box::new(std::array::from_fn(|_| Vec::new())))
                    [usize::from(l)] = items;
                (first, (0, n))
            }
        };
        for _ in 0..lp.source.takes() {
            stack.pop()?;
        }
        let Some(first) = first else {
            return Some(usize::from(end_pc));
        };
        *locals.get_mut(at)? = first;
        lr.enter(l, counter);
        Some(pc + 1)
    }

    /// The keys `for %h.keys` runs over, as the built-in `Map.keys` hands
    /// them to the frame's loop: a plain Hash (no composed role, no typed
    /// keys) whose `keys` no user changed (no `^find_method`, no wrap, no
    /// override). `None` for anything else.
    // Cost: O(k), k = keys.
    fn spec_loop_keys(&mut self, hash: &Value) -> Option<Vec<Value>> {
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
        // Another thread may be growing the map under the walk (ADR-0068).
        let _structure =
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, hash);
        Some(crate::value::list_gen_mappy::mappy_snapshot(hash, false))
    }

    /// The values `for @l.reverse` and `for @l.kv` run over, first to last,
    /// as the built-in `method` hands them to the frame's loop: an Array's
    /// element containers, read when their iteration comes (a store the body
    /// makes is seen), or a List's plain values. A plain source, no hole, and
    /// a `method` no user changed; `None` for anything else.
    // Cost: O(k), k = items.
    fn spec_loop_values(&mut self, list: &Value, method: Symbol) -> Option<Vec<Value>> {
        let ValueView::Array(items, kind) = list.view() else {
            return None;
        };
        if !plain_array_node(&items, kind, list) {
            return None;
        }
        if self.types.wrap_chains_may_reach(list)
            || self.native_lever_a_user_override_sym(list, method)
        {
            return None;
        }
        // Another thread may be restructuring the Array (ADR-0068).
        let _structure =
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, list);
        if let Some(cells) = Self::array_element_cells(list) {
            return Some(cells);
        }
        if kind.is_real_array() || !items.iter().all(plain_loop_item) {
            return None;
        }
        Some(items.to_vec())
    }
}

/// Eager, unshaped, with no composed role.
// Cost: O(1).
fn plain_array_node(items: &crate::value::ArrayData, kind: ArrayKind, list: &Value) -> bool {
    !kind.is_lazy()
        && !items.is_lazy()
        && !crate::value::shaped_array::is_shaped_array(list)
        && !items.composition.is_composed()
}

/// Whether `list` is an eager, unshaped Array or List with no composed role.
// Cost: O(1).
pub(super) fn is_plain_array(list: &Value) -> bool {
    matches!(list.view(), ValueView::Array(items, kind) if plain_array_node(&items, kind, list))
}

/// Whether `for @l` reads `list` in place, one element per iteration.
// Cost: O(1).
pub(super) fn plain_array_source(list: &Value) -> bool {
    let ValueView::Array(items, kind) = list.view() else {
        return false;
    };
    plain_array_node(&items, kind, list) && Interpreter::for_source_reads_in_place(list)
}

/// What a loop's parameter over an array's elements gets from `item`: a
/// `$v` its value, an Array or Hash itemized; an `@v` the element's Array.
/// `None` for a value the parameter would not hold as it is.
// Cost: O(1).
fn array_item(item: &Value, at_sigil: bool) -> Option<Value> {
    let v = if item.is_container_ref() {
        item.deref_container()
    } else {
        item.clone()
    };
    if !at_sigil && plain_loop_item(&v) {
        return Some(v);
    }
    match v.view() {
        ValueView::Array(items, kind) if plain_array_node(&items, kind, &v) => {}
        ValueView::Hash(map) if !at_sigil && !map.composition.is_composed() => {}
        _ => return None,
    }
    Some(if at_sigil {
        v.deitemize_for_sigil_bind()
    } else {
        Interpreter::itemize_scalar_store_value(v)
    })
}

/// Whether a loop's `$v` parameter can hold `v` as it is.
// Cost: O(1).
fn plain_loop_item(v: &Value) -> bool {
    (v.is_inert_scalar_store_payload() || v.is_inert_instance_store_payload()) && !v.is_nil()
}

/// What a loop's `$v` parameter gets from `item`, reading an element's
/// container now; `None` for a value it would not hold as it is.
// Cost: O(1).
pub(super) fn loop_item(item: &Value) -> Option<Value> {
    if item.is_container_ref() {
        let v = item.deref_container();
        return plain_loop_item(&v).then_some(v);
    }
    Some(item.clone())
}
