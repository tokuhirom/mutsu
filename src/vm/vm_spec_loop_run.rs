//! Running the loops of a compiled body (`vm_spec_body_loop`): their state in
//! one run, the ops `ForStart` and `ForNext`, and the state a frame continues
//! a running loop from.

use super::vm_spec_body_loop::{LoopSource, MAX_SPEC_LOOPS, SpecLoop};
use super::vm_spec_loop_source::{array_item, loop_item, plain_array_source};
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
            // the value to test above the loop's own depth. A stopped step has
            // stored nothing.
            let cond_end = cond_end as usize;
            let in_cond = ip < cond_end || (ip == cond_end && held > usize::from(lp.depth));
            return (ip < lp.body_end as usize).then(|| {
                crate::value::ForLoopResumeState::CStyleLoop {
                    inner: None,
                    in_body: !in_cond,
                    site: (code_id, lp.loop_ip as usize),
                    resume_body_ip: Some(ip.min(lp.step as usize)),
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
                    (items, Some(lr.array_now(l)?))
                }
                LoopSource::Kv => {
                    let n = usize::try_from(end_val).ok()?;
                    let mut items = Vec::with_capacity(2 * n);
                    for k in 0..n {
                        let (key, item) = kv_item(lr.items_of(l), n, k)?;
                        items.push(key);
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
                container_binding: lp.cell.map(|(name, slot)| (name.to_string(), slot)),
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

/// What the parameter of loop `lp` over `array` holds for its element `at`,
/// read as `item`: its value, or the container `$_` is (`SpecLoop::cell`).
/// `None` for an element the frame's loop has to look at.
// Cost: O(1).
fn array_param(array: &Value, lp: &SpecLoop, (at, item): (usize, &Value)) -> Option<Value> {
    let value = array_item(item, lp.arrays & 1 != 0)?;
    match lp.cell {
        Some((name, _)) => {
            super::vm_for_loop_alias::live_element_cell(array, at, name.as_str())
        }
        None => Some(value),
    }
}

/// The key and the value of iteration `at` of `n` over `items`: a list's
/// values, whose keys are their indices, or a Hash's keys and values in turn.
// Cost: O(1).
fn kv_item(items: &[Value], n: usize, at: usize) -> Option<(Value, &Value)> {
    if items.len() == n {
        return Some((Value::int(i64::try_from(at).ok()?), items.get(at)?));
    }
    Some((items.get(2 * at)?.clone(), items.get(2 * at + 1)?))
}

/// The running state of a body's loops in one run.
pub(super) struct LoopRun {
    /// Per loop, its counter and the range's end (the keys' count).
    pub(super) counters: [(i64, i64); MAX_SPEC_LOOPS],
    /// Per loop over items (keys, a reversed list, those of a `.kv`
    /// (`kv_item`)), the items; allocated
    /// by the first such loop, so a run without one drops nothing here.
    items: Option<Box<[Vec<Value>; MAX_SPEC_LOOPS]>>,
    /// The innermost loop running now (`SpecLoop::outer` is around it).
    pub(super) active: Option<u8>,
    /// The Array the innermost running `LoopSource::Array` loop reads.
    array: Option<LoopArray>,
    /// Those of the loops around it, outermost first.
    outer_arrays: Vec<LoopArray>,
    /// While a loop runs, a `next`/`last` raised in a call it makes is a
    /// signal for it, as for the frame's loop (`loop_handler_depth`).
    guard: Option<crate::runtime::loop_handler_depth::LoopHandlerGuard>,
}

/// The Array the loop `l` reads, registered so that a wholesale assignment to
/// it leaves the loop its elements.
struct LoopArray {
    l: u8,
    array: Value,
    registration: Option<super::vm_for_source_detach::ForSourceRegistration>,
}

impl LoopRun {
    // Cost: O(1).
    pub(super) fn new() -> Self {
        Self {
            counters: [(0, 0); MAX_SPEC_LOOPS],
            items: None,
            active: None,
            array: None,
            outer_arrays: Vec::new(),
            guard: None,
        }
    }

    /// The Array the running loop `l` reads: the one it started over, or the
    /// node now holding that one's elements.
    // Cost: O(d) unless an array was assigned wholesale since the last call,
    // d = the running loops.
    fn array_now(&self, l: u8) -> Option<Value> {
        let read = self
            .array
            .iter()
            .chain(&self.outer_arrays)
            .find(|read| read.l == l)?;
        let detached = read.registration.as_ref().and_then(|r| r.take_detached());
        Some(detached.unwrap_or_else(|| read.array.clone()))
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
            .get_or_insert_with(crate::runtime::loop_handler_depth::LoopHandlerGuard::any_label);
    }

    /// The innermost running loop ends; the one around it goes on.
    // Cost: O(1).
    pub(super) fn leave(&mut self, spec: &super::vm_spec_body::SpecBody) {
        if let (Some(l), Some(read)) = (self.active, &self.array)
            && read.l == l
        {
            self.array = self.outer_arrays.pop();
        }
        self.active = self
            .active
            .and_then(|l| spec.loops.get(usize::from(l)))
            .and_then(|lp| lp.outer);
        if self.active.is_none() {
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
                    let read = self.array.as_mut().filter(|read| read.l == l)?;
                    if let Some(old) = read.registration.as_ref().and_then(|r| r.take_detached()) {
                        read.array = old;
                    }
                    match super::vm_for_loop_items::for_live_array_item(&read.array, index) {
                        Some(item) => Some(array_param(&read.array, lp, (index, &item))?),
                        None => None,
                    }
                }
                LoopSource::Kv => {
                    let (k, item) = kv_item(self.items_of(l), usize::try_from(end).ok()?, index)?;
                    let v = array_item(item, lp.arrays & 2 != 0)?;
                    *locals.get_mut(at + 1)? = v;
                    Some(k)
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
    /// its `ForNext` (or its step), or past it. `None` when no loop takes `e`.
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
            return Some((usize::from(lp.step_op), usize::from(lp.depth)));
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
                // (An itemized list, as a call may answer, is one item.)
                let itemized = matches!(top.view(), ValueView::Array(_, k) if k.is_itemized());
                // While the program may read a lexical by a name made at run
                // time, the frame's loop keeps its `$_` in the env as well.
                let named = lp.cell.is_some()
                    && (crate::opcode::reflective_name_access_possible()
                        || crate::opcode::caller_frame_read_possible());
                if itemized || named || !plain_array_source(top) {
                    return None;
                }
                let first = match super::vm_for_loop_items::for_live_array_item(top, 0) {
                    Some(item) => Some(array_param(top, lp, (0, &item))?),
                    None => None,
                };
                if first.is_some() {
                    let array = top.clone();
                    let registration =
                        super::vm_for_source_detach::ForSourceRegistration::register(&array);
                    let read = LoopArray {
                        l,
                        array,
                        registration,
                    };
                    if let Some(outer) = lr.array.replace(read) {
                        lr.outer_arrays.push(outer);
                    }
                }
                // The Array's length is read as the loop goes.
                (first, (0, i64::MAX))
            }
            LoopSource::Keys
            | LoopSource::SortedKeys
            | LoopSource::Reversed
            | LoopSource::Sorted
            | LoopSource::Values
            | LoopSource::Kv => {
                let hash = matches!(top.view(), ValueView::Hash(_));
                let items = match lp.source {
                    LoopSource::Keys => self.spec_loop_keys(top)?,
                    LoopSource::SortedKeys => self.spec_loop_sorted_keys(top)?,
                    LoopSource::Reversed => {
                        let mut items = self.spec_loop_values(top, crate::sym!("reverse"))?;
                        items.reverse();
                        items
                    }
                    LoopSource::Sorted => self.spec_loop_sorted(top)?,
                    source => {
                        let method = match source {
                            LoopSource::Values => crate::sym!("values"),
                            _ => crate::sym!("kv"),
                        };
                        match hash {
                            true => self.spec_loop_entries(top, method)?,
                            false => self.spec_loop_values(top, method)?,
                        }
                    }
                };
                let kv = lp.source == LoopSource::Kv;
                let n = items.len() / if kv && hash { 2 } else { 1 };
                let first = match items.first() {
                    Some(_) if kv => {
                        let (k, item) = kv_item(&items, n, 0)?;
                        *locals.get_mut(at + 1)? = array_item(item, lp.arrays & 2 != 0)?;
                        Some(k)
                    }
                    Some(item) => Some(loop_item(item)?),
                    None => None,
                };
                lr.items
                    .get_or_insert_with(|| Box::new(std::array::from_fn(|_| Vec::new())))
                    [usize::from(l)] = items;
                (first, (0, i64::try_from(n).ok()?))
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
}
