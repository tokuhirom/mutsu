//! A loop kernel over a materialized list (ADR-19288 D5).
//!
//! `for %h.values { $sum += $_ }` and `for $line.split(' ') -> $w { %c{$w}++ }`
//! hand the general body driver (`exec_for_loop_body_from`) a list it already
//! holds. When the loop's variable has a slot (the topic's own,
//! `ForLoopSpec::topic_slot_only`, or one named parameter's), the body can run
//! as the same closed region a counted loop's kernel runs, with the counter
//! indexing the list (`LoopShape::Range { list, .. }`):
//!
//! - every item a plain `Int` (`ListKind::Int`): the items are copied out as
//!   machine words and the loop variable is the `Int` at the counter;
//! - every item a plain `Str` (`ListKind::Str`): the items are read in place,
//!   and the loop variable is only the item's index, which only a hash
//!   element's `++`/`--` consumes (its helper reads the item as the key).
//!
//! The kernel first runs before the driver binds anything. On a bail it hands
//! back the index of the iteration it could not finish, and the driver starts
//! there, so the generic path reruns that iteration from its beginning with
//! the state the kernel left at the end of the one before it. The driver then
//! goes back into the kernel from its item loop (`ListKernelRetry`, #23969).
//! A parameter the body could also find by name (`param_slot_only` is off:
//! `f($x)`, `@r.push($x)`) is bound and marked readonly by the driver's first
//! iteration, so that loop first tries its kernel at the second (#24032).

use super::vm_control_ops::ForLoopSpec;
use super::vm_loop_kernel::LoopOutcome;
use super::vm_loop_kernel_types::{ListKind, LoopShape, LoopVar};
use super::*;
use crate::opcode::OpCode;
use crate::value::ArrayData;
use crate::value::container_lane::LaneGuard;
use crate::value::container_lock::multi_mutator_threads_live;

/// A list this long compiles the kernel at the loop's first entry. A shorter
/// one runs a kernel only once its loop has been entered often
/// (`LOOP_ENTRY_THRESHOLD`): the compilation is what needs repaying, since an
/// entry costs no more than the general driver's setup.
const HOT_LIST_ITEMS: usize = 16;

/// Where a loop whose kernel declined at its start tries once more: by then
/// the generic iterations have warmed the subs the body calls.
const SECOND_TRY: usize = 256;
/// The fewest items one run after a bail reads.
const MIN_WINDOW: usize = 64;
/// How much more the next run reads after one that finished its window.
const WINDOW_GROWTH: usize = 4;

/// Where a list loop that bailed, or declined at its start, goes into its
/// kernel again.
///
/// The generic iterations in between may change a live array, so what an
/// earlier run read of it says nothing: each run reads its items again. It
/// reads a window, not the rest of the list, or a loop that bails every few
/// iterations would take O(n^2). The window grows while runs finish it and
/// follows the length of the last run after a bail, so all runs together read
/// O(iterations) items.
pub(super) struct ListKernelRetry {
    /// No run was tried yet in this loop.
    first: bool,
    /// The iteration to go back in at.
    pub(super) at: usize,
    window: usize,
    /// Iterations completed natively since the last bail.
    run: usize,
}

/// What going back into the kernel did.
pub(super) enum ListKernelStep {
    /// Nothing ran, and the loop stays on the generic path.
    Declined,
    /// The items before this one are done.
    At(usize),
    /// An item ran `last`: the loop is over.
    Left,
}

impl ListKernelRetry {
    /// After a bail at `at` that ended a run of `run` iterations; `wait` as in
    /// [`LoopOutcome::Bailed`].
    // Cost: O(1).
    fn after_bail(at: usize, wait: u32, run: usize) -> Self {
        ListKernelRetry {
            first: false,
            at: at.saturating_add(1).saturating_add(wait as usize),
            window: run.saturating_mul(2).max(MIN_WINDOW),
            run: 0,
        }
    }

    /// The first try of a loop whose driver has to bind an item before it.
    // Cost: O(1).
    fn after_first_bind() -> Self {
        ListKernelRetry {
            first: true,
            at: 1,
            window: MIN_WINDOW,
            run: 0,
        }
    }

    // Cost: O(1).
    fn second_try() -> Self {
        ListKernelRetry {
            first: false,
            at: SECOND_TRY,
            window: MIN_WINDOW,
            run: 0,
        }
    }
}

/// What a kernel run over a list did.
pub(super) enum ListKernelRun {
    /// Nothing ran.
    Declined { retry: Option<ListKernelRetry> },
    /// The loop is over: every item ran, or (`left`) one of them ran `last`.
    Done { left: bool },
    /// The items before `at` are done; iteration `at` is the driver's.
    Bailed { at: usize, retry: ListKernelRetry },
}

impl Interpreter {
    /// Go back into the kernel at `retry.at`, over the next window of `items`,
    /// or of the array `live` as it is now. `retry` then says where to try
    /// next.
    // Cost: O(w), w = the window, plus the native run.
    pub(super) fn retry_list_loop_kernel(
        &mut self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        (items, live): (&[Value], Option<&Value>),
        retry: &mut ListKernelRetry,
        body: (usize, usize),
        compiled_fns: &CompiledFns,
    ) -> Result<ListKernelStep, RuntimeError> {
        let at = retry.at;
        let window = |items: &[Value]| at..at.saturating_add(retry.window).min(items.len());
        let (len, outcome) = match live {
            None => {
                let Some(part) = items.get(window(items)).filter(|part| !part.is_empty()) else {
                    return Ok(ListKernelStep::Declined);
                };
                let run = self.run_list_kernel(
                    code,
                    spec,
                    part,
                    (true, retry.first),
                    body,
                    compiled_fns,
                )?;
                (part.len(), run)
            }
            Some(array) => {
                let ValueView::Array(node, _) = array.view() else {
                    return Ok(ListKernelStep::Declined);
                };
                // Asked again for each run: the generic iterations since the
                // last one may have bound a name to this array.
                if self.region_may_change_source(code, body, crate::gc::Gc::as_ptr(&node)) {
                    return Ok(ListKernelStep::Declined);
                }
                let copy: Vec<Value>;
                let part: &[Value] = if multi_mutator_threads_live() {
                    let Some(_guard) = LaneGuard::node(crate::gc::Gc::as_ptr(&node) as usize)
                    else {
                        return Ok(ListKernelStep::Declined);
                    };
                    copy = node
                        .get(window(&node))
                        .map(<[Value]>::to_vec)
                        .unwrap_or_default();
                    &copy
                } else {
                    node.get(window(&node)).unwrap_or_default()
                };
                if part.is_empty() {
                    return Ok(ListKernelStep::Declined);
                }
                let run = self.run_list_kernel(
                    code,
                    spec,
                    part,
                    (true, retry.first),
                    body,
                    compiled_fns,
                )?;
                (part.len(), run)
            }
        };
        Ok(match outcome {
            // Nothing ran; a loop too short for the second try ends before it.
            LoopOutcome::Declined if retry.first => {
                *retry = ListKernelRetry::second_try();
                ListKernelStep::At(at)
            }
            LoopOutcome::Declined => ListKernelStep::Declined,
            // The window ends early only at a `last`, which ends the loop.
            LoopOutcome::Done(end) if ran_last(end, len) => ListKernelStep::Left,
            LoopOutcome::Done(_) => {
                retry.first = false;
                retry.at = at + len;
                retry.window = retry.window.saturating_mul(WINDOW_GROWTH);
                retry.run = retry.run.saturating_add(len);
                ListKernelStep::At(at + len)
            }
            LoopOutcome::Bailed(done, wait) => {
                let done = usize::try_from(done).unwrap_or(0);
                *retry = ListKernelRetry::after_bail(at + done, wait, retry.run + done);
                ListKernelStep::At(at + done)
            }
        })
    }

    /// Run the loop at `body_start - 1` over `items` natively, when it is a
    /// plain implicit-topic loop with its own topic slot and every item is a
    /// plain `Int`.
    // Cost: as `run_list_kernel`.
    pub(super) fn try_list_loop_kernel(
        &mut self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        items: &[Value],
        body_start: usize,
        loop_end: usize,
        compiled_fns: &CompiledFns,
    ) -> Result<ListKernelRun, RuntimeError> {
        if binds_first(spec) {
            return Ok(ListKernelRun::Declined {
                retry: (items.len() >= HOT_LIST_ITEMS && list_kernel_spec(code, spec))
                    .then(ListKernelRetry::after_first_bind),
            });
        }
        Ok(
            match self.run_first_list_kernel(
                code,
                spec,
                items,
                (items.len() >= HOT_LIST_ITEMS, true),
                (body_start, loop_end),
                compiled_fns,
            )? {
                LoopOutcome::Declined => ListKernelRun::Declined {
                    retry: (items.len() > SECOND_TRY && list_kernel_spec(code, spec))
                        .then_some(ListKernelRetry::second_try()),
                },
                LoopOutcome::Done(end) => ListKernelRun::Done {
                    left: ran_last(end, items.len()),
                },
                LoopOutcome::Bailed(at, wait) => {
                    let at = usize::try_from(at).unwrap_or(0);
                    ListKernelRun::Bailed {
                        at,
                        retry: ListKernelRetry::after_bail(at, wait, at),
                    }
                }
            },
        )
    }

    /// [`Self::run_list_kernel`] before the driver has bound anything: the
    /// variables the kernel declares belong to a scope of the body's own, as
    /// the driver's iterations have one, and are gone after the loop.
    // Cost: as `run_list_kernel`.
    fn run_first_list_kernel(
        &mut self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        items: &[Value],
        first: (bool, bool),
        range: (usize, usize),
        compiled_fns: &CompiledFns,
    ) -> Result<LoopOutcome, RuntimeError> {
        self.topic_state
            .push_loop_local_scope(Default::default(), Default::default());
        let ran = self.run_list_kernel(code, spec, items, first, range, compiled_fns);
        self.pop_loop_local_scope(code);
        ran
    }

    /// Run `items`, all or a window of the loop's, in the loop's kernel. A
    /// bail names its iteration as an index into `items`. `hot` and `fresh` as
    /// in `try_loop_kernel`.
    // Cost: O(n) to check and copy the items, n = items, plus the native run.
    fn run_list_kernel(
        &mut self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        items: &[Value],
        (hot, fresh): (bool, bool),
        (body_start, loop_end): (usize, usize),
        compiled_fns: &CompiledFns,
    ) -> Result<LoopOutcome, RuntimeError> {
        let Some(slot) = loop_var_slot(code, spec) else {
            return Ok(LoopOutcome::Declined);
        };
        if !list_kernel_spec(code, spec)
            || self.async_state.gather_for_loop_resume.is_some()
            || self.async_state.gather_resume_body_ip.is_some()
        {
            return Ok(LoopOutcome::Declined);
        }
        let read;
        let items = if items.first().is_some_and(Value::is_container_ref) {
            if region_stores_elements(code, (body_start, loop_end)) {
                return Ok(LoopOutcome::Declined);
            }
            match self.read_element_cells(items) {
                Some(values) => read = values,
                None => return Ok(LoopOutcome::Declined),
            }
            &read
        } else {
            items
        };
        // Every item a plain `Int` (copied out as machine words), or every
        // item a plain `Str` (read in place by the hash helpers).
        let mut words = Vec::new();
        let kind = match items.first().map(Value::view) {
            Some(ValueView::Int(_)) => {
                words.reserve_exact(items.len());
                for item in items {
                    match item.view() {
                        ValueView::Int(n) => words.push(n),
                        _ => return Ok(LoopOutcome::Declined),
                    }
                }
                ListKind::Int
            }
            Some(ValueView::Str(_)) => {
                if !items.iter().all(Value::is_str_value) {
                    return Ok(LoopOutcome::Declined);
                }
                ListKind::Str
            }
            _ => return Ok(LoopOutcome::Declined),
        };
        let Ok(len) = i64::try_from(items.len()) else {
            return Ok(LoopOutcome::Declined);
        };
        let shape = LoopShape::Range {
            body: (body_start, loop_end),
            var: LoopVar::Slot(slot),
            list: kind,
        };
        let (list, str_items) = match kind {
            ListKind::Int => (Some(words.as_slice()), None),
            _ => (None, Some(items)),
        };
        self.try_loop_kernel(
            code,
            body_start - 1,
            shape,
            Some(super::vm_loop_kernel::KernelRange {
                start: 0,
                end: len,
                inclusive: false,
                list,
                items: str_items,
            }),
            (hot, fresh),
            compiled_fns,
        )
    }
}

impl Interpreter {
    /// The values of `items` that are containers of `Int`s or `Str`s: the
    /// elements a routine handed on (`sub f { |@a }`). `None` when one holds
    /// something else, or when a variable of the frame is bound to one: that
    /// is the only way left for a region without an element store to change an
    /// item. After a bail the next run reads the items again.
    // Cost: O(l + n * c), one lock per container, l = frame locals, n = items,
    // c = the locals that live in a container.
    fn read_element_cells(&self, items: &[Value]) -> Option<Vec<Value>> {
        let boxed: Vec<_> = self
            .locals
            .iter()
            .filter_map(Value::as_container_ref)
            .collect();
        items
            .iter()
            .map(|item| {
                if let Some(cell) = item.as_container_ref()
                    && boxed.iter().any(|held| crate::gc::Gc::ptr_eq(held, &cell))
                {
                    return None;
                }
                let value = item.with_deref(Value::clone);
                (value.as_int().is_some() || value.is_str_value()).then_some(value)
            })
            .collect()
    }

    /// [`Self::try_list_loop_kernel`] for a loop that iterates a plain Array
    /// in place (`ForItemIter::Live`): the kernel reads the array's own items,
    /// with no copy, when the region cannot change that array
    /// (`region_may_change_source`), so the items it holds are the ones the
    /// generic loop would read, one by one, at each iteration (#7549). A bail
    /// resumes the live loop at its index.
    // Cost: O(b) to scan the region, b = its ops, plus the list kernel's; O(n)
    // more once threads exist, n = items (the kernel itself reads them all).
    pub(super) fn try_live_list_loop_kernel(
        &mut self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        array: &Value,
        body_start: usize,
        loop_end: usize,
        compiled_fns: &CompiledFns,
    ) -> Result<ListKernelRun, RuntimeError> {
        // (The kernel would end at the last element a lazy tail has given.)
        if !list_kernel_spec(code, spec) || has_lazy_tail(array) {
            return Ok(ListKernelRun::Declined { retry: None });
        }
        let ValueView::Array(items, _) = array.view() else {
            return Ok(ListKernelRun::Declined { retry: None });
        };
        // Such a loop reads the region and the items when it goes in.
        if binds_first(spec) {
            return Ok(ListKernelRun::Declined {
                retry: (items.len() >= HOT_LIST_ITEMS).then(ListKernelRetry::after_first_bind),
            });
        }
        let (body, node) = ((body_start, loop_end), crate::gc::Gc::as_ptr(&items));
        // Another thread could restructure the array under the kernel, so a
        // program that has run threads iterates a copy made under the array's
        // stripe. The region runs no user code and takes no lock, so the copy
        // is what one order of the threads' accesses would read. The scan of
        // the region comes first here: it is what the copy must not precede.
        if multi_mutator_threads_live() {
            if self.region_may_change_source(code, body, node) {
                return Ok(ListKernelRun::Declined { retry: None });
            }
            let copy: Vec<Value> = {
                let Some(_guard) = LaneGuard::node(crate::gc::Gc::as_ptr(&items) as usize) else {
                    return Ok(ListKernelRun::Declined { retry: None });
                };
                if !items
                    .first()
                    .is_some_and(|v| v.as_int().is_some() || v.is_str_value())
                {
                    return Ok(ListKernelRun::Declined { retry: None });
                }
                items.to_vec()
            };
            return self.try_list_loop_kernel(
                code,
                spec,
                &copy,
                body_start,
                loop_end,
                compiled_fns,
            );
        }
        // The scan of the region comes last: a short loop pays for it at every
        // entry.
        if !items
            .first()
            .is_some_and(|v| v.as_int().is_some() || v.is_str_value())
            || self.region_may_change_source(code, body, node)
        {
            return Ok(ListKernelRun::Declined { retry: None });
        }
        // `items` is a handle on the node, which keeps it alive for the run.
        self.try_list_loop_kernel(code, spec, &items, body_start, loop_end, compiled_fns)
    }

    /// Whether an op the loop kernel runs natively in `code.ops[start..end]`
    /// can write the array node `source`, which the loop iterates.
    ///
    /// Such an op is a positional element store or a push on an array a slot
    /// holds, compared here by its node, or a by-name element store. Any other
    /// op that changes an array makes the kernel bail before it runs, and the
    /// items are read again after a bail. A sub kernel takes and holds only
    /// machine scalars (`vm_kernel_admit`), so a sub call writes no array.
    // Cost: O(b), b = end - start.
    fn region_may_change_source(
        &self,
        code: &CompiledCode,
        (start, end): (usize, usize),
        source: *const ArrayData,
    ) -> bool {
        // Next to other threads a node may be out of reach for the moment, and
        // a by-name store runs natively only then (`shared_store_root`).
        let shared = multi_mutator_threads_live();
        code.ops.get(start..end).is_none_or(|ops| {
            ops.iter().any(|op| match op {
                OpCode::IndexAssignLocal {
                    slot,
                    is_positional: true,
                    ..
                }
                | OpCode::ArrayPush {
                    target_slot: Some(slot),
                    ..
                } => match super::vm_kernel_elem::kernel_elem_node_id(self, *slot) {
                    Some(id) => id == source as usize,
                    // The kernel's entry declines a stored array it cannot reach.
                    None => shared,
                },
                OpCode::IndexAssignExprNamed { .. } => shared,
                _ => false,
            })
        })
    }
}

/// Whether `code.ops[start..end]` has an op that stores into an array's
/// element, which may be one of the containers the loop iterates.
// Cost: O(b), b = end - start.
fn region_stores_elements(code: &CompiledCode, (start, end): (usize, usize)) -> bool {
    code.ops.get(start..end).is_none_or(|ops| {
        ops.iter().any(|op| {
            matches!(
                op,
                OpCode::IndexAssignLocal {
                    is_positional: true,
                    ..
                } | OpCode::ArrayPush { .. }
                    | OpCode::IndexAssignExprNamed { .. }
            )
        })
    })
}

/// Whether a run over `len` items that finished with its counter at `end` was
/// ended by a `last`, which leaves the counter on its own iteration.
// Cost: O(1).
fn ran_last(end: i64, len: usize) -> bool {
    usize::try_from(end).is_ok_and(|end| end < len)
}

/// Whether the driver has to bind an item before the loop's kernel may run: the
/// parameter is one the body could also find by name.
// Cost: O(1).
fn binds_first(spec: &ForLoopSpec) -> bool {
    spec.param_idx.is_some() && !spec.param_slot_only
}

/// The slot of the loop's variable: the topic's own (`topic_slot_only`), or
/// that of one named plain `$` parameter.
// Cost: O(1).
fn loop_var_slot(code: &CompiledCode, spec: &ForLoopSpec) -> Option<u32> {
    let Some(name_idx) = spec.param_idx else {
        return spec
            .topic_local
            .filter(|_| spec.topic_slot_only && spec.param_local.is_none());
    };
    let scalar = |name: &str| name.starts_with(|c: char| c.is_alphabetic() || c == '_');
    match code.constants.get(name_idx as usize)?.view() {
        ValueView::Str(name) if spec.param_slot_only || scalar(&name) => spec.param_local,
        _ => None,
    }
}

/// A one-item-per-iteration loop over its implicit topic or one plain scalar
/// parameter, with nothing the driver must do per item beyond binding it: no
/// collection, threads, writeback, rw or typed binding, chunking, block
/// callable or routine declarations.
// Cost: O(1).
fn list_kernel_spec(code: &CompiledCode, spec: &ForLoopSpec) -> bool {
    loop_var_slot(code, spec).is_some()
        && !(spec.collect
            || spec.threaded
            || spec.is_rw
            || spec.kv_mode
            || spec.arity > 1
            || spec.chunk_local.is_some()
            || spec.block_callable_local.is_some()
            || spec.body_declares_routines
            || spec.param_type_constraint.is_some()
            || !spec.multi_param_names.is_empty()
            || spec.autothread_params != 0
            || spec.fatal_items
            || spec.param_sigilless
            || spec.param_raw
            || spec.do_writeback
            || spec.loop_var_wraps_element)
}
