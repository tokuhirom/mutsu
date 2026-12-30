//! `my @x = e` of a compiled body where `e` is not a plain list
//! (`SOp::ArrayDecl`): a Seq, or a list holding more than plain scalars; and
//! a later `@x = e` (`SOp::ArrayRefill`).

use super::vm_array_reassign_lane::plain_array_node;
use super::vm_list_assign_contents::{list_assign_plain, private_source, untyped_source};
use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_run::SpecStores;
use super::*;
use crate::value::container_lane::LaneGuard;
use crate::value::container_lock::container_node_addr;
use crate::value::{ArrayData, ArrayKind};

impl Interpreter {
    /// Store the value on top of `stack` into the body's `my @` `k`, as the
    /// frame's declaration lane does (`exec_set_local_decl_array_fast`).
    /// `None` with the value back on `stack`, a Seq then reified, when only
    /// the general store takes it.
    // Cost: O(n), n = elements, plus a Seq's own block.
    pub(super) fn spec_array_decl_general(
        &mut self,
        run: &SpecRun<'_>,
        (k, at): (u8, u16),
        (stack, local): (&mut SpecStack, &mut Value),
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        let name = self.spec_array_decl_name(run, k)?;
        let contents = match self.spec_reified_contents(run, at, stack, None, (stores, effected))? {
            Ok(contents) => contents,
            Err(e) => return Some(Step::Err(e)),
        };
        let mut stored = contents.into_list_assignment_container();
        stored.stamp_descriptor_name(name);
        *local = stored;
        Some(self.spec_after_reify())
    }

    /// `@x = e` of the value on top of `stack` into the Array the body's
    /// `my @x` `k` holds, refilled in place as the frame's lane does
    /// (`exec_set_local_array_reassign_fast`); `keep` leaves that Array on
    /// `stack`. `None`, with the value back on `stack`, when the frame has to
    /// decide. Refilling an Array this run made is no effect: a rerun makes
    /// its own.
    // Cost: O(n), n = elements, plus a Seq's own block.
    pub(super) fn spec_array_refill(
        &mut self,
        run: &SpecRun<'_>,
        (k, at, keep): (u8, u16, bool),
        (stack, local): (&mut SpecStack, &mut Value),
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        self.spec_array_decl_name(run, k)?;
        if !self.mark_ctx.store_flags_clear() {
            return None;
        }
        let old = {
            let _guard = LaneGuard::node(container_node_addr(local)?)?;
            plain_array_node(local)?
        };
        let (contents, step) =
            if let Some(contents) = plain_list_contents(stack.peek(0)?, Some(&old)) {
                stack.pop()?;
                (contents, Step::Next)
            } else {
                let to = (stores, effected);
                match self.spec_reified_contents(run, at, stack, Some(&old), to)? {
                    Ok(contents) => (contents, self.spec_after_reify()),
                    Err(e) => return Some(Step::Err(e)),
                }
            };
        if let ValueView::Array(new, _) = contents.view()
            && !crate::gc::Gc::ptr_eq(&new, &old)
        {
            drop(crate::vm::vm_var_assign_ops::array_inplace_reassign(
                &old,
                &new,
                ArrayKind::Array,
            ));
        }
        if keep {
            stack.push(local.clone())?;
        }
        Some(step)
    }

    /// Pop the list on top of `stack`: the elements a store into an untyped
    /// Array (`old`, when there is one) takes from it. A Seq is reified, which
    /// may run its block: buffered stores are committed first. `None` with the
    /// value back on `stack`, a Seq then reified, when only the general store
    /// takes it.
    // Cost: O(n), n = elements, plus the Seq's own block.
    fn spec_reified_contents(
        &mut self,
        run: &SpecRun<'_>,
        at: u16,
        stack: &mut SpecStack,
        old: Option<&crate::gc::Gc<ArrayData>>,
        (stores, effected): (&mut SpecStores, &mut bool),
    ) -> Option<Result<Value, RuntimeError>> {
        // Only a body a frame can continue may run code (it has calls, or an
        // accessor op that turned out to be one), and `spec_call_sub`'s
        // conditions hold for a block as for a sub.
        if !(run.spec.has_calls || run.frame.is_some())
            || !matches!(
                stack.peek(0)?.view(),
                ValueView::Seq(_) | ValueView::Array(..)
            )
            || !self.async_state.task_park.active.is_empty()
            || !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
        {
            return None;
        }
        self.spec_ensure_frame(run)?;
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        self.sync_source_line(run.body, usize::from(at));
        let base = self.stack.len();
        self.stack.push(stack.pop()?);
        let contents = self.list_assign_contents();
        let source = self.stack.get(base).cloned();
        self.stack.truncate(base);
        let contents = match contents {
            Ok(contents) => contents,
            Err(e) => return Some(Err(e)),
        };
        let plain = contents.filter(|c| {
            matches!(c.view(), ValueView::Array(new, _)
                if old.is_some_and(|old| crate::gc::Gc::ptr_eq(&new, old))
                    || list_assign_plain(&new, old))
        });
        if plain.is_none() {
            stack.push(source?)?;
        }
        plain.map(Ok)
    }

    /// The step after a reified Seq was stored: its block may have left
    /// writebacks for the caller's frame.
    // Cost: O(1).
    fn spec_after_reify(&self) -> Step {
        if self.coherence.pending_rw_writeback_sources.is_empty()
            && self.coherence.pending_local_updates.is_empty()
        {
            Step::Next
        } else {
            Step::Drain
        }
    }
}

/// What a store into the untyped Array `old`, or into a new one, takes from `v` without running
/// code: a plain scalar, or the elements of a plain Array or List.
// Cost: O(n), n = elements.
pub(super) fn plain_list_contents(
    v: &Value,
    old: Option<&crate::gc::Gc<ArrayData>>,
) -> Option<Value> {
    if v.is_inert_scalar_store_payload() && !v.is_nil() && !matches!(v.view(), ValueView::Slip(_)) {
        return Some(Value::real_array(vec![v.clone()]));
    }
    let ValueView::Array(items, ArrayKind::Array | ArrayKind::List) = v.view() else {
        return None;
    };
    if old.is_some_and(|old| crate::gc::Gc::ptr_eq(&items, old)) {
        return Some(v.clone());
    }
    let source = private_source(&items);
    if source.is_lazy() || source.composition.is_composed() {
        return None;
    }
    let private = Value::array_with_kind(source, ArrayKind::Array);
    let private = untyped_source(&private).unwrap_or(private);
    let contents = crate::value::array_coerce::coerce_finite_to_array(private);
    let plain = matches!(contents.view(), ValueView::Array(new, ArrayKind::Array)
        if list_assign_plain(&new, old));
    plain.then_some(contents)
}
