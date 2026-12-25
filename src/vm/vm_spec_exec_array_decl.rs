//! `my @x = e` of a compiled body where `e` is not a plain list
//! (`SOp::ArrayDecl`): a Seq, or a list holding more than plain scalars.

use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_run::SpecStores;
use super::*;

impl Interpreter {
    /// Store the value on top of `stack` into the body's `my @` `k`, as the
    /// frame's declaration lane does (`exec_set_local_decl_array_fast`). A
    /// Seq is reified first, which may run its block: buffered stores are
    /// committed before. `None` with the value back on `stack`, a Seq then
    /// reified, when only the general store takes it.
    // Cost: O(n), n = elements, plus the Seq's own block.
    pub(super) fn spec_array_decl_general(
        &mut self,
        run: &SpecRun<'_>,
        (k, at): (u8, u16),
        (stack, local): (&mut SpecStack, &mut Value),
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        // Only a body a frame can continue may run code (`has_calls`), and
        // `spec_call_sub`'s conditions hold for a block as for a sub.
        if !run.spec.has_calls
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
        let name = self.spec_array_decl_name(run, k)?;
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
            Err(e) => return Some(Step::Err(e)),
        };
        let plain = contents.filter(|c| {
            matches!(c.view(), ValueView::Array(new, _)
                if super::vm_list_assign_contents::list_assign_plain(&new, None))
        });
        let Some(contents) = plain else {
            stack.push(source?)?;
            return None;
        };
        drop(source);
        let mut stored = contents.into_list_assignment_container();
        stored.stamp_descriptor_name(name);
        *local = stored;
        // The block may have left writebacks for the caller's frame.
        if !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
        {
            return Some(Step::Drain);
        }
        Some(Step::Next)
    }
}
