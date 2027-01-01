//! Continuing a `for` loop from a recorded `ForLoopResumeState::List`.

use super::vm_control_ops::ForLoopSpec;
use super::*;

/// `TopicState::container_ref_var`: the name, the slot and the frame of a tagged
/// loop source.
type ContainerTag = Option<(Symbol, Option<u32>, (usize, usize))>;

impl Interpreter {
    /// Run the rest of a list loop from iteration `next_index` of `items`.
    /// With a `live` Array (a compiled body's loop over it, left mid-way),
    /// `items` ends with that iteration's item, and the loop then goes on
    /// after it over the Array read in place, as the frame's own loop reads it,
    /// under the tag of the variable that holds it (`TagContainerRef`).
    // Cost: O(1) beyond the iterations and the item list.
    pub(super) fn exec_resumed_list_loop(
        &mut self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        (items, live, next_index): (&[Value], Option<(Value, ContainerTag)>, usize),
        (body_start, loop_end): (usize, usize),
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let (live, tag) = live.unzip();
        // A wholesale assignment to the Array while its iteration finishes
        // leaves the loop the elements it started with (#22125).
        let registration = live
            .as_ref()
            .and_then(super::vm_for_source_detach::ForSourceRegistration::register);
        let completed = match self.exec_for_loop_body(
            code,
            spec,
            items,
            None,
            body_start,
            loop_end,
            compiled_fns,
            next_index,
        ) {
            Ok(completed) => completed,
            Err(e) => {
                // The body suspended again (a `take`, a parked `await`): the
                // loop's new state goes on in the Array too.
                let site = (code.ops.as_ptr() as usize, body_start - 1);
                if let Some(state) = self.async_state.gather_for_loop_resume.as_mut()
                    && state.resume_op_site() == site
                    && let crate::value::ForLoopResumeState::List { live: rest, .. } = state
                {
                    *rest = live;
                }
                return Err(e);
            }
        };
        let Some(mut array) = live.filter(|_| completed) else {
            return Ok(());
        };
        if let Some(detached) = registration.as_ref().and_then(|r| r.take_detached()) {
            array = detached;
        }
        self.reify_array_to(&array, items.len() + 1)?;
        if super::vm_for_loop_items::for_live_array_item(&array, items.len()).is_none() {
            return Ok(());
        }
        // The rest is one more run of the loop: it saves the parameter's
        // enclosing binding again, for the one `RestoreForParam` after it.
        if spec.param_idx.is_some()
            && let Some(entry) = self.topic_state.for_param_restore_stack.pop()
        {
            self.restore_saved_for_param(entry);
        }
        self.topic_state.container_ref_var = tag.flatten();
        self.exec_for_loop_body(
            code,
            spec,
            &[],
            Some(&array),
            body_start,
            loop_end,
            compiled_fns,
            items.len(),
        )?;
        Ok(())
    }
}
