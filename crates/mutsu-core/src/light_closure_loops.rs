//! Which `for` loops a closure body may hold and still run through the light
//! closure call (`light_closure_shape`).

use crate::opcode::{CompiledCode, ForLoopSpec};

/// The slot of a `for` loop's variable, when the loop binds each item in that
/// slot alone and does nothing else with names, threads or the source's
/// elements.
// Cost: O(1).
pub(crate) fn slot_only_loop_variable(cc: &CompiledCode, spec: &ForLoopSpec) -> Option<u32> {
    let slot = if spec.topic_slot_only && spec.param_idx.is_none() {
        spec.topic_local
    } else if spec.param_slot_only {
        spec.param_local
    } else {
        None
    }?;
    let plain = !(spec.threaded
        || spec.collect
        || spec.is_rw
        || spec.do_writeback
        || spec.kv_mode
        || spec.zero_positional_params
        || spec.fatal_items
        || spec.body_declares_routines)
        && spec.arity == 1
        && spec.label.is_none()
        && spec.block_callable_local.is_none()
        && spec.param_type_constraint.is_none()
        && spec.rw_param_names.is_empty()
        && spec.source_var_names.is_empty()
        && spec.readonly_marked_names.is_empty()
        && spec.multi_param_names.is_empty();
    (plain && (slot as usize) < cc.locals.len() && slot < 64).then_some(slot)
}
