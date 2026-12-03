//! `OpCode::PublishOuterVar` (ADR-19959 §7.2, `crate::outer_frame_vars`).

use super::*;

impl Interpreter {
    /// Publish the container of local `slot` as the latest one of the
    /// declaration `(constants[file_idx], from)`: a plain slot is promoted to a
    /// shared cell first, as a closure capture promotes it, so the frame and
    /// the code a slang action compiled at parse time share the variable.
    // Cost: O(1) expected (a slot promotion and one hash insert).
    pub(super) fn exec_publish_outer_var(
        &mut self,
        code: &CompiledCode,
        slot: usize,
        file_idx: u32,
        from: u32,
    ) {
        let Some(current) = self.locals.get(slot) else {
            return;
        };
        let cell = if current.is_container_ref() {
            current.clone()
        } else {
            let cell = Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
                current.clone(),
            )));
            self.locals[slot] = cell.clone();
            self.flush_local_to_env(code, slot);
            cell
        };
        crate::outer_frame_vars::publish(code.const_sym(file_idx), from, cell);
    }
}
