//! The elements of a list literal in a light closure body that are variables
//! (`{ ($_, $k) }`, `LightClosureShape::list_items`): the list takes the
//! container itself, without the search by name `MakeArray` makes for a
//! variable it is only told the name of.

use super::*;

impl Interpreter {
    /// The `WrapVarRef` at `ip`, whose variable's value is on top of the
    /// stack and becomes an element of a list literal: leave the variable's
    /// container there instead, or the value of a topic that has none.
    /// `false`, with nothing touched, for any other `WrapVarRef`.
    // Cost: O(i), i = the list elements of the body that are such variables.
    pub(super) fn hand_out_light_list_item(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        upvalue: u32,
    ) -> bool {
        let Some(Some(shape)) = code.light_closure_shape.get() else {
            return false;
        };
        if !shape.list_items.iter().any(|&item| item as usize == ip) {
            return false;
        }
        let item = if upvalue == u32::MAX {
            let slot = shape.first_param as usize;
            match self.locals.get(slot) {
                Some(held) if held.is_container_ref() => held.clone(),
                Some(held) if self.topic_is_bound_element(code) => {
                    let held = held.clone();
                    let Some(cell) = self.promote_topic_element(held) else {
                        return true;
                    };
                    // The topic is that container from here on.
                    self.locals[slot] = cell.clone();
                    cell
                }
                _ => return true,
            }
        } else {
            let Some(Some(cell)) = self.upvalues.get(upvalue as usize) else {
                return false;
            };
            if !cell.is_container_ref() {
                return false;
            }
            let cell = Self::bound_container(cell.clone());
            if let ValueView::ContainerRef(c) = cell.view()
                && c.descriptor_name().is_none()
                && let OpCode::WrapVarRef { name_idx, .. } = &code.ops[ip]
            {
                crate::value::name_container_cell(&cell, code.const_sym(*name_idx).as_str());
            }
            cell
        };
        if let Some(top) = self.stack.last_mut() {
            *top = item;
        }
        true
    }
}
