//! The topic as a Pair's value, `$_[0] => $_` (#23857).
//!
//! The value of a Pair built from a scalar variable is that variable's
//! container (`Interpreter::pop_pair_operands_capturing`), so each element of
//! `@l.map({ $_[0] => $_ })` puts its topic in a cell of its own. The general
//! route tags the value with the variable's name (`WrapVarRef`), then resolves
//! the name to a slot, an alias root or an outer store, and writes the cell
//! back by name. For a block's plain topic every one of those answers is
//! known: the binding is the env entry `_`, and nothing else holds it. This
//! module makes the cell from that entry directly.

use super::*;

impl Interpreter {
    /// `WrapVarRef` of the topic, a name that is no slot of this frame, whose
    /// result is a Pair's value: replace the topic's value on top of the stack
    /// by the topic's container, and answer whether that was done. `false`
    /// leaves the stack as it was, for the general route.
    // Cost: O(d), d = env tiers walked.
    pub(super) fn try_capture_env_topic_for_pair(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> bool {
        let topic = crate::symbol::wk::topic();
        if code.const_sym(name_idx) != topic
            // `given $x`: the container is the source variable's.
            || self.topic_state.topic_source_var.is_some()
            // A `.map` element: the container is the array's own (#23935).
            || self.topic_is_bound_element(code)
            // A topic bound to a value has no container.
            || self.lexicals.readonly_kind_sym(topic).is_some()
            || self.coherence.carrier_writes.is_some()
            || self.threads.shared_vars_active
            || !self.topic_lives_in_env(code)
        {
            return false;
        }
        let Some(value) = self.stack.last() else {
            return false;
        };
        // An unitemized aggregate is the topic itself: it has no Scalar.
        let is_item = match value.view() {
            ValueView::Array(_, kind) => kind.is_itemized(),
            ValueView::Hash(_) => value.hash_is_itemized(),
            ValueView::Str(_)
            | ValueView::Int(_)
            | ValueView::Num(_)
            | ValueView::Instance { .. } => true,
            _ => false,
        };
        if !is_item
            || self
                .env()
                .get_sym(crate::meta_ns::MetaNs::SigillessAlias.key(topic))
                .is_some()
        {
            return false;
        }
        let cell = match self.env().get_sym(topic) {
            Some(cell) if cell.is_container_ref() => cell.clone(),
            Some(current) if !current.is_nil() && !current.is_lazy_thunk_value() => {
                let cell = current.clone().into_container_ref();
                self.env_mut().insert_sym(topic, cell.clone());
                cell
            }
            _ => return false,
        };
        if let ValueView::ContainerRef(container) = cell.view() {
            container.name_once(crate::sym!("$_"));
        }
        if let Some(top) = self.stack.last_mut() {
            *top = cell;
        }
        true
    }
}
