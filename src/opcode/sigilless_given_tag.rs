//! A sigilless term's `given`/`with` source tag that needs no env mirror.
//!
//! `sub jsonify(\obj) { with obj { ... } }` compiles the topic to
//! `TagContainerRef("\\obj", Some(slot))` and then `Given`. The tag names the
//! topic's source variable, and `compute_needs_env_sync` counts a tag as a
//! by-name access of that variable: so `obj`'s slot was mirrored into the env
//! on every call, which made the light binder allocate the frame's env
//! overlay, insert the parameter, and keep its readonly verdict as an env
//! marker instead of in the frame's record (#19455). JSON::Fast's `jsonify`
//! paid that once per encoded value (#20411).
//!
//! A tag that carries its slot and feeds the topicalizer right after it is
//! resolved through that slot: `given_topic_alias_cell` takes the slot's
//! content (a sigilless binding is a container exactly when its slot holds
//! the caller's cell) and asks the readonly verdict through
//! `name_is_readonly_binding_for`, which the frame's record answers. What
//! the body later does with the source name (`$_ = v`, `s///` on the topic)
//! writes the env *and* the slot (`update_local_if_exists`), so it does not
//! read the mirror either. A pointy form (`given obj -> $p`) writes its
//! parameter back to the source by name, and stays counted.

use super::{CompiledCode, OpCode};
use crate::value::{Value, ValueView};

impl CompiledCode {
    /// Whether the `TagContainerRef` at `op_idx` names a sigilless term by
    /// its slot and only the `given`/`with` right after it consumes it, as
    /// the module comment describes: such a tag reads nothing by name.
    // Cost: O(1).
    pub(super) fn slotted_sigilless_given_tag(&self, op_idx: usize) -> bool {
        let Some(&OpCode::TagContainerRef(name_idx, Some(slot))) = self.ops.get(op_idx) else {
            return false;
        };
        let names_sigilless_slot = matches!(
            self.constants.get(name_idx as usize).map(Value::view),
            Some(ValueView::Str(name))
                if name.starts_with('\\')
                    && self.locals.get(slot as usize).map(String::as_str) == Some(name.as_str())
        );
        names_sigilless_slot
            && matches!(
                self.ops.get(op_idx + 1),
                Some(
                    OpCode::Given {
                        tagged_source: true,
                        pointy_param_idx: None,
                        restore_outer_topic: false,
                        has_pointy_topic_binding: false,
                        ..
                    } | OpCode::GivenEnter {
                        tagged_source: true,
                        ..
                    }
                )
            )
    }
}
