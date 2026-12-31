//! `$type.HOW.archetypes` and the flags of its answer (`.nominalizable`,
//! `.composable`, ...), answered at the top of the method-call opcodes.
//!
//! Both are rows of the method table, found from inside the general dispatch
//! after some thirty probes for receivers that are none of theirs: ~33k
//! instructions each. AttrX::Mooish asks both for every attribute of every
//! object it builds (#15688). The receivers are told by their class: a
//! metaobject of a built-in metaclass with no method of that name of the
//! program's own (`try_builtin_how_meta_lane` asks), and the
//! `Metamodel::Archetypes` object itself, not a subclass.

use super::*;
use crate::builtins::method_table;

const ARCHETYPES: &str = "Metamodel::Archetypes";

impl Interpreter {
    /// The answer of an argumentless `method` call on a metaobject or an
    /// archetypes object, which is then off the stack; `None` leaves the call
    /// to the general path.
    // Cost: O(1) to refuse (a name compare and a tag test); a hit costs the
    // row, or for `archetypes` a few registry probes.
    pub(super) fn try_archetypes_lane(
        &mut self,
        method: Symbol,
        arity: u32,
        plain_call: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if arity != 0 || !plain_call {
            return None;
        }
        let class = self.stack.last()?.as_instance()?.class_name;
        let of_metaobject = method == crate::sym!("archetypes");
        if !of_metaobject && class != crate::sym!("Metamodel::Archetypes")
            || self.types.registry().method_sym_ever_wrapped(method)
            || self.types.find_method_on(class)
        {
            return None;
        }
        let target = self.stack.last()?.clone();
        let answer = if of_metaobject {
            loan_env!(self, try_builtin_how_meta_lane(&target, "archetypes", &[]))?
        } else {
            if self.has_user_method_of(class, method) {
                return None;
            }
            method_table::invoke_owner(self, &[ARCHETYPES], method.as_str(), &[], || target)?
        };
        self.stack.pop();
        self.accessor_ref().set(false);
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        Some(answer)
    }
}
