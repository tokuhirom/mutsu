//! `.value`, `.key`, `.Int`, `.Numeric` and `.Str` on an enum member, at the
//! front of the `CallMethodMut` and `CallMethod` sites (#23784).
//!
//! An enum member is one opaque value kind, whose rows are found by their
//! owner role (`Enumeration`), so no receiver lane took it: each call walked
//! the whole dispatch chain, about 25k instructions for a field read.
//!
//! The front reads the member itself, and only what the rows of
//! `method_table::instances::enumeration` answer without the interpreter: the
//! key, the value, an `Int`-valued member's number and its `Str`, the key.
//! Everything that comes before those rows declines:
//!
//! * a role the enum composes (`enum E does R`), an `augment`, asked once per
//!   enum and registry write generation;
//! * a `.wrap` of a method of that name, a redispatch into a built-in method,
//!   and state left for the full path to settle, asked per call.
//!
//! A member with a role mixed in is a `Mixin`, another kind of value.

use super::*;
use crate::value::EnumValue;

impl Interpreter {
    /// The answer of the 0-argument call at `code.ops[ip]` on an enum member,
    /// written in place of the receiver. `false`: the stack is untouched and
    /// the call keeps its path.
    // Cost: O(k), k = chars of the member's key when the answer is the key;
    // O(1) otherwise. The first call per enum and registry write generation
    // adds the override probes.
    pub(super) fn try_enum_row_front(&mut self, code: &CompiledCode, ip: usize) -> bool {
        let Some(receiver) = self.stack.last() else {
            return false;
        };
        // The tag decides before `view()`, which builds the whole attribute
        // map of a lazy `Match` (#25777).
        if !receiver.is_enum_value() {
            return false;
        }
        let ValueView::Enum {
            enum_type,
            key,
            value,
            ..
        } = receiver.view()
        else {
            return false;
        };
        let Some(name_idx) = code
            .ops
            .get(ip)
            .and_then(super::vm_scalar_row_front::scalar_row_front_name)
        else {
            return false;
        };
        let method = code.const_sym(name_idx);
        let answer = if method == crate::sym!("value") {
            value.to_value()
        } else if method == crate::sym!("key") {
            Value::str(key.resolve())
        } else {
            match value {
                EnumValue::Int(number) if crate::sym_in!(method, "Int" | "Numeric") => {
                    Value::int(*number)
                }
                EnumValue::Int(_) if method == crate::sym!("Str") => Value::str(key.resolve()),
                _ => return false,
            }
        };
        if !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
            || self.dispatch.native_base_bypass.is_some()
            || self.types.registry().method_sym_ever_wrapped(method)
            || !self.enum_rows_are_its_own(enum_type)
        {
            return false;
        }
        self.sync_source_line(code, ip);
        self.finish_scalar_row_front(code, answer);
        true
    }

    /// Whether no role and no `augment` comes before the built-in rows this
    /// front answers for, on the members of `enum_type`: one of them is on top
    /// of the stack.
    // Cost: O(1) once remembered; else a registry lookup and one memoized
    // probe per method name.
    fn enum_rows_are_its_own(&mut self, enum_type: Symbol) -> bool {
        let generation = self.types.registry_write_generation();
        if self.caches.enum_rows_own.0 != generation {
            self.caches.enum_rows_own.0 = generation;
            self.caches.enum_rows_own.1.clear();
        }
        if let Some(own) = self.caches.enum_rows_own.1.get(&enum_type) {
            return *own;
        }
        let Some(member) = self.stack.last().cloned() else {
            return false;
        };
        let own = !self.types.enum_composes_roles(&member)
            && ["value", "key", "Int", "Numeric", "Str"]
                .into_iter()
                .all(|name| {
                    let name = Symbol::intern(name);
                    !self.native_lever_a_user_override_sym(&member, name)
                        && !self.has_user_method_sym(enum_type.as_str(), name)
                });
        self.caches.enum_rows_own.1.insert(enum_type, own);
        own
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::opcode::CompiledCode;
    use crate::value::regex_caps::{CapNode, MatchTarget};

    /// The front sees the receiver of every method call, so asking whether it
    /// is an enum member must not build a lazy `Match` (#25777).
    #[test]
    fn a_lazy_match_is_declined_unbuilt() {
        let cap = CapNode {
            from: 0,
            to: 2,
            ..Default::default()
        };
        let receiver = Value::lazy_match(std::sync::Arc::new(cap), MatchTarget::new("ab"));
        assert!(receiver.is_unbuilt_match_value());
        let mut interp = Interpreter::new();
        interp.stack.push(receiver);
        assert!(!interp.try_enum_row_front(&CompiledCode::default(), 0));
        assert!(interp.stack[0].is_unbuilt_match_value());
    }
}
