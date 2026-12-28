//! A qualified bareword read under the real name of its package prefix.

use super::*;

impl Interpreter {
    /// The real name of the qualified bareword `name` whose leading package
    /// is a short name the running routine's package resolves
    /// (`Debug::WARN` in a routine of `M::Debug` is `M::Debug::WARN`), or
    /// `None` when the head resolves to nothing else (#20504).
    // Cost: O(d + n), d = package depth, n = length of `name`.
    pub(super) fn qualified_via_current_package(&self, name: &str) -> Option<String> {
        use crate::qualified::{package_ancestors, package_parent, qualified};
        let name_sym = Symbol::intern(name);
        // The leading component, and the rest of the name after it.
        let head = package_ancestors(package_parent(name_sym)?).last()?;
        let rest = Symbol::intern(&name[head.as_str().len() + 2..]);
        let real_head = self.resolve_type_in_current_package(head.as_str())?;
        let real_head = Symbol::intern(&real_head);
        (real_head != head && !crate::qualified::is_full_name_near(name, real_head))
            .then(|| qualified(real_head, rest).as_str().to_string())
    }

    /// The value of the bareword `real` (the qualified name a short package
    /// prefix stands for), or `None` when it resolves to nothing either
    /// (#20504).
    // Cost: as `push_bare_word_value_in` for `real`.
    pub(super) fn bare_word_value_under(
        &mut self,
        real: &str,
        compiled_fns: &CompiledFns,
        route: &mut super::vm_bareword_site::BarewordRoute,
    ) -> Option<Value> {
        let depth = self.stack.len();
        match self.push_bare_word_value_routed(
            Symbol::intern(real),
            compiled_fns,
            false,
            false,
            route,
        ) {
            Ok(()) if self.stack.len() > depth => self.stack.pop(),
            _ => {
                self.stack.truncate(depth);
                None
            }
        }
    }
}

impl Interpreter {
    /// The qualified name `name` (`Debug::debug`) with its leading short
    /// type name replaced by the type the bare word names here
    /// (`My::U::Debug::debug`), or `None` when the head names no other type
    /// (#20519).
    // Cost: O(d + n), d = package depth, n = length of `name`.
    pub(crate) fn qualified_through_bareword_type(&self, name: &str) -> Option<String> {
        use crate::qualified::{package_ancestors, package_parent, qualified};
        let name_sym = Symbol::intern(name);
        let head = package_ancestors(package_parent(name_sym)?).last()?;
        let rest = Symbol::intern(&name[head.as_str().len() + 2..]);
        let real_head = self.resolve_bareword_type_name(head.as_str())?;
        let real_head = Symbol::intern(&real_head);
        (real_head != head && !crate::qualified::is_full_name_near(name, real_head))
            .then(|| qualified(real_head, rest).as_str().to_string())
    }
}
