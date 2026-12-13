//! The head of a compound type name declared in a module, published to the
//! module's importers (#20505).
//!
//! `unit module X::Rw; role Rw { }; class Rw::Sub does Rw { }`: rakudo
//! installs `Rw::Sub` under the `Rw` the module sees, the role `X::Rw::Rw`,
//! and after `use X::Rw` both `Rw::Sub` and the bare `Rw` name those types
//! (probed on 2026.11). A module that declares no `Rw::...` keeps `Rw` to
//! itself.

use super::*;

impl Interpreter {
    /// After a type was declared at a module's top level under the compound
    /// name `written` (`Rw::Sub`), publish the name's head (`Rw`) as a
    /// short package name of the module (as `publish_short_package_name`
    /// does for a same-named outer package, #13940) when, inside the module,
    /// the head names one of the module's own types (`X::Rw::Rw`).
    // Cost: O(d + n), d = package depth, n = length of `written`.
    pub(super) fn publish_compound_name_head(&mut self, written: &str) {
        use crate::qualified::{package_ancestors, package_parent};
        if !self.at_module_toplevel() {
            return;
        }
        let Some(parent) = package_parent(Symbol::intern(written)) else {
            return;
        };
        // A name already qualified with the module's own package (`S` in
        // `unit module A::V`, which the compiler spelled `A::V::S`) was not
        // written relative to a head: its head is the outermost package of
        // the module's own path. Resolving that head inside the module could
        // land on an unrelated type named like it (a `class A::A` makes `A`
        // mean `A::A` in package `A`), and publishing it rewrote every
        // `A::...` of the importer under `A::A` without end (#21581).
        let current = self.current_package();
        if parent.as_str() == current
            || parent
                .as_str()
                .strip_prefix(current.as_str())
                .is_some_and(|rest| rest.starts_with("::"))
        {
            return;
        }
        let Some(head) = package_ancestors(parent).last() else {
            return;
        };
        let Some(real_head) = self.resolve_type_in_current_package(head.as_str()) else {
            return;
        };
        // A lexical type (its storage name is mangled, `R\0<id>`) stays the
        // module's own.
        if real_head == head.as_str()
            || real_head.contains('\u{0}')
            || !self.has_type_direct(&real_head)
        {
            return;
        }
        self.publish_short_package_name(head.as_str(), &real_head);
    }
}
