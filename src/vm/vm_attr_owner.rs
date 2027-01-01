//! Whose private attribute a `$!x` access reads (#17936).
//!
//! A class and its parent may each declare `$!x`; each keeps its own copy,
//! and `$!x` names the copy of the package the code is *written* in. A method
//! body learns that package from the dispatch stack (the running method's
//! owner). A closure the method made, or a block inside it, runs in a frame
//! of its own: once the method has returned, or when the closure is called
//! from another method, the dispatch stack names someone else (or nobody), so
//! the access fell back to the bare key -- the most-derived class's copy.
//! Such a frame carries the fixture record of the method it was created in
//! (`?CLASS` / `?ROLE`, ADR-14843), which names the lexical owner.

use super::*;

/// The name of a role without its type arguments.
// Cost: O(n), n = length of the name.
fn role_root(name: &str) -> &str {
    name.split(['[', '\0']).next().unwrap_or(name)
}

impl Interpreter {
    /// Whether `class` itself composes `role`, whatever its type arguments.
    // Cost: O(r), r = roles `class` composes.
    fn class_composes_role(
        &self,
        class: crate::symbol::Symbol,
        role: crate::symbol::Symbol,
    ) -> bool {
        let role = role_root(role.as_str());
        self.types
            .registry()
            .class_composed_roles
            .get(class.as_str())
            .is_some_and(|roles| roles.iter().any(|r| role_root(r) == role))
    }

    /// The class that composed the role whose code `fixtures` describes:
    /// `?CLASS` names it also when a parent and a child both compose the role
    /// (#25973). `None` for code of no role, and for a role mixed into a value.
    // Cost: O(r), r = roles that class composes.
    fn composing_class(
        &self,
        fixtures: &crate::value::frame_fixtures::FrameFixtures,
    ) -> Option<crate::symbol::Symbol> {
        let role = fixtures.role?;
        match fixtures.class.as_ref()?.view() {
            ValueView::Package(class) if self.class_composes_role(class, role) => Some(class),
            _ => None,
        }
    }

    /// The owner of a `$!x` access made at `site`, and whether it is a role:
    /// the running method's owner for a method body; for any other frame that
    /// has a fixture record the class that composed the creating method's
    /// role, else its `?ROLE`, else its `?CLASS`.
    /// Without a site, `?CLASS` too.
    // Cost: O(1); without a site in code of a role O(r), r = roles the class
    // of the running method composes.
    pub(crate) fn attr_access_owner(
        &self,
        site: Option<(&CompiledCode, usize)>,
    ) -> (Option<crate::symbol::Symbol>, bool) {
        let method_owner = || {
            (
                self.types.method_class_stack_top_sym(),
                self.types.method_class_top_is_role(),
            )
        };
        let Some((code, _)) = site else {
            // An access by name does not say which code makes it: the fixture
            // record does, for a method body as for a closure (#25947). Only
            // the running method knows which level composed its role, and a
            // closure of a role may run in a method of another class.
            if let Some(class) = self.frame_fixtures().and_then(|f| self.composing_class(f)) {
                return (Some(class), false);
            }
            return match self.frame_fixtures().map(|f| (f.role, f.class.as_ref())) {
                Some((Some(role), _))
                    if !self
                        .types
                        .method_class_stack_top_sym()
                        .is_some_and(|top| top == role || self.class_composes_role(top, role)) =>
                {
                    (Some(role), true)
                }
                Some((None, Some(class))) => match class.view() {
                    ValueView::Package(class) => (Some(class), false),
                    _ => method_owner(),
                },
                _ => method_owner(),
            };
        };
        if crate::vm::vm_var_assign_computed_attr::is_method_body(code) {
            return method_owner();
        }
        let Some(fixtures) = self.frame_fixtures() else {
            return method_owner();
        };
        if let Some(class) = self.composing_class(fixtures) {
            return (Some(class), false);
        }
        if let Some(role) = fixtures.role {
            return (Some(role), true);
        }
        match fixtures.class.as_ref().map(Value::view) {
            Some(ValueView::Package(class)) => (Some(class), false),
            _ => method_owner(),
        }
    }
}

impl Interpreter {
    /// Whose private attributes the running code means when no access site says
    /// so (`cas $!v`, `$!v⚛++`, the declared type of `$!v`), for an invocant of
    /// class `class` (`None`: a value with roles mixed in): the class the code
    /// is written in, also in a closure whose method has returned or that a
    /// method of another class calls (#25947). For code of a role it is the
    /// class that composed the role, or the role itself on a mixed-in value.
    /// `None` when nobody can be named.
    // Cost: O(1), or for code of a role O(l * r), l = MRO length of `class`,
    // r = roles a level composes.
    pub(crate) fn lexical_attr_owner(
        &self,
        class: Option<crate::symbol::Symbol>,
    ) -> Option<crate::symbol::Symbol> {
        let running = self.types.method_class_stack_top_sym();
        let Some(fixtures) = self.frame_fixtures() else {
            return running;
        };
        let Some(role) = fixtures.role else {
            return match fixtures.class.as_ref().map(Value::view) {
                Some(ValueView::Package(class)) => Some(class),
                _ => running,
            };
        };
        let Some(class) = class else {
            return Some(role);
        };
        let composes = |level: &crate::symbol::Symbol| self.class_composes_role(*level, role);
        if let Some(class) = self.composing_class(fixtures) {
            return Some(class);
        }
        // A role's method runs with the class that composed the role as its
        // owner, which names the level when several levels do.
        if running.as_ref().is_some_and(composes) {
            return running;
        }
        self.types
            .mro_syms_readonly(class.as_str())
            .iter()
            .find(|level| composes(level))
            .copied()
            .or(running)
    }

    /// The class that stores role `role`'s own copy of the private attribute
    /// `bare` on `self_val`, when `self_val` is a plain instance whose class
    /// composed `role` at one of its MRO levels and that level keeps a
    /// per-class copy (`Level\0bare`).
    ///
    /// `$obj does N; $obj does P` reblesses into `C+{N}+{P}`; when N and P
    /// both declare `$!a`, each mixin level keeps its copy under its own
    /// class (`seed_mixin_role_attributes`). A role method runs with that
    /// level class as its owner, but a closure it made names the role
    /// (`?ROLE`), so the role is mapped back to the level composing it,
    /// most-derived first (#17890, #17936). `None` when no level does, and
    /// for a value that is no plain instance (a `Mixin` wrapper keeps its
    /// role cell).
    // Cost: O(l * r), l = MRO length of `self_val`'s class, r = roles a
    // level composes; taken only for a role-owned access outside a method
    // body, on an instance whose map holds owner-qualified keys.
    fn role_level_attr_owner(
        &self,
        self_val: &Value,
        role: crate::symbol::Symbol,
        bare: crate::symbol::Symbol,
        sigil: char,
        map: &crate::value::AttrMap,
    ) -> Option<crate::symbol::Symbol> {
        let class = match self_val.view() {
            ValueView::Instance { class_name, .. } => class_name,
            _ => return None,
        };
        let role = role_root(role.as_str());
        let registry = self.types.registry();
        let mro = registry.classes.get(class.as_str())?.mro.clone();
        mro.iter()
            .find(|level| {
                registry
                    .class_composed_roles
                    .get(level.as_str())
                    .is_some_and(|roles| roles.iter().any(|r| role_root(r) == role))
                    && {
                        let keys = crate::vm::vm_var_assign_computed_attr::qualified_attr_keys(
                            **level, bare, sigil,
                        );
                        map.contains_key(keys.with_sigil) || map.contains_key(keys.plain)
                    }
            })
            .copied()
    }

    /// The owner whose copy a private `$!bare` access with owner `owner`
    /// reads in `map`: for a role owner on an instance reblessed into a
    /// mixin type, the level class composing that role
    /// ([`Self::role_level_attr_owner`]); otherwise `owner` itself.
    // Cost: O(1) unless `owner` is a role; then role_level_attr_owner's.
    pub(super) fn private_attr_owner_in(
        &self,
        self_val: &Value,
        owner: Option<crate::symbol::Symbol>,
        owner_is_role: bool,
        bare: crate::symbol::Symbol,
        sigil: char,
        map: &crate::value::AttrMap,
    ) -> Option<crate::symbol::Symbol> {
        match owner {
            Some(role) if owner_is_role => self
                .role_level_attr_owner(self_val, role, bare, sigil, map)
                .or(owner),
            _ => owner,
        }
    }
}
