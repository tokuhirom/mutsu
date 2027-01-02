//! Whether a qualified call's name (`Pkg::f`) is visible from the running code
//! whatever the variables in scope are: the part of
//! [`Interpreter::qualified_name_visible_here`] that reads only the module
//! world's tables. A call site asks it on every call, so a "yes" is remembered.

use super::*;

impl Interpreter {
    /// `name` is visible here by the modules loaded, the running package and
    /// the running units alone. `false` says nothing: a binding in scope may
    /// still show the name (`qualified_name_visible_here`).
    // Cost: O(1), one memo probe, when it is; else as the full question.
    pub(crate) fn qualified_name_always_visible(&mut self, name: Symbol) -> bool {
        let world = &self.module.world;
        // Each only grows, so the sum is unchanged exactly when none changed.
        let generation = world
            .package_declaring_units
            .generation()
            .wrapping_add(world.class_declaring_units.generation())
            .wrapping_add(world.module_visibility.generation());
        let executing = self.executing_unit_sym_for_module_load();
        let key = (
            name,
            self.current_package_sym(),
            executing,
            self.current_unit,
        );
        if let Some(known) = self.caches.visible_qualified_names.get(generation, &key) {
            return *known;
        }
        let visible = self.qualified_name_visible_by_units(name, executing);
        self.caches
            .visible_qualified_names
            .insert(generation, key, visible);
        visible
    }

    /// The conditions of `qualified_name_visible_here` that no variable in
    /// scope, type or block-level `use` has a part in. Each is enough alone.
    // Cost: O(d + s), d = EVAL-parent depth, s = segments of the name.
    fn qualified_name_visible_by_units(&self, name: Symbol, executing: Symbol) -> bool {
        let module = &self.module;
        let world = &module.world;
        if world.package_declaring_units.read().is_empty()
            || self.current_package_is_ancestor_of(name)
        {
            return true;
        }
        let text = name.as_str();
        let units = [executing, self.current_unit];
        if let Some(declaring) = world.class_declaring_units.read().get(text)
            && units.contains(declaring)
        {
            return true;
        }
        let head = crate::qualified::segments(name)[0];
        let top = head.as_str();
        if super::compunit_scope::top_segment_is_setting_package(top)
            || units
                .iter()
                .any(|unit| module.package_granted_in_unit_chain(*unit, top))
        {
            return true;
        }
        let declared = module.longest_declared_package_prefix(text);
        let visibility = world.module_visibility.read();
        // A package a module published bare shows only where that module is
        // merged, or in the unit that declares the package.
        let published = visibility.module_name_providers.contains_key(&head)
            && !visibility.unit_package_names.contains(&head);
        drop(visibility);
        match declared {
            None => !published,
            Some((_, declaring)) if published => units
                .iter()
                .any(|unit| self.unit_chain_contains_unit(*unit, declaring)),
            Some((prefix, declaring)) => units
                .iter()
                .any(|unit| module.package_visible_in_unit_chain(*unit, prefix, declaring)),
        }
    }
}
