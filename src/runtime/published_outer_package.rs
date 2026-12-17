//! A nested package published under its short name by a same-named inner type
//! (#13940).
//!
//! Rakudo makes `M::P` visible as `P` from the compunit's top level when a
//! type of the same short name is declared inside it: `module Enums { package
//! Gender { enum Gender <...> } }` lets the program (and a module's importer)
//! write `Gender::Gender(1)`, `Gender` naming the package `Enums::Gender`.
//! Intl::CLDR's `Enums` module is written that way. mutsu records the short
//! name as a package alias (`package_type_aliases`) of the compunit's top
//! level, and a module's aliases are copied into each importer.

use super::*;

impl Interpreter {
    /// Note that the type `qualified` (`Enums::Gender::Gender`) was just
    /// declared: when its short name repeats the last segment of a nested
    /// package, publish that package under the short name.
    // Cost: O(n), n = length of `qualified`.
    pub(crate) fn publish_same_named_outer_package(&mut self, qualified: &str) {
        use crate::qualified::{is_qualified, package_parent, unqualified_part};
        let sym = Symbol::intern(qualified);
        let Some(outer) = package_parent(sym) else {
            return;
        };
        let short = unqualified_part(sym);
        if !is_qualified(outer)
            || unqualified_part(outer) != short
            || short.as_str().is_empty()
            || !self.is_declared_package(outer.as_str())
        {
            return;
        }
        // The compunit's own package is not a nested one: `unit module
        // Foo::Reg; class Reg {}` keeps `Reg` for the class, and the module
        // is reached as `Foo::Reg` alone (#14086).
        if self.module.module_load_stack.last().map(String::as_str) == Some(outer.as_str()) {
            return;
        }
        self.publish_short_package_name(short.as_str(), outer.as_str());
    }

    /// Publish the package or type `outer` under the short name `short` to
    /// the program, or, while a module loads, to that module's importers.
    // Cost: O(p), p = packages the module published so far.
    pub(crate) fn publish_short_package_name(&mut self, short: &str, outer: &str) {
        let entry = (short.to_string(), outer.to_string());
        // The program's own publications are filed under the empty name.
        let module = self.module.module_load_stack.last().cloned();
        {
            let mut published_outer_packages_w =
                self.module.world.published_outer_packages.write_guard();
            let table = crate::runtime::cow_table_mut(&mut published_outer_packages_w);
            let list = table.entry(module.clone().unwrap_or_default()).or_default();
            if !list.contains(&entry) {
                list.push(entry.clone());
            }
        }
        if module.is_none() {
            let (short, outer) = entry;
            crate::runtime::cow_table_mut(&mut self.types.package_type_aliases)
                .entry(crate::symbol::wk::global_package().as_str().to_string())
                .or_default()
                .entry(short)
                .or_insert(outer);
        }
    }

    /// The type `qualified` names when its head is a package published under
    /// its short name here (`Gender::Gender` = `Enums::Gender::Gender`).
    // Cost: O(n + m + p), n = length of `qualified`, m and p as in
    // [`Self::is_published_outer_package`]; O(1) when nothing was published.
    pub(crate) fn published_head_type(&self, qualified: &str) -> Option<String> {
        if self.module.world.published_outer_packages.read().is_empty() {
            return None;
        }
        use crate::qualified::{package_ancestors, package_parent, qualified_text};
        let sym = Symbol::intern(qualified);
        let head = package_ancestors(package_parent(sym)?).last()?;
        let target =
            self.lookup_in_running_package(&self.types.package_type_aliases, head.as_str())?;
        if !self
            .module
            .is_published_outer_package(head.as_str(), target)
        {
            return None;
        }
        let rest = &qualified[head.as_str().len() + 2..];
        let resolved = qualified_text(target.as_str(), rest).as_str().to_string();
        self.has_type_direct(&resolved).then_some(resolved)
    }

    /// Give `importer_package` the short package names the module `module`
    /// published (see [`Self::publish_same_named_outer_package`]).
    // Cost: O(p), p = packages the module published.
    pub(crate) fn copy_published_outer_packages(&mut self, module: &str, importer_package: &str) {
        let Some(list) = self
            .module
            .world
            .published_outer_packages
            .read()
            .get(module)
            .cloned()
        else {
            return;
        };
        let table = crate::runtime::cow_table_mut(&mut self.types.package_type_aliases);
        let entry = table.entry(importer_package.to_string()).or_default();
        for (short, outer) in list {
            entry.entry(short).or_insert(outer);
        }
    }
}

impl crate::runtime::module_state::ModuleState {
    /// Whether `target` is a package published under the short name `short`
    /// ([`Interpreter::publish_same_named_outer_package`]).
    // Cost: O(m + p), m = modules that published a package, p = their
    // publications; O(1) when none did.
    pub(crate) fn is_published_outer_package(&self, short: &str, target: &str) -> bool {
        self.world
            .published_outer_packages
            .read()
            .values()
            .any(|list| list.iter().any(|(s, t)| s == short && t == target))
    }
}
