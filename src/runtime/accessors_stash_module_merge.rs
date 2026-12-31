//! What a module merge contributes to the stash views (#13802, ADR-8751).
//!
//! Rakudo installs a `use`d module's packages lexically, in the importing
//! scope's pad (`MY::`), never in `GLOBAL`. mutsu keeps a loaded module's
//! packages in the process-wide type and package tables, so the stash views
//! reconstruct that rule here: `GLOBAL::` (and `OUR::` at the root) leaves out
//! what only a module merge brought, and `MY::` of the scope whose `use` merged
//! a module lists the module's top-level packages.
use super::*;
use crate::meta_ns::MetaNs;
use crate::value::ValueMap;
use std::collections::HashSet;

impl Interpreter {



    /// What the GLOBAL stash, or a loaded module's merge, binds the bare word
    /// `name` to: the last resorts of a bare word's resolution, such as the
    /// head package `B` of `class B::C {}` (#21601).
    // Cost: O(s + t), s = GLOBAL stash entries, t as `module_merge_tops`.
    pub(crate) fn bare_global_symbol(&mut self, name: &str) -> Option<Value> {
        Self::stash_lookup_term(&self.package_stash_value("GLOBAL"), name)
            .or_else(|| self.module.module_vivified_head_package(name))
    }

    /// The top-level names the program (not a module load) declared a type or
    /// package under. Such a name is the program's own `GLOBAL` member even
    /// when a module also declared something under it.
    // Cost: O(c), c = user-declared classes, roles and package kinds.
    fn program_declared_tops(&self) -> HashSet<Symbol> {
        let registry = self.types.registry();
        self.types
            .user_declared_classes
            .names()
            .iter()
            .chain(registry.user_declared_roles.iter())
            .chain(registry.package_kinds.keys())
            .filter(|name| !self.module.is_module_declared_package(name))
            // The class behind a role that was used as one (`R.new`) is
            // nobody's declaration.
            .filter(|name| crate::runtime::role_plain_pun::plain_role_pun_source(name).is_none())
            .map(|name| crate::qualified::segments(Symbol::intern(name))[0])
            .collect()
    }




    /// Drop from a `GLOBAL` stash build the entries a module merge put there:
    /// a module's top-level packages the program did not declare under the
    /// same name, and imported routines, unless a `merge-symbols` put
    /// them there.
    // Cost: O(s + t + c), s = stash entries, t and c as `module_merge_tops`
    // and `program_declared_tops`.
    pub(super) fn drop_module_merges_from_global(&self, symbols: &mut ValueMap) {
        let tops = self.module.module_merge_tops();
        let program = if tops.is_empty() {
            HashSet::new()
        } else {
            self.program_declared_tops()
        };
        let published = self.module.published_globalish_tops();
        symbols.retain(|key, _| {
            if let Some(routine) = key.strip_prefix('&') {
                return !self.module.global_routine_from_module_merge(routine);
            }
            if key.starts_with(['$', '@', '%']) {
                return true;
            }
            let Some(sym) = Symbol::lookup(key) else {
                return true;
            };
            !tops.contains(&sym) || program.contains(&sym) || published.contains(&sym)
        });
    }

    /// List the `our` subsets of `package` in its stash: a module's body
    /// leaves no env binding for one, as it leaves none for a class.
    // Cost: O(t), t = registered subsets.
    pub(super) fn add_subset_members(&self, package: &str, symbols: &mut ValueMap) {
        let is_global = Symbol::intern(package) == crate::symbol::wk::global_package();
        let registry = self.types.registry();
        let names = crate::runtime::accessors_stash_package::member_type_names(package, registry.subsets.keys());
        for name in names {
            if name.contains('\0')
                || registry.has_lexical_type_key_for(name)
                || self.types.is_my_scoped_package_item(name)
                || (package != "MY" && !is_global && self.types.package_stash_hidden.contains(name))
            {
                continue;
            }
            // A core subset (`UInt`) lives in the setting. The program's own
            // are in its env; a module's are known by the load that made them.
            if is_global && !self.module.is_module_declared_package(name) {
                continue;
            }
            let Some(rest) = crate::runtime::accessors_stash::stash_member_tail(name, package)
            else {
                continue;
            };
            if rest.is_empty() || crate::runtime::accessors_stash_keyed::is_anon_declaration_key(rest) {
                continue;
            }
            let member = crate::runtime::accessors_stash::stash_tail_sub_package(rest).unwrap_or(rest);
            symbols.entry(member.to_string()).or_insert_with(|| {
                Value::package(Symbol::intern(&Self::qualify_stash_name(package, member)))
            });
        }
    }

    /// List the `our` enums of `package` and their keys in its stash: only
    /// the frame that declares them has env bindings for them (#25676).
    // Cost: O(t + k), t = registered enums, k = enum keys of the package.
    pub(super) fn add_enum_members(&self, package: &str, symbols: &mut ValueMap) {
        let root = Symbol::intern(package) == crate::symbol::wk::global_package();
        for (key, value) in self.package_enum_keys(package) {
            // The registry does not tell an `our` enum of the root from one
            // of a block; the keys recorded for the root do.
            if root
                && let ValueView::Enum { enum_type, .. } = value.view()
                && !crate::qualified::is_qualified(enum_type)
                && !enum_type.as_str().contains('\0')
                && enum_type.as_str() != "__ANON_ENUM__"
            {
                symbols
                    .entry(enum_type.resolve())
                    .or_insert_with(|| Value::package(enum_type));
            }
            symbols.entry(key).or_insert(value);
        }
        if root {
            return;
        }
        let registry = self.types.registry();
        let names = crate::runtime::accessors_stash_package::member_type_names(
            package,
            registry.enum_types.keys(),
        );
        for name in names {
            if name.contains('\0')
                || self.types.is_my_scoped_package_item(name)
                || (package != "MY" && self.types.package_stash_hidden.contains(name))
            {
                continue;
            }
            let Some(rest) = crate::runtime::accessors_stash::stash_member_tail(name, package)
            else {
                continue;
            };
            if rest.is_empty() {
                continue;
            }
            let member =
                crate::runtime::accessors_stash::stash_tail_sub_package(rest).unwrap_or(rest);
            symbols.entry(member.to_string()).or_insert_with(|| {
                Value::package(Symbol::intern(&Self::qualify_stash_name(package, member)))
            });
        }
    }

    /// The modules merged at the running compunit's top level, plus those a
    /// block-level merge live in the env merged: what the unit's root pad (or
    /// a `LEXICAL::` view) sees.
    // Cost: O(v + m), v = env entries, m = modules the unit merged.
    pub(crate) fn modules_merged_in_view(&self) -> Vec<Symbol> {
        let unit = self.executing_unit_sym_for_module_load();
        let mut modules: Vec<Symbol> = self
            .module
            .world.module_visibility.read()
            .unit_merged_modules
            .get(&unit)
            .map(|set| set.iter().copied().collect())
            .unwrap_or_default();
        for (key, _) in self.env().iter() {
            if let Some(module) = module_merge_key_module(*key)
                && !modules.contains(&module)
            {
                modules.push(module);
            }
        }
        modules
    }
}

/// The module a `MetaNs::ModuleMerge` env key names, if `key` is one.
// Cost: O(m), m = bytes of the key.
pub(crate) fn module_merge_key_module(key: Symbol) -> Option<Symbol> {
    key.with_str(|s| {
        s.strip_prefix(MetaNs::ModuleMerge.prefix())
            .map(Symbol::intern)
    })
}

impl crate::runtime::module_state::ModuleState {
    /// Whether the type or package `name` is a module's own declaration, as
    /// far as the module-load provenance tables know (ADR-11136, #7797).
    // Cost: O(1), three set probes.
    pub(super) fn is_module_declared_package(&self, name: &str) -> bool {
        self.world.module_visibility.read()
            .module_declared_types
            .contains(name)
            || self.world.package_declaring_units.read().contains_key(name)
            || Symbol::lookup(name).is_some_and(|sym| {
                self.world.module_visibility.read()
                    .module_name_providers
                    .contains_key(&sym)
            })
    }

    /// The top-level names (the first `::` segment) of every package or type
    /// some loaded module declared.
    // Cost: O(t), t = module-declared types + attributed names + declaring-unit
    // entries.
    fn module_merge_tops(&self) -> HashSet<Symbol> {
        let visibility = &self.world.module_visibility.read();
        visibility
            .module_declared_types
            .iter()
            .map(|name| Symbol::intern(name))
            .chain(visibility.module_name_providers.keys().copied())
            .chain(
                self.world.package_declaring_units.read()
                    .keys()
                    .map(|name| Symbol::intern(name)),
            )
            .filter(|sym| !sym.with_str(|s| s.starts_with(['$', '@', '%', '&'])))
            .map(|sym| crate::qualified::segments(sym)[0])
            .collect()
    }

    /// The top-level names of the modules whose symbols a `merge-symbols` put
    /// into `GLOBAL` (`globalish_published`), second units' packages included.
    // Cost: O(1) when nothing was merged so; else O(n + g), n = attributed
    // names, g = packages those modules granted.
    fn published_globalish_tops(&self) -> HashSet<Symbol> {
        let visibility = self.world.module_visibility.read();
        let replaced = self.world.second_units.read().replaced.clone();
        if visibility.globalish_published.is_empty() {
            return replaced;
        }
        let granted = visibility
            .globalish_published
            .iter()
            .filter_map(|module| module.with_str(|m| visibility.module_granted_packages.get(m)))
            .flatten()
            .map(|package| crate::qualified::segments(Symbol::intern(package))[0]);
        visibility
            .module_name_providers
            .iter()
            .filter(|(_, module)| visibility.globalish_published.contains(module))
            .map(|(name, _)| *name)
            .chain(granted)
            .chain(replaced)
            .collect()
    }

    /// Whether `GLOBAL`'s routine entry `&name` is only there because of an
    /// import or a module's package-less `our sub`, both of which rakudo keeps
    /// out of `GLOBAL`.
    // Cost: O(1), two set probes.
    pub(super) fn global_routine_from_module_merge(&self, name: &str) -> bool {
        let qualified =
            crate::qualified::qualified(crate::symbol::wk::global_package(), Symbol::intern(name));
        self.imported_routine_aliases.contains(&qualified)
            || Symbol::lookup(name).is_some_and(|sym| {
                let visibility = self.world.module_visibility.read();
                visibility
                    .module_routine_providers
                    .get(&sym)
                    .is_some_and(|module| !visibility.globalish_published.contains(module))
            })
    }

    /// The compunits of the loaded modules whose symbols no `merge-symbols`
    /// put into `GLOBAL`.
    // Cost: O(m), m = loaded modules.
    pub(super) fn unpublished_module_units(&self) -> HashSet<Symbol> {
        let visibility = self.world.module_visibility.read();
        visibility
            .module_units
            .iter()
            .filter(|(module, _)| !visibility.globalish_published.contains(module))
            .map(|(_, unit)| *unit)
            .collect()
    }

    /// The compunits of the loaded modules.
    // Cost: O(m), m = loaded modules.
    pub(super) fn loaded_module_units(&self) -> HashSet<Symbol> {
        self.world.module_visibility.read()
            .module_units
            .values()
            .copied()
            .collect()
    }

    /// The top-level packages merging `module` installs in the importing
    /// scope: the first `::` segment of each type the module declared and of
    /// each bare name its load published.
    // Cost: O(d + n), d = types the module declared, n = attributed names.
    fn module_merge_packages(&self, module: Symbol) -> Vec<Symbol> {
        let mut tops: Vec<Symbol> = Vec::new();
        let mut push = |sym: Symbol| {
            let top = crate::qualified::segments(sym)[0];
            if !tops.contains(&top) {
                tops.push(top);
            }
        };
        let module_owned_types_r = self.world.module_owned_types.read();
        if let Some(owned) = module.with_str(|m| module_owned_types_r.get(m)) {
            for name in &owned.declared {
                push(Symbol::intern(name));
            }
        }
        for (name, provider) in self.world.module_visibility.read().module_name_providers.iter() {
            if *provider == module && !name.with_str(|s| s.starts_with(['$', '@', '%', '&'])) {
                push(*name);
            }
        }
        tops
    }
}

impl crate::runtime::module_state::ModuleState {
    /// The package a loaded module vivified as the head of a compound name it
    /// declared (`Aa` of `unit class Aa::V`), when `name` is such a head and
    /// nothing registered `name` itself: rakudo's merge installs that package
    /// in the importing scope, so the bare word is the package (#21601).
    // Cost: O(t), as `module_merge_tops`; reached only by a bare word that
    // nothing else resolved.
    pub(crate) fn module_vivified_head_package(&self, name: &str) -> Option<Value> {
        let sym = Symbol::lookup(name)?;
        if crate::qualified::is_qualified(sym) || !self.module_merge_tops().contains(&sym) {
            return None;
        }
        Some(Value::package(sym))
    }

    /// Add to a `MY::` view the top-level packages of each module in
    /// `modules`, as a bareword read of the name sees them.
    // Cost: O(m * (d + n)), m = modules, d and n as `module_merge_packages`.
    pub(crate) fn add_merged_module_packages(
        &self,
        modules: impl IntoIterator<Item = Symbol>,
        entries: &mut ValueMap,
    ) {
        for module in modules {
            for top in self.module_merge_packages(module) {
                let name = top.resolve();
                if crate::runtime::term_names::term_spelling(&name).is_some() {
                    continue;
                }
                entries.entry(name).or_insert_with(|| Value::package(top));
            }
        }
    }
}

impl crate::runtime::io_state::IoState {
    /// Whether the routine `def` was declared in one of the compunits `units`.
    // Cost: O(f), f = bytes of its source file name.
    pub(super) fn routine_declared_in_units(
        &self,
        def: &crate::ast::FunctionDef,
        units: &HashSet<Symbol>,
    ) -> bool {
        def.source_file
            .as_deref()
            .is_some_and(|file| units.contains(&self.unit_of_source(Some(file))))
    }
}
