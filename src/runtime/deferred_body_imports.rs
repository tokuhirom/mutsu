//! Attaching a deferred body's imports to the package that wrote them.
//!
//! A role's body and an `augment` body are not compunit mainlines: they are
//! recorded at declaration time and re-run later, from whatever scope composes
//! or augments. A `use` inside one therefore misses both halves of the
//! bookkeeping a mainline `use` gets for free:
//!
//! * the module load keys its type aliases by the *compunit* being loaded
//!   (`unit_module_loading_stack`), which names the composing file — handled by
//!   [`ModuleState::import_target_package`](crate::runtime::module_state::ModuleState::import_target_package);
//! * `module_scope_lexicals` / `module_imported_lexical_names` are folded in
//!   once, when the importing compunit finishes loading. A role body's `use`
//!   runs *after* its own compunit finished, so its names were never folded in
//!   at all.
//!
//! This module covers the second half. Without it a role that imports an enum
//! and defaults an attribute to one of its values (`use Selkie::Alpha; has
//! AlphaMode $!alpha = AlphaOpaque;`) has no route from the role's package to
//! `AlphaOpaque` at construction time, and the bareword degrades to the plain
//! string `"AlphaOpaque"` (#8842).

use std::collections::{HashMap, HashSet};

use super::{Interpreter, ValueMap};
use crate::symbol::Symbol;
use crate::value::{Value, ValueView};

/// A name that a `use` in the body of `package` imported while a module loads.
/// The body's packages see it; the rest of the file does not.
pub(crate) struct BodyImport {
    name: String,
    value: Value,
    package: Symbol,
    /// Whether `module_imported_names` has an entry of this import too.
    logged: bool,
}

/// How a package of a module's file has a name.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum NameOrigin {
    /// A `use` that the package sees imported it.
    Import,
    /// A `use` in the body of another package of the file did. It is found for
    /// what runs without a package of its own; any other meaning is nearer.
    ImportOfOtherBody,
    /// The file declares it, over the import of another package.
    Declared,
}

impl NameOrigin {
    /// Of a name the file imports; `body_only` if only bodies of packages do.
    // Cost: O(1).
    pub(crate) fn of_file_import(body_only: bool) -> Self {
        if body_only { Self::ImportOfOtherBody } else { Self::Import }
    }

    /// Of a name that a package has a meaning of its own for.
    // Cost: O(1).
    pub(crate) fn of_body(imported: bool) -> Self {
        if imported { Self::Import } else { Self::Declared }
    }

    // Cost: O(1).
    pub(crate) fn is_import(self) -> bool {
        self != Self::Declared
    }
}

impl Interpreter {
    /// Note that a `use` imported `name` into the package that is running, when
    /// a module is being loaded; `logged` as in [`BodyImport`].
    // Cost: O(|name|).
    pub(crate) fn note_body_import(&mut self, name: &str, value: &Value, logged: bool) {
        if self.module.module_load_stack.is_empty() || self.current_package_is_global() {
            return;
        }
        let package = self.current_package_sym();
        self.module.body_imports.push(BodyImport {
            name: name.to_string(),
            value: value.clone(),
            package,
            logged,
        });
    }

    /// Whether the running `use` stands in the body of a package and repeats
    /// one at the top of the file, whose import set it fills then: for the
    /// body its names are nearer than what a package around it imports.
    // Cost: O(|name|) of the running package.
    pub(crate) fn repeats_file_import(&self) -> bool {
        self.module
            .lexical_import_capture
            .as_ref()
            .is_some_and(|capture| capture.module_unit)
            && self
                .module
                .module_load_stack
                .last()
                .is_some_and(|file| self.current_package_sym().as_str() != file)
    }

    /// The constants of the file itself (`declared`) that an import of a
    /// package body has the name of, with the values in `scope`.
    // Cost: O(i * d), i = body imports, d = declared names.
    pub(crate) fn file_names_over_body_imports(
        imports: &[BodyImport],
        declared: &[String],
        scope: &ValueMap,
    ) -> ValueMap {
        imports
            .iter()
            .filter(|import| declared.contains(&import.name))
            .filter_map(|import| Some((import.name.clone(), scope.get(&import.name)?.clone())))
            .collect()
    }

    /// The names that only a `use` in the body of a package imports: every entry
    /// of `imported` of the name is one of `body`.
    // Cost: O(b + i), b = body imports, i = imported names; O(1) without body
    // imports.
    pub(crate) fn body_only_imports(
        body: &[BodyImport],
        imported: &[(String, Value, Option<Value>)],
    ) -> HashSet<String> {
        let mut left: HashMap<&str, isize> = HashMap::new();
        for import in body.iter().filter(|import| import.logged) {
            *left.entry(import.name.as_str()).or_default() += 1;
        }
        if left.is_empty() {
            return HashSet::new();
        }
        for (name, ..) in imported {
            if let Some(left) = left.get_mut(name.as_str()) {
                *left -= 1;
            }
        }
        let only = left.into_iter().filter(|(_, left)| *left == 0);
        only.map(|(name, _)| name.to_string()).collect()
    }

    /// Record what the names of `imports` mean in each plain package (`module
    /// B { .. }`) that is none of the types `owners`: a routine of one finds
    /// the names of the whole file otherwise.
    // Cost: O(k * i * (p + i)), k = known packages, i = body imports, p =
    // packages around one; O(1) without body imports.
    pub(crate) fn scope_body_imports_of_packages(
        &mut self,
        imports: &[BodyImport],
        owners: &[String],
    ) {
        if imports.is_empty() {
            return;
        }
        let packages: Vec<String> = {
            let registry = self.types.registry();
            let names = registry.package_kinds.keys().map(ToString::to_string);
            names.filter(|name| !owners.contains(name)).collect()
        };
        for package in packages {
            let meanings = self.body_import_meanings(imports, &package);
            if meanings.is_empty() {
                continue;
            }
            let mut scopes = self.module.world.module_scope_lexicals.write_guard();
            let values = crate::runtime::cow_table_mut(&mut scopes)
                .entry(package.clone())
                .or_default();
            let names = crate::runtime::cow_table_mut(&mut self.module.module_imported_lexical_names)
                .entry(package)
                .or_default();
            for (name, value, imported) in meanings {
                values.insert(name.clone(), value);
                names.insert(name, NameOrigin::of_body(imported));
            }
        }
    }

    /// What each name of `imports` means in the package `owner` of the file,
    /// where a package around it, `owner` included, imports or declares the
    /// name: its value, and whether it is an import.
    // Cost: O(i * (p + i)), i = body imports, p = packages around `owner`.
    pub(crate) fn body_import_meanings(
        &self,
        imports: &[BodyImport],
        owner: &str,
    ) -> Vec<(String, Value, bool)> {
        let owner = Symbol::intern(owner);
        let nearest = |name: &str| {
            crate::qualified::package_ancestors(owner).find_map(|package| {
                let import = imports
                    .iter()
                    .rev()
                    .find(|import| import.package == package && import.name == name);
                if let Some(import) = import {
                    return Some((import.value.clone(), true));
                }
                // A `my` of the body of a package or a class. Under a type's
                // name is what a class inside the body imported.
                let held = self.lexicals.package_lexicals.read();
                let own = held.get(package.as_str()).and_then(|names| names.get(name));
                if let Some(own) = own.filter(|own| !matches!(own.view(), ValueView::Package(_))) {
                    return Some((own.clone(), false));
                }
                let key = crate::qualified::qualified_var(package, Symbol::intern(name));
                if let Some(own) = self.get_our_var_sym(key) {
                    return Some((own, false));
                }
                let term = name.strip_prefix(crate::runtime::term_names::TERM_PREFIX)?;
                let own_type = crate::qualified::qualified(package, Symbol::intern(term));
                self.has_type_direct(own_type.as_str())
                    .then(|| (Value::package(own_type), false))
            })
        };
        imports
            .iter()
            .filter_map(|import| {
                let (value, imported) = nearest(&import.name)?;
                Some((import.name.clone(), value, imported))
            })
            .collect()
    }
}

impl crate::runtime::module_state::ModuleState {
    /// The length of the import log, to be passed back to
    /// [`Self::record_deferred_body_imports`] once the `use` has run.
    pub(crate) fn deferred_body_import_mark(&self) -> usize {
        self.module_imported_names.len()
    }

    /// Fold every name imported since `mark` into `owner`'s package-keyed
    /// lexical scope, exactly as the end of a compunit load folds the mainline's
    /// imports into the packages that compunit declared.
    ///
    /// Additive: the entries stay in `module_imported_names` so the compunit
    /// whose load is composing this body still folds them into its own packages
    /// too. Both scopes really can see the name — the composing file's, because
    /// the import landed in the live `env` there, and the declaring body's,
    /// because that is where the `use` is written.
    pub(crate) fn record_deferred_body_imports(&mut self, owner: &str, mark: usize) {
        if self.module_imported_names.len() <= mark {
            return;
        }
        // `module_imported_names` records the ENV KEY the import landed under,
        // and the two scope tables are keyed by the same text: an enum key stays
        // in the enum-key namespace (#7914, #14255) so it cannot answer a
        // same-named `$`-scalar read.
        let imported: Vec<(String, crate::value::Value)> = self.module_imported_names
            [mark..]
            .iter()
            .map(|(name, value, _)| (name.clone(), value.clone()))
            .collect();
        let mut module_scope_lexicals_w = self.world.module_scope_lexicals.write_guard();
        let lexicals = crate::runtime::cow_table_mut(&mut module_scope_lexicals_w)
            .entry(owner.to_string())
            .or_default();
        for (name, value) in &imported {
            lexicals.insert(name.clone(), value.clone());
        }
        let names = crate::runtime::cow_table_mut(&mut self.module_imported_lexical_names)
            .entry(owner.to_string())
            .or_default();
        for (name, _) in &imported {
            let bare = name.strip_prefix(['$', '@', '%']).unwrap_or(name);
            names.entry(bare.to_string()).or_insert(NameOrigin::Import);
            names.entry(name.clone()).or_insert(NameOrigin::Import);
        }
    }
}
