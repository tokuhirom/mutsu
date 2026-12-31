//! Families a module extended by a `multi` of its own.
//!
//! `use A; multi f(Str) { }` adds a candidate to `A`'s exported `proto f`. The
//! candidate is no export of the module that declares it: a program that uses
//! that module alone knows no `f`. But the proto is one object, so a program
//! that imports it from `A` calls the added candidate too, once the module
//! that adds it is loaded.
//!
//! [`JoinedFamily`] records, per module, which imported protos it extended;
//! [`ImportedProto`] records which protos the running unit imported. An import
//! of a proto takes the candidates that joined it so far, and an import of a
//! module that extended a proto the unit has already runs that proto's import
//! again.

use super::runtime_module_import_family::RoutineImportContext;
use super::*;

/// The protos a unit imported, by the key it calls them under.
pub(crate) type ImportedProtos = Arc<rustc_hash::FxHashMap<Symbol, ImportedProto>>;

/// An exported `proto` the running unit imported.
#[derive(Clone)]
pub(crate) struct ImportedProto {
    /// The module it was imported from.
    module: String,
    package: String,
    name: String,
    proto: Arc<FunctionDef>,
    tags: rustc_hash::FxHashSet<String>,
}

/// An imported family that a module added a `multi` to.
#[derive(Clone)]
pub(crate) struct JoinedFamily {
    /// The package the added candidates are registered under.
    package: Symbol,
    name: Symbol,
    /// The unit that declares them.
    unit: Symbol,
    proto: Arc<FunctionDef>,
}

impl crate::runtime::module_state::ModuleState {
    /// Record that the running unit imported `proto` from `module` as
    /// `package::name`.
    // Cost: O(t), t = tags, plus a copy of the table when it is shared.
    pub(crate) fn record_imported_proto(
        &mut self,
        package: &str,
        name: &str,
        module: &str,
        proto: &Arc<FunctionDef>,
        tags: &rustc_hash::FxHashSet<String>,
    ) {
        let key = crate::qualified::qualified_text(package, name);
        crate::runtime::cow_table_mut(&mut self.imported_protos).insert(
            key,
            ImportedProto {
                module: module.to_string(),
                package: package.to_string(),
                name: name.to_string(),
                proto: Arc::clone(proto),
                tags: tags.clone(),
            },
        );
    }
}

impl Interpreter {
    /// The loading module declares a `multi` `name` in `package` that it does
    /// not export: record it when it extends a proto the module imported.
    // Cost: O(1) unless it does; then O(j), j = the module's joined families.
    pub(crate) fn note_joined_family(&mut self, package: Symbol, name: &str) {
        if self.module.imported_protos.is_empty() {
            return;
        }
        let Some(loading) = self.module.module_load_stack.last() else {
            return;
        };
        let name = Symbol::intern(name);
        let key = crate::qualified::qualified(package, name);
        let Some(imported) = self.module.imported_protos.get(&key) else {
            return;
        };
        let mut joined = self.module.world.joined_families.write_guard();
        let families =
            crate::runtime::cow_table_mut(&mut joined).entry(loading.clone()).or_default();
        if !families.iter().any(|family| {
            family.name == name
                && family.package == package
                && Arc::ptr_eq(&family.proto, &imported.proto)
        }) {
            families.push(JoinedFamily {
                package,
                name,
                unit: self.current_unit,
                proto: Arc::clone(&imported.proto),
            });
        }
    }

    /// Add to `entries`, the candidates an import of `name` found, those that
    /// loaded modules added to its `proto`, keyed under `target`.
    // Cost: O(m), m = loaded modules that extend a family, plus O(c) per
    // extension of this one, c = its candidates.
    pub(crate) fn add_joined_candidates(
        &self,
        name: &str,
        proto: &Arc<FunctionDef>,
        target: &str,
        entries: &mut Vec<(Symbol, Arc<FunctionDef>)>,
    ) {
        let name = Symbol::intern(name);
        for family in self.module.world.joined_families.read().values().flatten() {
            if family.name != name || !Arc::ptr_eq(&family.proto, proto) {
                continue;
            }
            let source = crate::qualified::qualified(family.package, name);
            let keys = self.types.routines().functions.family_keys(source.as_str());
            let mut found = Vec::new();
            self.types.rebase_family_entries(source.as_str(), &keys, target, &mut found);
            for (key, def) in found {
                if key.as_str().contains('/')
                    && self.io.unit_of_source(def.source_file.as_deref()) == family.unit
                    && !entries.iter().any(|(_, have)| Arc::ptr_eq(have, &def))
                {
                    entries.push((key, def));
                }
            }
        }
    }

    /// The running unit imports `module`: the protos it imported earlier and
    /// `module` extended are imported again, with the added candidates.
    // Cost: O(1) unless `module` extended a family; then O(p) per family,
    // p = the unit's imported protos, plus the import of those it has.
    pub(crate) fn import_joined_families(&mut self, module: &str) {
        if self.module.imported_protos.is_empty() {
            return;
        }
        let again: Vec<ImportedProto> = {
            let joined = self.module.world.joined_families.read();
            let Some(families) = joined.get(module) else {
                return;
            };
            self.module
                .imported_protos
                .values()
                .filter(|imported| {
                    families.iter().any(|family| Arc::ptr_eq(&family.proto, &imported.proto))
                })
                .cloned()
                .collect()
        };
        for ImportedProto { module, package, name, tags, .. } in again {
            self.materialize_pending_base(Symbol::intern(
                crate::runtime::dispatch_resolve::function_key_base_name(&name),
            ));
            let world = &self.module.world;
            let unit_global_subs =
                world.unit_module_exported_subs.read().get(&module).cloned().unwrap_or_default();
            let ctx = RoutineImportContext {
                module: &module,
                declared_unit_package: world
                    .module_declared_unit_packages
                    .read()
                    .get(&Symbol::intern(&module))
                    .copied(),
                bare_file_module: unit_global_subs.is_empty()
                    && !world.exported_subs.read().contains_key(&module),
                unit_global_subs: &unit_global_subs,
                imported_before: true,
            };
            let is_operator = matches!(
                name.split_once(":<").map(|(category, _)| category),
                Some("prefix" | "postfix" | "infix" | "circumfix" | "postcircumfix")
            );
            self.import_routine_family(&ctx, &name, &tags, is_operator, &package);
        }
    }
}
