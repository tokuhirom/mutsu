//! The bare type names a `use` gives its importer (#19906).
//!
//! A module's exported types are registered under their qualified name
//! (`TagOnly::Tagged`); the importing package reaches one by its bare name
//! through `package_type_aliases`. That alias is an import like any other: a
//! `use` copies only the types its tags select (`DEFAULT` with no tags,
//! `MANDATORY` always, everything under `:ALL`), and `need` copies none --
//! rakudo rejects `use M; Tagged` for a `class Tagged is export(:extra)`, and
//! `need M; Tagged` for any exported type.

use super::*;

impl Interpreter {
    /// Copy the bare-name aliases of the types `module` exports under `tags`
    /// into the importing package's alias table. `module`'s own alias entry
    /// (recorded when it loaded) holds the candidates; a type whose export
    /// tags are known and select none of `tags` is left out.
    // Cost: O(a * k), a = the module's alias entries, k = the export-table
    // keys probed per alias (at most three).
    pub(super) fn import_exported_type_aliases(&mut self, module: &str, tags: &[String]) {
        let admitted = self.exported_type_aliases(module, tags);
        if admitted.is_empty() {
            return;
        }
        let importer_package = self.import_target_package_for_load();
        let entry = crate::runtime::cow_table_mut(&mut self.types.package_type_aliases)
            .entry(importer_package)
            .or_default();
        for (short, qualified) in admitted {
            entry.entry(short).or_insert(qualified);
        }
    }

    /// The `(bare name, qualified name)` of each type `module` declared and
    /// exports under `tags`: what a `use` of it with those tags copies into
    /// its importer, and what the importer's parse reads from the loaded
    /// unit (ADR-17558 §2.2).
    // Cost: O(a * k), as [`Interpreter::import_exported_type_aliases`].
    pub(crate) fn exported_type_aliases(
        &self,
        module: &str,
        tags: &[String],
    ) -> Vec<(String, String)> {
        let Some(module_aliases) = self.types.package_type_aliases.get(module) else {
            return Vec::new();
        };
        let module_owned_types_r = self.module.world.module_owned_types.read();
        let exported = module_owned_types_r.get(module);
        let exported_vars_r = self.module.world.exported_vars.read();
        module_aliases
            .iter()
            .filter(|(short, qualified)| {
                // The module's own alias table also holds private types
                // and aliases it imported from dependencies. Copy only a
                // type this module declared and exported.
                exported.is_some_and(|types| types.exported.contains(*qualified))
                    && Self::export_tags_admit(
                        Self::type_export_tags(&exported_vars_r, module, short, qualified),
                        tags,
                    )
            })
            .map(|(short, qualified)| (short.clone(), qualified.clone()))
            .collect()
    }

    /// The tags `qualified` (bare name `short`) was exported under, read from
    /// the export table of `module`, of the package it was declared in, or of
    /// `GLOBAL` (a `unit`-less file's declarations run there); `None` when no
    /// table lists it.
    // Cost: O(1) expected: three hash probes, two lookups each.
    fn type_export_tags<'a>(
        exported_vars: &'a HashMap<String, HashMap<String, HashSet<String>>>,
        module: &str,
        short: &str,
        qualified: &str,
    ) -> Option<&'a HashSet<String>> {
        let declaring_package =
            crate::qualified::split_qualified(crate::qualified::known_symbol(qualified))
                .map(|(package, _)| package.as_str());
        [Some(module), declaring_package, Some("GLOBAL")]
            .into_iter()
            .flatten()
            .filter_map(|package| exported_vars.get(package))
            .find_map(|names| names.get(short).or_else(|| names.get(qualified)))
    }

    /// Whether an export declared under `declared` is imported by a `use`
    /// with `tags`. Unknown tags (`None`) admit, so a type whose export
    /// record this lookup cannot find keeps its alias.
    // Cost: O(t), t = tags.
    fn export_tags_admit(declared: Option<&HashSet<String>>, tags: &[String]) -> bool {
        let Some(declared) = declared else {
            return true;
        };
        declared.contains("MANDATORY")
            || if tags.is_empty() {
                declared.contains("DEFAULT")
            } else {
                tags.iter()
                    .any(|tag| tag.eq_ignore_ascii_case("ALL") || declared.contains(tag.as_str()))
            }
    }
}
