//! The type and term names a loaded module exports, read from the module
//! itself instead of predicted from its source (#13441).
//!
//! The CHECK-time checks of a unit (`check_eval_param_type_constraints` and
//! the undeclared-name scans) need the names a `use` imports before the unit
//! runs. A module the parser loaded at parse time (ADR-17558), or that an
//! `EVAL`'s pre-run loaded, has registered its export stashes by then: what a
//! `use` of it imports is known, including names no source scan can see (a
//! symbol bound into `EXPORT::DEFAULT` by code) and excluding declarations the
//! module does not export.

use super::*;

impl Interpreter {
    /// The sigilless names (types, constants, enum values, terms) `module`
    /// exports under the tags a `use` with `tags` imports, spelled as the
    /// export stash spells them; `None` when the module is not loaded, so its
    /// exports are not known yet.
    ///
    /// A `use` with no tags imports `DEFAULT`, one with tags imports those;
    /// `MANDATORY` always comes, and `:ALL` takes everything (the same rule
    /// as [`Self::module_exported_routine_names`]).
    // Cost: O(v), v = the module's exported symbols.
    pub(crate) fn loaded_module_export_terms(
        &self,
        module: &str,
        tags: &[String],
    ) -> Option<Vec<String>> {
        let (module, _) = Self::split_dist_selectors(module);
        if !self.is_module_loaded(module) {
            return None;
        }
        let admits = |declared: &HashSet<String>| {
            declared.contains("MANDATORY")
                || if tags.is_empty() {
                    declared.contains("DEFAULT")
                } else {
                    tags.iter()
                        .any(|tag| tag == "ALL" || declared.contains(tag.as_str()))
                }
        };
        let names: Vec<String> = self
            .module
            .world
            .exported_vars
            .read()
            .get(module)
            .into_iter()
            .flat_map(|vars| vars.iter())
            .filter(|(_, declared)| admits(declared))
            .map(|(name, _)| name.clone())
            .collect();
        Some(
            names
                .iter()
                .map(|name| self.exported_var_stash_key(module, name))
                .filter(|key| !key.starts_with(['$', '@', '%', '&']))
                .collect(),
        )
    }

    /// The names a `sub EXPORT` hook module's `use` imports, when an `EVAL`'s
    /// pre-run already ran the hook (`run_eval_hook_uses`): the keys of every
    /// map the hook returned for this module (`eval_hook_results`, by any
    /// arguments), sigil stripped, plus what its export stashes give under
    /// `tags`. `None` when the pre-run did not run this module's hook, so its
    /// import set is still unknown (#13441).
    // Cost: O(r + k + v), r = recorded hook runs, k = their keys, v = the
    // module's exported symbols.
    pub(crate) fn preran_hook_import_names(
        &self,
        module: &str,
        tags: &[String],
    ) -> Option<Vec<String>> {
        let (module, _) = Self::split_dist_selectors(module);
        let mut out = Vec::new();
        let mut found = false;
        for (key, (map, _)) in &self.module.eval_hook_results {
            let ours = key
                .strip_prefix(module)
                .is_some_and(|rest| rest.is_empty() || rest.starts_with('\u{1f}'));
            if ours {
                found = true;
                Self::hook_map_keys(map, &mut out);
            }
        }
        if !found {
            return None;
        }
        out.extend(
            self.loaded_module_export_terms(module, tags)
                .unwrap_or_default(),
        );
        Some(out)
    }

    /// The sigil-stripped keys of a hook's returned map, walking the shapes
    /// `install_export_map` installs from (a Hash, an Array of them, a stash).
    // Cost: O(k), k = keys.
    fn hook_map_keys(map: &Value, out: &mut Vec<String>) {
        match map.view() {
            ValueView::Hash(gc) => out.extend(
                gc.map
                    .keys()
                    .map(|k| k.trim_start_matches(['&', '$', '@', '%']).to_string()),
            ),
            ValueView::Array(items, ..) => {
                for item in items.iter() {
                    Self::hook_map_keys(item, out);
                }
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if crate::value::types::is_stash_class_name(&class_name.resolve()) => {
                if let Some(symbols) = attributes.as_map().get("symbols") {
                    Self::hook_map_keys(symbols, out);
                }
            }
            _ => {}
        }
    }
}
