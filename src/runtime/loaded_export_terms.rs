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
    /// Whether a loaded module may have brought in the term `name`: a key of an
    /// enum, a type, or an exported constant. Which module it is of is not
    /// asked.
    // Cost: O(m) hash probes, m = loaded modules that export something.
    pub(crate) fn loaded_modules_have_term(&self, name: &str) -> bool {
        self.module.module_toplevel.enum_keys.read().contains_name(name)
            || self.has_type(name)
            || self
                .module
                .world
                .exported_vars
                .read()
                .values()
                .any(|vars| vars.contains_key(name))
    }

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
        if !self.module.is_module_loaded(module) {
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
        // `enum A::B is export` / `class A::B is export` is imported under
        // its last name segment, `B`, as Rakudo's `is export` installs it; the
        // stash key keeps the declared (qualified) spelling, so the short name
        // is added beside it.
        let mut out = Vec::with_capacity(names.len());
        for key in names
            .iter()
            .map(|name| self.exported_var_stash_key(module, name))
            .filter(|key| !key.starts_with(['$', '@', '%', '&']))
        {
            if let Some((_, short)) = crate::qualified::split_qualified(Symbol::intern(&key))
                && self.has_type_direct(&key)
            {
                out.push(short.resolve().to_string());
            }
            out.push(key);
        }
        Some(out)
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
                hook_map_keys(map, &mut out);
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

    /// The routine names (`&` stripped) the maps a `sub EXPORT` hook of
    /// `module` returned for the parse-time load of the `use` at parse site
    /// `site` bind: names the hook computed (`"&infix:<$n>"`) included, which
    /// no source scan can see (#21118). Empty for site `0` or no recorded map.
    // Cost: O(m + k), m = maps recorded for the site, k = their keys.
    pub(crate) fn parse_time_hook_routine_names(&self, module: &str, site: u32) -> Vec<String> {
        self.parse_time_hook_keys(module, site)
            .iter()
            .filter_map(|key| key.strip_prefix('&'))
            .filter(|name| !name.is_empty())
            .map(str::to_string)
            .collect()
    }

    /// The keys, as written, of the maps a `sub EXPORT` hook of `module`
    /// returned for the parse-time load of the `use` at parse site `site`
    /// (see [`Self::parse_time_hook_routine_names`]). Empty for site `0` or
    /// no recorded map.
    // Cost: O(r + k), r = the recorded maps, k = their keys.
    pub(crate) fn parse_time_hook_keys(&self, module: &str, site: u32) -> Vec<String> {
        if site == 0 {
            return Vec::new();
        }
        let key = crate::runtime::runtime_module_export_sub::parse_time_hook_key(module, &[], site);
        let mut keys = Vec::new();
        for map in self
            .module
            .parse_time_hook_fact_maps
            .get(&key)
            .into_iter()
            .flatten()
        {
            raw_hook_map_keys(map, &mut keys);
        }
        keys
    }

    /// The `Routine.prec` hash of the routine the maps a `sub EXPORT` hook of
    /// `module` returned for the `use` at parse site `site` bind under
    /// `&name`: the hook's own routine, which a lexical `sub` inside the hook
    /// is and no registry lookup finds. `None` when no map binds a routine
    /// with a declared precedence there.
    // Cost: O(r + k), r = the recorded maps, k = their keys.
    pub(crate) fn parse_time_hook_op_prec(
        &mut self,
        module: &str,
        site: u32,
        name: &str,
    ) -> Option<crate::op_prec::OpPrec> {
        if site == 0 {
            return None;
        }
        let key = crate::runtime::runtime_module_export_sub::parse_time_hook_key(module, &[], site);
        let wanted = format!("&{name}");
        let value = self
            .module
            .parse_time_hook_fact_maps
            .get(&key)
            .into_iter()
            .flatten()
            .find_map(|map| hook_map_value(map, &wanted))?;
        let ValueView::Sub(data) = value.view() else {
            return None;
        };
        self.declared_op_prec(data.package, data.name, Some(&data.routine_cell))
    }

    /// The value the unit's parse-time imports bind to `name` (`&describe`):
    /// what a top-level `use` imported at parse time, the latest import of the
    /// name winning, else what a `sub EXPORT` hook returned for a parse-time
    /// load (its import runs with the unit).
    // Cost: O(i + r + k), i = the parse-time imports, r = the recorded hook
    // maps, k = their keys.
    pub(crate) fn parse_time_import_value(&mut self, name: &str) -> Option<Value> {
        if let Some((_, value)) = self
            .module
            .parse_time_import_overlay
            .iter()
            .rev()
            .find(|(key, _)| key.as_str() == name)
        {
            return Some(value.clone());
        }
        if let Some(value) = self
            .module
            .parse_time_hook_fact_maps
            .values()
            .flatten()
            .find_map(|map| hook_map_value(map, name))
        {
            return Some(value);
        }
        // A routine a loaded module exports with `is export`, whose import
        // runs with the unit.
        // TODO: answer from the module the unit's `use` named, once the parse
        // records which module each imported name came from; a name two
        // loaded modules export answers either's.
        let bare = name.strip_prefix('&')?;
        let module = {
            let exported = self.module.world.exported_subs.read();
            exported
                .iter()
                .find(|(_, subs)| subs.iter().any(|(sub, _)| sub == bare))
                .map(|(module, _)| module.clone())
        }?;
        // As the module's `EXPORT::<tag>` stash answers it.
        let fq = crate::qualified::qualified(Symbol::intern(&module), Symbol::intern(bare));
        [
            self.resolve_code_var(fq.as_str()),
            self.export_alias_code_value(&module, bare),
        ]
        .into_iter()
        .find(|code| !code.is_nil())
    }
}

/// The value a hook's returned map binds under `key`, walking the shapes
/// [`raw_hook_map_keys`] walks.
// Cost: O(m), m = the maps nested in `map`.
fn hook_map_value(map: &Value, key: &str) -> Option<Value> {
    match map.view() {
        ValueView::Hash(gc) => gc.map.get(key).cloned(),
        ValueView::Array(items, ..) => items.iter().find_map(|item| hook_map_value(item, key)),
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if crate::value::types::is_stash_class_name(class_name.as_str()) => attributes
            .as_map()
            .get(crate::sym!("symbols"))
            .and_then(|symbols| hook_map_value(symbols, key)),
        _ => None,
    }
}

/// The sigil-stripped keys of a hook's returned map (see
/// [`raw_hook_map_keys`]).
// Cost: O(k), k = keys.
fn hook_map_keys(map: &Value, out: &mut Vec<String>) {
    let mut raw = Vec::new();
    raw_hook_map_keys(map, &mut raw);
    out.extend(
        raw.iter()
            .map(|k| k.trim_start_matches(['&', '$', '@', '%']).to_string()),
    );
}

/// The keys of a hook's returned map as written, walking the shapes
/// `install_export_map` installs from (a Hash, an Array of them, a stash).
// Cost: O(k), k = keys.
fn raw_hook_map_keys(map: &Value, out: &mut Vec<String>) {
    match map.view() {
        ValueView::Hash(gc) => out.extend(gc.map.keys().map(|k| k.to_string())),
        ValueView::Array(items, ..) => {
            for item in items.iter() {
                raw_hook_map_keys(item, out);
            }
        }
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } if crate::value::types::is_stash_class_name(class_name.as_str()) => {
            if let Some(symbols) = attributes.as_map().get(crate::sym!("symbols")) {
                raw_hook_map_keys(symbols, out);
            }
        }
        _ => {}
    }
}
