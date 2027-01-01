//! `is export` for routines: the `EXPORT::<TAG>::name` aliases a sub or a
//! multi family gets in the routine registry, and the export-tag tables
//! `import_module` reads back.
//!
//! A multi family is exported candidate by candidate as each one is installed
//! (#11761): once a family's tags are recorded, a later candidate aliases only
//! its own keys, so exporting a family of c candidates costs O(c) alias inserts
//! instead of re-aliasing the whole family on every arrival.

use super::*;

/// Record `tags` as exports of `name` in `table[key]`. A family's later
/// candidates re-record tags that are already there, so check before taking
/// the copy-on-write table: `cow_table_mut` copies a shared table whole.
// Cost: O(t), t = tags, when every tag is recorded already; otherwise O(t)
// plus a copy of `table` when it is shared.
fn record_export_tags(
    table: &mut std::sync::Arc<super::module_state::ExportTagTable>,
    key: &str,
    name: &str,
    tags: &[String],
) {
    let recorded = table.get(key).and_then(|exports| exports.get(name));
    if recorded.is_some_and(|recorded| tags.iter().all(|tag| recorded.contains(tag))) {
        return;
    }
    // The package's row is usually there already: probe before `entry`,
    // which would allocate an owned key just to drop it.
    let table = crate::runtime::cow_table_mut(table);
    if !table.contains_key(key) {
        table.insert(key.to_string(), Default::default());
    }
    let Some(row) = table.get_mut(key) else {
        return;
    };
    let entry = row.entry(name.to_string()).or_default();
    for tag in tags {
        if !entry.contains(tag) {
            entry.insert(tag.clone());
        }
    }
}

/// Whether `tags` are all recorded for `name` in `table[key]`.
// Cost: O(t), t = tags.
fn tags_recorded(
    table: &super::module_state::ExportTagTable,
    key: &str,
    name: &str,
    tags: &[String],
) -> bool {
    table
        .get(key)
        .and_then(|exports| exports.get(name))
        .is_some_and(|recorded| tags.iter().all(|tag| recorded.contains(tag)))
}

/// The spellings an exported routine is aliased under, as the qualifying
/// package (`None` for the bare spelling) and the tag of a key
/// `[<package>::]EXPORT::<TAG>::<name>[/<suffix>]`: the bare one, `package`'s
/// and, when a different module is being loaded, the `owner`'s, for each of
/// `tags` and for `ALL`.
// Cost: O(t), t = tags.
fn export_alias_spellings<'a>(
    package: &'a str,
    owner: Option<&'a str>,
    tags: &'a [String],
) -> Vec<(Option<&'a str>, &'a str)> {
    let all = (!tags.iter().any(|tag| tag == "ALL")).then_some("ALL");
    let tags = tags.iter().map(String::as_str).chain(all);
    tags.flat_map(|tag| {
        [Some(None), Some(Some(package)), owner.map(Some)]
            .into_iter()
            .flatten()
            .map(move |qualifier| (qualifier, tag))
    })
    .collect()
}

impl Interpreter {
    pub(crate) fn register_exported_sub(
        &mut self,
        package: String,
        name: String,
        tags: Vec<String>,
    ) {
        self.register_exported_sub_inner(&package, &name, &tags, None);
    }

    /// [`Self::register_exported_sub`] for a `multi` candidate that was just
    /// installed under `new_keys`. When every tag is already recorded for the
    /// family, every earlier candidate was aliased when it arrived, so only
    /// `new_keys` need aliases: O(k) instead of a registry scan that re-aliases
    /// the whole family (#11761). Otherwise (first export of the family, a new
    /// tag) it aliases the whole family, listed from the interned-name family
    /// index rather than a registry scan.
    // Cost: O(t·k) once the family's tags are recorded, t = tags, k = new keys;
    // otherwise O(t·c + n), c = family candidates, n = interned names spelled
    // like one of them (plus the index's amortized O(1) per newly interned name).
    pub(crate) fn register_exported_multi_candidates(
        &mut self,
        package: &str,
        name: &str,
        tags: &[String],
        new_keys: &[Symbol],
    ) {
        self.register_exported_sub_inner(package, name, tags, Some(new_keys));
    }


    /// Insert the export aliases of `candidates` — each a `/<suffix>` of a
    /// multi candidate's registry key (`None` for a plain sub) and its def —
    /// under every one of `spellings` (see [`export_alias_spellings`]),
    /// keeping an alias that already exists.
    ///
    /// The keys are built in one reused buffer and installed under a single
    /// registry write, and only when one of them is new. Every alias of one
    /// candidate shares the `::name[/suffix]` tail its base name is read from,
    /// so one representative key per candidate evicts them all from the
    /// base-name index.
    // Cost: O(s·c), s = spellings, c = candidates.
    fn install_export_aliases(
        &mut self,
        spellings: &[(Option<&str>, &str)],
        name: &str,
        candidates: &[(Option<&str>, Arc<FunctionDef>)],
    ) {
        let mut buf = String::with_capacity(96);
        let mut planned: Vec<(Symbol, usize)> =
            Vec::with_capacity(spellings.len() * candidates.len());
        for (idx, (suffix, _)) in candidates.iter().enumerate() {
            for (qualifier, tag) in spellings {
                buf.clear();
                if let Some(qualifier) = qualifier {
                    buf.push_str(qualifier);
                    buf.push_str("::");
                }
                buf.push_str("EXPORT::");
                buf.push_str(tag);
                buf.push_str("::");
                buf.push_str(name);
                if let Some(suffix) = suffix {
                    buf.push('/');
                    buf.push_str(suffix);
                }
                planned.push((Symbol::intern(&buf), idx));
            }
        }
        {
            let registry = self.types.routines();
            planned.retain(|(key, _)| registry.functions.get(key).is_none());
        }
        if planned.is_empty() {
            return;
        }
        {
            let mut registry = self.types.routines_mut();
            let functions = registry.functions_mut();
            for (key, idx) in &planned {
                functions
                    .entry(*key)
                    .or_insert_with(|| candidates[*idx].1.clone());
            }
        }
        let mut last = usize::MAX;
        self.invalidate_fn_resolution_for_keys(
            planned
                .iter()
                .filter(|(_, idx)| std::mem::replace(&mut last, *idx) != *idx)
                .map(|(key, _)| *key),
        );
    }


    fn register_exported_sub_inner(
        &mut self,
        package: &str,
        name: &str,
        tags: &[String],
        new_keys: Option<&[Symbol]>,
    ) {
        static DEFAULT_TAGS: std::sync::LazyLock<[String; 1]> =
            std::sync::LazyLock::new(|| ["DEFAULT".to_string()]);
        let tags = if tags.is_empty() {
            &DEFAULT_TAGS[..]
        } else {
            tags
        };
        let recorded = self.module.export_tags_recorded(package, name, tags);
        // Register EXPORT namespace aliases so that EXPORT::TAG::name and
        // Package::EXPORT::TAG::name resolve via normal function lookup.
        let fq_sym = crate::qualified::qualified_text(package, name);
        // The family reads below see a deferred registration under the same
        // base name only once it is registered (ADR-21203, #21652).
        self.materialize_pending_base(crate::runtime::function_table_pending::pending_base_of(
            fq_sym,
        ));
        // Hoist the clone to a `let` so the read guard drops before the
        // registry_mut writes below (read->write on the same lock deadlocks).
        let def = self.types.routines().functions.get(&fq_sym).cloned();
        // Multi candidates are stored under an arity-qualified key, so there
        // is no exact `package::name` entry to use for the EXPORT aliases.
        // Snapshot that family before taking mutable registry access. These
        // aliases also let imports recover a family when a distribution's
        // `unit module` name differs from its provided module path.
        let candidates: Vec<(Option<&'static str>, Arc<FunctionDef>)> = if let Some(def) = def {
            vec![(None, def)]
        } else {
            // Once the family's tags are recorded, every earlier candidate was
            // aliased when it arrived and only `new_keys` are new. Otherwise
            // (the family's first export, or a new tag) list the whole family
            // from the interned-name family index, a superset of its registry
            // keys: neither a registry scan nor the base-name index, which
            // every registration in between evicts (#11761).
            let family = fq_sym.as_str();
            let family_keys: std::borrow::Cow<'_, [Symbol]> = match new_keys {
                Some(new_keys) if recorded => new_keys.into(),
                // The index records qualified, sigil-less spellings only.
                _ if crate::qualified::is_qualified(fq_sym)
                    && !family.starts_with(['$', '@', '%', '&']) =>
                {
                    crate::qualified_tail_index::names_in_family(family).into()
                }
                _ => self
                    .types.routines()
                    .functions
                    .keys_all()
                    .copied()
                    .collect::<Vec<_>>()
                    .into(),
            };
            let registry = self.types.routines();
            family_keys
                .iter()
                .filter_map(|key| {
                    let suffix = key.as_str().strip_prefix(family)?.strip_prefix('/')?;
                    Some((Some(suffix), registry.functions.get(key)?.clone()))
                })
                .collect()
        };
        if !candidates.is_empty() {
            let owner = self
                .module
                .module_load_stack
                .last()
                .filter(|owner| owner.as_str() != package)
                .cloned();
            let spellings = export_alias_spellings(package, owner.as_deref(), tags);
            self.install_export_aliases(&spellings, name, &candidates);
        }
        if recorded {
            return;
        }
        self.record_export_metadata(package, name, tags);
    }

    /// Record `name` as exported under `tags` (already defaulted to
    /// `DEFAULT`) in every export table `import_module` and the stash reads
    /// consult, and declare the tags' `EXPORT` namespaces. A deferred
    /// registration (ADR-21203 §2.5 slice 2) records this when its
    /// declaration runs and installs the aliases when it materializes.
    // Cost: O(t), t = tags.
    pub(crate) fn record_export_metadata(&mut self, package: &str, name: &str, tags: &[String]) {
        // Mirror this export into the unit-module export table so that
        // `import_module` can validate tags for `unit module X` files whose
        // runtime package registration used "GLOBAL".
        if let Some(unit_mod) = self.module.declared_unit_module_here().cloned() {
            self.declare_export_namespaces(&unit_mod, tags);
            record_export_tags(
                &mut self.module.world.unit_module_exported_subs.write_guard(),
                &unit_mod,
                name,
                tags,
            );
        }
        // Attribute this export to the module currently being loaded (any kind:
        // unit, package-block, or bare-file). The `use MOD` tag-filter uses this
        // to hide only MOD's own exports, never a symbol MOD imported from a
        // transitively-`use`d module.
        if let Some(owner) = self.module.module_load_stack.last() {
            record_export_tags(&mut self.module.world.module_owned_exports.write_guard(), owner, name, tags);
        }
        // The module load stack names the requested compunit path. Keep a
        // second metadata entry under that path when the declared unit package
        // is different, so `use Lingua::EN::Numbers :short` can validate the
        // export even though the file says `unit module Numbers`.
        if self.module.declared_unit_module_here().is_some()
            && let Some(module) = self.module.module_load_stack.last().cloned()
        {
            self.declare_export_namespaces(&module, tags);
            record_export_tags(&mut self.module.world.exported_subs.write_guard(), &module, name, tags);
            // The unit-module table is read by the requested compunit path as
            // well (`import_module`), which is how a bodied `proto` of a
            // `unit module` named differently from its file is found.
            if module != unit_mod_name_for_path(self.module.declared_unit_module_here()) {
                record_export_tags(&mut self.module.world.unit_module_exported_subs.write_guard(), &module, name, tags);
            }
        }
        self.declare_export_namespaces(package, tags);
        record_export_tags(&mut self.module.world.exported_subs.write_guard(), package, name, tags);
    }

    /// Refresh the export aliases for a multi family after a later candidate
    /// is registered. An exported proto exports its candidates too, but the
    /// proto commonly appears before those candidates in a module body. The
    /// first export registration therefore cannot create the arity-qualified
    /// aliases until the candidates exist.
    ///
    /// `new_keys` are the registry keys the arriving candidate was installed
    /// under (empty when nothing new was installed); see
    /// [`Self::register_exported_multi_candidates`]. `exported_with` names the
    /// tags the caller has just exported this candidate under, in the current
    /// package (`Some(&[])` meaning `DEFAULT`): when they cover every tag the
    /// family is exported under, the candidate is aliased already.
    // Cost: O(t), t = the family's tags, when `exported_with` covers them;
    // otherwise that of `register_exported_multi_candidates`.
    pub(crate) fn refresh_exported_multi_family(
        &mut self,
        name: &str,
        new_keys: &[Symbol],
        exported_with: Option<&[String]>,
    ) {
        let package = self.current_package();
        let recorded = if crate::qualified::is_global_name(&package) {
            let module_owned_exports_r = self.module.world.module_owned_exports.read();
            self.module
                .module_load_stack
                .last()
                .and_then(|module| module_owned_exports_r.get(module))
                .and_then(|exports| exports.get(name))
                .cloned()
        } else {
            self.module
                .world
                .exported_subs
                .read()
                .get(&package)
                .and_then(|exports| exports.get(name))
                .cloned()
        };
        let tags: Option<Vec<String>> = match recorded {
            Some(recorded) => {
                if let Some(exported_with) = exported_with {
                    let covered = |tag: &String| match exported_with {
                        [] => tag == "DEFAULT",
                        tags => tags.contains(tag),
                    };
                    if recorded.iter().all(covered) {
                        return;
                    }
                }
                Some(recorded.iter().cloned().collect())
            }
            // A `multi` that extends an imported family is exported by its own
            // `is export` alone.
            None => {
                self.note_joined_family(self.current_package_sym(), name);
                None
            }
        };
        if let Some(tags) = tags {
            self.register_exported_multi_candidates(&package, name, &tags, new_keys);
        }
    }
}

/// The declared `unit module` name as plain text (empty when none).
fn unit_mod_name_for_path(unit_mod: Option<&String>) -> &str {
    unit_mod.map_or("", String::as_str)
}

impl crate::runtime::module_state::ModuleState {
    /// The family keys `install_export_aliases` would alias an export of
    /// `name` from `package` under (`EXPORT::<tag>::name`,
    /// `package::EXPORT::<tag>::name` and the loading module's spelling),
    /// without a candidate suffix. A deferred registration lists them so a
    /// key or stash question about those packages sees it (ADR-21203).
    // Cost: O(t), t = tags.
    pub(crate) fn export_alias_family_keys(
        &self,
        package: &str,
        name: &str,
        tags: &[String],
    ) -> Vec<Symbol> {
        let default_tags = ["DEFAULT".to_string()];
        let tags = if tags.is_empty() { &default_tags[..] } else { tags };
        let owner = self.module_load_stack
            .last()
            .map(String::as_str)
            .filter(|owner| *owner != package);
        // One reused buffer instead of a `format!` per spelling: this runs
        // for every deferred exported declaration of a cache-served module.
        let mut key = String::new();
        export_alias_spellings(package, owner, tags)
            .into_iter()
            .map(|(qualifier, tag)| {
                key.clear();
                if let Some(qualifier) = qualifier {
                    key.push_str(qualifier);
                    key.push_str("::");
                }
                key.push_str("EXPORT::");
                key.push_str(tag);
                key.push_str("::");
                key.push_str(name);
                Symbol::intern(&key)
            })
            .collect()
    }
}

impl crate::runtime::module_state::ModuleState {
    /// Whether `tags` are already recorded as exports of `name` in every table
    /// [`crate::runtime::Interpreter::register_exported_sub_inner`] records them in — i.e. whether an
    /// earlier registration already aliased the family under every tag, and
    /// recording them again would change nothing.
    // Cost: O(t), t = tags.
    pub(crate) fn export_tags_recorded(&self, package: &str, name: &str, tags: &[String]) -> bool {
        let module = self;
        let unit_mod = self.declared_unit_module_here();
        let loading = module.module_load_stack.last();
        tags_recorded(&module.world.exported_subs.read(), package, name, tags)
            && loading
                .is_none_or(|owner| tags_recorded(&module.world.module_owned_exports.read(), owner, name, tags))
            && unit_mod.is_none_or(|unit_mod| {
                tags_recorded(&module.world.unit_module_exported_subs.read(), unit_mod, name, tags)
                    && loading
                        .is_none_or(|owner| tags_recorded(&module.world.exported_subs.read(), owner, name, tags))
            })
    }
}
