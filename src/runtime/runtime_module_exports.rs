use super::*;

impl Interpreter {
    /// Record a trait-modified routine value for an exported sub, so that
    /// `import_module` can restore the `&name` env binding with the role mixed in.
    /// Install an imported multi candidate under `target_key`, merging with
    /// candidates other modules already installed there: strip any `__mN`
    /// suffix to the base key, then walk base, `__m1`, `__m2`, ... and insert
    /// at the first vacant slot. A slot already holding this exact `Arc`
    /// (same-module re-import) makes the call a no-op.
    fn import_multi_candidate_merged(
        &mut self,
        target_key: &str,
        def: Arc<FunctionDef>,
    ) -> (Symbol, bool) {
        let base = match target_key.rfind("__m") {
            Some(pos)
                if pos + 3 < target_key.len()
                    && target_key[pos + 3..].chars().all(|c| c.is_ascii_digit()) =>
            {
                &target_key[..pos]
            }
            _ => target_key,
        };
        let mut registry = self.routines_mut();
        let funcs = registry.functions_mut();
        let mut idx = 0usize;
        loop {
            let key = if idx == 0 {
                base.to_string()
            } else {
                format!("{}__m{}", base, idx)
            };
            match funcs.entry(Symbol::intern(&key)) {
                std::collections::hash_map::Entry::Vacant(entry) => {
                    let key = *entry.key();
                    entry.insert(def);
                    return (key, true);
                }
                std::collections::hash_map::Entry::Occupied(entry) => {
                    if Arc::ptr_eq(entry.get(), &def) {
                        return (*entry.key(), false);
                    }
                }
            }
            idx += 1;
        }
    }

    /// `name`'s multi candidates registered under one of `source_packages`
    /// (keys `{pkg}::{name}/<suffix>`), each re-keyed as
    /// `{target_pkg}::{name}/<suffix>` for aliasing into another package.
    ///
    /// Reads only the keys sharing `name`'s base name, from the per-base-name
    /// key index, never the whole functions map (#9665).
    // Cost: O(k·p), k = registry keys sharing `name`'s base name, p = source packages, amortized:
    // a base name evicted since the index's last refill costs one O(r) pass, r = registered
    // functions, shared by every name evicted before it (`runtime::fn_keys_index`).
    fn multi_family_aliases(
        &mut self,
        source_packages: &[String],
        name: &str,
        target_pkg: &str,
    ) -> Vec<(String, Arc<FunctionDef>)> {
        let name_sym = Symbol::intern(name);
        let source_prefixes: Vec<Symbol> = source_packages
            .iter()
            .map(|pkg| crate::qualified::qualified(Symbol::intern(pkg), name_sym))
            .collect();
        let target = crate::qualified::qualified(Symbol::intern(target_pkg), name_sym);
        let keys = self.fn_keys_for_base(name);
        let registry = self.routines();
        keys.iter()
            .filter_map(|key| {
                let key_str = key.as_str();
                let suffix = source_prefixes
                    .iter()
                    .find_map(|prefix| key_str.strip_prefix(prefix.as_str())?.strip_prefix('/'))?;
                let def = registry.functions.get(key)?.clone();
                Some((format!("{}/{suffix}", target.as_str()), def))
            })
            .collect()
    }

    /// The export tag a package name denotes when it names a module's export
    /// stash: `EXPORT::DEFAULT` -> `DEFAULT`, `Foo::EXPORT::ALL` -> `ALL`.
    /// Any other package (including a deeper `EXPORT::A::B`) is not one.
    ///
    /// `pub(crate)`: also consulted by `vm_register_sub_ops.rs`, which is a
    /// different module tree, to implicitly export an `our sub`/`our multi
    /// sub` declared directly inside such a package (see
    /// `exec_register_sub_op`'s `SubScope::Our` branch).
    pub(crate) fn export_stash_tag(package: &str) -> Option<&str> {
        let tag = match package.strip_prefix("EXPORT::") {
            Some(tag) => tag,
            None => package.split_once("::EXPORT::")?.1,
        };
        (!tag.is_empty() && !crate::qualified::is_qualified_str(tag)).then_some(tag)
    }

    /// Publish a routine bound through an `OUR::` code stash entry.
    ///
    /// A binding such as `OUR::{'&trait_mod:<is>'} := &trait_mod:<is>` creates
    /// the code value in the package stash, but the normal name-based dispatcher
    /// still searches `Registry::functions`.  The RHS is a materialized routine,
    /// so copy the currently visible definitions (every candidate, for a multi)
    /// into the package's registry namespace as well. Keep those aliases in the
    /// persistent `our_scoped_functions` table: an import scope may otherwise
    /// remove the temporary `GLOBAL::` aliases installed while the binding's
    /// source module was loaded, making the stash entry callable but invisible
    /// to later users.
    ///
    /// When the binding lands in a module's own export stash — the re-export
    /// idiom `my package EXPORT::DEFAULT { OUR::{'&name'} := &name }`, which
    /// `JSON::Class` uses to re-export `JSON::Marshal`'s attribute traits — the
    /// stash contents ARE that module's export list, so the aliases go under the
    /// loading module's name and the routine is recorded as one of its exports.
    /// Without that, `use`-ing the re-exporting module imported nothing at all.
    pub(crate) fn register_our_code_alias(&mut self, name: &str, value: &Value) {
        let Some(name) = name.strip_prefix("&OUR::") else {
            return;
        };
        let current_pkg = self.current_package();
        self.register_package_code_alias(current_pkg, name, value);
    }

    /// [`Self::register_our_code_alias`] for an explicitly named package:
    /// `current_pkg` is the package whose stash receives the `&name` entry
    /// (the current one for `OUR::`, the named one for `Foo::{'&name'}`).
    pub(crate) fn register_package_code_alias(
        &mut self,
        current_pkg: String,
        name: &str,
        value: &Value,
    ) {
        let ValueView::Sub(data) = value.view() else {
            return;
        };
        let is_multi = data.env.contains_key("__mutsu_multi_dispatch_candidates");
        if name.is_empty() {
            return;
        }
        // `module_load_stack` names the compunit being loaded, which is the
        // namespace `import_module` reads an export back out of.
        let export_target = match (
            Self::export_stash_tag(&current_pkg),
            self.module.module_load_stack.last(),
        ) {
            (Some(tag), Some(module)) => Some((module.clone(), tag.to_string())),
            _ => None,
        };
        if !is_multi && export_target.is_none() {
            return;
        }
        let target_pkg = match &export_target {
            Some((module, _)) => module.clone(),
            None => current_pkg,
        };

        let source_packages = self.bare_name_packages();
        let entries: Vec<(String, Arc<FunctionDef>)> = if is_multi {
            // Both the candidate list and the family's keys come from the
            // per-base-name key index, so re-aliasing costs the family's size
            // rather than a walk of every registered function (#9665).
            let candidates: HashSet<*const FunctionDef> = self
                .resolve_all_multi_candidates_indexed(name)
                .iter()
                .map(Arc::as_ptr)
                .collect();
            if candidates.is_empty() {
                return;
            }
            let mut entries = self.multi_family_aliases(&source_packages, name, &target_pkg);
            entries.retain(|(_, def)| candidates.contains(&Arc::as_ptr(def)));
            entries
        } else {
            // A single routine has one registry entry, under whichever
            // enclosing package the binding's source resolved in.
            source_packages
                .iter()
                .find_map(|pkg| {
                    let def = self
                        .routines()
                        .functions
                        .get(&Symbol::intern(
                            crate::qualified::qualified_text(pkg, name).as_str(),
                        ))?
                        .clone();
                    Some(vec![(
                        crate::qualified::qualified_text(&target_pkg, name)
                            .as_str()
                            .to_string(),
                        def,
                    )])
                })
                .unwrap_or_default()
        };

        let mut installed = Vec::with_capacity(entries.len());
        for (target_key, def) in entries {
            let installed_key = if target_key.contains('/') {
                self.import_multi_candidate_merged(&target_key, def.clone())
                    .0
            } else {
                let key = Symbol::intern(&target_key);
                self.routines_mut().functions_mut().insert(key, def.clone());
                key
            };
            std::sync::Arc::make_mut(&mut self.routines_mut().our_scoped_functions)
                .insert(installed_key, def);
            crate::runtime::cow_table_mut(
                &mut self.module.world.module_registered_functions.write_guard(),
            )
            .insert(installed_key);
            installed.push(installed_key);
        }
        if !installed.is_empty() {
            // Every write above went into `Registry::functions` under exactly
            // these keys, so only their base name's index entry is evicted:
            // the wholesale form dropped the whole index and made the next
            // binding in a `BEGIN for ... { EXPORT::DEFAULT::{$_} = ... }`
            // loop rebuild it from a full registry scan.
            self.invalidate_fn_resolution_for_keys(installed);
            if let Some((module, tag)) = export_target {
                self.register_exported_sub(module, name.to_string(), vec![tag]);
            }
        }
    }

    /// Publish a symbol bound through the `OUR::` pseudo-stash.
    ///
    /// `OUR::` names the CURRENT package's own symbol table, so `OUR::<&f> :=
    /// ...` inside `package Foo { }` binds `Foo::f` -- the same slot `our &f
    /// := ...` writes, and the one `Foo::f()` calls. mutsu stored the binding
    /// under the literal env key `&OUR::f` instead, which read back only
    /// through the identical spelling: `Foo::f()` answered "Could not find
    /// symbol '&f' in 'Foo'" and the scalar form `OUR::<$x> := 1` was simply
    /// lost, because `our_pseudo_var_read` resolves a read against the current
    /// package and so never looked where the write had landed.
    ///
    /// The case that matters in practice is the generated-export idiom, where
    /// the enclosing package is a module's export stash:
    ///
    /// ```raku
    /// my package EXPORT::DEFAULT {
    ///     for @tags -> $tag {
    ///         OUR::{'&' ~ $tag} := sub (*@inners) { do-regular-tag($tag, @inners) }
    ///     }
    /// }
    /// ```
    ///
    /// That is how `Air::Functional` exports one sub per HTML tag (`h3`, `p`,
    /// `article`, ...), and none of them existed under mutsu. It cannot go
    /// through [`Self::register_our_code_alias`], which aliases an *existing*
    /// named routine by copying its `FunctionDef`: these are fresh closures
    /// over the loop variable, so there is no `FunctionDef` to find and the
    /// captured `$tag` is exactly what must be preserved. The closure value
    /// itself is published instead, as the module's exported symbol -- the
    /// same representation an `our &f is export = sub { ... }` already uses.
    pub(crate) fn publish_our_pseudo_stash_symbol(&mut self, name: &str, value: &Value) {
        // The compiler's pseudo-var spelling: a scalar arrives sigil-less
        // (`OUR::x`), every other sigil leads (`&OUR::f`, `@OUR::a`, `%OUR::h`).
        let (sigil, rest) = match name.as_bytes().first() {
            Some(b'&' | b'@' | b'%') => (&name[..1], &name[1..]),
            _ => ("", name),
        };
        let Some(bare) = rest.strip_prefix("OUR::") else {
            return;
        };
        let package = self.current_package();
        self.publish_package_stash_symbol(package, sigil, bare, value);
    }

    /// [`Self::publish_our_pseudo_stash_symbol`] for an explicitly named
    /// package: binds `{sigil}{package}::{bare}` and, when `package` is an
    /// `EXPORT::<tag>` stash of the module being loaded, records the export.
    pub(crate) fn publish_package_stash_symbol(
        &mut self,
        package: String,
        sigil: &str,
        bare: &str,
        value: &Value,
    ) {
        // A nested name is a package path, not a symbol of THIS package.
        if bare.is_empty() || crate::qualified::is_qualified_str(bare) {
            return;
        }
        // `OUR::<DEFAULT> := Pkg` inside a module's `EXPORT` package makes the
        // whole symbol table of `Pkg` the export list of that tag.
        if sigil.is_empty()
            && (package == "EXPORT" || package.ends_with("::EXPORT"))
            && let ValueView::Package(source) = value.view()
        {
            let source = source.resolve();
            // An export stash handed on by an import (`use Inner :EXPORT`
            // binds `Outer::EXPORT::DEFAULT := Inner::EXPORT::DEFAULT`) is
            // the importer's ordinary stash pointer, not a package to expand.
            if !crate::qualified::is_qualified_str(&source) || !source.contains("::EXPORT") {
                self.reexport_package_as_tag(&package, bare, &source);
                return;
            }
        }
        let qualified =
            if crate::qualified::is_global_package(crate::qualified::known_symbol(&package)) {
                format!("{sigil}{bare}")
            } else {
                format!("{sigil}{package}::{bare}")
            };
        // `our_vars` is the durable package store a qualified read consults
        // after the declaring block's env entry is gone; `env` serves the
        // reads that happen while it is still live.
        self.set_our_var(qualified.clone(), value.clone());
        self.env_mut().insert(qualified, value.clone());
        let Some(tag) = Self::export_stash_tag(&package).map(str::to_string) else {
            return;
        };
        let Some(module) = self.module.module_load_stack.last().cloned() else {
            return;
        };
        // `exported_var_value` reads the sigil-leading spelling, so the
        // module-qualified key is `&Mod::f`, not `Mod::&f`. The `env` entry
        // is dropped when the module's scope is restored after loading, so
        // the value also goes to the durable `our_vars` store that
        // `exported_var_value` falls back to; without it an import found the
        // symbol only when its name happened to resolve through the routine
        // registry, and a `:SYMBOL`-renamed export was never imported.
        let module_key = format!("{sigil}{module}::{bare}");
        self.set_our_var(module_key.clone(), value.clone());
        self.env_mut().insert(module_key, value.clone());
        self.register_exported_var(module, format!("{sigil}{bare}"), vec![tag]);
    }

    /// Export every symbol of the package `source` under `tag` of the module
    /// being loaded (`OUR::<DEFAULT> := Pkg` in `my package EXPORT`).
    // Cost: O(s), s = the symbols in `source`'s stash.
    fn reexport_package_as_tag(&mut self, export_package: &str, tag: &str, source: &str) {
        let stash = self.package_stash_value(source);
        let symbols = match stash.view() {
            ValueView::Instance { attributes, .. } => attributes.as_map().get("symbols").cloned(),
            _ => None,
        };
        let Some(symbols) = symbols else {
            return;
        };
        let entries: Vec<(String, Value)> = match symbols.view() {
            ValueView::Hash(map) => map
                .iter()
                .map(|(k, v)| (k.to_string(), v.clone()))
                .collect(),
            _ => return,
        };
        let target = crate::qualified::qualified_text(export_package, tag)
            .as_str()
            .to_string();
        for (key, value) in entries {
            let (sigil, bare) = match key.as_bytes().first() {
                Some(b'&' | b'@' | b'%' | b'$') => (&key[..1], &key[1..]),
                _ => ("", key.as_str()),
            };
            let sigil = if sigil == "$" { "" } else { sigil };
            self.publish_package_stash_symbol(target.clone(), sigil, bare, &value);
        }
    }

    /// Register a value assigned directly into an `EXPORT::<tag>` stash.
    ///
    /// Modules such as Interval use `BEGIN EXPORT::refine::<DateTime> :=
    /// Interval` rather than an `is export` declaration.  The assignment
    /// creates the stash entry, but the import table still needs the module's
    /// exported-variable metadata and a durable module-qualified value.
    pub(crate) fn register_manual_export_var(&mut self, target: &str, value: &Value) {
        let Some((tag, name)) = (if let Some(rest) = target.strip_prefix("EXPORT::") {
            crate::qualified::split_first(crate::qualified::known_symbol(rest))
        } else if let Some((_, rest)) = target.split_once("::EXPORT::") {
            crate::qualified::split_first(crate::qualified::known_symbol(rest))
        } else {
            None
        }) else {
            return;
        };
        if tag.is_empty()
            || name.is_empty()
            || crate::qualified::is_qualified_str(tag)
            || crate::qualified::is_qualified_str(name)
        {
            return;
        }
        let Some(module) = self.module.module_load_stack.last().cloned() else {
            return;
        };
        self.env_mut().insert(
            crate::qualified::qualified_text(&module, name)
                .as_str()
                .to_string(),
            value.clone(),
        );
        self.register_exported_var(module, name.to_string(), vec![tag.to_string()]);
    }

    /// Companion to [`Self::register_our_code_alias`] for the plainer half of
    /// the same "manual EXPORT stash" idiom: an ordinary `our sub`/
    /// `our multi sub` declared directly inside `my package EXPORT::<tag>
    /// { ... }`, rather than an `OUR::{'&name'} := &name` re-export binding.
    /// `exec_register_sub_op` calls this right after installing such a sub,
    /// passing the bare name it registered under `current_package()` (e.g.
    /// `EXPORT::DEFAULT::infix:<< ip== >>` for `Net::IP::Parse`).
    ///
    /// A no-op unless `current_package()` actually names an export stash and
    /// a module is currently loading — the common case of an `our sub`
    /// declared in some other nested package.
    ///
    /// `import_module` resolves an export by looking up `{module}::{name}`
    /// (see its `source_single`), where `module` is the name on
    /// `module_load_stack` — never the literal `EXPORT::<tag>` package the
    /// sub was actually registered under. So, like `register_our_code_alias`,
    /// this aliases the installed definition(s) to that key before recording
    /// the export; skipping the alias would leave `register_exported_sub`'s
    /// own registry lookup (keyed the same way) empty-handed too.
    pub(crate) fn export_implicit_stash_sub(&mut self, resolved_name: &str, multi: bool) {
        let current_pkg = self.current_package();
        let Some(tag) = Self::export_stash_tag(&current_pkg) else {
            return;
        };
        let tag = tag.to_string();
        let Some(module) = self.module.module_load_stack.last().cloned() else {
            return;
        };
        let entries: Vec<(String, Arc<FunctionDef>)> = if multi {
            self.multi_family_aliases(std::slice::from_ref(&current_pkg), resolved_name, &module)
        } else {
            let source_single = crate::qualified::qualified_text(&current_pkg, resolved_name)
                .as_str()
                .to_string();
            self.routines()
                .functions
                .get(&Symbol::intern(&source_single))
                .cloned()
                .map(|def| {
                    vec![(
                        crate::qualified::qualified_text(&module, resolved_name)
                            .as_str()
                            .to_string(),
                        def,
                    )]
                })
                .unwrap_or_default()
        };
        if entries.is_empty() {
            return;
        }
        let mut installed = Vec::with_capacity(entries.len());
        for (target_key, def) in entries {
            let installed_key = if target_key.contains('/') {
                self.import_multi_candidate_merged(&target_key, def.clone())
                    .0
            } else {
                let key = Symbol::intern(&target_key);
                self.routines_mut()
                    .functions_mut()
                    .entry(key)
                    .or_insert_with(|| def.clone());
                key
            };
            std::sync::Arc::make_mut(&mut self.routines_mut().our_scoped_functions)
                .insert(installed_key, def);
            crate::runtime::cow_table_mut(
                &mut self.module.world.module_registered_functions.write_guard(),
            )
            .insert(installed_key);
            installed.push(installed_key);
        }
        self.invalidate_fn_resolution_for_keys(installed);
        self.register_exported_sub(module, resolved_name.to_string(), vec![tag]);
    }

    /// [`Self::export_implicit_stash_sub`] for an `our proto sub name(...)
    /// {*}` declared directly inside a module's own `my package
    /// EXPORT::<tag> { ... }` block — the only legal way to put a multi
    /// family into an export stash this way, since raku rejects `our multi
    /// sub` outright ("Cannot use 'our' with individual multi candidates.
    /// Please declare an our-scoped proto instead").
    ///
    /// The proto itself lives in `Registry::proto_functions`, not
    /// `functions`, so it needs its own alias here before delegating to
    /// `export_implicit_stash_sub` for the candidate family. The proto
    /// commonly precedes its `multi sub` candidates, and those candidates are
    /// not themselves `our`-scoped (so `exec_register_sub_op` cannot reach
    /// them via its `SubScope::Our` branch) — `exec_register_sub_op` instead
    /// calls this again as each bare candidate registers, once it recognises
    /// (via [`Self::is_our_scoped_proto`]) that the proto already put the
    /// family in this stash's export list. `export_implicit_stash_sub`
    /// already tolerates being called before any candidate exists.
    pub(crate) fn export_implicit_stash_proto(&mut self, name: &str) {
        let current_pkg = self.current_package();
        if Self::export_stash_tag(&current_pkg).is_none() {
            return;
        }
        let Some(module) = self.module.module_load_stack.last().cloned() else {
            return;
        };
        let name_sym = Symbol::intern(name);
        let proto_key = crate::qualified::qualified(Symbol::intern(&current_pkg), name_sym);
        // Hoist the clone to a `let` so the read guard drops before the
        // registry_mut write below (read->write on the same lock deadlocks).
        let proto_def = self.routines().proto_functions.get(&proto_key).cloned();
        if let Some(def) = proto_def {
            let target = crate::qualified::qualified(Symbol::intern(&module), name_sym);
            self.routines_mut()
                .proto_functions_mut()
                .entry(target)
                .or_insert(def);
        }
        self.export_implicit_stash_sub(name, true);
    }

    /// Whether `name`'s `proto` in the current package was declared
    /// `our`-scoped (see `register_proto_decl`'s `mark_our_scoped_package_item`
    /// call). `pub(crate)`: consulted by `vm_register_sub_ops.rs`, a
    /// different module tree, so a later bare `multi sub` candidate can tell
    /// whether its proto already made this name part of an export stash's
    /// list (see [`Self::export_implicit_stash_proto`]).
    pub(crate) fn is_our_scoped_proto(&self, name: &str) -> bool {
        let fq_name = crate::qualified::qualified(
            Symbol::intern(&self.current_package()),
            Symbol::intern(name),
        );
        let fq_name = fq_name.as_str();
        self.routines().proto_subs_contains(fq_name)
            && self.types.our_scoped_package_items.contains(fq_name)
    }

    /// Hide the candidate family already visible at `target_single` before an
    /// import that keeps the registry installs its own proto or only-sub of
    /// that name: raku treats the import as a new lexical family, while the flat
    /// registry otherwise merges its candidates with an enclosing `my sub` and
    /// lets the older declaration win. Inside an import scope the hidden
    /// entries go on the scope's write log, which puts them back at the pop;
    /// further imports of the name in the scope merge with the first one.
    // Cost: O(k + c), k = interned names of the family (the family index), c =
    // its candidates removed.
    fn shadow_imported_proto_family(&mut self, target_single: &str) {
        if self.import_target_declares_family(target_single) {
            return;
        }
        let importer = self.executing_unit_sym_for_module_load();
        // (`None`: a top-level import hides everything visible.)
        let visible_before = if let Some(scope) =
            Self::importing_scope_mut(&mut self.module.import_scope_stack, importer)
        {
            if !scope.shadowed_proto_names.insert(target_single.to_string()) {
                return;
            }
            Some(scope.decl_order_at_open)
        } else {
            None
        };
        let in_scope = visible_before.is_some();
        let target_sym = Symbol::intern(target_single);
        let mut keys = self.routines().functions.family_keys(target_single);
        if self.routines().functions.contains_key(&target_sym) {
            keys.push(target_sym);
        }
        let mut removed_keys: Vec<Symbol> = Vec::new();
        // The block's own declarations are not the enclosing family. Nor, at
        // the top level, are the importer's own candidates: they are in the
        // `use`'s own scope, which an import extends rather than replaces
        // (rakudo: `multi f(Str) {}; use M;` dispatches over both). They are
        // registered before the import when the module was loaded at parse
        // time (ADR-17558), with nothing hiding them during the import.
        keys.retain(|key| {
            let registry = self.routines();
            let Some(def) = registry.functions.get(key) else {
                return false;
            };
            match visible_before {
                Some(before) => def.decl_order < before,
                None => {
                    self.unit_of_source_sym(def.source_file.as_deref().map(Symbol::intern))
                        != importer
                }
            }
        });
        for key in keys {
            let removed = self.routines_mut().functions_mut().remove(&key);
            if let Some(def) = removed {
                self.log_import_write(crate::runtime::ImportWrite::Function(key, Some(def)));
                removed_keys.push(key);
            }
        }
        let proto = self
            .routines_mut()
            .proto_functions_mut()
            .remove(&target_sym);
        if let Some(def) = proto {
            self.log_import_write(crate::runtime::ImportWrite::Proto(target_sym, Some(def)));
        }
        if self.routines().proto_subs_contains(target_single) {
            self.log_import_write(crate::runtime::ImportWrite::ProtoSub(
                target_single.to_string(),
                true,
            ));
        }
        // Replace the old proto marker along with its candidate family.
        self.routines_mut()
            .proto_subs_retain(|key| key != target_single);
        if !in_scope && !removed_keys.is_empty() {
            // A top-level import has no scope to restore: the family is gone
            // for good. `module_registered_functions` is a flat set of registry
            // keys protected because some loaded module's own body once
            // installed them; it has no notion of a key being reassigned to a
            // different owner, and a later import reusing the exact same
            // `GLOBAL::` key must not inherit the stale protection (#8798).
            let mut module_registered_functions_w =
                self.module.world.module_registered_functions.write_guard();
            let table = crate::runtime::cow_table_mut(&mut module_registered_functions_w);
            for key in &removed_keys {
                table.remove(key);
            }
        }
        // Only the shadowed family's keys left the functions map (#9170).
        self.invalidate_fn_resolution_changing_keys(removed_keys);
    }

    pub(crate) fn record_exported_sub_value(&mut self, package: String, name: String, val: Value) {
        crate::runtime::cow_table_mut(&mut self.module.world.exported_sub_values.write_guard())
            .entry(package)
            .or_default()
            .insert(name, val);
    }

    /// Capture an `is export` regex declarator's bodies so `import_module` can
    /// re-install them under the importing package. Keyed by the module being
    /// loaded (any kind: unit, package-block or bare file), matching how
    /// `register_exported_sub` attributes an export to its owner. Outside a
    /// module load there is nothing to import into, so nothing is recorded.
    pub(crate) fn record_exported_token_defs(
        &mut self,
        name: &str,
        defs: Vec<std::sync::Arc<FunctionDef>>,
    ) {
        let Some(owner) = self.module.module_load_stack.last().cloned() else {
            return;
        };
        crate::runtime::cow_table_mut(&mut self.module.world.exported_token_defs.write_guard())
            .entry(owner)
            .or_default()
            .insert(name.to_string(), defs);
    }

    /// Mark `name` as an exported `$`-scalar of `package` and of every module
    /// key [`Self::register_exported_var`] mirrors the export under.
    // Cost: O(1).
    pub(crate) fn register_exported_scalar_name(&mut self, package: String, name: &str) {
        let mut keys = vec![package];
        if let Some(unit_mod) = self.declared_unit_module_here().cloned() {
            keys.push(unit_mod);
        }
        if let Some(owner) = self.module.module_load_stack.last().cloned() {
            keys.push(owner);
        }
        for key in keys {
            crate::runtime::cow_table_mut(
                &mut self.module.world.exported_scalar_vars.write_guard(),
            )
            .entry(key)
            .or_default()
            .insert(name.to_string());
        }
    }

    pub(crate) fn register_exported_var(
        &mut self,
        package: String,
        name: String,
        mut tags: Vec<String>,
    ) {
        self.declare_export_namespaces(&package, &tags);
        if tags.is_empty() {
            tags.push("DEFAULT".to_string());
        }
        let mirror_name = name.clone();
        let mirror_tags = tags.clone();
        let mut exported_vars_w = self.module.world.exported_vars.write_guard();
        let entry = crate::runtime::cow_table_mut(&mut exported_vars_w)
            .entry(package)
            .or_default()
            .entry(name)
            .or_default();
        for tag in tags {
            entry.insert(tag);
        }
        // A unit module's top-level declarations execute while the runtime
        // package is still GLOBAL. Mirror variable exports under the declared
        // module name, just as exported subs are mirrored above, so a tagged
        // `our &alias is export(:tag)` is visible to a later `use Module :tag`.
        if let Some(unit_mod) = self.declared_unit_module_here().cloned() {
            let mirror = crate::runtime::cow_table_mut(&mut exported_vars_w)
                .entry(unit_mod)
                .or_default()
                .entry(mirror_name.clone())
                .or_default();
            for tag in &mirror_tags {
                mirror.insert(tag.clone());
            }
        }
        // Use the requested compunit path as a second key when a file's
        // declared `unit module` name differs from that path. This mirrors
        // the variable's export metadata to the namespace import_module
        // actually receives.
        if self.declared_unit_module_here().is_some()
            && let Some(module) = self.module.module_load_stack.last().cloned()
        {
            let mirror = crate::runtime::cow_table_mut(&mut exported_vars_w)
                .entry(module)
                .or_default()
                .entry(mirror_name.clone())
                .or_default();
            for tag in &mirror_tags {
                mirror.insert(tag.clone());
            }
        }
        // Bare-file modules execute their top-level declarations in GLOBAL,
        // so an exported `our` variable is registered under GLOBAL rather
        // than under the module path. Attribute the export to the module that
        // is loading as well, allowing `use Module :tag` to import it and to
        // expose it through the importing lexical pseudo-stash.
        if let Some(owner) = self.module.module_load_stack.last().cloned() {
            let mirror = crate::runtime::cow_table_mut(&mut exported_vars_w)
                .entry(owner)
                .or_default()
                .entry(mirror_name)
                .or_default();
            for tag in mirror_tags {
                mirror.insert(tag);
            }
        }
    }

    /// A module's top-level enum key once its load has finished
    /// (`ModuleToplevel::enum_keys`): the module's own table, its declared
    /// unit package's, or the `GLOBAL` one.
    // Cost: O(1): three hashed lookups.
    fn module_toplevel_enum_key(&self, module: &str, name: &str) -> Option<Value> {
        let table = self.module.module_toplevel.enum_keys.read();
        let declared = self
            .module
            .world
            .module_declared_unit_packages
            .read()
            .get(&crate::symbol::Symbol::intern(module))
            .map(|pkg| pkg.as_str().to_string());
        let block = self
            .module
            .world
            .module_block_packages
            .read()
            .get(&crate::symbol::Symbol::intern(module))
            .map(|pkg| pkg.as_str().to_string());
        [
            Some(module.to_string()),
            declared,
            block,
            Some("GLOBAL".to_string()),
        ]
        .into_iter()
        .flatten()
        .find_map(|owner| table.get(owner.as_str()).and_then(|keys| keys.get(name)))
        .cloned()
    }

    /// Record the importer's short name for an exported enum type that a
    /// block-scoped binding (`my \Errno := ...`) otherwise carries alone, so a
    /// call-by-name coercion `Errno(2)` resolves it. The enum lives under its
    /// declaring package (`unit module Other::Name` in `C10.rakumod`), which
    /// the importer cannot spell from the file's module name (#16041).
    // Cost: O(|name|) for the lookups, plus one alias-table write on a hit.
    fn alias_exported_enum_type(&mut self, module: &str, name: &str) {
        if name.starts_with(['$', '@', '%', '&', '\\']) || crate::qualified::is_qualified_str(name)
        {
            return;
        }
        let Some(value) = self.exported_var_value(module, name) else {
            return;
        };
        let ValueView::Package(sym) = value.view() else {
            return;
        };
        let target = sym.resolve().to_string();
        if target == name || !self.registry().enum_types.contains_key(target.as_str()) {
            return;
        }
        let importer = self.import_target_package_for_load();
        crate::runtime::cow_table_mut(&mut self.types.package_type_aliases)
            .entry(importer)
            .or_default()
            .entry(name.to_string())
            .or_insert(target);
    }

    /// Resolve the value behind a statically exported variable. Most exports
    /// live in the qualified environment, but a `my constant` in a unit class
    /// is persisted in that class's package-lexical store when its body exits.
    /// Keep both import-time and EXPORT-stash reads on the same lookup path.
    pub(crate) fn exported_var_value(&self, module: &str, name: &str) -> Option<Value> {
        if let Some(owner) = self
            .module
            .world
            .reexported_var_owners
            .read()
            .get(&(module.to_string(), name.to_string()))
        {
            return self.exported_var_value(owner, name);
        }
        // A sigil-less constant's export name is its term key (#9962): its
        // package store is keyed by the spelling, its lexical copies by the key.
        if let Some(spelled) = crate::runtime::term_names::term_spelling(name) {
            let qualified = crate::qualified::qualified(
                crate::symbol::Symbol::intern(module),
                crate::symbol::Symbol::intern(spelled),
            );
            // The qualified env key also binds a same-named nested TYPE
            // (`Syndicate::Atom`), whose entry is that type object itself. A
            // constant exported under the short name (`my constant Atom is
            // export` inside `unit class Syndicate`) is not that binding, so
            // the type's self-binding is consulted only after every store a
            // constant can live in.
            let qualified_binding = self.env.get_sym(qualified);
            let is_type_self_binding =
                |v: &&Value| matches!(v.view(), ValueView::Package(p) if p == qualified);
            // A module's top-level enum key, once its load has finished.
            if let Some(key) = self.module_toplevel_enum_key(module, spelled) {
                return Some(key);
            }
            let package_lexical = self
                .lexicals
                .package_lexicals
                .read()
                .get(module)
                .and_then(|e| e.get(name))
                .cloned();
            let our_value = self.our_table().get(qualified.as_str()).cloned();
            let module_scope_lexicals_r = self.module.world.module_scope_lexicals.read();
            return qualified_binding
                .filter(|v| !is_type_self_binding(v))
                .or(package_lexical.as_ref())
                .or(our_value.as_ref())
                .or_else(|| {
                    module_scope_lexicals_r
                        .get(module)
                        .and_then(|e| e.get(name))
                })
                .or_else(|| self.env.get(name))
                .or(qualified_binding)
                .cloned();
        }
        let (sigil, bare) = match name.chars().next() {
            Some(sigil @ ('$' | '@' | '%' | '&')) => (Some(sigil), &name[1..]),
            _ => (None, name),
        };
        let qualified = match sigil {
            Some(sigil) => format!("{sigil}{module}::{bare}"),
            None => crate::qualified::qualified_text(module, name)
                .as_str()
                .to_string(),
        };
        self.env
            .get(&qualified)
            .cloned()
            // A module's top-level type or enum value is not bound in the env
            // under its qualified name (ADR-0084 §2 group 2): the registry
            // answers for the type, the package-symbol table for the value.
            .or_else(|| {
                if sigil.is_some() {
                    return None;
                }
                self.toplevel_package_symbol(&qualified).or_else(|| {
                    self.has_type_or_package_kind(&qualified)
                        .then(|| Value::package(crate::symbol::Symbol::intern(&qualified)))
                })
            })
            // The requested compunit path can differ from its declared unit
            // package. In that case the exported role/class value lives under
            // the declared package, even though its export metadata is also
            // mirrored under the requested path.
            .or_else(|| {
                let declared = *self
                    .module
                    .world
                    .module_declared_unit_packages
                    .read()
                    .get(&crate::symbol::Symbol::intern(module))?;
                let key =
                    crate::qualified::qualified(declared, crate::symbol::Symbol::intern(name));
                // An exported enum value lives in the package-symbol table
                // under the declared package, not in the env.
                self.env
                    .get_sym(key)
                    .cloned()
                    .or_else(|| self.toplevel_package_symbol(key.as_str()))
                    .or_else(|| {
                        self.has_type_or_package_kind(key.as_str())
                            .then(|| Value::package(key))
                    })
            })
            .or_else(|| self.enum_bare_value(name))
            .or_else(|| self.module_toplevel_enum_key(module, name))
            // A qualified package exported as itself (`unit module A::B::C is
            // export`) is registered under its full name, not under `module::`.
            .or_else(|| {
                (sigil.is_none()
                    && crate::qualified::is_qualified(crate::symbol::Symbol::intern(name))
                    // A class/role named outside its module's own name
                    // (`class A::B::EmptyCI is export` in `A/B/CI.rakumod`)
                    // is exported under its full name as well; the importer
                    // reaches it by the last part (`EmptyCI`).
                    && (self.is_declared_package(name) || self.has_type_direct(name)))
                .then(|| Value::package(crate::symbol::Symbol::intern(name)))
            })
            .or_else(|| {
                self.lexicals
                    .package_lexicals
                    .read()
                    .get(module)
                    .and_then(|entries| entries.get(name).or_else(|| entries.get(bare)))
                    .cloned()
            })
            // `our &name` bindings are persistent package variables.  The
            // module load restores their lexical env entries after the first
            // import, so a later tagged re-import must read the durable
            // package store as well (e.g. Math::Trig's code aliases).
            .or_else(|| self.our_table().get(&qualified).cloned())
            .or_else(|| self.our_table().get(name).cloned())
            // Code variables use the routine registry as an additional
            // durable store.  This matters for `our &alias = &routine`: the
            // module's lexical `env` entry is restored after its first load,
            // but the qualified code value remains resolvable by name.
            .or_else(|| {
                (sigil == Some('&'))
                    .then(|| {
                        self.resolve_code_var(
                            crate::qualified::qualified_text(module, bare).as_str(),
                        )
                    })
                    .filter(|value| !value.is_nil())
            })
            // A bare-file module's `my constant &name` lives in the
            // compunit's durable module-scope lexical table after module
            // loading restores the importer's plain environment.  The first
            // import can still read the live env entry, but a later tagged
            // re-import must recover the same code value from that table.
            .or_else(|| {
                self.module
                    .world
                    .module_scope_lexicals
                    .read()
                    .get(module)
                    .and_then(|entries| entries.get(name).or_else(|| entries.get(bare)))
                    .cloned()
            })
            .or_else(|| self.env.get(name).cloned())
    }

    pub(crate) fn import_module(
        &mut self,
        module: &str,
        tags: &[String],
    ) -> Result<(), RuntimeError> {
        let requested: HashSet<String> = if tags.is_empty() {
            ["DEFAULT".to_string()].into_iter().collect()
        } else {
            tags.iter().cloned().collect()
        };
        let import_all = requested.contains("ALL");

        let subs = self
            .module
            .world
            .exported_subs
            .read()
            .get(module)
            .cloned()
            .unwrap_or_default();
        let vars = self
            .module
            .world
            .exported_vars
            .read()
            .get(module)
            .cloned()
            .unwrap_or_default();
        // For `unit module Foo`, sub registration at runtime may have used
        // the default "GLOBAL" package (because the interpreter's runtime
        // `current_package` is not switched by the compile-time unit
        // declaration). When a module declared the `unit_module` marker,
        // its exports are tracked separately so we can still validate tags
        // and report X::Import::NoSuchTag correctly.
        let unit_global_subs: rustc_hash::FxHashMap<String, rustc_hash::FxHashSet<String>> = self
            .module
            .world
            .unit_module_exported_subs
            .read()
            .get(module)
            .cloned()
            .unwrap_or_default();
        let declared_unit_package = self
            .module
            .world
            .module_declared_unit_packages
            .read()
            .get(&Symbol::intern(module))
            .copied();
        // A bare-file module (no `unit module`/package block) registers its
        // exports only under GLOBAL, so `exported_subs[module]` is empty; its
        // owned exports (name -> tags) live in `module_owned_exports`. Consult
        // that too, so a later `use MOD :tag` (after a plain `use MOD` hid the
        // tagged exports by renaming them to `MOD::name`) can re-import them.
        let owned_subs: rustc_hash::FxHashMap<String, rustc_hash::FxHashSet<String>> = self
            .module
            .world
            .module_owned_exports
            .read()
            .get(module)
            .cloned()
            .unwrap_or_default();
        let bare_file_module =
            subs.is_empty() && unit_global_subs.is_empty() && !owned_subs.is_empty();
        if subs.is_empty()
            && vars.is_empty()
            && unit_global_subs.is_empty()
            && owned_subs.is_empty()
        {
            return Err(RuntimeError::new(format!(
                "No exports found for module: {}",
                module
            )));
        }

        // Every requested tag must be one the module declares, `:ALL` beside
        // it or not (`import_tags`).
        if let Some(tag) = self.unknown_import_tag(module, tags) {
            return Err(Self::no_such_import_tag(module, &tag));
        }

        // Ordinary imports use the runtime package selected by the loading
        // compunit. A file-level operator `use` can run before its later
        // `unit class`/`unit module` declaration has registered and switched
        // `current_package`; operator candidates must instead be installed in
        // the unit package so methods in that declaration can dispatch them.
        // Keep this distinction local to operators: regular nested `use`s in
        // a `need`-loaded compunit remain in their historical GLOBAL/import
        // scope, while operator syntax needs the unit package during the
        // declaration's pre-registration window.
        //
        // A `use` inside a package body (`class K { use OpT; ... }`) already
        // runs under that package, and imports into it: the operator is
        // lexical to the class body, so the unit module's other routines must
        // not see it (#9944).
        let current_pkg = self.current_package().to_string();
        let unit_pkg = self
            .module
            .import_target_package
            .clone()
            .or_else(|| {
                crate::qualified::is_global_package(self.current_package_sym())
                    .then(|| self.enclosing_unit_module_for_operators())
                    .flatten()
            })
            .unwrap_or_else(|| current_pkg.clone());
        // Module bodies execute with the caller's runtime package, but their
        // imports belong to the module's lexical compilation unit. Keep those
        // aliases under the loading module's package so its methods can still
        // resolve an imported multi after the temporary import scope is
        // restored.
        let module_import_pkg = if crate::qualified::is_global_package(self.current_package_sym()) {
            // A bare one-segment module has no lexical package of its own: its
            // top-level declarations and OUR aliases live in GLOBAL. A
            // namespaced module, however, owns the package named by its load
            // stack entry even before its later class/package declaration runs.
            self.module
                .module_load_stack
                .last()
                .filter(|package| {
                    crate::qualified::is_qualified(crate::symbol::Symbol::intern(package))
                })
                .cloned()
                .unwrap_or_else(|| current_pkg.clone())
        } else {
            current_pkg.clone()
        };
        // For a `unit module Foo`, the actual exports live in
        // `unit_module_exported_subs[Foo]` (runtime registration used the
        // GLOBAL package), while `exported_subs[Foo]` is empty. Merge both so a
        // re-import (`use Foo; use Foo :tag`) of a unit-module export is
        // actually re-installed, not just tag-validated.
        let mut merged_subs = subs;
        for (name, tags) in unit_global_subs.iter() {
            merged_subs
                .entry(name.clone())
                .or_default()
                .extend(tags.iter().cloned());
        }
        // Bare-file module exports (see `owned_subs` above). Their source
        // functions live under `MOD::name` (a plain `use` renamed the hidden
        // tagged ones there; DEFAULT ones stay `GLOBAL::name` and are already
        // imported, so the re-alias below is a harmless no-op for them).
        // A module that ALSO binds a routine into its export stash
        // (`BEGIN EXPORT::DEFAULT::{.key} := .value for Test::EXPORT::DEFAULT::`,
        // Test::Coverage) fills `exported_subs` too, so `bare_file_module` is
        // false -- its `is export` subs still have to be aliased, or `MY::<&f>`
        // misses them after the import.
        for (name, tags) in owned_subs.iter() {
            merged_subs
                .entry(name.clone())
                .or_default()
                .extend(tags.iter().cloned());
        }

        let mut monkey_see_no_eval_def: Option<Arc<FunctionDef>> = None;
        for (name, symbol_tags) in merged_subs {
            // MANDATORY exports are always imported regardless of requested tags
            let is_mandatory = symbol_tags.contains("MANDATORY");
            if !import_all
                && !is_mandatory
                && !symbol_tags.iter().any(|tag| requested.contains(tag))
            {
                continue;
            }
            // ADR-21203: the import reads the exported family's candidates,
            // so a deferred registration of it registers now.
            self.materialize_pending_base(Symbol::intern(
                crate::runtime::dispatch_resolve::function_key_base_name(&name),
            ));
            let is_operator = matches!(
                name.split_once(":<").map(|(category, _)| category),
                Some("prefix" | "postfix" | "infix" | "circumfix" | "postcircumfix")
            );
            // Non-operator categorical symbols such as `trait_mod:<is>` are
            // package-qualified aliases too: a namespaced module can import
            // one from a provider and re-export it from its own EXPORT stash.
            // Plain routines keep the historical caller package; otherwise a
            // nested `use OpenSSL::NativeLib` inside a bare-file module would
            // move `gen-lib` out of the module's GLOBAL scope and break its
            // NativeCall declarations.
            let target_pkg = if is_operator {
                &unit_pkg
            } else if name.contains(":<") {
                &module_import_pkg
            } else {
                &current_pkg
            };
            self.record_imported_routine_alias(target_pkg, &name);
            // An imported operator sub (e.g. `method infix:<as> is export`'s
            // sub form) must be visible to the EVAL parser so code parsed at
            // runtime recognizes the new operator symbol.
            if matches!(
                name.split_once(":<").map(|(c, _)| c),
                Some("prefix" | "postfix" | "infix" | "circumfix" | "postcircumfix")
            ) {
                crate::runtime::cow_table_mut(&mut self.module.imported_operator_names)
                    .insert(name.clone());
            }
            // An EXPORTED operator becomes lexically visible in the unit that
            // imported it -- and only there (#9944).
            self.record_infix_import_gate(&name);
            let source_single_sym = crate::qualified::qualified_text(module, &name);
            // The file's `unit module` may have a different name from the
            // requested module. Its proto belongs to that declared package,
            // even though the export table is keyed by the requested name.
            let proto_source_sym = declared_unit_package
                .map(|package| crate::qualified::qualified(package, Symbol::intern(&name)))
                .filter(|key| self.routines().proto_functions.contains_key(key))
                .unwrap_or(source_single_sym);
            let source_single = source_single_sym.as_str();
            let target_single = crate::qualified::qualified_text(target_pkg, &name)
                .as_str()
                .to_string();
            // Each family below is listed through `FunctionTable::family_keys`,
            // not by scanning every registry key once per exported name
            // (#11756).
            let source_family = self.routines().functions.family_keys(source_single);
            // An exported method is represented by synthetic arity-qualified
            // candidates.  A class may also contain a same-named plain sub;
            // that plain sub occupies `source_single` but is not the method's
            // export.  Prefer the method candidates when rebuilding the
            // importing scope, otherwise the exact plain sub steals the
            // export simply because it sorts first in this lookup.
            let exported_method_candidates =
                self.routines()
                    .functions
                    .get(&source_single_sym)
                    .is_some_and(|def| def.declarator != crate::ast::RoutineDeclarator::Method)
                    && source_family.iter().any(|key| {
                        self.routines().functions.get(key).is_some_and(|def| {
                            def.declarator == crate::ast::RoutineDeclarator::Method
                        })
                    });
            let bare_file_multi = bare_file_module
                && !self
                    .routines()
                    .functions
                    .family_keys(&format!("{module}::EXPORT::ALL::{name}"))
                    .is_empty();
            let global_single = format!("GLOBAL::{name}");
            // Whether the source declared a real `proto` (as opposed to a bare
            // file whose `is export` multis merely form a family). A bare
            // file's own `proto` is registered under `GLOBAL::name`, and its
            // load recorded it among the module's own families.
            let bare_file_proto = bare_file_multi
                && self
                    .module
                    .module_own_families
                    .get(module)
                    .is_some_and(|own| own.declares_proto(&name));
            let imported_real_proto = bare_file_proto
                || self
                    .routines()
                    .proto_functions
                    .contains_key(&proto_source_sym)
                || (unit_global_subs.contains_key(&name)
                    && self
                        .routines()
                        .proto_functions
                        .contains_key(&Symbol::intern(&global_single)));
            let imported_proto = imported_real_proto || bare_file_multi;
            let global_family_present = bare_file_module
                && !self
                    .routines()
                    .functions
                    .family_keys(&global_single)
                    .is_empty();
            // A top-level package-block import such as Zef::CLI's exported
            // `proto MAIN` has no target family to hide: the module's own
            // promoted GLOBAL candidates are the family we are importing.
            // Shadow an imported proto in a lexical scope, or a preloaded
            // GLOBAL family for a bare-file module, but do not shadow a
            // package-qualified proto merely because the source has one.
            let mut function_entries: Vec<(Symbol, Arc<FunctionDef>)> = Vec::new();
            if !exported_method_candidates
                && let Some(def) = self.routines().functions.get(&source_single_sym)
            {
                function_entries.push((Symbol::intern(&target_single), def.clone()));
            }
            self.rebase_family_entries(
                source_single,
                &source_family,
                &target_single,
                &mut function_entries,
            );
            // A unit module's top-level multi candidates are registered under
            // GLOBAL::name/<arity>, while the unit-module export table records
            // the public name under the module. The ordinary exact-key lookup
            // above therefore finds nothing (and the EXPORT::ALL fallback can
            // only recover a single candidate). Reuse the global candidate
            // family when this is a unit export so every dispatch alternative
            // is imported.
            if function_entries.is_empty() && unit_global_subs.contains_key(&name) {
                if let Some(def) = self
                    .routines()
                    .functions
                    .get(&Symbol::intern(&global_single))
                {
                    function_entries.push((Symbol::intern(&target_single), def.clone()));
                }
                let global_family = self.routines().functions.family_keys(&global_single);
                self.rebase_family_entries(
                    &global_single,
                    &global_family,
                    &target_single,
                    &mut function_entries,
                );
                // `GLOBAL::name` is also where the importer's own routine of
                // the name lives: an export with no routine of its own (a
                // candidate-less proto, which lives in the proto table) must
                // not pick that one up as the unit module's (#13994).
                let importer = self.executing_unit_sym_for_module_load();
                function_entries.retain(|(_, def)| {
                    def.source_file.as_deref().is_none_or(|file| {
                        self.unit_of_source_sym(Some(Symbol::intern(file))) != importer
                    })
                });
                // The `GLOBAL::name` family holds this module's candidates only
                // until another compunit's candidates of the same name shared
                // it (a `unit module Core` file loaded as `Pkg::Core` registers
                // under GLOBAL, and its load-time cleanup removes what it put
                // there). The module's own `{module}::EXPORT::ALL::name` alias
                // family is the stable copy: add the candidates the global
                // family no longer carries (`use Test; use Pkg::Core;` lost
                // Core's `trait_mod:<is>` candidate, so `is aliased-by` was an
                // unknown trait).
                let own_alias = format!("{module}::EXPORT::ALL::{name}");
                let own_family = self.routines().functions.family_keys(&own_alias);
                let mut own_entries: Vec<(Symbol, Arc<FunctionDef>)> = Vec::new();
                self.rebase_family_entries(
                    &own_alias,
                    &own_family,
                    &target_single,
                    &mut own_entries,
                );
                for (key, def) in own_entries {
                    if !function_entries
                        .iter()
                        .any(|(_, have)| Arc::ptr_eq(have, &def))
                    {
                        function_entries.push((key, def));
                    }
                }
            }
            // Fallback for a re-import (`use Foo; use Foo :tag`) of a `unit
            // module Foo` sub: the sub is registered under `GLOBAL::name`, not
            // `Foo::name`, and an earlier default `use Foo` already stripped the
            // `GLOBAL::name` alias for a non-DEFAULT export. Restore it from the
            // stable `EXPORT::ALL::name` alias (registered for every non-ALL
            // export) so the tagged re-import makes the sub callable again.
            if function_entries.is_empty() {
                for alias in [
                    format!("{module}::EXPORT::ALL::{name}"),
                    format!("GLOBAL::EXPORT::ALL::{name}"),
                    format!("EXPORT::ALL::{name}"),
                ] {
                    if let Some(def) = self
                        .routines()
                        .functions
                        .get(&Symbol::intern(&alias))
                        .cloned()
                    {
                        function_entries.push((Symbol::intern(&target_single), def));
                    }
                    let alias_family = self.routines().functions.family_keys(&alias);
                    self.rebase_family_entries(
                        &alias,
                        &alias_family,
                        &target_single,
                        &mut function_entries,
                    );
                    if !function_entries.is_empty() {
                        break;
                    }
                }
            }
            let proto_def = self
                .routines()
                .proto_functions
                .get(&proto_source_sym)
                .cloned()
                .or_else(|| {
                    (unit_global_subs.contains_key(&name) || bare_file_module)
                        .then(|| {
                            self.routines()
                                .proto_functions
                                .get(&Symbol::intern(&global_single))
                                .cloned()
                        })
                        .flatten()
                });
            // A proto with no candidates whose body answers the call itself is
            // an ordinary routine (#10696): it imports as one (#13994).
            let bodied_proto = function_entries.is_empty()
                && proto_def.as_ref().is_some_and(|proto| {
                    !crate::runtime::lexical_imports::proto_body_only_dispatches(&proto.body)
                });
            if bodied_proto && let Some(proto) = &proto_def {
                function_entries.push((Symbol::intern(&target_single), Arc::clone(proto)));
            }
            if Self::is_monkey_see_no_eval_routine(&name)
                && let [(_, def)] = function_entries.as_slice()
            {
                monkey_see_no_eval_def = Some(Arc::clone(def));
            }
            // A block-scoped `use` binds a plain routine in the block's lexical
            // import set instead of aliasing it into the registry (ADR-8751
            // stage 1): code written outside the block, called from inside it,
            // must not see it. A user operator that is no built-in one binds
            // the same way (stage 2, `lexically_bindable_operator`); a proto, a
            // candidate of a built-in operator and `postcircumfix` keep the alias.
            let mut bound_plain_routine = false;
            // A plain `sub infix:<+>` replaces the built-in operator in the
            // importing block (rakudo: the import is a pad declaration that
            // hides CORE's). Its uses all read the set, so it binds as a
            // one-candidate family that shadows the built-in (#17767).
            let mut plain_operator_bound = false;
            if name.contains(":<")
                && crate::lexical_builtin_op::binds_lexically(&name)
                && !imported_proto
                && !exported_method_candidates
                && let [(key, def)] = function_entries.as_slice()
                && key.as_str() == target_single
                && self.bind_plain_builtin_operator_lexically(&name, &def.clone())
            {
                function_entries.clear();
                plain_operator_bound = true;
            }
            if !plain_operator_bound
                && (!name.contains(":<") || Self::lexically_bindable_operator(&name))
                && (!imported_proto || bodied_proto)
                && !exported_method_candidates
                && let [(key, def)] = function_entries.as_slice()
                && key.as_str() == target_single
                && self.bind_routine_lexically(&name, &def.clone())
            {
                function_entries.clear();
                bound_plain_routine = true;
            }
            // A multi family likewise binds as its dispatcher value (stage 2),
            // when its proto only dispatches. An operator family keeps the
            // alias, except user candidates of a built-in operator whose every
            // use in the block reads the set (`crate::lexical_builtin_op`).
            // (A plain routine bound just above is the whole import: the
            // `GLOBAL::name` proto a bare-file module's family left behind is
            // another file's, not this export's.)
            let family_bound_lexically = if plain_operator_bound {
                true
            } else if bound_plain_routine {
                // The routine is bound; the proto a bare-file module left under
                // `GLOBAL::name` only keeps the family's own handling off.
                proto_def.is_some()
            } else if crate::runtime::lexical_imports::is_trait_mod_family(&name) {
                // A trait family a block imports binds in the block's set too
                // (ADR-8751 stage 2), as a dispatcher trait application asks
                // first; a unit's top-level import keeps the registry path.
                !exported_method_candidates
                    && self.bind_trait_family_lexically(
                        &name,
                        &function_entries,
                        proto_def.as_deref(),
                    )
            } else {
                // A user operator that is no built-in one binds as a family
                // too when a block imports it, as its plain `sub` form already
                // does: every use of it is a by-name call that reads the set
                // (#8751). A unit's top-level import keeps the registry path,
                // which a module re-exports from and the parser's chained
                // (`is assoc<list>`) infix reads.
                ((!is_operator && !name.contains(":<"))
                    || crate::lexical_builtin_op::binds_lexically(&name)
                    || (Self::lexically_bindable_operator(&name)
                        && self.import_runs_in_open_block()))
                    && !exported_method_candidates
                    && self.bind_family_lexically(&name, &function_entries, proto_def.as_deref())
            };
            if family_bound_lexically {
                // A module unit's own top-level `use` is the unit's, whole: the
                // candidates stay visible to it, and a `multi` it declares
                // extends the family in what it exports (#15619). An operator
                // family keeps its own scoping: it is ranked per importer.
                if !name.contains(":<") && self.lexical_import_is_module_unit() {
                    self.record_operator_import(
                        &name,
                        function_entries.iter().map(|(_, def)| def),
                        false,
                    );
                }
                function_entries.clear();
            }
            // An imported `only` sub (no multi candidates) is a single lexical
            // symbol: inside a nested scope it hides every outer candidate of
            // the name, exactly as a locally declared `sub` would. Without
            // this, `{ use Green :harness; ok ... }` merged Green's `ok` next to
            // Test's outer `multi ok` and dispatch picked Test's.
            let imports_only_sub = !function_entries.is_empty()
                && function_entries
                    .iter()
                    .all(|(key, _)| !key.as_str().contains('/'));
            // The protos this import installs, read before the shadowing below:
            // a bare-file module's own proto lives under the very
            // `GLOBAL::name` key it shadows (the importer's when the import
            // runs at parse time, ADR-17558 §7.19), and read after it the
            // import lost the proto, so the family stopped shadowing a
            // built-in operator (#20131).
            // Interned once, not per `proto_functions` entry: that table grows
            // as this loop imports each export (in hash order), so a per-entry
            // intern also made the import's cost vary from run to run.
            let global_proto_key = (unit_global_subs.contains_key(&name) || bare_file_module)
                .then(|| Symbol::intern(&format!("GLOBAL::{name}")));
            let proto_entries: Vec<(Symbol, Arc<FunctionDef>)> =
                [Some(proto_source_sym), global_proto_key]
                    .into_iter()
                    .flatten()
                    .filter(|_| !family_bound_lexically)
                    .filter_map(|k| self.routines().proto_functions.get(&k).cloned())
                    .map(|v| (Symbol::intern(&target_single), v))
                    .collect();
            if !family_bound_lexically
                && (((imported_proto || imports_only_sub)
                    && !self.module.import_scope_stack.is_empty())
                    || global_family_present)
            {
                self.shadow_imported_proto_family(&target_single);
            }
            // An operator family becomes scoped by being imported (#9944); any
            // other family only when its declaring compunit already scoped it
            // (`scope_unit_multi_families`, #11004) -- this import is then what
            // makes it visible here.
            self.record_operator_import(
                &name,
                function_entries.iter().map(|(_, def)| def),
                is_operator,
            );
            let mut installed_keys: Vec<Symbol> = Vec::with_capacity(function_entries.len());
            for (k, v) in function_entries {
                let ks = k.resolve();
                if ks.contains('/') {
                    // A multi candidate. Two modules exporting candidates of the
                    // same multi (JSON::OptIn / JSON::Name / JSON::Class each
                    // export a `trait_mod:<is>`) land on the SAME target key
                    // (`GLOBAL::trait_mod:<is>/2`), so a plain insert would let
                    // the last `use` overwrite every earlier module's
                    // candidates. Chain into the first free `__mN` slot
                    // instead, and skip candidates already installed (a
                    // re-import of the same module must stay idempotent).
                    self.note_lexical_import_candidate(&name, &v);
                    let (key, inserted) = self.import_multi_candidate_merged(&ks, v);
                    if inserted {
                        self.log_import_write(crate::runtime::ImportWrite::Function(key, None));
                    }
                    installed_keys.push(key);
                } else {
                    let prior = self.routines().functions.get(&k).cloned();
                    self.log_import_write(crate::runtime::ImportWrite::Function(k, prior));
                    self.routines_mut().functions_mut().insert(k, v);
                    installed_keys.push(k);
                }
            }
            // Function set changed: invalidate the name-keyed resolution caches
            // (multi_candidates_cache), and evict the installed keys' base
            // names from `fn_keys_by_base` (#9170).
            self.invalidate_fn_resolution_changing_keys(installed_keys);

            for (k, v) in proto_entries {
                let prior = self.routines().proto_functions.get(&k).cloned();
                self.log_import_write(crate::runtime::ImportWrite::Proto(k, prior));
                self.routines_mut().proto_functions_mut().insert(k, v);
            }
            // `has_proto` consults the `proto_subs` name set, not just
            // `proto_functions`, so an imported proto has to be recorded there
            // under the importing package too. (Before unit-module routines
            // registered under their own package, a module's proto was already
            // in `proto_subs` as `GLOBAL::name` and this was invisible.)
            // A bare file's exported `multi infix:<op>` candidates are NOT a
            // `proto`: recording the name in `proto_subs` made the operator
            // look shadowed, so a core candidate never competed with them
            // (Color's `infix:<*>` made CSS::Units' own `($v * $n)` recurse).
            let records_proto_name =
                imported_real_proto || (bare_file_multi && !name.starts_with("infix:<"));
            if records_proto_name && !family_bound_lexically {
                let was_present = self.routines().proto_subs_contains(&target_single);
                if !was_present {
                    self.log_import_write(crate::runtime::ImportWrite::ProtoSub(
                        target_single.clone(),
                        false,
                    ));
                }
                self.routines_mut().proto_subs_insert(target_single.clone());
                self.record_imported_exported_proto(target_pkg, &name, symbol_tags.iter().cloned());
            }

            // A `token`/`rule`/`regex` marked `is export` lives in
            // `Registry::token_defs`, not `functions`, and a lexical one is
            // dropped when the module's scope exits — so it is re-installed
            // here from the defs captured at declaration time. Registering it
            // under the importing package is what makes `&name` (a lazy
            // by-name Routine) and `<name>` inside the importer's own regexes
            // both resolve.
            let exported_token = self
                .module
                .world
                .exported_token_defs
                .read()
                .get(module)
                .and_then(|m| m.get(&name))
                .cloned();
            if let Some(defs) = exported_token {
                let key = Symbol::intern(&target_single);
                let prior = std::sync::Arc::make_mut(&mut self.routines_mut().token_defs)
                    .insert(key, defs);
                // A `use` in a block imports the token for that block only
                // (#21409): its scope's pop restores what this replaced.
                self.log_import_write(crate::runtime::ImportWrite::TokenDefs(key, prior));
                crate::runtime::regex_parse::TOKEN_DEFS_GEN
                    .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            }

            // If this exported sub carried a trait-modified value (e.g. a role
            // mixed in via a custom `is` trait), restore it as the `&name` env
            // binding so `&name ~~ Role` works after import.
            let exported_value = self
                .module
                .world
                .exported_sub_values
                .read()
                .get(module)
                .and_then(|m| m.get(&name))
                .cloned();
            if let Some(val) = exported_value {
                let bare_key = format!("&{name}");
                self.import_env_insert(&bare_key, val);
            }
        }
        if let Some(def) = monkey_see_no_eval_def {
            self.import_monkey_see_no_eval(&def)?;
        }
        for (name, symbol_tags) in vars {
            let is_mandatory = symbol_tags.contains("MANDATORY");
            if !import_all
                && !is_mandatory
                && !symbol_tags.iter().any(|tag| requested.contains(tag))
            {
                continue;
            }
            // The importing block declares it itself (ADR-8751).
            if self.block_binds_imported_var(&name) {
                self.note_block_bound_import(&name);
                self.alias_exported_enum_type(module, &name);
                continue;
            }
            let target = name.clone();
            if let Some(value) = self.exported_var_value(module, &name) {
                // An imported ENUM KEY is a package symbol/term, not a `$`-scalar,
                // so it goes into the enum-key namespace rather than under its own
                // plain `env` key — which, being sigil-less, is where a same-named
                // `my $s` lives (#7914). Importing `:s<time>` from
                // `CSS::Grammar::Defs` otherwise replaced the importing scope's
                // `$s` wholesale. See `runtime::enum_bare_names`.
                // A sigil-less constant is exported under its term key
                // (#9962), and is imported under it too: a `my $b` in the
                // importing scope is a different symbol. See
                // `runtime::term_names`.
                let term_spelling = crate::runtime::term_names::term_spelling(&target);
                let is_term = term_spelling.is_some();
                let is_enum_key = !is_term
                    && !crate::qualified::is_qualified_str(&target)
                    && !target.starts_with(['$', '@', '%', '&'])
                    && matches!(value.view(), ValueView::Enum { .. });
                let env_target = if is_enum_key {
                    crate::runtime::enum_bare_names::enum_bare_key_for_insert(&target)
                } else {
                    target.clone()
                };
                if !crate::qualified::is_qualified_str(&target) {
                    self.unsuppress_name(term_spelling.unwrap_or(&target));
                }
                // Slice F (env<->locals coherence): `import` writes the symbol
                // into env by name, but a later bare reference (e.g. an imported
                // `constant c`) may read a stale caller local slot when the
                // reverse env->locals pull is disabled. Record the imported
                // name (sigil stripped to match the local-slot key) so the
                // ImportModule opcode writes it through to the caller slot.
                //
                // An enum key is skipped: it names no caller local slot, and
                // recording it made the importing frame pull `env[<key>]` over a
                // same-named lexical's slot on the next frame reconcile — the
                // half of #7914 that turned the caller's `my $s` into `Any`.
                if !crate::qualified::is_qualified_str(&target) && !is_enum_key && !is_term {
                    let slot_name = match target.chars().next() {
                        Some('$' | '@' | '%') => target[1..].to_string(),
                        _ => target.clone(),
                    };
                    self.pending_rw_writeback_sources.push(slot_name);
                }
                // Part of the LOADING module's own lexical scope, whether or not
                // it is new to `env` (see `module_imported_names`).
                if !self.module.module_load_stack.is_empty()
                    && !crate::qualified::is_qualified_str(&target)
                {
                    let previous = self.env.get(&env_target).cloned();
                    self.module.module_imported_names.push((
                        env_target.clone(),
                        value.clone(),
                        previous,
                    ));
                }
                // A qualified package exported as itself is also reachable by its
                // last name part (`Fac::make` for `unit module P::Q::Fac is
                // export`); `resolve_package_alias_prefix` maps it back.
                let short_pkg = (!target.starts_with(['$', '@', '%', '&'])
                    && matches!(value.view(), ValueView::Package(_)))
                .then(|| {
                    let sym = crate::symbol::Symbol::intern(&target);
                    crate::qualified::is_qualified(sym)
                        .then(|| crate::qualified::unqualified_part(sym).as_str().to_string())
                })
                .flatten()
                .filter(|short| !short.is_empty());
                // An exported code variable (`our &unpack is export = ...`)
                // is a plain routine to the importer's call sites: a unit
                // whose `use` has a lexical import set reads it from there, as
                // it reads a `sub EXPORT` hook's routine. The by-name reader
                // hides the env alias from the unit's own imports (#12907).
                if let Some(routine) = target.strip_prefix('&')
                    && !crate::qualified::is_qualified_str(&target)
                {
                    let routine_value = value.deref_container();
                    if self.bind_hook_routine_lexically(routine, &routine_value) {
                        self.note_lexical_import_routine(&current_pkg, routine);
                        continue;
                    }
                    self.note_unit_hook_routine(routine, &routine_value);
                }
                self.import_env_insert(&env_target, value.clone());
                // The loading module's own routines run in their CALLER's env
                // once the load restores it, so they find a short type name
                // only through the package's alias table
                // (`resolve_package_alias_prefix`): `Level::error` inside a
                // `unit module LogP6` sub whose importer took only `:configure`.
                if let Some(short) = short_pkg.as_ref()
                    && !self.module.module_load_stack.is_empty()
                {
                    let importer_package = self.import_target_package_for_load();
                    crate::runtime::cow_table_mut(&mut self.types.package_type_aliases)
                        .entry(importer_package)
                        .or_default()
                        .entry(short.clone())
                        .or_insert_with(|| target.clone());
                }
                // A built-in type of the same spelling (`Endian`, seeded as a
                // bare name marker) is no local binding: the exported type
                // takes the short name over it.
                if let Some(short) = short_pkg
                    && self.env.get(&short).is_none_or(|bound| match bound.view() {
                        ValueView::Package(p) => p.as_str() == short,
                        ValueView::Str(s) => s.as_str() == short,
                        _ => false,
                    })
                {
                    self.unsuppress_name(&short);
                    // Part of the loading module's own lexical scope too (see
                    // `module_imported_names`).
                    if !self.module.module_load_stack.is_empty() {
                        self.module.module_imported_names.push((
                            short.clone(),
                            value.clone(),
                            None,
                        ));
                    }
                    self.import_env_insert(&short, value);
                }
            }
        }
        Ok(())
    }

    /// Load a module without importing its exports (Raku `need` keyword).
    pub(crate) fn need_module(&mut self, module: &str) -> Result<(), RuntimeError> {
        // A module never sees its importer's parse-time imports (ADR-17558
        // §7.19).
        self.with_parse_time_imports_hidden(|interp| interp.need_module_inner(module))
    }

    fn need_module_inner(&mut self, module: &str) -> Result<(), RuntimeError> {
        // `$*REPO`'s chain is asked first, even for a module loaded already
        // (ADR-20604).
        self.consult_repo_chain_once(module)?;
        let is_nested_need = !self.module.module_load_stack.is_empty();
        // Another thread loading the same module finishes first (ADR-17216).
        let _claim = self.claim_module_load(module);
        if self.module.world.loaded_modules.read().contains(module) {
            self.replay_module_visibility_grant(module);
            return Ok(());
        }
        if self.module.module_load_stack.iter().any(|m| m == module) {
            let mut chain = self.module.module_load_stack.clone();
            chain.push(module.to_string());
            return Err(RuntimeError::new(format!(
                "circular module dependency detected: {}",
                chain.join(" -> ")
            )));
        }
        self.module.module_load_stack.push(module.to_string());
        let class_snapshot = self.registry().classes.clone();
        let env_snapshot: rustc_hash::FxHashSet<Symbol> = self.env.keys().copied().collect();
        let package_symbols_before = self.module.module_toplevel.package_symbols.clone();
        // `need` withholds only the *import* into the caller's lexical
        // scope: the module's `is export` routines are still registered, so
        // its own `Mod::EXPORT::<tag>` stashes are populated as in Rakudo
        // (a `sub EXPORT` hook re-exports them, #10683). Clear the flag
        // explicitly, since an enclosing compunit-repository load may have
        // set it.
        let saved = std::mem::replace(&mut self.module.suppress_exports, false);
        let saved_no_import = std::mem::replace(&mut self.module.loading_without_import, true);
        let result = self.load_module(module);
        self.module.loading_without_import = saved_no_import;
        self.module.suppress_exports = saved;
        self.module.module_load_stack.pop();
        if result.is_ok() {
            let short_name = if let Some((_, short)) =
                crate::qualified::split_qualified(crate::qualified::known_symbol(module))
                    .map(|(head, tail)| (head.as_str(), tail.as_str()))
            {
                short.to_string()
            } else {
                module.to_string()
            };
            let class_names: Vec<String> = self
                .registry()
                .classes
                .keys_added_since(&class_snapshot)
                .cloned()
                .collect();
            for class_name in &class_names {
                crate::runtime::cow_table_mut(
                    &mut self.module.world.need_hidden_classes.write_guard(),
                )
                .insert(class_name.clone());
                if let Some((_, short)) =
                    crate::qualified::split_qualified(crate::qualified::known_symbol(class_name))
                        .map(|(head, tail)| (head.as_str(), tail.as_str()))
                {
                    crate::runtime::cow_table_mut(
                        &mut self.module.world.need_hidden_classes.write_guard(),
                    )
                    .insert(short.to_string());
                }
            }
            // A module's top-level package-qualified symbols live off the env
            // (ADR-0084 §2 group 2), so the new ones are scanned alongside.
            let new_package_symbols = self
                .module
                .module_toplevel
                .package_symbols
                .keys()
                .filter(|k| !package_symbols_before.contains_key(*k));
            for key in self.env.keys().chain(new_package_symbols) {
                if env_snapshot.contains(key) {
                    continue;
                }
                if key.starts_with("$")
                    || key.starts_with("@")
                    || key.starts_with("%")
                    || key.starts_with("&")
                {
                    continue;
                }
                let key_s = key.resolve();
                let key_short = crate::qualified::last_segment(*key).as_str();
                if !key_short
                    .chars()
                    .next()
                    .is_some_and(|c| c.is_ascii_uppercase())
                {
                    continue;
                }
                if is_nested_need || key_short != short_name {
                    crate::runtime::cow_table_mut(
                        &mut self.module.world.need_hidden_classes.write_guard(),
                    )
                    .insert(key_s.clone());
                    crate::runtime::cow_table_mut(
                        &mut self.module.world.need_hidden_classes.write_guard(),
                    )
                    .insert(key_short.to_string());
                }
            }
            if is_nested_need {
                crate::runtime::cow_table_mut(
                    &mut self.module.world.need_hidden_classes.write_guard(),
                )
                .insert(short_name);
            }
            crate::runtime::cow_table_mut(&mut self.module.world.loaded_modules.write_guard())
                .insert(module.to_string());
        }
        result
    }

    pub(crate) fn no_module(&mut self, module: &str) -> Result<(), RuntimeError> {
        if module == "strict" {
            self.module.strict_mode = false;
            self.mark_strict_pragma(false);
        } else if module == "fatal" {
            self.module.fatal_mode = false;
            self.module.lexical_fatal_mode = false;
        } else if module == "MONKEY-SEE-NO-EVAL" || module == "MONKEY" {
            self.set_monkey_see_no_eval(false);
        }
        Ok(())
    }
}
