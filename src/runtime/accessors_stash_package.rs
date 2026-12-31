//! Whole-stash materialization for a package (`P::`, `::("P")`, `.WHO`).
use super::accessors_stash_keyed::EnvStashMember;
use super::*;
use crate::value::ValueMap;
use crate::value::ValueView;

impl Interpreter {
    // Cost: GLOBAL: O(v + c), v = entries scanned across the env and registries,
    // c = candidate code values captured for the package's multi routines.
    // Rakudo: O(1) (the package's persistent Stash) -- see #9171. A named package:
    // O(k + t + c), k = interned names under the package (the package index),
    // t = registered classes, roles and package declarations.
    pub(crate) fn package_stash_value(&mut self, package: &str) -> Value {
        // A stash lists every routine of the package, and a member's code
        // value captures the callees of its body, wherever they are
        // (ADR-21203).
        self.materialize_all_pending();
        self.package_stash_value_with(package, false)
    }

    /// [`Self::package_stash_value`] for a `&self` caller, which cannot
    /// materialize deferred registrations: it asserts, in a debug build, that
    /// none is pending (ADR-21203).
    // Cost: as `package_stash_value`.
    pub(crate) fn package_stash_value_ref(&self, package: &str) -> Value {
        debug_assert!(
            !self.types.routines().functions.has_pending_under(package),
            "a `&self` stash read of {package:?} while its routines are deferred (ADR-21203)"
        );
        self.package_stash_value_with(package, false)
    }

    /// [`Self::package_stash_value_ref`] for a caller that reads only a
    /// sigil-less (type or term) name out of the stash: a deferred routine
    /// would only be a missing `&name` entry, which such a read never asks
    /// for, so nothing is asserted (ADR-21203).
    // Cost: as `package_stash_value`.
    pub(crate) fn package_stash_value_ref_for_type(&self, package: &str) -> Value {
        self.package_stash_value_with(package, false)
    }

    /// `GLOBAL`'s stash including what the loaded modules' merges put there:
    /// the view a file-system CompUnit's `globalish-package` navigates
    /// (`.globalish-package<Pkg>`), which is the loaded module's own packages.
    // Cost: as `package_stash_value`.
    pub(crate) fn globalish_stash_value(&self) -> Value {
        debug_assert!(
            !self.types.routines().functions.has_pending(),
            "the merged GLOBAL stash read while registrations are deferred (ADR-21203)"
        );
        self.package_stash_value_with("GLOBAL", true)
    }

    /// The symbols of the `CORE::` stash: the core types and terms, and every
    /// built-in routine that has a first-class `&name` value.
    // Cost: O(b), b = built-in names (about 1500), one resolution each.
    fn core_stash_symbols(&self) -> ValueMap {
        let mut symbols = ValueMap::default();
        if let Some(topic) = self.core_stash_member("CORE", "$_") {
            symbols.insert("$_".to_string(), topic);
        }
        for name in Self::core_term_and_type_names() {
            if let Some(value) = self.core_setting_symbol(name) {
                symbols.insert(name.to_string(), value);
            }
        }
        // One list for `CORE::`, `SETTING::` and the suggestion walk (#20079).
        for &name in crate::runtime::setting_routine_names::core_routine_names() {
            // A name the program (or an import) also declares must still be the
            // CORE routine here, never the user's (`CORE::<&not>` under a
            // `sub not`); only those pay for a captured-env Sub.
            let value = if self.user_declares_routine(name) {
                self.core_routine_sub(name)
            } else {
                self.resolve_code_var_unshadowed(name)
            };
            if !value.is_nil() {
                symbols.insert(format!("&{name}"), value);
            }
        }
        symbols
    }

    /// [`Self::package_stash_value`]; `module_merges` keeps in a `GLOBAL`
    /// stash the entries only a module merge put there (#13802).
    // Cost: as `build_package_stash`, plus `without_deleted_members`.
    fn package_stash_value_with(&self, package: &str, module_merges: bool) -> Value {
        let stash = self.build_package_stash(package, module_merges);
        self.without_deleted_members(package, stash)
    }

    /// The members of `export_package`, the `EXPORT` package of `module`: one
    /// package for each tag something is exported with, and `ALL`.
    // Cost: O(e * t), e = the module's exports, t = tags of each.
    fn export_tag_packages(&self, export_package: &str, module: &str) -> ValueMap {
        let mut tags = std::collections::BTreeSet::new();
        // A package-less compunit's exports are recorded under GLOBAL;
        // the module the load attributed them to still names them
        // (`CompUnit::Handle.export-package`, #15371).
        let exported_subs_r = self.module.world.exported_subs.read();
        let module_owned_exports_r = self.module.world.module_owned_exports.read();
        if let Some(subs) = exported_subs_r
            .get(module)
            .or_else(|| module_owned_exports_r.get(module))
        {
            for tagset in subs.values() {
                tags.extend(tagset.iter().cloned());
            }
        }
        if let Some(vars) = self.module.world.exported_vars.read().get(module) {
            for tagset in vars.values() {
                tags.extend(tagset.iter().cloned());
            }
        }
        // `ALL` is always a member of an EXPORT package — it is the
        // everything-tag, not a tag any symbol is declared with, so it never
        // appears in the collected tag sets. Leaving it out made
        // `::('Mod::EXPORT::ALL')` (resolved one component at a time) fail on
        // the last step even though the whole name resolves.
        tags.insert("ALL".to_string());
        let mut symbols: ValueMap = ValueMap::default();
        for tag in tags {
            symbols.insert(
                tag.clone(),
                Value::package(Symbol::intern(&Self::qualify_stash_name(
                    export_package,
                    &tag,
                ))),
            );
        }
        symbols
    }

    /// The stash of `package` with every symbol the program ever put in it.
    fn build_package_stash(&self, package: &str, module_merges: bool) -> Value {
        // The program's own `EXPORT` is kept under the package it runs in.
        if package == "EXPORT" && !self.module.loaded_module_units().contains(&self.current_unit) {
            let exports_anything = self.module.world.exported_subs.read().contains_key("GLOBAL")
                || self.module.world.exported_vars.read().contains_key("GLOBAL");
            let tags = if exports_anything {
                self.export_tag_packages(package, "GLOBAL")
            } else {
                ValueMap::default()
            };
            return self.package_stash_instance(package, tags);
        }
        let package_name = Self::normalize_stash_package(package);
        // Classified once for the whole build (every member loop below asks).
        let package_sym = Symbol::intern(&package_name);
        let pkg_is_global = package_sym == crate::symbol::wk::global_package();

        // CORE:: / SETTING:: list the core types and the core routines
        // (`&print`, `&say`, ...); the routine values resolve through the
        // same lazy `CORE::name` lookup `CORE::.<&not>` uses.
        if matches!(package_name.as_str(), "CORE" | "SETTING") {
            return self.package_stash_instance(package, self.core_stash_symbols());
        }

        // PROCESS:: pseudo-package: exposes process-level dynamic variables
        // like $*PROGRAM, $*PID, %*ENV, @*ARGS, etc.
        // PROCESS::<$PROGRAM> looks up key "$PROGRAM" in the stash.
        //
        // Dynamic vars are visible across the whole caller chain (that's what
        // makes them dynamic), not just the CURRENT frame's own `self.env` --
        // a `PROCESS::<$X> = ...` set in an outer frame must still resolve
        // from a callee (e.g. Log::Timeline's `PROCESS::<$LOG-TIMELINE-OUTPUT>`,
        // set at the mainline and read from deep inside its logging subs). Reuse
        // `dynamic_pseudo_stash_entries` (the same caller-chain walk backing
        // `DYNAMIC::`) instead of only scanning `self.env`, which silently
        // dropped every outer-frame dynamic once called from a sub.
        if package_name == "PROCESS" {
            let symbols = self.process_stash_entries();
            return self.package_stash_instance(package, symbols);
        }

        // Bool is a built-in enum whose members are not registered through the
        // usual enum path; its stash still exposes them (`Bool::.values`).
        if package_name == "Bool" {
            let mut symbols: ValueMap = ValueMap::default();
            symbols.insert("False".to_string(), Value::FALSE);
            symbols.insert("True".to_string(), Value::TRUE);
            return self.package_stash_instance(package, symbols);
        }

        if let Some((module, tag)) = crate::runtime::accessors_stash::package_export_tag_parts(package) {
            let mut symbols: ValueMap = ValueMap::default();
            // A package-less compunit's exports are recorded under GLOBAL;
            // the module the load attributed them to still names them
            // (`CompUnit::Handle.export-package`, #15371). Cloned out of the
            // world tables so no guard is held across the loop's calls.
            let subs = {
                let exported_subs_r = self.module.world.exported_subs.read();
                let module_owned_exports_r = self.module.world.module_owned_exports.read();
                exported_subs_r
                    .get(module)
                    .or_else(|| module_owned_exports_r.get(module))
                    .cloned()
            };
            if let Some(subs) = subs.as_ref() {
                for (name, tags) in subs {
                    if tag != "ALL" && !tags.contains(tag) {
                        continue;
                    }
                    let fq =
                        crate::qualified::qualified(Symbol::intern(module), Symbol::intern(name));
                    let fq = fq.as_str();
                    // A natively-provided module's routines are registered
                    // under their BARE name (there is no `Mod::name`
                    // `FunctionDef` to find), so the package-qualified lookup
                    // yields Nil and the stash entry would exist with no value
                    // behind it -- `::("Test::EXPORT::DEFAULT::&ok")` resolved
                    // the path and then answered Nil.
                    // A scoped family's export holds the candidates the module
                    // imported too, which a by-name read of its own does not.
                    let mut code = if !name.contains(":<") && self.module.operator_has_import_scope(name) {
                        self.export_alias_code_value(module, name)
                    } else {
                        Value::NIL
                    };
                    if code.is_nil() {
                        code = self.resolve_code_var(fq);
                    }
                    if code.is_nil() {
                        code = self.export_alias_code_value(module, name);
                    }
                    if code.is_nil() {
                        code = self.resolve_code_var(name);
                    }
                    symbols.insert(format!("&{name}"), code);
                }
            }
            if let Some(vars) = self.module.world.exported_vars.read().get(module) {
                for (name, tags) in vars {
                    if tag != "ALL" && !tags.contains(tag) {
                        continue;
                    }
                    let val = self.exported_var_value(module, name).unwrap_or(Value::NIL);
                    // A term export is published under its spelling (#9962).
                    symbols.insert(self.exported_var_stash_key(module, name), val);
                }
            }
            return self.package_stash_instance(package, symbols);
        }

        if let Some(module) = crate::runtime::accessors_stash::package_export_module(&package_name)
        {
            let tags = self.export_tag_packages(&package_name, module);
            return self.package_stash_instance(package, tags);
        }

        let mut symbols: ValueMap = ValueMap::default();
        let is_lowercase_export_stash =
            package_name == "EXPORT::all" || package_name.ends_with("::EXPORT::all");

        // Top-level `our` variables live in GLOBAL. They persist in the flat
        // `our_vars` store (keyed by bare name), separate from the env, so the
        // env scan below never sees them; add them explicitly so
        // `GLOBAL::.<$x>` / `::("GLOBAL")::('$x')` find package-scoped `our`
        // declarations. Only GLOBAL and the root get these; a named user
        // package must not vacuum up every bare `our` name.
        if crate::qualified::is_global_package(package_sym) {
            for (key, val) in self.lexicals.our_vars.snapshot().iter() {
                // `our_vars` carries both a bare mirror (`o`) and a
                // fully-qualified one (`GLOBAL::o`) for a root-scope `our`
                // declaration. The qualified spelling is the *same* symbol,
                // not a sub-package member named literally "GLOBAL" -- strip
                // the self-qualification before deciding what kind of member
                // this is (a genuine cross-package key like `Mod::modvar`
                // still yields its head as a sub-package, same as the env
                // scan below).
                let effective_key = key.strip_prefix("GLOBAL::").unwrap_or(key.as_str());
                if let Some(head) = crate::runtime::accessors_stash::stash_tail_sub_package(effective_key) {
                    // `our_vars` also carries internal bookkeeping markers
                    // qualified the same way a real sub-package would be
                    // (e.g. `__mutsu_sigilless_readonly::EvalPreseedTerm`);
                    // these are not user-visible symbols.
                    if head.is_empty()
                        || crate::runtime::accessors_stash::env_tail_has_sigil(head)
                        || head.starts_with("__mutsu_")
                    {
                        continue;
                    }
                    symbols.entry(head.to_string()).or_insert_with(|| {
                        Value::package(Symbol::intern(&Self::qualify_stash_name(
                            &package_name,
                            head,
                        )))
                    });
                    continue;
                }
                // A root `our $x` lives in a shared cell under `GLOBAL::x`
                // (`DeclareOurScalar`); the `our_vars` mirror is a plain copy.
                // Publish the cell, so a write through the stash entry
                // (`for OUR::.kv -> \k, \v { v = Nil }`, P5reset) lands in
                // the variable.
                // An unsigiled stash entry (`GLOBAL::{"a"} = 1`) is marked a
                // term: its stash key is the bare name, not the `$` scalar
                // its store key also spells (#20913).
                let is_term = !effective_key.starts_with(['$', '@', '%', '&', '*', '\\'])
                    && [key.as_str(), effective_key].iter().any(|k| {
                        Symbol::lookup(k).is_some_and(|sym| self.lexicals.our_table().is_term_key(sym))
                    });
                let stash_key = if is_term {
                    effective_key.to_string()
                } else {
                    Self::add_sigil_prefix(effective_key)
                };
                symbols
                    .entry(stash_key)
                    .or_insert_with(|| {
                        let global = crate::qualified::qualified(
                            crate::sym!("GLOBAL"),
                            Symbol::intern(effective_key),
                        );
                        match self.env.get(global.as_str()) {
                            Some(cell) if cell.is_container_ref() => cell.clone(),
                            _ => val.clone(),
                        }
                    });
            }
        }

        // A module's top-level package-qualified symbols live off the env
        // (ADR-0084 §2 group 2); an env binding of the same key shadows one.
        let package_symbols = self
            .module
            .module_toplevel
            .package_symbols
            .iter()
            .filter(|(key, _)| !self.env.contains_key_sym(**key));
        // The keys of `GLOBAL`'s `our` enums are terms of the package. The env
        // holds the lexical bindings of enum keys, a `my enum`'s among them,
        // which are no members.
        if pkg_is_global {
            for (name, val) in self.package_enum_keys("GLOBAL") {
                symbols.insert(name, val);
            }
        }
        // A named package's members are qualified keys naming it, so only the
        // names the package index lists can be any (#9171); GLOBAL's members
        // are every bare key, and its scans stay whole.
        let candidates: Option<Vec<Symbol>> =
            (!pkg_is_global).then(|| named_stash_candidates(&package_name));
        let env_entries: Vec<(&Symbol, &Value)> = match &candidates {
            Some(names) => names
                .iter()
                .filter_map(|name| self.env.iter_get_sym(*name).map(|v| (name, v)))
                .chain(names.iter().filter_map(|name| {
                    self.module
                        .module_toplevel
                        .package_symbols
                        .get(name)
                        .filter(|_| !self.env.contains_key_sym(*name))
                        .map(|v| (name, v))
                }))
                .collect(),
            None => self
                .env
                .iter()
                .chain(package_symbols)
                .collect(),
        };
        for (key, val) in env_entries {
            let key_s = key.resolve();
            if self.types.binds_lexical_type(&key_s, val)
                || (pkg_is_global && self.types.binds_enum_of_a_package(&key_s, val))
            {
                continue;
            }
            match self.env_stash_member(&key_s, &package_name) {
                Some(EnvStashMember::Value(stash_key)) => {
                    let stash_key = type_member_stash_key(val, &key_s, stash_key);
                    symbols.insert(stash_key, val.clone());
                }
                Some(EnvStashMember::SubPackage(head)) => {
                    let qualified = Self::qualify_stash_name(&package_name, &head);
                    // `E::a` of a `my enum E` is a name in a lexical type, and
                    // so is that of a package's enum in the body declaring it.
                    if self.types.is_lexical_type(&qualified)
                        || (pkg_is_global && enum_key_of_a_package(&head, val))
                    {
                        continue;
                    }
                    symbols
                        .entry(head)
                        .or_insert_with(|| Value::package(Symbol::intern(&qualified)));
                }
                None => {}
            }
        }

        // A named package's `our` symbols also live in the flat `our_vars`
        // store -- that is where an `our` declared in a branch that never RAN
        // is pre-installed (`EndWalker::install_our_symbol`), so a dead-branch
        // `class Foo { if False { our $c = 1 } }` still lists `$c`. `or_insert`
        // so a live env value always wins over the pre-installed type object.
        // A root `our` (`our $x` at the mainline, `GLOBAL::<$x> = ...`) is
        // in the env only of the frame that declared it; read from a routine,
        // the store is where it lives (#18835).
        if pkg_is_global {
            let table = self.lexicals.our_table();
            for (key, val) in table.iter() {
                if let Some(stash_key) = self.root_our_stash_key(key, val) {
                    symbols.entry(stash_key).or_insert_with(|| val.clone());
                }
            }
        }
        if let Some(names) = &candidates {
            let mut sub_packages = Vec::new();
            for name in names {
                let key = name.as_str();
                // A package object's stash is the package's own, whichever unit
                // asks (`ModA.WHO` inside `ModB`'s routine): read the `our`
                // store directly, not through `get_our_var`, which redirects a
                // package this running unit did not merge to the empty store
                // a qualified `$ModA::x` read uses (#17054).
                let Some(val) = self.lexicals.our_table().get(key).cloned() else {
                    continue;
                };
                match self.our_var_stash_member(key, &package_name) {
                    Some(EnvStashMember::Value(stash_key)) => {
                        let stash_key = type_member_stash_key(&val, key, stash_key);
                        symbols.entry(stash_key).or_insert_with(|| val.clone());
                    }
                    // Listed after the direct members, so a sub-package's own
                    // `our` entry (`tmp::Foo`) is not shadowed by the
                    // placeholder for a term nested in it (`tmp::Foo::Bar`,
                    // #17475).
                    Some(EnvStashMember::SubPackage(head)) => sub_packages.push(head),
                    None => {}
                }
            }
            for head in sub_packages {
                let qualified = Self::qualify_stash_name(&package_name, &head);
                symbols
                    .entry(head)
                    .or_insert_with(|| Value::package(Symbol::intern(&qualified)));
            }
        }

        // Enum members are stored in the enum registry as `(name, value)`
        // pairs, while the package stash is assembled from ordinary lexical
        // and package bindings. Reconstruct the enum's members here so an
        // indirect package lookup such as `EnumBits::{"OPEN_READONLY"}` can
        // traverse a type object captured through a parametric role.
        if let Some(variants) = self.types.registry().enum_types.get(&package_name) {
            for (index, (key, value)) in variants.iter().enumerate() {
                symbols.entry(key.clone()).or_insert_with(|| {
                    Value::enum_parts(
                        Symbol::intern(package_name.as_str()),
                        Symbol::intern(key),
                        value.clone(),
                        index,
                    )
                });
            }
        }

        let mut registered_routines = std::collections::HashSet::new();
        let registry = self.types.routines();
        let functions: Vec<(Symbol, Arc<FunctionDef>)> = match &candidates {
            Some(names) => names
                .iter()
                .filter_map(|name| {
                    registry.functions.get_materialized(*name).map(|def| (*name, def.clone()))
                })
                .collect(),
            // Pending keys are package-qualified and never under this
            // package here (taken or asserted above), so they are not members.
            None => registry
                .functions
                .iter_materialized()
                .map(|(key, def)| (*key, def.clone()))
                .collect(),
        };
        drop(registry);
        // An `our sub` another thread declared (`EVAL 'our sub f {...}'` on a
        // worker) is a member of its package's stash on every thread
        // (ADR-17216 §3.5): it is in the world routine map, not this thread's
        // lexical routine table.
        let mut functions = functions;
        functions.extend(self.published_routines_not_local(candidates.as_deref()));
        // A loaded module's own routines are its importers' lexicals, never
        // `GLOBAL` members (#13802).
        let module_units = (pkg_is_global && !module_merges).then(|| self.module.unpublished_module_units());
        // Likewise the unit's own `EXPORT` stash (`EXPORT::DEFAULT::`): a
        // package-less module's exports land in the same table, but they are
        // that module's, except to the module's own code (its `sub EXPORT`
        // reading `EXPORT::all::`) (#13854).
        let module_units = module_units.or_else(|| {
            (package_name == "EXPORT" || package_name.starts_with("EXPORT::")).then(|| {
                let mut units = self.module.loaded_module_units();
                units.remove(&self.current_unit);
                units
            })
        });
        // The package's name may name another package by now (`GLOBAL::<A> :=
        // B`, `merge-symbols`): its routines are then not the ones the
        // qualified names reach.
        let names_other_package = !pkg_is_global
            && self
                .resolve_package_alias_prefix(&format!("{package_name}::_"))
                .is_some();
        for (key, def) in &functions {
            let key_s = key.resolve();
            let Some(base) = self.routine_stash_member(&key_s, &package_name, true) else {
                continue;
            };
            if let Some(units) = &module_units
                && self.io.routine_declared_in_units(def, units)
            {
                continue;
            }
            // A package-less top-level routine of a module file whose only
            // package block shares the file's name is registered under that
            // package so `use` can find it, but it is the file's own lexical
            // routine -- declared in GLOBAL -- not a member of the package's
            // stash (`CG6::.keys` is empty in raku for `class CG6 {}; sub f is export {}`).
            if !pkg_is_global
                && !is_lowercase_export_stash
                && package_name != "EXPORT"
                && !package_name.starts_with("EXPORT::")
                && def.package == crate::symbol::wk::global_package()
                && key_s != crate::qualified::qualified(def.package, def.name).as_str()
            {
                continue;
            }
            if !registered_routines.insert(base.to_string()) {
                continue;
            }
            // A custom EXPORT hook reads the lowercase stash as a source of
            // first-class code values (`EXPORT::all::{...}:p`). Preserve the
            // compiled definition there; ordinary package stashes resolve
            // their qualified routine values.
            if is_lowercase_export_stash {
                symbols.entry(format!("&{base}")).or_insert_with(|| {
                    let candidates = self.resolve_all_multi_candidates(base);
                    if candidates.len() > 1 {
                        self.sub_value_from_multi_candidates(base, candidates)
                    } else {
                        self.sub_value_from_function_def((**def).clone())
                    }
                });
            } else if names_other_package {
                let candidates: Vec<Arc<FunctionDef>> = functions
                    .iter()
                    .filter(|(key, _)| {
                        self.routine_stash_member(key.as_str(), &package_name, true) == Some(base)
                    })
                    .map(|(_, def)| Arc::clone(def))
                    .collect();
                symbols.insert(
                    format!("&{base}"),
                    if candidates.len() > 1 {
                        self.sub_value_from_multi_candidates(base, candidates)
                    } else {
                        self.sub_value_from_function_def((**def).clone())
                    },
                );
            } else {
                let qualified = crate::qualified::qualified(def.package, def.name);
                let mut code = self.resolve_code_var(qualified.as_str());
                // The routine of a unit whose symbols are merged nowhere here
                // (`$*REPO.need`) has no name to resolve: only its stash
                // reaches it.
                if code.is_nil() {
                    code = self.sub_value_from_function_def((**def).clone());
                }
                symbols.insert(format!("&{base}"), code);
            }
        }

        // An `our token` is a stash member like an `our sub`; its value is
        // the Regex `&G::t` names.
        let our_tokens = std::sync::Arc::clone(&self.types.routines().our_tokens);
        for key in our_tokens.iter() {
            let key_s = key.resolve();
            let Some(base) = self.routine_stash_member(&key_s, &package_name, true) else {
                continue;
            };
            if registered_routines.insert(base.to_string()) {
                symbols.insert(format!("&{base}"), self.resolve_code_var(&key_s));
            }
        }

        // A custom EXPORT hook commonly reads the lowercase stash as a
        // source of first-class code values (`EXPORT::all::{...}:p`).  The
        // registry loop above covers exported subs, but code-valued `our
        // constant &alias is export(...)` declarations live in
        // `exported_vars` instead.  Include those entries in the process-wide
        // lowercase view as well; this is the view used while a module's
        // custom EXPORT hook is running, before its module-qualified stash is
        // available through a lexical package binding.
        if is_lowercase_export_stash {
            for (module, vars) in self.module.world.exported_vars.read().iter() {
                for name in vars.keys() {
                    if let Some(value) = self.exported_var_value(module, name) {
                        let value = if let (true, ValueView::Sub(data)) =
                            (name.starts_with('&'), value.view())
                        {
                            // Code-valued export aliases such as `&distinct =
                            // &uniq` must point at the same first-class
                            // dispatcher as their source.  The source entry
                            // was materialized by the registry loop above;
                            // reusing it preserves `=:=` identity and the
                            // complete multi-candidate family.
                            symbols
                                .get(&format!("&{}", data.name))
                                .cloned()
                                .unwrap_or(value)
                        } else {
                            value
                        };
                        let key = crate::runtime::term_names::term_spelling(name).unwrap_or(name);
                        symbols.entry(key.to_string()).or_insert(value);
                    }
                }
            }
        }

        // A module that exports anything has an `EXPORT` member in its stash
        // (`module Foo { our sub bar is export {} }` gives `Foo::.keys` ==
        // `(&bar EXPORT)` in Rakudo). Without it, walking a name one component
        // at a time — which is what `::('Foo::EXPORT::ALL')` does — stopped at
        // `EXPORT` even though `Foo::EXPORT::ALL` resolves when spelled whole.
        // The program's own `EXPORT` is a lexical of its unit, and `GLOBAL`
        // lists none.
        if !pkg_is_global
            && (self
                .module
                .world.exported_subs.read()
                .contains_key(package_name.as_str())
                || self
                    .module
                    .world.exported_vars.read()
                    .contains_key(package_name.as_str()))
        {
            symbols.entry("EXPORT".to_string()).or_insert_with(|| {
                Value::package(Symbol::intern(&format!("{package_name}::EXPORT")))
            });
        }

        // A `proto sub` is held in its own registry, not in `functions`, so the
        // loop above never saw it — `module M { our proto sub f(|) {*} }` had an
        // empty stash and `::('M::&f')` was a Failure. Its candidates are not
        // stash members in Rakudo either (a bare `multi` is lexical); the proto
        // is the one visible name, and it is visible exactly when it is `our`.
        let registry = self.types.routines();
        let proto_functions: Vec<(Symbol, Arc<FunctionDef>)> = match &candidates {
            Some(names) => names
                .iter()
                .filter_map(|name| {
                    registry
                        .proto_functions
                        .get(name)
                        .map(|def| (*name, def.clone()))
                })
                .collect(),
            None => registry
                .proto_functions
                .iter()
                .map(|(key, def)| (*key, def.clone()))
                .collect(),
        };
        drop(registry);
        for (key, def) in &proto_functions {
            let key_s = key.resolve();
            let Some(base) = self.routine_stash_member(&key_s, &package_name, false) else {
                continue;
            };
            if !registered_routines.insert(base.to_string()) {
                continue;
            }
            let qualified = crate::qualified::qualified(def.package, def.name);
            symbols.insert(
                format!("&{base}"),
                self.resolve_code_var(qualified.as_str()),
            );
        }

        let types = self.types.registry();
        let class_names = member_type_names(&package_name, types.classes.keys());
        for class_name in class_names {
            let class_short = crate::qualified::last_segment(Symbol::intern(class_name)).as_str();
            if (package_name == "MY" || pkg_is_global)
                && (self.module.world.need_hidden_classes.read().contains(class_name)
                    || self.module.world.need_hidden_classes.read().contains(class_short))
            {
                continue;
            }
            // A plain role's pun (`R\0pun<id>`, #20789) is reached through
            // the role, never by name: neither it nor the packages its name
            // implies are stash members (`role A::R`'s pun must not make `A`
            // a GLOBAL member where the module declaring it is not merged).
            if crate::runtime::role_plain_pun::plain_role_pun_source(class_name).is_some() {
                continue;
            }
            // Skip classes hidden from package stash lookups (transitive deps)
            if package_name != "MY"
                && !pkg_is_global
                && self.types.package_stash_hidden.contains(class_name)
            {
                continue;
            }
            // GLOBAL is the root package: `stash_member_tail` treats every
            // registered class as a match (there is no `GLOBAL::` prefix to
            // require), which otherwise drags every builtin type (`Int`,
            // `Promise`, `Thread`, ...) into the user's own GLOBAL stash. Real
            // Raku keeps core types in the setting, not the user's GLOBAL --
            // only a class the user actually declared (`class`/`package`/
            // `module`/`grammar`) is a genuine GLOBAL member.
            if pkg_is_global && !self.types.user_declared_classes.contains(class_name) {
                continue;
            }
            // Skip my-scoped classes (they should not appear in the package stash)
            if self.types.is_my_scoped_package_item(class_name) {
                continue;
            }
            // A type only a metaobject minted (`Metamodel::GrammarHOW.new_type(
            // :name<A::B::G>)`) is installed nowhere until something binds it
            // (`A::B.WHO.BIND-KEY('G', $g)`, which the stash then lists on its
            // own): neither it nor the packages its name implies are members, so
            // a fresh `A` stub's stash is empty (Grammar::BNF's `modern-install`).
            if !self.types.user_declared_classes.contains(class_name)
                && (self.types.registry().minted_type_names.contains(class_name)
                    || super::metamodel_new_type::is_minted_type_name(class_name))
            {
                continue;
            }
            let Some(rest) = crate::runtime::accessors_stash::stash_member_tail(class_name, &package_name) else {
                continue;
            };
            // An anonymous declaration (`class { }`, `anon class Foo { }`) is
            // installed nowhere (#21636).
            if rest.is_empty() || crate::runtime::accessors_stash_keyed::is_anon_declaration_key(rest) {
                continue;
            }
            // `class M::c2` inside `module M` is the plain member `c2`.
            if let Some(member) = crate::runtime::accessors_stash_keyed::self_qualified_member(rest, &package_name) {
                symbols
                    .entry(member.to_string())
                    .or_insert_with(|| Value::package(Symbol::intern(class_name)));
                continue;
            }
            if let Some(head) = crate::runtime::accessors_stash::stash_tail_sub_package(rest) {
                symbols.entry(head.to_string()).or_insert_with(|| {
                    Value::package(Symbol::intern(&Self::qualify_stash_name(
                        &package_name,
                        head,
                    )))
                });
                continue;
            }
            symbols.entry(rest.to_string()).or_insert_with(|| {
                Value::package(Symbol::intern(&Self::qualify_stash_name(
                    &package_name,
                    rest,
                )))
            });
        }
        let role_names = member_type_names(&package_name, types.roles.keys());
        for role_name in role_names {
            // Skip roles hidden from package stash lookups (transitive deps)
            if package_name != "MY"
                && !pkg_is_global
                && self.types.package_stash_hidden.contains(role_name)
            {
                continue;
            }
            // GLOBAL is the root package: same reasoning as the classes loop
            // above -- only a role the user actually declared is a genuine
            // GLOBAL member, not every built-in role (`Positional`, `Iterable`, ...).
            if pkg_is_global && !self.types.registry().user_declared_roles.contains(role_name) {
                continue;
            }
            // A `my role` is lexical: like a `my class` (classes loop above) it
            // is never a member of the enclosing package's stash.
            if self.types.is_my_scoped_package_item(role_name) {
                continue;
            }
            let Some(rest) = crate::runtime::accessors_stash::stash_member_tail(role_name, &package_name) else {
                continue;
            };
            if rest.is_empty() || crate::runtime::accessors_stash_keyed::is_anon_declaration_key(rest) {
                continue;
            }
            if let Some(head) = crate::runtime::accessors_stash::stash_tail_sub_package(rest) {
                symbols.entry(head.to_string()).or_insert_with(|| {
                    Value::package(Symbol::intern(&Self::qualify_stash_name(
                        &package_name,
                        head,
                    )))
                });
                continue;
            }
            symbols.entry(rest.to_string()).or_insert_with(|| {
                Value::package(Symbol::intern(&Self::qualify_stash_name(
                    &package_name,
                    rest,
                )))
            });
        }

        self.add_subset_members(&package_name, &mut symbols);
        self.add_enum_members(&package_name, &mut symbols);

        // A qualified `package`/`module` a module's mainline declared is not
        // bound in the frame env (ADR-0084 §7.6), so the env scan above misses
        // it; its kind record is the persistent one.
        let package_names = member_type_names(&package_name, types.package_kinds.keys());
        for package_decl in package_names {
            if !crate::qualified::is_qualified_str(package_decl)
                && !(pkg_is_global && self.module.is_module_declared_package(package_decl))
            {
                continue;
            }
            let decl_short = crate::qualified::last_segment(Symbol::intern(package_decl)).as_str();
            if (package_name == "MY" || pkg_is_global)
                && (self.module.world.need_hidden_classes.read().contains(package_decl)
                    || self.module.world.need_hidden_classes.read().contains(decl_short))
            {
                continue;
            }
            if package_name != "MY"
                && !pkg_is_global
                && self.types.package_stash_hidden.contains(package_decl)
            {
                continue;
            }
            if self.types.is_my_scoped_package_item(package_decl) {
                continue;
            }
            let Some(rest) = crate::runtime::accessors_stash::stash_member_tail(package_decl, &package_name) else {
                continue;
            };
            if rest.is_empty() {
                continue;
            }
            let head = crate::runtime::accessors_stash::stash_tail_sub_package(rest).unwrap_or(rest);
            symbols.entry(head.to_string()).or_insert_with(|| {
                Value::package(Symbol::intern(&Self::qualify_stash_name(
                    &package_name,
                    head,
                )))
            });
        }

        drop(types);

        // Rakudo installs a `use`d module's packages lexically in the
        // importing scope, never in `GLOBAL` (#13802).
        if pkg_is_global && !module_merges {
            self.drop_module_merges_from_global(&mut symbols);
        }
        for (key, value) in self.lexicals.our_table().literal_members(&package_name) {
            symbols.insert(key.to_string(), value.clone());
        }
        self.package_stash_instance(package, symbols)
    }

    /// Every interned name that can be a member of the named (non-GLOBAL)
    /// package `package`: the qualified names with `package` among their
    /// package components (`qualified_tail_index::names_under_package`), plus
    /// the enum-key namespace's spelling of those it leads (#9171). A superset:
    /// each one is still judged by the member rules the whole scans apply.
    // Cost: O(k + m), k = the names listed, m = symbols interned since the
    // index last caught up (amortized O(1) per symbol).
    /// The key a stash publishes the exported variable `name` of `module` under:
    /// a term constant by its spelling (#9962), a `$`-scalar with its sigil (the
    /// export record keeps it sigil-less), anything else as recorded.
    // Cost: O(1).
    pub(super) fn exported_var_stash_key(&self, module: &str, name: &str) -> String {
        let key = crate::runtime::term_names::term_spelling(name).unwrap_or(name);
        // An export qualified with the module's own name (`class M::c3 is
        // export` in `module M`) is the plain member `c3`.
        let key = crate::runtime::accessors_stash_keyed::self_qualified_member(key, module).unwrap_or(key);
        let is_scalar = self
            .module
            .world.exported_scalar_vars.read()
            .get(module)
            .is_some_and(|names| names.contains(name));
        if is_scalar {
            format!("${key}")
        } else {
            key.to_string()
        }
    }



    /// The code value of `module`'s exported routine `name`, read from the
    /// `Mod::EXPORT::ALL::name` aliases `register_exported_sub` installs —
    /// they point at the module's own definition(s), whether or not the
    /// routine was ever imported anywhere.
    ///
    /// A `need`ed module's routines are not in the caller's lexical scope, so
    /// the bare-name fallback would hand back a by-name routine reference; a
    /// `sub EXPORT` re-exporting that value installs it under the very name it
    /// dispatches through, and the first call recursed forever (#10683).
    // Cost: O(f), f = registry function keys (one scan for a multi family;
    // a single-def export is an O(1) probe).
    pub(crate) fn export_alias_code_value(&self, module: &str, name: &str) -> Value {
        use crate::qualified::qualified;
        let pkg = qualified(
            qualified(Symbol::intern(module), crate::sym!("EXPORT")),
            crate::sym!("ALL"),
        );
        let name_sym = Symbol::intern(name);
        let exact = self
            .types.routines()
            .functions
            .get(&qualified(pkg, name_sym))
            .cloned();
        let pkg_str = pkg.as_str();
        let is_exact = exact.is_some();
        let mut candidates: Vec<(Symbol, Arc<FunctionDef>)> = match exact {
            Some(def) => vec![(qualified(pkg, name_sym), def)],
            // Only keys of `name`'s base name match, which the stash read
            // materialized (ADR-21203).
            None => self
                .types.routines()
                .functions
                .iter_materialized()
                .filter(|(key, _)| {
                    super::dispatch_key::key_is_candidate_of(key.as_str(), pkg_str, name)
                })
                .map(|(key, def)| (*key, def.clone()))
                .collect(),
        };
        if candidates.is_empty() {
            return Value::NIL;
        }
        // Registry iteration order is unspecified; the key is the candidate
        // order's stable tie-break, as in the ordinary candidate gather.
        candidates.sort_by(|a, b| a.0.as_str().cmp(b.0.as_str()));
        // A `multi` the module declares while it imported the family's `proto`
        // extends that family: its `&name` holds the imported candidates too.
        let unit = self.io.unit_of_source(candidates[0].1.source_file.as_deref());
        let imported = self.imported_family_candidates(unit, name);
        if is_exact && imported.is_empty() {
            return self.sub_value_from_function_def((*candidates[0].1).clone());
        }
        // The family's `proto` is the module's own even when only its
        // candidates carry `is export` (Red::Do's `proto red-do(|c)`, whose
        // body binds the row-security context before `{*}`): the exported
        // `&name` dispatches through it, as a direct import of the family
        // does.
        let proto = self.types.declared_family_proto(&candidates[0].1, name_sym);
        candidates.extend(imported);
        let dispatcher = self.sub_value_from_multi_candidates(
            name,
            candidates.into_iter().map(|(_, def)| def).collect(),
        );
        match proto {
            Some(proto) => self.with_dispatch_proto(dispatcher, &proto),
            None => dispatcher,
        }
    }

}

/// `stash_key` unless `val` is the type object `qualified_key` itself: a
/// declared type is a package member under its bare name, whatever its
/// case (a lowercase `class c1` reads like a `$`-scalar to the name-only
/// rule in `stash_symbol_key_from_env_tail`).
// Cost: O(1).
fn type_member_stash_key(val: &Value, qualified_key: &str, stash_key: String) -> String {
    match val.view() {
        ValueView::Package(sym)
            if sym.as_str() == qualified_key
                || sym.as_str().ends_with(&format!("::{qualified_key}")) =>
        {
            stash_key.strip_prefix('$').map_or(stash_key.clone(), str::to_string)
        }
        _ => stash_key,
    }
}

/// The names of one type table that can be members of `package`; every one of
/// them for `GLOBAL`. The package index cannot list them: a built-in type is
/// registered without its name being interned.
// Cost: O(t * n), t = the table's names, n = bytes of a name; no allocation or
// interning for a name of another package.
pub(super) fn member_type_names<'a>(
    package: &str,
    keys: impl Iterator<Item = &'a String>,
) -> Vec<&'a str> {
    keys.map(String::as_str)
        .filter(|key| crate::runtime::accessors_stash::stash_member_tail(key, package).is_some())
        .collect()
}

fn named_stash_candidates(package: &str) -> Vec<Symbol> {
    let mut names = crate::qualified_tail_index::names_under_package(package);
    if crate::runtime::enum_bare_names::enum_bare_keys_in_use() {
        names.extend(crate::qualified_tail_index::names_under_package(
            &crate::runtime::enum_bare_names::enum_bare_key(package),
        ));
    }
    names
}

impl crate::runtime::type_state::TypeState {
    /// Whether the type registered as `name` is one declared with `my`.
    // Cost: O(1), two probes.
    fn is_lexical_type(&self, name: &str) -> bool {
        self.is_my_scoped_package_item(name) || self.registry().enum_sites.contains_key(name)
    }

    /// Whether the entry `key` => `value` of the env is the binding of a type
    /// or package declared with `my`, which no package stash lists.
    // Cost: O(|key|), plus one probe of the `my`-scoped names.
    fn binds_lexical_type(&self, key: &str, value: &Value) -> bool {
        let ValueView::Package(sym) = value.view() else {
            return false;
        };
        let registered = sym.as_str();
        let (written, lexical) = match registered.split_once('\0') {
            Some((written, _)) => (written, true),
            None => (registered, self.is_lexical_type(registered)),
        };
        lexical && crate::qualified::last_segment(Symbol::intern(written))
            == crate::qualified::last_segment(Symbol::intern(key))
    }

    /// Whether the env entry `key` => `value` is the short name an enum of
    /// another package has where it is declared: no member of `GLOBAL`.
    // Cost: O(|key|), plus one registry probe for a type object whose
    // qualified name ends in `key`.
    fn binds_enum_of_a_package(&self, key: &str, value: &Value) -> bool {
        let ValueView::Package(sym) = value.view() else {
            return false;
        };
        sym.as_str() != key
            && crate::qualified::is_qualified(sym)
            && crate::qualified::last_segment(sym).as_str() == key
            && self.registry().enum_types.contains_key(sym.as_str())
    }

    /// The `proto` declared for `name` in the package and source file
    /// `candidate` was declared in, if any.
    // Cost: O(1), one registry probe.
    fn declared_family_proto(&self, candidate: &FunctionDef, name: Symbol) -> Option<Arc<FunctionDef>> {
        let key = crate::qualified::qualified(candidate.package, name);
        let proto = self.routines().proto_functions.get(&key)?.clone();
        (proto.source_file == candidate.source_file).then_some(proto)
    }
}

/// Whether `value`, bound as `head::<key>` at the root, is a key of an enum
/// `head` that a package holds: the root has no such type.
// Cost: O(|enum name|).
fn enum_key_of_a_package(head: &str, value: &Value) -> bool {
    let ValueView::Enum { enum_type, .. } = value.view() else {
        return false;
    };
    enum_type.as_str() != head
        && crate::qualified::is_qualified(enum_type)
        && crate::qualified::last_segment(enum_type).as_str() == head
}
