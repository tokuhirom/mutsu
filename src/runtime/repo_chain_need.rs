//! A user-defined `CompUnit::Repository` on `$*REPO`'s chain (ADR-20604
//! slice 3).
//!
//! Before a `use`, `need` or `require` loads a module, the chain is consulted
//! from its head: a built-in link that holds the module answers natively, and
//! a user link has its own `need` called. A user link usually delegates with
//! `self.next-repo.need($spec)`; that lands in a built-in link's `need`, which
//! during a consultation only continues the walk from its own position
//! ([`Interpreter::consulting_repo_need`]) instead of loading. Nothing loads
//! while the chain is consulted: once every link agreed, the load runs as it
//! always does. A link that dies (`CompUnit::Repository::Mask`) fails the
//! `use`/`require` with its exception.
//!
//! The chain is consulted on every request, even for a module already loaded
//! (ADR-20604 §3.1): a link installed after the first load still sees the
//! next `require`. A program with no user link pays one native walk.

use super::repo_chain::RepoLink;
use super::*;

/// The names a `use` handles as a pragma, never asking a repository.
// Cost: O(1).
fn is_pragma(module: &str) -> bool {
    matches!(
        module,
        "strict"
            | "warnings"
            | "fatal"
            | "lib"
            | "nqp"
            | "newline"
            | "soft"
            | "worries"
            | "trace"
            | "oo"
            | "class"
            | "isms"
            | "variables"
            | "dynamic-scope"
            | "experimental"
            | "precompilation"
            | "customtrait"
            | "invocant"
            | "parameters"
            | "attributes"
            | "internals"
            | "MONKEY"
            | "MONKEY-TYPING"
            | "MONKEY-SEE-NO-EVAL"
            | "MONKEY-GUTS"
            | "MONKEY-BARS"
            | "MONKEY-BRAINS"
            | "MONKEY-SHINE"
    ) || module.starts_with("v6")
}

impl Interpreter {
    /// The compile-time loader's `use` (`CompileTimeLoader::load_use`): ask
    /// `$*REPO`'s chain for the module, then load it.
    // Cost: as `consult_repo_chain` plus the load.
    pub(super) fn load_use_consulting_repo_chain(
        &mut self,
        request: &crate::compile_time_loader::UseRequest<'_>,
    ) -> crate::compile_time_loader::LoadOutcome {
        use crate::compile_time_loader::LoadOutcome;
        let Some(module) = crate::compiler::begin_use::preloadable_use_shape(
            request.module,
            request.tags,
            request.has_condition,
            request.has_arg && request.literal_args.is_none(),
        ) else {
            return self.load_use_taken(request);
        };
        // `$*REPO`'s chain is asked for the module now, once for this `use`,
        // even when it is loaded already (ADR-20604). A link that refuses
        // the module fails the `use` at compile time, as on rakudo. The load
        // below and the `use`'s own run in position each take a token
        // instead of asking again.
        let (bare, selectors) = Self::split_dist_selectors(module);
        let saved_selectors =
            std::mem::replace(&mut self.module.pending_dist_selectors, selectors);
        let consulted = self.consult_repo_chain(bare);
        self.module.pending_dist_selectors = saved_selectors;
        match consulted {
            Err(err) => LoadOutcome::Failed(err.into()),
            Ok(false) => self.load_use_taken(request),
            Ok(true) => {
                let bare = bare.to_string();
                self.module.parse_time_repo_consulted.push(bare.clone());
                let outcome = self.load_use_taken(request);
                if let Some(at) = self
                    .module
                    .parse_time_repo_consulted
                    .iter()
                    .rposition(|m| *m == bare)
                {
                    self.module.parse_time_repo_consulted.remove(at);
                }
                if matches!(outcome, LoadOutcome::Loaded) {
                    self.module.parse_time_repo_consulted.push(bare);
                }
                outcome
            }
        }
    }

    /// [`Self::consult_repo_chain`] for a run-time `use`, `need` or
    /// `require`, unless the compile-time loader asked the chain for this
    /// statement already and left a token for it.
    // Cost: O(t) for the token, t = tokens outstanding (a handful); else as
    // `consult_repo_chain`.
    pub(crate) fn consult_repo_chain_once(&mut self, module: &str) -> Result<(), RuntimeError> {
        if let Some(at) = self
            .module
            .parse_time_repo_consulted
            .iter()
            .rposition(|m| m == module)
        {
            self.module.parse_time_repo_consulted.remove(at);
            return Ok(());
        }
        self.consult_repo_chain(module).map(|_| ())
    }

    /// Ask `$*REPO`'s chain for `module` before it is loaded: each user link
    /// on the way to the first built-in link that holds it has its `need`
    /// called. An exception a link throws is the request's. Whether the
    /// chain held a user link to ask at all.
    // Cost: O(c) native link probes, c = links of the chain, plus each user
    // link's `need`.
    pub(crate) fn consult_repo_chain(&mut self, module: &str) -> Result<bool, RuntimeError> {
        if is_pragma(module) || self.module.repo_consultation.is_some() {
            return Ok(false);
        }
        let links = self.repo_chain_links();
        if !links.iter().any(|link| matches!(link, RepoLink::User(_))) {
            return Ok(false);
        }
        let spec = self.module.dependency_spec_for(module);
        let saved = self.module.repo_consultation.replace(module.to_string());
        let result = self.consult_links(links, module, &spec);
        self.module.repo_consultation = saved;
        result.map(|_| true)
    }

    /// Walk `links` for `module`: true at the first built-in link holding
    /// it, or the first user link (whose `need` answered rather than died);
    /// otherwise whether the bundled tail holds it.
    // Cost: as `consult_repo_chain`.
    fn consult_links(
        &mut self,
        links: Vec<RepoLink>,
        module: &str,
        spec: &Value,
    ) -> Result<bool, RuntimeError> {
        for link in links {
            if let RepoLink::User(repo) = &link {
                // A repository class the program defined: its own `need` is
                // the only thing that knows what it holds.
                let answer =
                    self.call_method_with_values(repo.clone(), "need", vec![spec.clone()])?;
                self.check_user_link_answer(repo, module, &answer)?;
                return Ok(true);
            }
            if self.probe_repo_link(&link, module).is_some() {
                return Ok(true);
            }
        }
        Ok(self.module.probe_bundled(module).is_some())
    }

    /// What a user link's `need` answered for `module`, before the request
    /// imports it: a unit a repository loaded (a FileSystem repository over
    /// the link's own storage loads for real, #21211), or the chain's answer
    /// for a module a built-in link holds, which the request then loads as
    /// usual. A `CompUnit` that is neither -- one a handle was built for by
    /// other means (`CompUnit::Handle.from-unit`) -- is refused by name
    /// rather than reported as not found.
    // Cost: O(1) for a loaded module; else one native walk of the chain.
    fn check_user_link_answer(
        &mut self,
        repo: &Value,
        module: &str,
        answer: &Value,
    ) -> Result<(), RuntimeError> {
        let answer = &answer.deref_container();
        let is_compunit = matches!(
            answer.view(),
            ValueView::Instance { class_name, .. } if class_name.as_str() == "CompUnit"
        );
        if !is_compunit {
            return Ok(());
        }
        if let Some(unit) = stash_unit_of_compunit(answer) {
            self.merge_stash_unit(module, &unit);
            return Ok(());
        }
        // A unit an Installation repository loaded keeps the types it
        // declared hidden until a `merge-symbols`; the request that asked for
        // it merges them, as rakudo's `require` merges its GLOBALish.
        self.module.reveal_globalish_symbols(answer);
        if self.module.world.loaded_modules.read().contains(module)
            || self.resolve_module_source(module).is_some()
        {
            return Ok(());
        }
        // A unit `CompUnit::Loader` ran (a repository that reads its sources
        // itself, from an archive say): it has declared what it declares.
        if compunit_over_loaded_source(answer) {
            crate::runtime::cow_table_mut(&mut self.module.world.loaded_modules.write_guard())
                .insert(module.to_string());
            return Ok(());
        }
        let link = match repo.view() {
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            _ => "A user repository".to_string(),
        };
        Err(RuntimeError::new(format!(
            "{link} answered `need` for {module} with a CompUnit mutsu cannot import from yet: \
             only a unit a CompUnit::Repository::FileSystem loaded, or one over a \
             CompUnit::Handle.from-unit stash, is supported"
        )))
    }




    /// Take a unit a repository built over a stash as `module`'s: its
    /// `GLOBALish` contributions -- the whole stash, `$handle.globalish-package`
    /// -- are merged into `GLOBAL`, as rakudo's `require` merges them, and the
    /// module counts as loaded, so the request's load step finds it there.
    /// Its `export-package` (the unit's `EXPORT` package) is recorded for a
    /// `use` to import from and a `require` with an import list to read
    /// (`stash_unit_tag_entries`).
    // Cost: O(s), s = the stash's symbols.
    fn merge_stash_unit(&mut self, module: &str, unit: &Value) {
        let symbols = Self::stash_entries(unit);
        for (key, value) in &symbols {
            self.bind_package_stash_entry("GLOBAL", key, value);
        }
        let export = symbols
            .iter()
            .find(|(key, _)| key == "EXPORT")
            .and_then(|(_, export)| package_named(export));
        match export {
            Some(export) => self.module.stash_unit_exports.insert(module.to_string(), export),
            None => self.module.stash_unit_exports.remove(module),
        };
        crate::runtime::cow_table_mut(&mut self.module.world.loaded_modules.write_guard())
            .insert(module.to_string());
    }


    /// The symbols the export package of the unit a user repository built
    /// over a stash for `module` holds under `tag` (#21291); `None` when
    /// `module` is no such unit or the tag is absent.
    // Cost: O(e + t), e = the export package's entries, t = the tag's.
    pub(crate) fn stash_unit_tag_entries(
        &self,
        module: &str,
        tag: &str,
    ) -> Option<Vec<(String, Value)>> {
        let export = self.module.stash_unit_exports.get(module)?;
        let tag_package = Self::stash_entries(&self.package_stash_value_ref(export.as_str()))
            .into_iter()
            .find(|(key, _)| key == tag)
            .and_then(|(_, package)| package_named(&package))?;
        Some(Self::stash_entries(&self.package_stash_value_ref(tag_package.as_str())))
    }

    /// The value `symbol` names in the `export-package<DEFAULT>` of the unit
    /// a user repository built over a stash for `module` (#21291), as
    /// rakudo's `require` with an import list reads it.
    // Cost: as `stash_unit_tag_entries`.
    pub(crate) fn stash_unit_export(&self, module: &str, symbol: &str) -> Option<Value> {
        self.stash_unit_tag_entries(module, "DEFAULT")?
            .into_iter()
            .find_map(|(key, value)| (key == symbol).then_some(value))
    }

    /// Import into the current scope what a `use` of `module` with `tags`
    /// selects from the export package of a unit a user repository built
    /// over a stash: `DEFAULT` with no tags, else the named tags (`ALL`
    /// included), plus `MANDATORY`. Returns whether `module` is such a unit.
    // Cost: O(t * e), t = the tags, e = each tag's entries.
    pub(crate) fn import_stash_unit_exports(&mut self, module: &str, tags: &[String]) -> bool {
        if !self.module.stash_unit_exports.contains_key(module) {
            return false;
        }
        let mut wanted: Vec<&str> = if tags.is_empty() {
            vec!["DEFAULT"]
        } else {
            tags.iter().map(String::as_str).collect()
        };
        wanted.push("MANDATORY");
        for tag in wanted {
            for (key, value) in self.stash_unit_tag_entries(module, tag).unwrap_or_default() {
                self.import_env_insert(&key, value);
            }
        }
        true
    }

    /// What the `need` of the built-in link `repo` answers for a module it does
    /// not hold: its `next-repo`'s answer, or without one
    /// `X::CompUnit::UnsatisfiedDependency`.
    // Cost: O(c), c = links of the chain, plus the next link's `need`.
    pub(crate) fn next_repo_need(
        &mut self,
        repo: &Value,
        depspec: Value,
        short_name: &str,
    ) -> Result<Value, RuntimeError> {
        let next = match repo.view() {
            ValueView::Instance { attributes, .. } => attributes.as_map().get("next-repo").cloned(),
            _ => None,
        };
        match next.filter(Value::truthy) {
            Some(next) => self.call_method_with_values(next, "need", vec![depspec]),
            None => Err(self.module_not_found(short_name)),
        }
    }

    /// A built-in link's `need` reached while the chain is consulted for the
    /// same module (a user link delegating to its `next-repo`): continue the
    /// walk from `repo` and answer a `CompUnit` of it, or throw
    /// `X::CompUnit::UnsatisfiedDependency` when nothing from here on holds
    /// the module. `None` outside a consultation, where `need` loads.
    // Cost: as `consult_repo_chain`, from `repo` on.
    pub(crate) fn consulting_repo_need(
        &mut self,
        repo: &Value,
        depspec: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let target = self.module.repo_consultation.clone()?;
        let (short_name, ..) = self.extract_depspec_fields(depspec);
        // A repository the user link built over its own storage is not a
        // link the walk can continue from: its `need` loads for real, and
        // the unit it answers is what the request imports (#21211).
        if short_name != target || !self.repo_is_chain_link(repo) {
            return None;
        }
        // `repo` is searched as the built-in repository it is (or inherits
        // from): a subclass that keeps the built-in `need` is a user link on
        // the chain, and asking it again would only recurse.
        let mut links = Vec::new();
        let mut next = None;
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = repo.view()
        {
            let attrs = attributes.as_map();
            let prefix = attrs.get("prefix").map(Value::to_string_value);
            let mro = self.types.class_mro(class_name.as_str());
            let is_a = |name: &str| class_name.as_str() == name || mro.iter().any(|c| c.as_str() == name);
            match prefix {
                Some(prefix) if is_a("CompUnit::Repository::Installation") => {
                    links.push(RepoLink::Installation(prefix))
                }
                Some(prefix)
                    if is_a("CompUnit::Repository::FileSystem")
                        && !attrs.contains_key(super::repo_chain::DEFAULT_REPO_HEAD_ATTR) =>
                {
                    links.push(RepoLink::FileSystem(prefix))
                }
                _ => {}
            }
            next = attrs.get("next-repo").filter(|next| next.truthy()).cloned();
        }
        links.extend(self.repo_links_from(next));
        Some(match self.consult_links(links, &short_name, depspec) {
            Ok(true) => {
                let mut attrs = std::collections::HashMap::new();
                attrs.insert("from".to_string(), Value::str_from("Perl6"));
                attrs.insert("repo".to_string(), repo.clone());
                attrs.insert("short-name".to_string(), Value::str(short_name));
                attrs.insert("precompiled".to_string(), Value::FALSE);
                Ok(Value::make_instance(crate::sym!("CompUnit"), attrs))
            }
            Ok(false) => Err(self.module_not_found(&short_name)),
            Err(err) => Err(err),
        })
    }

    /// Run a built-in repository's real `need` outside any consultation of
    /// `$*REPO`'s chain: the unit it loads asks the chain for its own `use`s
    /// as any load does, and a built-in link's `need` it reaches loads.
    // Cost: O(1) plus `load`.
    pub(crate) fn outside_repo_consultation<T>(&mut self, load: impl FnOnce(&mut Self) -> T) -> T {
        let saved = self.module.repo_consultation.take();
        let result = load(self);
        self.module.repo_consultation = saved;
        result
    }

}

/// Whether `compunit`'s handle is one `CompUnit::Loader` built over a
/// unit it ran here.
// Cost: O(1).
fn compunit_over_loaded_source(compunit: &Value) -> bool {
    let ValueView::Instance { attributes, .. } = compunit.view() else {
        return false;
    };
    let Some(handle) = attributes.as_map().get(crate::sym!("handle")).map(Value::deref_container) else {
        return false;
    };
    matches!(handle.view(), ValueView::Instance { attributes, .. }
        if attributes.as_map().contains_key(
            super::class_methods_loader::LOADED_SOURCE_HANDLE_ATTR,
        ))
}

/// The stash of a `CompUnit` whose handle a repository built over it
/// (`CompUnit::Handle.from-unit`).
// Cost: O(1).
fn stash_unit_of_compunit(compunit: &Value) -> Option<Value> {
    let ValueView::Instance { attributes, .. } = compunit.view() else {
        return None;
    };
    let handle = attributes.as_map().get(crate::sym!("handle"))?.deref_container();
    let ValueView::Instance { attributes, .. } = handle.view() else {
        return None;
    };
    let unit = attributes.as_map().get(crate::sym!("unit"))?.deref_container();
    match unit.view() {
        ValueView::Instance { class_name, .. } if class_name.as_str() == "Stash" => Some(unit),
        _ => None,
    }
}

/// The package a stash entry binds, if it binds one.
// Cost: O(1).
fn package_named(value: &Value) -> Option<Symbol> {
    match value.deref_container().view() {
        ValueView::Package(name) => Some(name),
        _ => None,
    }
}

impl crate::runtime::module_state::ModuleState {
    /// Make the types a `CompUnit` lists as its `globalish-symbols` (what an
    /// Installation repository's `need` loaded and kept hidden) visible by
    /// name.
    // Cost: O(g), g = the listed symbols.
    fn reveal_globalish_symbols(&mut self, compunit: &Value) {
        let ValueView::Instance { attributes, .. } = compunit.view() else {
            return;
        };
        let Some(symbols) = attributes.as_map().get(crate::sym!("globalish-symbols")).cloned() else {
            return;
        };
        let names: Vec<String> = symbols
            .into_array()
            .map(|(items, _)| items.iter().map(Value::to_string_value).collect())
            .unwrap_or_default();
        if names.is_empty() {
            return;
        }
        let mut cur_repo = self.world.cur_repo.write_guard();
        for name in &names {
            cur_repo.pending_global_symbols.remove(name);
        }
    }

    /// The `CompUnit::DependencySpecification` a `use` of `module` hands the
    /// chain, with the request's `:ver`/`:auth`/`:api` selectors.
    // Cost: O(s), s = the request's selectors.
    fn dependency_spec_for(&self, module: &str) -> Value {
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("short-name".to_string(), Value::str(module.to_string()));
        for (key, want) in &self.pending_dist_selectors {
            let attr = match key.as_str() {
                "ver" => "version-matcher",
                "auth" => "auth-matcher",
                "api" => "api-matcher",
                _ => continue,
            };
            attrs.insert(attr.to_string(), Value::str(want.clone()));
        }
        Value::make_instance(crate::sym!("CompUnit::DependencySpecification"), attrs)
    }
}
