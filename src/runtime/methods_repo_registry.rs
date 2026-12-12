//! `CompUnit::RepositoryRegistry`'s class methods `repository-for-name`,
//! `repository-for-spec` and `run-script` (ADR-11276 §9.122). The rows are in
//! `builtins/method_table/io_concurrency/class_methods.rs`; each calls one
//! method here.

use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    /// A new repository of class `class` rooted at `prefix`, with the named
    /// arguments `extra` after it.
    // Cost: as the repository's constructor.
    fn new_repository(
        &mut self,
        class: &str,
        prefix: &str,
        extra: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let mut args = vec![Value::pair(
            "prefix".to_string(),
            Value::str(prefix.to_string()),
        )];
        args.extend(extra);
        self.call_method_with_values(Value::package(Symbol::intern(class)), "new", args)
    }

    /// `CompUnit::RepositoryRegistry.repository-for-name($name)`: a `file#`
    /// path names a `FileSystem` repository; `site`, `home`, `vendor`, `perl`
    /// and `core` the installation repository of that name. `Nil` otherwise.
    // Cost: as the repository's constructor.
    pub(crate) fn repo_registry_for_name(&mut self, name: &str) -> Result<Value, RuntimeError> {
        if let Some(repo) = self.module.world.named_repositories.read().get(name) {
            return Ok(repo.clone());
        }
        if let Some(prefix) = name.strip_prefix("file#") {
            return self.new_repository("CompUnit::Repository::FileSystem", prefix, Vec::new());
        }
        if matches!(name, "site" | "home" | "vendor" | "perl" | "core")
            && let Some(dir) = self.default_repo_dir(name)
        {
            let mut extra = Vec::new();
            // Rakudo's core repository holds the modules it ships
            // (`Test`, ...); mutsu bundles those as a battery, so
            // chain that battery behind it (#9071).
            if name == "core"
                && let Some(bundled) = self.bundled_core_repo()
            {
                extra.push(Value::pair("next-repo".to_string(), bundled));
            }
            return self.new_repository(
                "CompUnit::Repository::Installation",
                &dir.display().to_string(),
                extra,
            );
        }
        Ok(Value::NIL)
    }

    /// `CompUnit::RepositoryRegistry.register-name($name, $repo)`: later
    /// `repository-for-name($name)` calls answer `$repo`.
    // Cost: O(1) amortized (the table is copy-on-write).
    pub(crate) fn repo_registry_register_name(&mut self, name: &str, repo: Value) -> Value {
        crate::runtime::cow_table_mut(&mut self.module.world.named_repositories.write_guard())
            .insert(name.to_string(), repo);
        Value::NIL
    }

    /// `CompUnit::RepositoryRegistry.name-for-repository($repo)` /
    /// `Installation.name`: the name `$repo` was registered under
    /// (`register-name`), or the built-in one (`site`, `home`, `vendor`,
    /// `core`, `perl`) whose directory is its prefix. `Nil` for an unnamed one.
    // Cost: O(r), r = registered names plus the five built-in ones.
    pub(crate) fn repo_registry_name_for(&self, repo: &Value) -> Value {
        let prefix_of = |repo: &Value| -> Option<String> {
            let ValueView::Instance { attributes, .. } = repo.view() else {
                return None;
            };
            attributes.as_map().get("prefix").map(Value::to_string_value)
        };
        let Some(prefix) = prefix_of(repo) else {
            return Value::NIL;
        };
        if let Some((name, _)) = self
            .module
            .world.named_repositories.read()
            .iter()
            .find(|(_, registered)| prefix_of(registered).as_deref() == Some(prefix.as_str()))
        {
            return Value::str(name.clone());
        }
        for name in ["site", "home", "vendor", "perl", "core"] {
            if self
                .default_repo_dir(name)
                .is_some_and(|dir| dir.as_path() == std::path::Path::new(&prefix))
            {
                return Value::str(name.to_string());
            }
        }
        Value::NIL
    }

    /// `CompUnit::RepositoryRegistry.repository-for-spec($spec)`: an `inst#`
    /// or `file#` spec names an installation or a `FileSystem` repository.
    /// `Nil` otherwise.
    // Cost: as the repository's constructor.
    pub(crate) fn repo_registry_for_spec(&mut self, spec: &str) -> Result<Value, RuntimeError> {
        if let Some(prefix) = spec.strip_prefix("inst#") {
            return self.new_repository("CompUnit::Repository::Installation", prefix, Vec::new());
        }
        if let Some(prefix) = spec.strip_prefix("file#") {
            return self.new_repository("CompUnit::Repository::FileSystem", prefix, Vec::new());
        }
        Ok(Value::NIL)
    }

    /// `CompUnit::RepositoryRegistry.use-repository($repo)`: put `$repo` at
    /// the head of `$*REPO`'s chain, as `use lib` does, and answer it. A
    /// `FileSystem` repository joins as its directory, an `Installation` one
    /// as its `inst#` spec. A repository of another class cannot join the
    /// path-based chain.
    // TODO(#20604): a user-defined `CompUnit::Repository` (`CompUnit::Repository::Mask`)
    // needs a chain of repository objects, not of path specs, to be
    // consulted; until then it is refused rather than silently ignored.
    // Cost: O(1) plus the search path's registration.
    pub(crate) fn repo_registry_use_repository(
        &mut self,
        repo: Value,
    ) -> Result<Value, RuntimeError> {
        let (class, prefix) = match repo.view() {
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } => (
                class_name.resolve(),
                attributes.as_map().get("prefix").map(Value::to_string_value),
            ),
            _ => (repo.to_string_value(), None),
        };
        let spec = match (class.as_str(), prefix) {
            ("CompUnit::Repository::FileSystem", Some(prefix)) => prefix,
            ("CompUnit::Repository::Installation", Some(prefix)) => format!("inst#{prefix}"),
            _ => {
                return Err(RuntimeError::new(format!(
                    "CompUnit::RepositoryRegistry.use-repository: a {class} cannot join the repository chain"
                )));
            }
        };
        self.add_lib_paths(&Value::str(spec.clone()))?;
        self.publish_repo_chain_head();
        self.module.used_repository_specs.push(spec);
        Ok(repo)
    }
}
