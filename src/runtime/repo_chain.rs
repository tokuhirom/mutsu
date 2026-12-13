//! `$*REPO`'s chain of repository objects as the module search structure
//! (ADR-20604, option A).
//!
//! The chain is a linked list of `CompUnit::Repository` instances, each with a
//! `next-repo`. `use lib`, `-I`, `MUTSULIB`, `RAKULIB`, the site repository,
//! `CompUnit::RepositoryRegistry.use-repository` and a program's own
//! `PROCESS::<$REPO> := ...` binding all put links on it, and module
//! resolution walks it from the head. The path-spec list the parser and the
//! script runner read ([`Interpreter::repo_chain_specs`]) is derived from it,
//! never kept beside it.
//!
//! Built-in links (`CompUnit::Repository::FileSystem` and `::Installation`)
//! are classified here and searched natively by `resolve_module_path`; no Raku
//! code runs for them. The bundled batteries stay an implicit tail after the
//! visible chain (ADR-20604 §3.3).

use super::*;

/// Marks the default `$*REPO` head that `runtime_init` installs. Its `.`
/// prefix is the repository API's view of the program, not a search
/// location: module resolution never searches the current directory (#11213).
pub(crate) const DEFAULT_REPO_HEAD_ATTR: &str = "__mutsu_default_repo_head";

/// A `use lib` spec that names a repository class of the program
/// ([`Interpreter::user_repo_spec`]).
struct UserRepoSpec {
    class: String,
    /// The `#name(VALUE)` options, passed to `.new` as named arguments.
    options: Vec<(String, String)>,
    path: String,
}

/// What one link of the chain is, for module resolution.
pub(crate) enum RepoLink {
    /// A `CompUnit::Repository::FileSystem` searched under its prefix.
    FileSystem(String),
    /// A `CompUnit::Repository::Installation` searched through its `dist/`.
    Installation(String),
    /// Any other link: a repository class the program defines (or a subclass
    /// of a built-in one). Resolution asks the object itself.
    User(Value),
}

impl Interpreter {
    /// The head of `$*REPO`'s chain: the program's process-level binding when
    /// it made one, else the interpreter's own.
    // Cost: O(1).
    pub(crate) fn repo_chain_head(&self) -> Option<Value> {
        self.get_process_dynamic("*REPO")
            .or_else(|| self.env.get("*REPO").cloned())
            .map(|head| head.deref_container())
    }

    /// Make `head` the head of `$*REPO`'s chain, where
    /// [`Self::repo_chain_head`] reads it.
    // Cost: O(1).
    pub(crate) fn set_repo_chain_head(&mut self, head: Value) {
        if self.get_process_dynamic("*REPO").is_some() {
            self.publish_process_dynamic("*REPO", head.clone());
        }
        self.env.insert("*REPO".to_string(), head);
    }

    /// Make the current head process-wide, as rakudo's `use-repository`
    /// binds `PROCESS::<$REPO>`: a repository a routine installs (a module's
    /// `mask-module`, FindBin::libs' `EXPORT`) outlives the routine's frame.
    // Cost: O(1).
    pub(crate) fn publish_repo_chain_head(&mut self) {
        if let Some(head) = self.repo_chain_head() {
            self.publish_process_dynamic("*REPO", head);
        }
    }

    /// Whether `repo` is a link of `$*REPO`'s chain itself, not merely a
    /// repository of the same class and prefix: a repository a user link
    /// builds over its own storage is off the chain.
    // Cost: O(c), c = links ahead of the bundled tail.
    pub(crate) fn repo_is_chain_link(&self, repo: &Value) -> bool {
        let ValueView::Instance { id: wanted, .. } = repo.view() else {
            return false;
        };
        let mut cursor = self.repo_chain_head();
        // Bounded as `repo_links_from` is: a program can bind any `next-repo`.
        for _ in 0..10_000usize {
            let Some(link) = cursor.take() else {
                return false;
            };
            let ValueView::Instance { id, attributes, .. } = link.view() else {
                return false;
            };
            if id == wanted {
                return true;
            }
            cursor = attributes
                .as_map()
                .get("next-repo")
                .filter(|next| next.truthy())
                .map(Value::deref_container);
        }
        false
    }

    /// The links module resolution searches, head first. The default head
    /// (not a search location) is left out, and the walk stops at the
    /// bundled batteries, which `resolve_module_path` searches as the
    /// implicit tail. The bundled links are never materialized here.
    // Cost: O(c), c = links ahead of the bundled tail.
    pub(crate) fn repo_chain_links(&self) -> Vec<RepoLink> {
        self.repo_links_from(self.repo_chain_head())
    }

    /// The links from `start` (itself included) to the bundled tail, as
    /// [`Self::repo_chain_links`] lists them from the head.
    // Cost: O(c), c = links from `start` to the bundled tail.
    pub(crate) fn repo_links_from(&self, start: Option<Value>) -> Vec<RepoLink> {
        let mut links = Vec::new();
        let mut cursor = start;
        // A chain is acyclic by construction, but a program can bind any
        // `next-repo`: bound the walk rather than trust it.
        let mut budget = 10_000usize;
        while let Some(link) = cursor.take() {
            if budget == 0 {
                break;
            }
            budget -= 1;
            let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = link.view()
            else {
                break;
            };
            let attrs = attributes.as_map();
            if attrs.contains_key(super::run_modules_bundled_repo::BUNDLED_DIST_ATTR) {
                break;
            }
            let prefix = || attrs.get("prefix").map(Value::to_string_value);
            if !attrs.contains_key(DEFAULT_REPO_HEAD_ATTR) {
                match (class_name.resolve().as_str(), prefix()) {
                    ("CompUnit::Repository::FileSystem", Some(prefix)) => {
                        links.push(RepoLink::FileSystem(prefix))
                    }
                    ("CompUnit::Repository::Installation", Some(prefix)) => {
                        links.push(RepoLink::Installation(prefix))
                    }
                    _ => links.push(RepoLink::User(link.clone())),
                }
            }
            cursor = attrs.get("next-repo").filter(|next| next.truthy()).cloned();
        }
        links
    }

    /// `X::CompUnit::UnsatisfiedDependency` for `module`, listing the chain
    /// from the head as rakudo does: a built-in link by its prefix, a user
    /// link by its `Str` (`Masker<42>`). The bundled tail, not a visible
    /// link, is not listed.
    // Cost: O(c), c = links ahead of the bundled tail.
    pub(crate) fn module_not_found(&self, module: &str) -> RuntimeError {
        let repos: Vec<String> = self
            .repo_chain_links()
            .into_iter()
            .map(|link| match link {
                RepoLink::FileSystem(prefix) => std::path::absolute(&prefix)
                    .map(|path| path.to_string_lossy().into_owned())
                    .unwrap_or(prefix),
                RepoLink::Installation(prefix) => prefix,
                RepoLink::User(repo) => repo.to_string_value(),
            })
            .collect();
        RuntimeError::unsatisfied_dependency_in(module, &repos)
    }

    /// The chain's built-in links as path specs (`<dir>` for a FileSystem
    /// link, `inst#<dir>` for an Installation one), head first: the derived
    /// view the parser's module scan, the script runner and `require` of a
    /// file read. A user link has no path spec and is left out.
    // Cost: O(c), c = links ahead of the bundled tail.
    pub(crate) fn repo_chain_specs(&self) -> Vec<String> {
        self.repo_chain_links()
            .into_iter()
            .filter_map(|link| match link {
                RepoLink::FileSystem(prefix) => Some(prefix),
                RepoLink::Installation(prefix) => Some(format!("inst#{prefix}")),
                RepoLink::User(_) => None,
            })
            .collect()
    }

    /// The canonical form of a repository spec, as a chain link stores it:
    /// a FileSystem directory canonicalized (symlinks and `..` resolved), an
    /// `inst#` spec as written.
    // Cost: O(n), n = the path's length, plus one `canonicalize`.
    pub(crate) fn canonical_repo_spec(spec: &str) -> String {
        if spec.contains('#') {
            return spec.to_string();
        }
        std::fs::canonicalize(spec)
            .map(|p| p.to_string_lossy().to_string())
            .unwrap_or_else(|_| spec.to_string())
    }

    /// A new built-in link for the repository spec `spec` (`<dir>` or
    /// `inst#<dir>`), chained to `next`.
    // Cost: O(n), n = the path's length, plus one `canonicalize`.
    pub(crate) fn new_repo_link(&self, spec: &str, next: Value) -> Value {
        let mut attrs = std::collections::HashMap::new();
        let class = if let Some(prefix) = spec.strip_prefix("inst#") {
            attrs.insert("prefix".to_string(), Value::str(prefix.to_string()));
            "CompUnit::Repository::Installation"
        } else {
            let canonical = Self::canonical_repo_spec(spec);
            attrs.insert(
                "prefix".to_string(),
                self.make_io_path_instance(&canonical),
            );
            attrs.insert("short-id".to_string(), Value::str_from("file"));
            // A `use lib` path is part of the normal repository chain, so it
            // keeps the default repository's precompilation behavior.
            attrs.insert("__mutsu_precomp_enabled".to_string(), Value::TRUE);
            "CompUnit::Repository::FileSystem"
        };
        attrs.insert("next-repo".to_string(), next);
        Value::make_instance(Symbol::intern(class), attrs)
    }

    /// Put a link for `spec` at the head of `$*REPO`'s chain, as `use lib`
    /// does.
    // Cost: O(1) plus the link's construction.
    pub fn chain_repo_in_front(&mut self, spec: &str) {
        let prev = self.repo_chain_head().unwrap_or(Value::NIL);
        let link = self.new_repo_link(spec, prev);
        self.set_repo_chain_head(link);
    }

    /// Put a link for the `use lib` spec `spec` at the head of `$*REPO`'s
    /// chain. A spec that names a repository class of the program
    /// (`CompUnit::Repository::Tar#<path>`) puts a new instance of that class
    /// there, as rakudo's `CompUnit::RepositoryRegistry.repository-for-spec`
    /// does; any other spec is a built-in link ([`Self::chain_repo_in_front`]).
    // Cost: O(1) plus the link's construction (one `.new` call for a class spec).
    pub(crate) fn chain_lib_spec_in_front(&mut self, spec: &str) -> Result<(), RuntimeError> {
        let Some(repo_spec) = self.user_repo_spec(spec) else {
            self.chain_repo_in_front(spec);
            return Ok(());
        };
        let repo = match self.module.user_repos_by_spec.get(spec) {
            Some(repo) => repo.clone(),
            None => {
                let mut args = vec![Value::pair("prefix".to_string(), Value::str(repo_spec.path))];
                args.extend(
                    repo_spec
                        .options
                        .into_iter()
                        .map(|(name, value)| Value::pair(name, Value::str(value))),
                );
                let class = Value::package(Symbol::intern(&repo_spec.class));
                let repo = self.call_method_with_values(class, "new", args)?;
                self.module
                    .user_repos_by_spec
                    .insert(spec.to_string(), repo.clone());
                repo
            }
        };
        self.chain_repo_object_in_front(repo);
        Ok(())
    }

    /// The parts of a `use lib` spec that names a repository class of the
    /// program: `CLASS#name(VALUE)#...#PATH`, CLASS a class under
    /// `CompUnit::Repository::` that does `CompUnit::Repository` (rakudo looks
    /// the short id up from the setting, where only names under the core
    /// `CompUnit::Repository` package are visible). `None` for a built-in
    /// spec (a path, `file#`, `inst#`, a core repository class).
    // Cost: O(n), n = the spec's length, plus one role check.
    fn user_repo_spec(&self, spec: &str) -> Option<UserRepoSpec> {
        let (class, mut rest) = spec.split_once('#')?;
        if !class.starts_with("CompUnit::Repository::")
            || matches!(
                class,
                "CompUnit::Repository::FileSystem"
                    | "CompUnit::Repository::Installation"
                    | "CompUnit::Repository::Staging"
            )
            || !self.has_class(class)
            || !self.class_does_role(class, "CompUnit::Repository")
        {
            return None;
        }
        let mut options = Vec::new();
        // `#name(VALUE)` option segments ahead of the path, any of the
        // bracket pairs `()`, `[]`, `{}` and `<>`.
        while let Some((segment, after)) = rest.split_once('#') {
            let Some(open) = segment.find(['(', '[', '{', '<']) else {
                break;
            };
            let name = &segment[..open];
            let close = match segment.as_bytes()[open] {
                b'(' => ')',
                b'[' => ']',
                b'{' => '}',
                _ => '>',
            };
            let Some(value) = segment[open + 1..].strip_suffix(close) else {
                break;
            };
            if name.is_empty() || !name.chars().all(|c| c.is_alphanumeric() || c == '_') {
                break;
            }
            options.push((name.to_string(), value.to_string()));
            rest = after;
        }
        Some(UserRepoSpec {
            class: class.to_string(),
            options,
            path: rest.to_string(),
        })
    }

    /// Put the repository object `repo` at the head of `$*REPO`'s chain, its
    /// `next-repo` the old head, as `use-repository` does.
    // Cost: O(1).
    pub(crate) fn chain_repo_object_in_front(&mut self, repo: Value) {
        let prev = self.repo_chain_head().unwrap_or(Value::NIL);
        if let ValueView::Instance { attributes, .. } = repo.view() {
            attributes.insert("next-repo", prev);
        }
        self.set_repo_chain_head(repo);
    }

    /// Put a link for `spec` just ahead of the default head, behind every
    /// link added before it: `-I` and `MUTSULIB` paths keep their command-line
    /// order and stay in front of the installed repositories.
    // Cost: O(c), c = links ahead of the default head.
    pub(crate) fn chain_repo_before_default_head(&mut self, spec: &str) {
        let Some(head) = self.repo_chain_head() else {
            self.chain_repo_in_front(spec);
            return;
        };
        let is_default_head = |link: &Value| match link.view() {
            ValueView::Instance { attributes, .. } => {
                attributes.as_map().contains_key(DEFAULT_REPO_HEAD_ATTR)
            }
            _ => false,
        };
        if is_default_head(&head) {
            self.chain_repo_in_front(spec);
            return;
        }
        let mut cursor = head;
        loop {
            let next = match cursor.view() {
                ValueView::Instance { attributes, .. } => attributes
                    .as_map()
                    .get("next-repo")
                    .filter(|next| next.truthy())
                    .cloned(),
                _ => None,
            };
            match next {
                Some(next) if is_default_head(&next) => {
                    let link = self.new_repo_link(spec, next);
                    if let ValueView::Instance { attributes, .. } = cursor.view() {
                        attributes.insert("next-repo", link);
                    }
                    return;
                }
                Some(next) => cursor = next,
                None => {
                    // No default head on this chain: the program replaced it.
                    self.chain_repo_in_front(spec);
                    return;
                }
            }
        }
    }

    /// Whether the chain's head is the link for `spec` already, so putting
    /// it in front again would change nothing.
    ///
    /// This is what makes the BEGIN-time preload prologue's replay of a
    /// unit's literal `use lib` specs invisible: the prologue puts the spec at
    /// the head of the chain, and the `use lib` at its own position then
    /// recognizes it rather than adding a second copy. Deliberately NOT
    /// "present anywhere": `use lib` outranks `-I` and `MUTSULIB`, so
    /// re-specifying a path that is already deeper in the chain must still
    /// promote it to the front (`t/modules/compunit/lib-path-precedence.t`).
    // Cost: O(1) plus one `canonicalize`.
    pub(crate) fn lib_path_is_front(&self, spec: &str) -> bool {
        let Some(head) = self.repo_chain_head() else {
            return false;
        };
        if let Some(repo) = self.module.user_repos_by_spec.get(spec) {
            return crate::runtime::values_identical(&head, repo);
        }
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = head.view()
        else {
            return false;
        };
        let attrs = attributes.as_map();
        if attrs.contains_key(DEFAULT_REPO_HEAD_ATTR) {
            return false;
        }
        let Some(prefix) = attrs.get("prefix").map(Value::to_string_value) else {
            return false;
        };
        match (class_name.resolve().as_str(), spec.strip_prefix("inst#")) {
            ("CompUnit::Repository::Installation", Some(inst)) => prefix == inst,
            ("CompUnit::Repository::FileSystem", None) => {
                prefix == Self::canonical_repo_spec(spec)
            }
            _ => false,
        }
    }
}
