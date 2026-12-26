//! Native constructors: distribution family (lifted from `dispatch_new_unallocated`).

use super::CtorCall;
use crate::runtime::*;
use crate::symbol::Symbol;
use crate::value::ValueView;

impl Interpreter {
    // Encoding::Decoder::Builtin.new($encoding, :translate-nl):
    // Rakudo's `nqp::decoderconfigure(nqp::create(self), ...)`.
    /// `Encoding::Decoder::Builtin`.
    pub(super) fn ctor_encoding_decoder_builtin(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
            let encoding = args
                .iter()
                .find(|a| !matches!(a.view(), ValueView::Pair(..)))
                .map(Value::to_string_value)
                .unwrap_or_default();
            let translate_nl =
                crate::runtime::call_helpers::named_value(&args, "translate-nl").is_some_and(|v| v.truthy());
            crate::runtime::stream_decoder_object::new_decoder(
                &encoding,
                translate_nl,
            )
    }

    // `CompUnit.new(:short-name, :repo, :repo-id, ...)`: a plain
    // record of its named arguments, read back by the accessors in
    // `methods_distribution_cur_compunit`.
    /// `CompUnit`.
    pub(super) fn ctor_compunit(
        &mut self,
        c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let class_name = &c.class_name;
            let mut attrs = HashMap::new();
            for arg in &args {
                if let ValueView::Pair(key, value) = arg.view() {
                    attrs.insert(key.to_string(), value.clone());
                }
            }
            Ok(Value::make_instance(*class_name, attrs))
    }

    /// `CompUnit::Handle.new($unit)` / `.new(:unit($unit))`: a handle over a
    /// unit's lexical pad, modelled as a Hash (what `load-source` also hands
    /// back), so `.unit` / `.globalish-package` answer for it.
    // Cost: O(1) -- the pad is stored by reference.
    pub(super) fn ctor_compunit_handle(
        &mut self,
        c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let mut unit = None;
        for arg in &args {
            match arg.view() {
                ValueView::Pair(key, value) if matches!(key.as_str(), "unit" | "UNIT") => {
                    unit = Some(value.clone());
                }
                ValueView::Pair(..) => {}
                _ => unit = Some(arg.clone()),
            }
        }
        let mut attrs = HashMap::new();
        attrs.insert("unit".to_string(), unit.unwrap_or_else(|| Value::hash(ValueMap::default())));
        Ok(Value::make_instance(c.class_name, attrs))
    }

    /// `CompUnit::DependencySpecification`.
    pub(super) fn ctor_compunit_dependencyspecification(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        Self::build_compunit_dependencyspecification(&args)
    }

    /// The `CompUnit::DependencySpecification` the constructor arguments name;
    /// also the payload a user subclass carries (`seed_native_subclass_payloads`).
    // Cost: O(a), a = constructor arguments.
    pub(crate) fn build_compunit_dependencyspecification(
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
            let read_named = crate::value::call_args::read_named_args(args);
            let args = read_named.as_ref();
            let mut short_name: Option<String> = None;
            // Rakudo's matchers: an undefined one is the default `True`; a
            // version or api matcher is a `Version` (`Version.new` of anything
            // else given), an auth matcher is kept as given.
            let mut auth_matcher: Option<Value> = None;
            let mut version_matcher: Option<Value> = None;
            let mut api_matcher: Option<Value> = None;
            let as_version = |value: &Value| match value.view() {
                ValueView::Version { .. } => value.clone(),
                _ => Value::version_from_str(&value.to_string_value()),
            };
            for arg in args {
                if let ValueView::Pair(key, value) = arg.view() {
                    if !matches!(key.as_str(), "short-name")
                        && !crate::runtime::types::value_is_defined(value)
                    {
                        continue;
                    }
                    match key.as_str() {
                        "short-name" => {
                            if let ValueView::Str(s) = value.view() {
                                short_name = Some(s.to_string());
                            } else {
                                return Err(RuntimeError::new(
                                    "CompUnit::DependencySpecification.new: :short-name must be a Str",
                                ));
                            }
                        }
                        "auth-matcher" => {
                            if !matches!(value.view(), ValueView::Bool(true)) {
                                auth_matcher = Some(value.clone());
                            }
                        }
                        // `True` is the default matcher (it matches any
                        // version), as an omitted one is.
                        "version-matcher" if !matches!(value.view(), ValueView::Bool(true)) => {
                            version_matcher = Some(as_version(value))
                        }
                        "api-matcher" if !matches!(value.view(), ValueView::Bool(true)) => {
                            api_matcher = Some(as_version(value))
                        }
                        _ => {}
                    }
                }
            }
            let short_name = short_name.ok_or_else(|| {
                RuntimeError::new(
                    "CompUnit::DependencySpecification.new: :short-name is required",
                )
            })?;
            let mut attrs = HashMap::new();
            attrs.insert("short-name".to_string(), Value::str(short_name));
            if let Some(a) = auth_matcher {
                attrs.insert("auth-matcher".to_string(), a);
            }
            if let Some(v) = version_matcher {
                attrs.insert("version-matcher".to_string(), v);
            }
            if let Some(a) = api_matcher {
                attrs.insert("api-matcher".to_string(), a);
            }
            Ok(Value::make_instance(
                crate::sym!("CompUnit::DependencySpecification"),
                attrs,
            ))
    }

    /// `Distribution::Path`.
    pub(super) fn ctor_distribution_path(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
            let dir_path = args
                .first()
                .map(Value::to_string_value)
                .unwrap_or_else(|| ".".to_string());
            let meta_path = std::path::Path::new(&dir_path).join("META6.json");
            if !meta_path.exists() {
                return Err(RuntimeError::new(format!(
                    "No meta file located at {}",
                    meta_path.display()
                )));
            }
            let meta_json = std::fs::read_to_string(&meta_path).map_err(|e| {
                RuntimeError::new(format!("Cannot read {}: {e}", meta_path.display()))
            })?;
            let meta_hash = self.parse_json_to_value(&meta_json)?;
            let files_hash = self.build_dist_files_hash(&dir_path, &meta_hash);
            let mut attrs = HashMap::new();
            attrs.insert("prefix".to_string(), self.make_io_path_instance(&dir_path));
            attrs.insert("meta".to_string(), meta_hash);
            attrs.insert("files".to_string(), files_hash);
            Ok(Value::make_instance(
                crate::sym!("Distribution::Path"),
                attrs,
            ))
    }

    /// `Distribution::Hash`.
    pub(super) fn ctor_distribution_hash(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
            let mut meta_hash = Value::NIL;
            let mut prefix = String::new();
            for arg in &args {
                match arg.view() {
                    ValueView::Pair(key, value) if key == "prefix" => {
                        prefix = value.to_string_value();
                    }
                    ValueView::Hash(_) => {
                        if meta_hash == Value::NIL {
                            meta_hash = arg.clone();
                        }
                    }
                    _ => {
                        if meta_hash == Value::NIL {
                            meta_hash = arg.clone();
                        }
                    }
                }
            }
            let files_hash = self.build_dist_files_hash(&prefix, &meta_hash);
            let mut attrs = HashMap::new();
            attrs.insert("prefix".to_string(), self.make_io_path_instance(&prefix));
            attrs.insert("meta".to_string(), meta_hash);
            attrs.insert("files".to_string(), files_hash);
            Ok(Value::make_instance(
                crate::sym!("Distribution::Hash"),
                attrs,
            ))
    }

    /// `CompUnit::Repository::Distribution.new($dist, :repo, :dist-id,
    /// :repo-name)` (or `:dist($dist)`): rakudo's wrapper a repository hands
    /// out for a distribution object, any class doing `Distribution` (a
    /// repository of the program's own builds one over its own distribution
    /// class). It keeps `$dist` for `content` and `prefix` and its `meta`,
    /// read once here as rakudo's `TWEAK` does.
    // Cost: O(a) plus one `.meta` call, a = arguments.
    pub(super) fn ctor_compunit_repository_distribution(
        &mut self,
        c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let mut attrs = HashMap::new();
        let mut dist = None;
        for arg in &args {
            match arg.view() {
                ValueView::Pair(key, value) => match key.as_str() {
                    "dist" => dist = Some(value.clone()),
                    "repo" | "dist-id" | "repo-name" => {
                        attrs.insert(key.to_string(), value.clone());
                    }
                    _ => {}
                },
                _ => dist = Some(arg.clone()),
            }
        }
        if let Some(dist) = dist {
            let meta = self.call_method_with_values(dist.clone(), "meta", Vec::new())?;
            attrs.insert("meta".to_string(), meta);
            attrs.insert("dist".to_string(), dist);
        }
        Ok(Value::make_instance(c.class_name, attrs))
    }

    /// The state an instance of a user subclass of a repository class holds
    /// itself (`class CompUnit::Repository::Staging is
    /// CompUnit::Repository::Installation`): the `prefix` / `next-repo` its
    /// constructor was given, and the marker the method table reads to answer
    /// the repository rows on it (`method_table::carried_state`).
    // Cost: O(m + a), m = classes in the MRO, a = arguments.
    pub(crate) fn seed_repository_state(
        &mut self,
        attrs: &mut AttrMap,
        class_mro: &[Symbol],
        args: &[Value],
    ) {
        use crate::builtins::method_table::carried_state::REPO_SUBCLASS;
        if attrs.contains_key(REPO_SUBCLASS) {
            return;
        }
        let kind = if class_mro
            .iter()
            .any(|name| *name == crate::symbol::wk::repo_installation_class())
        {
            "inst"
        } else if class_mro
            .iter()
            .any(|name| *name == crate::symbol::wk::repo_filesystem_class())
        {
            "file"
        } else {
            return;
        };
        let mut prefix = None;
        for arg in args {
            if let ValueView::Pair(key, value) = arg.view() {
                if key == "prefix" {
                    prefix = Some(value.to_string_value());
                } else if key == "next-repo" && value.truthy() {
                    attrs.insert("next-repo", value.deref_container());
                }
            }
        }
        if let Some(prefix) = prefix {
            attrs.insert("prefix", self.make_io_path_instance(&prefix));
        }
        attrs.insert(
            "short-id",
            Value::str_from(if kind == "file" { "file" } else { "inst" }),
        );
        attrs.insert(REPO_SUBCLASS, Value::str_from(kind));
    }

    /// `CompUnit::Repository::Installation`.
    pub(super) fn ctor_compunit_repository_installation(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
            let mut prefix = String::new();
            let mut next_repo = None;
            for arg in &args {
                if let ValueView::Pair(key, value) = arg.view() {
                    if key == "prefix" {
                        prefix = value.to_string_value();
                    } else if key == "next-repo" && value.truthy() {
                        next_repo = Some(value.deref_container());
                    }
                }
            }
            let mut attrs = HashMap::new();
            attrs.insert("prefix".to_string(), self.make_io_path_instance(&prefix));
            attrs.insert("short-id".to_string(), Value::str_from("inst"));
            if let Some(next) = next_repo {
                attrs.insert("next-repo".to_string(), next);
            }
            Ok(Value::make_instance(
                crate::sym!("CompUnit::Repository::Installation"),
                attrs,
            ))
    }

    /// `CompUnit::Repository::FileSystem`.
    pub(super) fn ctor_compunit_repository_filesystem(
        &mut self,
        c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let class_name = &c.class_name;
            let mut prefix = ".".to_string();
            let mut next_repo = None;
            for arg in &args {
                if let ValueView::Pair(key, value) = arg.view() {
                    if key == "prefix" {
                        prefix = value.to_string_value();
                    } else if key == "next-repo" && value.truthy() {
                        next_repo = Some(value.deref_container());
                    }
                }
            }
            let prefix_path = if prefix.is_empty() { "." } else { &prefix };
            // A relative prefix goes by `$*CWD`, which `indir` changes.
            let absolute_prefix = self.resolve_path(prefix_path);
            let canonical_prefix = std::fs::canonicalize(&absolute_prefix)
                .unwrap_or(absolute_prefix)
                .to_string_lossy()
                .to_string();
            let cache_key = (*class_name, canonical_prefix);
            let existing = self
                .module
                .world
                .file_system_repositories
                .read()
                .get(&cache_key)
                .cloned();
            if let Some(existing) = existing {
                return Ok(existing);
            }
            let mut attrs = HashMap::new();
            attrs.insert(
                "prefix".to_string(),
                self.make_io_path_instance(&cache_key.1),
            );
            attrs.insert("short-id".to_string(), Value::str_from("file"));
            attrs.insert("__mutsu_precomp_enabled".to_string(), Value::FALSE);
            // Like Rakudo, the per-prefix instance is created once, so
            // the first construction's `next-repo` is the one that sticks.
            if let Some(next) = next_repo {
                attrs.insert("next-repo".to_string(), next);
            }
            let repo = Value::make_instance(*class_name, attrs);
            crate::runtime::cow_table_mut(
                &mut self
                    .module
                    .world
                    .file_system_repositories
                    .write_guard(),
            )
            .insert(cache_key, repo.clone());
            Ok(repo)
    }
}
