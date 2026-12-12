//! A FileSystem repository's distribution (`$?DISTRIBUTION`): the root's
//! `META6.json`, or one synthesized from a `-I lib` directory (#20658).

use super::run_dist::RESOURCE_FILES_ATTR;
use super::*;
use crate::value::ValueMap;

impl Interpreter {
    /// The distribution a FileSystem repository rooted at `root` describes,
    /// as rakudo's does: the `META6.json` at its root when there is one
    /// (`-I dist`), whose declared resources sit under `root/resources`
    /// whether or not they exist; otherwise one synthesized from the root
    /// (`-I dist/lib`), whose resources are the files under
    /// `root/../resources`. A `META6.json` outside the root is never read.
    // Cost: O(m) to read the root's `META6.json`, m = its size; the
    // synthesized one is O(f), f = files under the lib and resources dirs.
    pub(super) fn distribution_at_repo_root(root: &Path) -> Value {
        if let Ok(content) = fs::read_to_string(root.join("META6.json"))
            && let Some(dist) =
                Self::build_distribution_from_meta(&content, &root.to_string_lossy())
        {
            return dist;
        }
        Self::build_distribution_from_lib_dir(root)
    }

    fn build_distribution_from_meta(json_content: &str, dist_prefix: &str) -> Option<Value> {
        let mut meta_hash = Self::parse_meta6_json(json_content)?;
        Self::normalize_meta_identity(&mut meta_hash);
        // Store the distribution prefix in meta so %?RESOURCES can build absolute paths.
        meta_hash.insert("prefix".to_string(), Value::str(dist_prefix.to_string()));
        Some(Self::repository_distribution(meta_hash))
    }

    fn build_distribution_from_lib_dir(lib_dir: &Path) -> Value {
        let mut meta = ValueMap::default();
        let lib_path = lib_dir.to_string_lossy().to_string();
        meta.insert("name".to_string(), Value::str(lib_path));
        meta.insert("ver".to_string(), Value::str("*".to_string()));
        meta.insert("api".to_string(), Value::str("*".to_string()));
        meta.insert("auth".to_string(), Value::str(String::new()));
        let provides = Self::scan_lib_provides(lib_dir);
        meta.insert("provides".to_string(), provides);
        let resources_dir = lib_dir.parent().map(|p| p.join("resources"));
        let files = match resources_dir {
            Some(ref rd) if rd.exists() => Self::scan_resources(rd),
            _ => ValueMap::default(),
        };
        // `meta<resources>` names the resources, as rakudo's synthesized
        // distribution does (Raku::Elements maps over it, #21440); the paths
        // `%?RESOURCES` answers with ride beside the meta.
        let mut names: Vec<String> = files.keys().cloned().collect();
        names.sort();
        meta.insert(
            "resources".to_string(),
            Value::array(names.into_iter().map(Value::str).collect()),
        );
        Self::repository_distribution_with_files(meta, Some(files))
    }

    /// The `CompUnit::Repository::Distribution` a module's `$?DISTRIBUTION`
    /// is: its `meta` (which carries the distribution's `prefix`, so
    /// `%?RESOURCES` can build absolute paths).
    fn repository_distribution(meta: ValueMap) -> Value {
        Self::repository_distribution_with_files(meta, None)
    }

    /// [`Self::repository_distribution`], plus the resource files a
    /// synthesized distribution found (name => path), kept out of its meta.
    fn repository_distribution_with_files(meta: ValueMap, files: Option<ValueMap>) -> Value {
        let mut attrs = HashMap::new();
        attrs.insert(
            "meta".to_string(),
            Value::hash_with_data(Value::hash_arc(meta)),
        );
        if let Some(files) = files {
            attrs.insert(
                RESOURCE_FILES_ATTR.to_string(),
                Value::hash_with_data(Value::hash_arc(files)),
            );
        }
        Value::make_instance_without_destroy(
            crate::symbol::Symbol::intern("CompUnit::Repository::Distribution"),
            attrs,
        )
    }

    fn scan_lib_provides(lib_dir: &Path) -> Value {
        let mut provides = ValueMap::default();
        let extensions = [".rakumod", ".pm6", ".pm"];
        if let Ok(entries) = std::fs::read_dir(lib_dir) {
            for entry in entries.flatten() {
                let path = entry.path();
                if path.is_file() {
                    for ext in &extensions {
                        if let Some(name) = path.file_name().and_then(|n| n.to_str())
                            && let Some(stem) = name.strip_suffix(ext)
                        {
                            let module_name = stem.replace('/', "::");
                            let relative = format!("lib/{}", name);
                            provides.insert(module_name, Value::str(relative));
                        }
                    }
                }
            }
        }
        Value::hash_with_data(Value::hash_arc(provides))
    }

    /// The files under a synthesized distribution's `resources/`, keyed by
    /// their path below it (`libraries/x.so`), each to its absolute path.
    // Cost: O(f), f = files under the directory.
    fn scan_resources(resources_dir: &Path) -> ValueMap {
        fn walk(dir: &Path, base: &Path, files: &mut ValueMap, depth: usize) {
            // Bounded: a resources tree is shallow, and a link cycle must not
            // recurse without end.
            if depth > 16 {
                return;
            }
            let Ok(entries) = std::fs::read_dir(dir) else {
                return;
            };
            for entry in entries.flatten() {
                let path = entry.path();
                if path.is_dir() {
                    walk(&path, base, files, depth + 1);
                } else if path.is_file()
                    && let Ok(key) = path.strip_prefix(base)
                {
                    let absolute = std::path::absolute(&path).unwrap_or(path.clone());
                    files.insert(
                        key.to_string_lossy().to_string(),
                        Value::str(absolute.to_string_lossy().to_string()),
                    );
                }
            }
        }
        let mut files = ValueMap::default();
        walk(resources_dir, resources_dir, &mut files, 0);
        files
    }
}
