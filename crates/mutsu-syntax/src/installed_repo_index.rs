//! Per-process index of an installed repository's dist metadata (#22601).
//!
//! An installed repository (`inst#<prefix>`) keeps one metadata file per
//! dist in `<prefix>/dist/*.json`; a module's source lives at
//! `<prefix>/sources/<file-id>`. Answering "which dists provide `Foo::Bar`"
//! used to read and JSON-parse every metadata file on every lookup, so a
//! program paid O(lookups x installed dists) at parse time and again at load
//! time. The index reads each metadata file once per process and maps every
//! provided module name to its providers.
//!
//! The parser (`find_module_file`) and the runtime (`resolve_in_inst_repo`)
//! both answer from this index, so they keep agreeing on which file a module
//! is (#12626).
//!
//! Invalidation: the index remembers the `dist/` directory's mtime and is
//! rebuilt when it changes. Installing or uninstalling a dist adds or removes
//! a file there (e.g. `CompUnit::Repository::Installation.install` in the
//! same process), which bumps the directory's mtime.

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, OnceLock};
use std::time::SystemTime;

/// One installed dist that provides a module.
#[derive(Debug, Clone)]
pub struct Provider {
    /// The source file id: the module's source is `<prefix>/sources/<file_id>`.
    pub file_id: String,
    /// The dist's metadata file, `<prefix>/dist/<id>.json`.
    pub meta_path: PathBuf,
    /// The dist's `version`, split on `.` (non-numeric parts read as 0).
    pub version: Vec<u64>,
}

/// The `provides` map of every dist in one installed repository.
#[derive(Debug, Default)]
pub struct RepoIndex {
    dist_mtime: Option<SystemTime>,
    modules: HashMap<String, Vec<Provider>>,
}

impl RepoIndex {
    /// The dists that provide `module`, in `dist/` directory order.
    pub fn providers(&self, module: &str) -> &[Provider] {
        self.modules.get(module).map_or(&[], Vec::as_slice)
    }
}

/// Only the two keys the index needs; serde skips the rest of the document
/// without building values for it.
#[derive(serde::Deserialize)]
struct DistMeta {
    #[serde(default)]
    provides: Option<HashMap<String, serde_json::Value>>,
    #[serde(default)]
    version: Option<serde_json::Value>,
}

/// The source file id a `provides` entry names. A dist installed by
/// `mzef`/zef maps the module to its source path, which maps to
/// `{ "file": <id> }`; older metadata names the id or the `file` object
/// directly.
fn file_id_of(entry: &serde_json::Value) -> Option<&str> {
    entry
        .as_str()
        .or_else(|| entry.get("file").and_then(serde_json::Value::as_str))
        .or_else(|| {
            entry.as_object()?.values().find_map(|v| {
                v.as_str()
                    .or_else(|| v.get("file").and_then(serde_json::Value::as_str))
            })
        })
}

fn parse_version(v: Option<&serde_json::Value>) -> Vec<u64> {
    v.and_then(serde_json::Value::as_str)
        .map(|v| v.split('.').map(|p| p.parse().unwrap_or(0)).collect())
        .unwrap_or_default()
}

fn dist_mtime(dist_dir: &Path) -> Option<SystemTime> {
    std::fs::metadata(dist_dir).and_then(|m| m.modified()).ok()
}

// Cost: O(d * m), d = installed dists, m = size of one dist's metadata.
// Paid once per repository per process (and again after an install).
fn build(dist_dir: &Path, dist_mtime: Option<SystemTime>) -> RepoIndex {
    let mut modules: HashMap<String, Vec<Provider>> = HashMap::new();
    if let Ok(entries) = std::fs::read_dir(dist_dir) {
        for entry in entries.flatten() {
            let meta_path = entry.path();
            if meta_path.extension().and_then(|e| e.to_str()) != Some("json") {
                continue;
            }
            let Ok(text) = std::fs::read_to_string(&meta_path) else {
                continue;
            };
            let Ok(meta) = serde_json::from_str::<DistMeta>(&text) else {
                continue;
            };
            let Some(provides) = meta.provides else {
                continue;
            };
            let version = parse_version(meta.version.as_ref());
            for (module, entry) in provides {
                let Some(file_id) = file_id_of(&entry) else {
                    continue;
                };
                modules.entry(module).or_default().push(Provider {
                    file_id: file_id.to_owned(),
                    meta_path: meta_path.clone(),
                    version: version.clone(),
                });
            }
        }
    }
    RepoIndex {
        dist_mtime,
        modules,
    }
}

type IndexMap = HashMap<PathBuf, Arc<RepoIndex>>;

fn indexes() -> &'static Mutex<IndexMap> {
    static INDEXES: OnceLock<Mutex<IndexMap>> = OnceLock::new();
    INDEXES.get_or_init(|| Mutex::new(HashMap::new()))
}

/// The index of the installed repository at `prefix`, built on first use and
/// rebuilt when `<prefix>/dist` has changed since.
// Cost: one stat of `<prefix>/dist` per call; a rebuild as in `build`.
pub fn index_for(prefix: &Path) -> Arc<RepoIndex> {
    let dist_dir = prefix.join("dist");
    let mtime = dist_mtime(&dist_dir);
    if let Some(found) = indexes()
        .lock()
        .ok()
        .and_then(|map| map.get(prefix).cloned())
        && mtime.is_some()
        && found.dist_mtime == mtime
    {
        return found;
    }
    // Built outside the lock: two threads racing on a cold repository both
    // build it once, which is harmless.
    let built = Arc::new(build(&dist_dir, mtime));
    if let Ok(mut map) = indexes().lock() {
        map.insert(prefix.to_path_buf(), Arc::clone(&built));
    }
    built
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn indexes_every_provides_shape_and_sees_new_installs() {
        let dir = std::env::temp_dir().join(format!(
            "mutsu-repo-index-{}-{:?}",
            std::process::id(),
            std::thread::current().id()
        ));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(dir.join("dist")).unwrap();
        std::fs::write(
            dir.join("dist/A.json"),
            r#"{"name":"A","version":"1.2","provides":{"A":{"lib/A.rakumod":{"file":"AID"}},"A::B":"BID"},"depends":["X"]}"#,
        )
        .unwrap();
        std::fs::write(dir.join("dist/junk.txt"), "{}").unwrap();
        let idx = index_for(&dir);
        assert_eq!(idx.providers("A")[0].file_id, "AID");
        assert_eq!(idx.providers("A")[0].version, vec![1, 2]);
        assert_eq!(idx.providers("A::B")[0].file_id, "BID");
        assert!(idx.providers("C").is_empty());
        // Same mtime: the cached index is reused.
        assert!(Arc::ptr_eq(&idx, &index_for(&dir)));

        // A later install shows up (force a distinct mtime on coarse clocks).
        std::thread::sleep(std::time::Duration::from_millis(20));
        std::fs::write(
            dir.join("dist/C.json"),
            r#"{"version":"0.1","provides":{"C":{"file":"CID"}}}"#,
        )
        .unwrap();
        let later = SystemTime::now() + std::time::Duration::from_secs(1);
        let _ = std::fs::File::open(dir.join("dist")).and_then(|f| f.set_modified(later));
        let idx2 = index_for(&dir);
        assert_eq!(idx2.providers("C")[0].file_id, "CID");
        let _ = std::fs::remove_dir_all(&dir);
    }
}
