//! Parse-time module lookup inside an installed repository (`inst#<prefix>`).
//!
//! The runtime resolves such a module through the dist metadata
//! (`Interpreter::resolve_in_inst_repo`); the import scan has to find the same
//! source file, or an installed module's `constant`s, types and exports are
//! invisible to the importer's parse (#12626).

use std::path::Path;

/// Find the source file for `module` in the installed repository at `prefix`
/// (`<prefix>/dist/*.json` metadata, `<prefix>/sources/<file-id>` sources).
/// When several installed dists provide the module the highest version wins;
/// the `use` statement's `:ver`/`:auth` selectors are not consulted here.
// Cost: O(p), p = installed dists providing `module` (one stat each), after
// the repository's index is built once per process (#22601).
pub(super) fn find_in_installed_repo(prefix: &str, module: &str) -> Option<String> {
    let prefix = Path::new(prefix);
    let index = crate::installed_repo_index::index_for(prefix);
    let mut best: Option<(&[u64], std::path::PathBuf)> = None;
    for provider in index.providers(module) {
        let source = prefix.join("sources").join(&provider.file_id);
        if !source.is_file() {
            continue;
        }
        if best
            .as_ref()
            .is_none_or(|(b, _)| provider.version.as_slice() > *b)
        {
            best = Some((&provider.version, source));
        }
    }
    best.map(|(_, source)| source.to_string_lossy().into_owned())
}

/// Find `module` through the `provides` map of `<base>/META6.json`, the way the
/// runtime does for a repository whose prefix holds the `META6.json` itself.
// Cost: O(m), m = size of the META6.json file.
pub(super) fn find_in_meta6(base: &Path, module: &str) -> Option<String> {
    let text = std::fs::read_to_string(base.join("META6.json")).ok()?;
    let meta = serde_json::from_str::<serde_json::Value>(&text).ok()?;
    let entry = meta.get("provides")?.get(module)?;
    let file = entry
        .as_str()
        .or_else(|| entry.get("file").and_then(serde_json::Value::as_str))?;
    let source = base.join(file);
    source
        .is_file()
        .then(|| source.to_string_lossy().into_owned())
}
