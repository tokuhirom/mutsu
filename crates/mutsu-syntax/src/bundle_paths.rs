//! The bundled batteries' module search paths (`modules/<Dist>/lib` shipped
//! alongside the binary, BATTERIES.md §3/§6): where the bundle is, and the
//! process-wide scan of its distributions.
//!
//! Plain filesystem logic below the runtime, so the parser can expand its
//! search paths with the bundle only when a parse resolves a `use`, rather
//! than every run handing it a scanned list (#19197).

use std::sync::Arc;

/// The process-wide memo behind [`shared`],
/// keyed by the `MUTSU_BUNDLE_DIR` value the last scan was made under so a
/// process that changes it still re-scans.
#[allow(clippy::type_complexity)]
fn memo() -> &'static std::sync::RwLock<Option<(Option<String>, Arc<Vec<String>>)>> {
    static MEMO: std::sync::RwLock<Option<(Option<String>, Arc<Vec<String>>)>> =
        std::sync::RwLock::new(None);
    &MEMO
}

/// [`resolve`], scanned at most once per process
/// (per `MUTSU_BUNDLE_DIR` value) and handed out as a shared `Arc`.
///
/// The scan is a `read_dir` of the bundle base plus a `join` + `is_dir`
/// stat for every distribution in it — ~40 entries, ~130 KB of
/// instructions. `Interpreter::new` used to run it unconditionally, and a
/// grammar-with-actions parse builds one scratch interpreter per
/// subrule-with-arguments call and per embedded code block: 3,109 of them
/// on a 60-row `benchmarks/bench-yaml-parse.raku` document, i.e. 3,109 full
/// directory scans (124,360 `DirEntry::path`s, 133,687 `is_dir` stats) of a
/// directory whose contents cannot change under us, for 6.7% of the whole
/// program's instructions (#7576 round 12).
///
/// The answer depends only on `MUTSU_BUNDLE_DIR` and the running
/// executable's location, so it is memoized on the former (the latter
/// cannot change within a process). A bundle directory whose *contents*
/// change mid-process is not picked up — adding a module search path at
/// runtime is what `-I` / `MUTSULIB` / `use lib` are for.
pub fn shared() -> Arc<Vec<String>> {
    let bundle_dir = std::env::var("MUTSU_BUNDLE_DIR").ok();
    if let Ok(memo) = memo().read()
        && let Some((key, paths)) = memo.as_ref()
        && *key == bundle_dir
    {
        return Arc::clone(paths);
    }
    let paths = Arc::new(resolve());
    if let Ok(mut memo) = memo().write() {
        *memo = Some((bundle_dir, Arc::clone(&paths)));
    }
    paths
}

pub fn resolve() -> Vec<String> {
    let Some(base) = bundle_base() else {
        return Vec::new();
    };
    scan(&base)
}

/// The `lib/` directory of every distribution in the bundle directory `base`,
/// sorted.
// Cost: O(d), d = entries of `base` (a `read_dir` and a `stat` each).
pub fn scan(base: &std::path::Path) -> Vec<String> {
    let Ok(entries) = std::fs::read_dir(base) else {
        return Vec::new();
    };
    let mut paths: Vec<String> = Vec::new();
    for entry in entries.flatten() {
        let lib = entry.path().join("lib");
        if lib.is_dir() {
            paths.push(lib.display().to_string());
        }
    }
    paths.sort();
    paths
}

/// The directory holding the bundled distributions (`MUTSU_BUNDLE_DIR`,
/// or the first of the exe-relative candidates that exists), without
/// scanning it.
// Cost: O(1): an environment read, `current_exe` and a few `stat`s.
pub fn bundle_base() -> Option<std::path::PathBuf> {
    use std::path::PathBuf;
    let base: Option<PathBuf> = if let Ok(dir) = std::env::var("MUTSU_BUNDLE_DIR") {
        Some(PathBuf::from(dir))
    } else {
        std::env::current_exe().ok().and_then(|exe| {
            let dir = exe.parent()?.to_path_buf();
            let mut candidates = vec![
                dir.join("..").join("share").join("mutsu").join("modules"),
                dir.join("..").join("..").join("modules"),
                dir.join("modules"),
            ];
            // A cargo test binary lives one level deeper, in
            // `target/<profile>/deps/`, so the dev-build candidate above
            // lands on `target/modules` and finds nothing — every `use`
            // of a bundled battery inside a `#[test]` then failed with
            // "Could not find <Module> in: (module repositories)". Only
            // taken when the binary really sits in a `deps` directory, so
            // an installed layout can't reach a stray `modules/` three
            // levels up.
            if dir.file_name().is_some_and(|n| n == "deps") {
                candidates.push(dir.join("..").join("..").join("..").join("modules"));
            }
            // Cargo 1.100's build-dir layout puts a test binary in
            // `target/<profile>/build/<pkg>/<hash>/out/`, which is neither
            // `deps` nor near `modules/`. Taken only when the path really
            // is `<root>/target/<profile>/build/..`, so an installed
            // layout can't reach a stray `modules/` through it.
            if let Some(build) = dir
                .ancestors()
                .find(|a| a.file_name().is_some_and(|n| n == "build"))
                && let Some(target) = build.parent().and_then(|p| p.parent())
                && target.file_name().is_some_and(|n| n == "target")
                && let Some(root) = target.parent()
            {
                candidates.push(root.join("modules"));
            }
            // Canonical, so a bundled module has one spelling: the module
            // bytecode cache compares the unit's path, and the same file
            // reached as `target/release/../../modules/...` and through a
            // `use lib` of the checkout's `modules/` recompiled on every
            // alternate load (#20092).
            candidates
                .into_iter()
                .find(|c| c.is_dir())
                .map(|c| std::fs::canonicalize(&c).unwrap_or(c))
        })
    };
    base.filter(|b| b.is_dir())
}

/// The search path of the built-in core library: `Rakudo-Core`'s `lib/`,
/// compiled into the `mutsu` crate and served from memory (ADR-22524 D9).
///
/// A module found under it has a path such as
/// `mutsu:core/Rakudo-Core/lib/Test.rakumod`, which names no file: every
/// read and existence probe of a module source goes through [`read_source`]
/// and [`source_exists`], which answer a path under this root from the table
/// alone and never ask the filesystem about it.
pub const BUILTIN_CORE_LIB: &str = "mutsu:core/Rakudo-Core/lib";

/// One built-in module source: its path below [`BUILTIN_CORE_LIB`]
/// (`Test.rakumod`, `NativeCall/Types.rakumod`) and its text.
pub type BuiltinSource = (&'static str, &'static str);

static BUILTIN_CORE: std::sync::OnceLock<&'static [BuiltinSource]> = std::sync::OnceLock::new();

/// Install the built-in core library's sources (the `mutsu` crate does, before
/// it builds an interpreter). The first installation wins.
// Cost: O(1).
pub fn install_builtin_core(sources: &'static [BuiltinSource]) {
    let _ = BUILTIN_CORE.set(sources);
}

/// The part of `path` below [`BUILTIN_CORE_LIB`], when `path` is under it.
// Cost: O(l), l = path length.
fn builtin_relative(path: &std::path::Path) -> Option<&str> {
    let text = path.to_str()?;
    let rest = text.strip_prefix(BUILTIN_CORE_LIB)?;
    rest.strip_prefix('/').or_else(|| rest.strip_prefix('\\'))
}

/// Whether `path` lies under the built-in core library's root (whether or not
/// the table holds a source there): such a path names no file.
// Cost: O(l), l = path length.
pub fn is_builtin(path: &std::path::Path) -> bool {
    path.to_str()
        .is_some_and(|text| text.starts_with(BUILTIN_CORE_LIB))
}

/// The built-in source at `path`, when `path` is under [`BUILTIN_CORE_LIB`]
/// and the table holds it.
// Cost: O(m), m = built-in modules (about a dozen).
pub fn builtin_source(path: &std::path::Path) -> Option<&'static str> {
    let rel = builtin_relative(path)?.replace('\\', "/");
    BUILTIN_CORE
        .get()?
        .iter()
        .find(|(name, _)| *name == rel)
        .map(|(_, source)| *source)
}

/// Read a module source: from the built-in table for a path under
/// [`BUILTIN_CORE_LIB`] (never from the filesystem), else from the file.
// Cost: O(n), n = source bytes.
pub fn read_source(path: &std::path::Path) -> std::io::Result<String> {
    if is_builtin(path) {
        return builtin_source(path).map(str::to_owned).ok_or_else(|| {
            std::io::Error::new(std::io::ErrorKind::NotFound, "no such built-in core module")
        });
    }
    std::fs::read_to_string(path)
}

/// Whether a module source exists at `path`: in the built-in table for a path
/// under [`BUILTIN_CORE_LIB`], else on disk.
// Cost: O(m) for a built-in path, else one `stat`.
pub fn source_exists(path: &std::path::Path) -> bool {
    if is_builtin(path) {
        return builtin_source(path).is_some();
    }
    path.exists()
}

#[cfg(test)]
mod tests {
    /// The exe-relative bundle directory has one spelling, with no `..` in
    /// it, so a bundled module's bytecode cache entry is not split between
    /// spellings (#20092).
    #[test]
    fn exe_relative_bundle_base_is_canonical() {
        if std::env::var_os("MUTSU_BUNDLE_DIR").is_some() {
            return;
        }
        if let Some(base) = super::bundle_base() {
            assert!(
                !base
                    .components()
                    .any(|c| matches!(c, std::path::Component::ParentDir)),
                "{}",
                base.display()
            );
        }
    }
}
