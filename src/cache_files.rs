//! The on-disk cache files the precompilation cache and the parser's module
//! scan cache share: the cache root, file stamps and hashes, and the
//! process-wide switch (moved out of `precomp` for ADR-21905: the scan cache
//! belongs to the parser).

pub(crate) mod private_files;

use std::collections::hash_map::DefaultHasher;
use std::fs;
use std::hash::{Hash, Hasher};
use std::io;
use std::path::{Path, PathBuf};
use std::time::SystemTime;

#[cfg(test)]
thread_local! {
    static TEST_CACHE_DIR: std::cell::RefCell<Option<PathBuf>> = const {
        std::cell::RefCell::new(None)
    };
}

/// Get the cache directory, creating it if needed.
/// Returns an error if the cache directory cannot be determined or created.
pub(crate) fn cache_dir() -> io::Result<PathBuf> {
    #[cfg(test)]
    if let Some(dir) = TEST_CACHE_DIR.with(|cell| cell.borrow().clone()) {
        private_files::ensure_private_dir(&dir)?;
        return Ok(dir);
    }

    let base = if let Ok(xdg) = std::env::var("XDG_CACHE_HOME") {
        PathBuf::from(xdg)
    } else if let Ok(home) = std::env::var("HOME") {
        PathBuf::from(home).join(".cache")
    } else {
        return Err(io::Error::new(
            io::ErrorKind::NotFound,
            "neither XDG_CACHE_HOME nor HOME is set",
        ));
    };
    // `<cache>/mutsu` and everything below it are mutsu's, so each is checked
    // to be the current user's private directory (#14516); the user's cache
    // root itself is not.
    let root = base.join("mutsu");
    private_files::ensure_private_dir(&root)?;
    let dir = root.join("precomp");
    private_files::ensure_private_dir(&dir)?;
    Ok(dir)
}

/// A cache directory next to the precompilation cache, for the other caches
/// keyed the same way (currently [`crate::scan_cache`]). Sharing the root
/// means one `~/.cache/mutsu` to clear and one test override to set.
pub(crate) fn sibling_cache_dir(name: &str) -> io::Result<PathBuf> {
    let precomp_dir = cache_dir()?;
    let root = precomp_dir
        .parent()
        .map(Path::to_path_buf)
        .unwrap_or(precomp_dir);
    let dir = root.join(name);
    private_files::ensure_private_dir(&dir)?;
    Ok(dir)
}

/// Set (or clear) the cache root used by tests, so a test never writes into
/// the developer's real `~/.cache/mutsu`.
#[cfg(test)]
pub(crate) fn set_test_cache_dir(dir: Option<PathBuf>) {
    TEST_CACHE_DIR.with(|cell| *cell.borrow_mut() = dir);
}

/// Cleared by `--no-precomp` (via `Interpreter::set_precomp_enabled`), which
/// otherwise only reaches the interpreter it was passed to. The parser's
/// module export scan runs with no interpreter in scope, so its cache needs a
/// process-wide switch of its own to read.
static PROCESS_ENABLED: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(true);

/// Mirror an interpreter's precompilation setting into the process-wide switch
/// the parser-side caches read.
pub(crate) fn set_process_enabled(enabled: bool) {
    PROCESS_ENABLED.store(enabled, std::sync::atomic::Ordering::Relaxed);
}

/// Whether on-disk caching is permitted at all in this process — the
/// `MUTSU_PRECOMP=0` environment switch and the `--no-precomp` flag combined.
pub(crate) fn enabled_for_process() -> bool {
    PROCESS_ENABLED.load(std::sync::atomic::Ordering::Relaxed) && enabled_by_default()
}

pub(crate) fn warn_cache_unavailable(err: &dyn std::fmt::Display) {
    static WARNED: std::sync::OnceLock<()> = std::sync::OnceLock::new();
    if WARNED.set(()).is_ok() {
        eprintln!("Warning: precompilation cache is unavailable: {err}");
    }
}

/// Whether the cache is on unless a caller turns it off.
///
/// `MUTSU_PRECOMP=0` disables it process-wide, which `--no-precomp` could not do:
/// that flag only reaches interpreters built by `main.rs`, so a test harness, a
/// CI step, or an embedding host had no way to exercise the no-cache path.
/// Any other value (or an unset variable) leaves the cache enabled.
pub(crate) fn enabled_by_default() -> bool {
    #[cfg(not(target_arch = "wasm32"))]
    {
        // Read once per process: `Interpreter::new` asks on every construction,
        // and `std::env::var` locks the environment and allocates a `String` for
        // the answer. The variable is a process-wide switch, so a later
        // `set_var` was never meant to change an already-built interpreter's
        // default anyway (`precomp_enabled` is a per-interpreter field the CLI
        // overrides directly).
        static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
        *ENABLED.get_or_init(|| {
            std::env::var("MUTSU_PRECOMP")
                .map(|v| v != "0")
                .unwrap_or(true)
        })
    }
    #[cfg(target_arch = "wasm32")]
    {
        true
    }
}

/// Compute a deterministic hash of a canonical file path for use as cache filename.
pub(crate) fn path_hash(path: &Path) -> String {
    path_hash_hex(&path.to_string_lossy())
}

/// The same path hash, for callers holding the path as a string (the module
/// scan cache, which names its entries exactly the way this one does).
pub(crate) fn path_hash_hex(path: &str) -> String {
    let mut hasher = DefaultHasher::new();
    path.hash(&mut hasher);
    format!("{:016x}", hasher.finish())
}

/// Get the modification time of a file as seconds since UNIX epoch.
pub(crate) fn source_mtime_nanos(path: &Path) -> Option<u128> {
    let metadata = fs::metadata(path).ok()?;
    let modified = metadata.modified().ok()?;
    let duration = modified.duration_since(SystemTime::UNIX_EPOCH).ok()?;
    Some(duration.as_nanos())
}

pub(crate) fn source_content_hash(path: &Path) -> Option<u64> {
    let bytes = fs::read(path).ok()?;
    Some(content_hash(&bytes))
}

/// Hash source bytes the same way `source_content_hash` does, so an in-memory
/// hash validates against an entry written from a disk read (and vice versa).
///
/// A fixed-seed foldhash: the value is stored in cache entries, so it must not
/// vary between processes, and it is computed several times per `use` of a
/// module (SipHash cost ~38k instructions per call on `Test.rakumod`, #11756).
/// It only has to notice a changed source, next to the path and mtime checks;
/// it is not a security boundary.
// Cost: O(n), n = bytes.
pub(crate) fn content_hash(bytes: &[u8]) -> u64 {
    use std::hash::BuildHasher;
    foldhash::quality::FixedState::with_seed(0x6d75_7473_755f_7372).hash_one(bytes)
}

/// Upper bound on cache entry files (`.bin`, plus `.code` in the precomp
/// directory) before the oldest are evicted.
pub(crate) const MAX_CACHE_ENTRIES: usize = 4096;

/// Evict the oldest entries when the cache grows past `MAX_CACHE_ENTRIES`.
///
/// Nothing ever removed an entry whose source path stopped being loaded, so the
/// directory grew without bound — one real checkout had accumulated 12,355 files
/// across renamed/deleted modules and abandoned worktrees. Entries are cheap to
/// rebuild (that is the whole point of a cache), so evicting by file mtime —
/// which a regenerated entry refreshes, making this an approximate LRU — is
/// enough.
///
/// The same sweep also removes abandoned scratch files. `save_cached_unit`
/// cleans up its own on any failure it can observe, but a process killed between
/// the write and the rename leaves one behind, and since the name is now
/// per-writer (see `private_files::scratch_path`) it will never be reused. They are only
/// dropped once they are old enough that no live writer could still own them.
///
/// Runs at most once per process, and only from the save path, so a warm run
/// that never writes never pays for the scan. The `once` guard is the caller's,
/// so each cache directory (this one and the module scan cache's) gets its own.
pub(crate) fn prune_cache_once(dir: &Path, once: &std::sync::OnceLock<()>) {
    if once.set(()).is_err() {
        return;
    }
    let Ok(entries) = fs::read_dir(dir) else {
        return;
    };
    const STALE_TEMP_AGE: std::time::Duration = std::time::Duration::from_secs(60 * 60);
    let mut files: Vec<(SystemTime, PathBuf)> = entries
        .flatten()
        .filter(|e| {
            let path = e.path();
            if path.extension().is_some_and(|ext| ext == "tmp") {
                let abandoned = e
                    .metadata()
                    .and_then(|m| m.modified())
                    .ok()
                    .and_then(|t| t.elapsed().ok())
                    .is_some_and(|age| age > STALE_TEMP_AGE);
                if abandoned {
                    let _ = fs::remove_file(&path);
                }
                return false;
            }
            // An AST entry (`.bin`) and its compiled section (`.code`,
            // `precomp::bytecode`) are pruned alike; each is validated on its
            // own, so evicting one of a pair leaves the other usable.
            path.extension()
                .is_some_and(|ext| ext == "bin" || ext == "code")
        })
        .filter_map(|e| {
            let modified = e.metadata().ok()?.modified().ok()?;
            Some((modified, e.path()))
        })
        .collect();
    if files.len() <= MAX_CACHE_ENTRIES {
        return;
    }
    // Oldest first, then drop everything past half the cap so the next prune is
    // not immediately due again.
    files.sort_by_key(|(modified, _)| *modified);
    let keep = MAX_CACHE_ENTRIES / 2;
    for (_, path) in files.iter().take(files.len() - keep) {
        let _ = fs::remove_file(path);
    }
}
