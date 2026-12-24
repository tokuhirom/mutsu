//! The precompilation cache's version stamp (moved below the runtime for
//! the core crate split, ADR-22524).

/// The version stamp embedded in cache files; a file with another stamp is
/// not read. It holds:
///
/// - the crate version;
/// - a hash of the sources that define what is serialized (`Stmt`, `Expr`,
///   `Value`, `OpCode`, `CompiledCode`), made by `build.rs`. The runtime adds
///   its own (`mutsu`'s `precomp::interpreter_version`). Nothing here is
///   bumped by hand: an added variant or field changes the hash;
/// - the modification time of the running executable, which also tells apart
///   two builds of the same sources with other features or another profile;
/// - the frontend and inlining settings.
///
/// The hash is needed beside the modification time, because two builds of one
/// crate version can share the latter: a packager sets it to a fixed date
/// (Nix, `SOURCE_DATE_EPOCH`, npm), it cannot be read, or the executable is the
/// program that loads `libmutsu_capi.so` and stays as it was when the library
/// is replaced.
// Cost: O(1) after the first call, plus a clone of the string.
pub fn interpreter_version() -> String {
    // The exe mtime cannot change while this process runs, so stat it once —
    // every cache validation used to re-stat the (large) binary per module.
    static VERSION: std::sync::OnceLock<String> = std::sync::OnceLock::new();
    VERSION
        .get_or_init(|| {
            let exe_stamp = std::env::current_exe()
                .and_then(std::fs::metadata)
                .and_then(|m| m.modified())
                .ok()
                .and_then(|t| t.duration_since(std::time::UNIX_EPOCH).ok())
                .map(|d| d.as_nanos())
                .unwrap_or(0);
            format!(
                "{}+core{}+fe{}+exe{}{}",
                env!("CARGO_PKG_VERSION"),
                env!("MUTSU_CORE_SOURCES"),
                crate::rakuast::frontend::cache_tag(),
                exe_stamp,
                crate::trir_ir::inline_cache_tag()
            )
        })
        .clone()
}
