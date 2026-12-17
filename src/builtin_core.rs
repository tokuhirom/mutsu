//! The built-in core library: `modules/Rakudo-Core/lib`, compiled into the
//! crate so that `use Test` and `use NativeCall` work in a program that
//! embeds mutsu with no files on disk (ADR-22524 D9).
//!
//! An interpreter built for a library ([`crate::embed`]) searches it where
//! the bundled batteries sit in the search order, under
//! [`crate::bundle_paths::BUILTIN_CORE_LIB`]. The `mutsu` binary still reads
//! its on-disk copy, so that module precompilation keeps keying the core
//! modules by their file.

use crate::bundle_paths::BuiltinSource;

macro_rules! core_sources {
    ($($rel:literal),* $(,)?) => {
        &[$(($rel, include_str!(concat!("../modules/Rakudo-Core/lib/", $rel)))),*]
    };
}

/// Every module source of `modules/Rakudo-Core/lib`, by its path below `lib/`.
pub(crate) static SOURCES: &[BuiltinSource] = core_sources![
    "CompUnit/Repository/Staging.rakumod",
    "NativeCall.rakumod",
    "NativeCall/Compiler/GNU.rakumod",
    "NativeCall/Compiler/MSVC.rakumod",
    "NativeCall/Dispatcher.rakumod",
    "NativeCall/Types.rakumod",
    "Pod/To/Text.rakumod",
    "RakuAST/Deparse/Highlight.rakumod",
    "RakuAST/Deparse/Highlight/CORE.rakumod",
    "Telemetry.rakumod",
    "Test.rakumod",
];

/// Make the built-in core library readable through
/// [`crate::bundle_paths::read_source`]. Idempotent.
// Cost: O(1).
pub(crate) fn install() {
    crate::bundle_paths::install_builtin_core(SOURCES);
}

#[cfg(test)]
mod tests {
    /// The table names every file of `modules/Rakudo-Core/lib`, and nothing
    /// else, so a module added there is not missing from an embedder.
    #[test]
    fn table_matches_the_directory() {
        let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("modules/Rakudo-Core/lib");
        let mut on_disk = Vec::new();
        let mut stack = vec![root.clone()];
        while let Some(dir) = stack.pop() {
            for entry in std::fs::read_dir(&dir).expect("Rakudo-Core/lib is readable") {
                let path = entry.expect("a directory entry").path();
                if path.is_dir() {
                    stack.push(path);
                } else {
                    let rel = path.strip_prefix(&root).expect("under lib/");
                    on_disk.push(rel.to_string_lossy().replace('\\', "/"));
                }
            }
        }
        on_disk.sort();
        let mut table: Vec<String> = super::SOURCES
            .iter()
            .map(|(rel, _)| (*rel).to_owned())
            .collect();
        table.sort();
        assert_eq!(table, on_disk);
    }

    /// A path under the built-in root reads from the table, and a missing one
    /// is "not found" without touching the filesystem.
    #[test]
    fn builtin_paths_read_from_the_table() {
        super::install();
        let root = std::path::Path::new(crate::bundle_paths::BUILTIN_CORE_LIB);
        let test = root.join("Test.rakumod");
        assert!(crate::bundle_paths::source_exists(&test));
        let text = crate::bundle_paths::read_source(&test).expect("Test is built in");
        assert!(text.contains("unit module Test") || text.contains("module Test"));
        let missing = root.join("No/Such.rakumod");
        assert!(!crate::bundle_paths::source_exists(&missing));
        assert!(crate::bundle_paths::read_source(&missing).is_err());
    }
}
