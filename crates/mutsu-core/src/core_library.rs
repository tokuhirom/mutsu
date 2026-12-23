//! The Raku sources mutsu compiles into itself: the built-in core library
//! (`modules/Rakudo-Core/lib`) and Rakudo's `RakuAST::Deparse`.
//!
//! Only the text lives here: the evaluator (`mutsu`) loads it. `bundled/`
//! holds symbolic links to the files' own places, which `cargo package`
//! follows. They are embedded by this crate because `mutsu`'s published
//! archive is the one close to the crates.io size limit (ADR-22524 D7, D8).

use mutsu_syntax::bundle_paths::BuiltinSource;

macro_rules! core_sources {
    ($($rel:literal),* $(,)?) => {
        &[$(($rel, include_str!(concat!("../bundled/Rakudo-Core/lib/", $rel)))),*]
    };
}

/// Every module source of `modules/Rakudo-Core/lib`, by its path below `lib/`.
pub static SOURCES: &[BuiltinSource] = core_sources![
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

/// Rakudo's own `RakuAST::Deparse` (ADR-14845), vendored verbatim from the
/// release mutsu's RakuAST tracks (`vendor.lock`, row `rakudo`).
pub const DEPARSE_CLASS: &str = include_str!("../bundled/Deparse.rakumod");
