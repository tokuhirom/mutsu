//! The parts of the built-in routines that need no interpreter: the Unicode
//! properties, and what is derived from Rakudo's own tables.
//!
//! The evaluator (`mutsu`) re-exports each module under its own `builtins`, so
//! a path is the same in both crates. A module belongs here when it names
//! nothing above this crate: `mutsu`'s published archive is the one close to
//! the crates.io size limit (ADR-22524 D7, D8).

pub mod method_snapshot_index_gen;
pub mod nqp_uniprop_data;
pub mod unicode;
pub mod unicode_blocks;
pub mod unicode_prop_class;
pub mod unicode_script;
mod unicode_script_data;
pub mod uniprop;
mod uniprop_tables;
pub mod uniprop_value_names;

// The general-category table and NFC live in `crate::ucd`, below the parser
// (issue #10779); these keep the evaluator's paths.
pub use crate::ucd::gc as unicode_gc;
pub use crate::ucd::normalize::nfc;
pub use crate::ucd::unicode_name;

// Test-only: the generator and verifier of the script table. Declared with the
// `#[path]` form so `check-panic-surface` excludes it.
#[cfg(test)]
#[path = "unicode_script_gen.rs"]
mod unicode_script_gen;
