//! What Rakudo declares about its own built-in routines and types, as the
//! committed output of the generator scripts named beside each table.
//!
//! Only the text lives here: the evaluator (`mutsu`) parses and applies it.
//! The files sit in this crate because `mutsu`'s published archive is the one
//! close to the crates.io size limit (ADR-22524 D7, D8).

/// The routine candidates of Rakudo's core (`scripts/gen-rakudo-candidates.raku`).
pub const CANDIDATES: &str = include_str!("rakudo_candidates.txt");

/// The signatures of its core routines' dispatchers (`scripts/gen-rakudo-protos.raku`).
pub const PROTOS: &str = include_str!("rakudo_protos.txt");

/// The candidates of its multi subs (`scripts/gen-rakudo-routine-candidates.raku`).
pub const ROUTINE_CANDIDATES: &str = include_str!("rakudo_routine_candidates.txt");

/// The candidates of its multi methods (`scripts/gen-rakudo-method-candidates.raku`).
pub const METHOD_CANDIDATES: &str = include_str!("rakudo_method_candidates.txt");

/// The method table of each core type (`scripts/gen-rakudo-method-tables.raku`).
pub const METHOD_TABLES: &str = include_str!("rakudo_method_tables.txt");

/// The candidate signatures of the built-in methods (`scripts/builtin-method-sigs.raku`).
pub const METHOD_SIGS: &str = include_str!("builtin_method_sigs.tsv");

/// The attributes each built-in exception declares (`scripts/builtin-exception-attrs.raku`).
pub const EXCEPTION_ATTRS: &str = include_str!("builtin_exception_attrs.tsv");
