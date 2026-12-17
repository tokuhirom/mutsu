//! Unicode Character Database lookups that do not depend on the runtime:
//! the general-category table, single-character numeric values and NFC.
//! The parser needs them for literals and identifiers, so they live below
//! it rather than in `builtins` (issue #10779); `builtins` re-exports them
//! under their old names.

pub mod case;
pub mod gc;
mod gc_data;
pub mod normalize;
pub mod numeric;
pub mod numval_table;
// Character names for `\c[...]`, `uniname` and `uniparse` (ADR-21905 slice 2:
// the tokenizer reads them, so they moved here from `builtins`, which
// re-exports them).
#[cfg(test)]
#[path = "emoji_name_gen.rs"]
mod emoji_name_gen;
pub mod emoji_name_table;
pub mod unicode_name;
pub mod unicode_name_alias_table;
mod unicode_name_data;
#[cfg(test)]
#[path = "unicode_name_gen.rs"]
mod unicode_name_gen;
pub mod unicode_named_sequence_table;
// Test-only: the general-category generator/verifier and the table machinery
// it shares with `builtins::unicode_script_gen`. Declared with the `#[path]`
// form so `check-panic-surface` excludes them (their `expect`/`panic!` calls
// are test scaffolding).
#[cfg(test)]
#[path = "gc_gen.rs"]
mod gc_gen;
#[cfg(test)]
#[path = "table_gen.rs"]
pub mod table_gen;
