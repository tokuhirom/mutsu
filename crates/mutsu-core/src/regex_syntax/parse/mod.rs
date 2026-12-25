//! The structural regex parser (`RegexParser`), below the runtime (#20250).
//!
//! It asks the runtime its questions through
//! [`RegexParseHost`](super::host::RegexParseHost) and names nothing above
//! the regex syntax. The runtime re-exports each module under its old
//! `runtime::regex_parse*` path.

pub mod regex_parse;
pub mod regex_parse_atom_scan;
pub mod regex_parse_charclass;
pub mod regex_parse_charclass_alts;
pub mod regex_parse_charclass_union;
pub mod regex_parse_core;
pub mod regex_parse_escape;
pub mod regex_parse_fold_modes;
pub mod regex_parse_grapheme;
pub mod regex_parse_ltm_expand;
pub mod regex_parse_numbering;
pub mod regex_parse_prop_expr;
pub mod regex_parse_split;
pub mod regex_parse_split_atom;
pub mod regex_parse_textual;
pub mod regex_parser;
pub mod regex_plan_replay;

/// The names the parser modules reach through `use super::*`.
pub use crate::regex_syntax::types::*;
pub use crate::symbol::Symbol;
pub use crate::value::{ArrayData, RuntimeError, Value, ValueMap, ValueView};
