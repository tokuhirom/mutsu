//! The structural regex parser (`RegexParser`), below the runtime (#20250).
//!
//! It asks the runtime its questions through
//! [`RegexParseHost`](super::host::RegexParseHost) and names nothing above
//! the regex syntax. The runtime re-exports each module under its old
//! `runtime::regex_parse*` path.

pub(crate) mod regex_parse;
pub(crate) mod regex_parse_atom_scan;
pub(crate) mod regex_parse_charclass;
pub(crate) mod regex_parse_charclass_alts;
pub(crate) mod regex_parse_charclass_union;
pub(crate) mod regex_parse_core;
pub(crate) mod regex_parse_escape;
pub(crate) mod regex_parse_grapheme;
pub(crate) mod regex_parse_ltm_expand;
pub(crate) mod regex_parse_numbering;
pub(crate) mod regex_parse_split;
pub(crate) mod regex_parse_split_atom;
pub(crate) mod regex_parse_textual;
pub(crate) mod regex_parser;
pub(crate) mod regex_plan_replay;

/// The names the parser modules reach through `use super::*`.
pub(crate) use crate::regex_syntax::types::*;
pub(crate) use crate::symbol::Symbol;
pub(crate) use crate::value::{ArrayData, RuntimeError, Value, ValueMap, ValueView};
