//! String/quote parsing: facade re-exporting themed submodules.
//!
//! Split from the original monolithic `string.rs`. Each submodule owns a
//! cohesive group of free functions; this facade preserves every function's
//! original visibility through explicit named re-exports so external callers
//! (`string::<name>`) keep working unchanged.

mod escape_codepoint;
mod escapes;
mod helpers;
mod heredoc;
mod interp_args;
mod interp_code_call;
mod interp_content;
mod interp_contextualizer;
mod interp_error;
mod interp_helpers;
mod interp_hyper_subscript;
mod interp_var;
pub(crate) use interp_var::split_top_level_commas;
mod q_string;
mod quoted;
mod quotewords;
mod qx;
mod regex_quote;
mod word_result;

pub(super) use escapes::process_escape_sequence;
pub(super) use helpers::{
    is_closing_bracket, non_variable_dollar_perror, read_bracketed, unicode_bracket_close_pub,
    unrecognized_backslash_perror, word_quote_text_is_plain, word_quote_text_is_plain_mode,
};
pub(super) use interp_content::{finalize_interpolation, parse_closure_part};
pub(in crate::parser::primary) use interp_content::{
    parse_braced_interpolation, parse_interpolation_block,
};
pub(super) use interp_error::interpolate_var;
pub use q_string::normalized_quote;
pub(super) use q_string::{big_q_string, q_string};
pub(super) use quoted::{corner_bracket_string, parse_backslash_c_bracket};
pub use regex_quote::{decode_q_regex_quote, decode_qq_regex_quote};
// Reachable from other `crate::parser` submodules (e.g. pointy-block literal
// parameters in `stmt::control::pointy_param`), so widen past `pub(super)`.
pub(in crate::parser) use quoted::{
    double_quoted_string, single_quoted_string, smart_double_quoted_string,
    smart_single_quoted_string,
};
pub(super) use quotewords::parse_quotewords_quoted_atom;

pub(in crate::parser) use interp_content::{
    interpolate_string_content, interpolate_string_content_with_modes,
};
pub(in crate::parser) use qx::qx_string;

pub use helpers::word_quote_items;
pub use helpers::{
    count_repeated_bracket, process_q_escapes, quote_delimiters, read_delimited_content,
    read_delimited_content_interpolating, read_multi_bracketed, unicode_bracket_close,
};
pub use heredoc::{heredoc_delimiter_after, parse_to_heredoc_with_flags};
pub use interp_content::parse_single_quote_qq;
pub use interp_content::try_embedded_qw;
pub use interp_helpers::{
    has_malformed_angle_interpolation, parse_shell_words_index, try_double_sigil_interp,
    try_parse_interp_call, try_parse_interp_method_call, try_parse_interp_self_accessor_call,
};
pub use quotewords::parse_quotewords_items;
pub use quotewords::{QuoteWordsPart, quotewords_spelled_parts};
