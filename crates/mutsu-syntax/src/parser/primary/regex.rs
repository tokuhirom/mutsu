//! Regex/subst/version/topic-method primary parsing: facade re-exporting themed submodules.
//!
//! Split from the original monolithic `regex.rs`. Each submodule owns a
//! cohesive group of free functions; this facade preserves every function's
//! original visibility through explicit named re-exports so external callers
//! (`regex::<name>`) keep working unchanged.
//!
//! Submodules:
//!   - `trans`      (63 lines)  — tr/// escape processing + adverb parsing
//!   - `adverbs`    (310 lines) — MatchAdverbs struct + all adverb parsing/building
//!   - `subst`      (217 lines) — s/// / S/// building helpers
//!   - `scan`       — regex delimiter scanning and embedded-code helpers
//!   - `call_args`  (140 lines) — parse_call_arg_list + colon-method-arg helpers
//!   - `lit`        (~1060 lines) — regex_lit (~800 ln, indivisible), version_lit, topic_method_call

mod adverbs;
mod call_args;
mod error_place;
mod lit;
mod open_walk;
mod perl5_vars;
mod quoted_terms;
mod rakuast_adverbs;
mod scan;
pub(in crate::parser) mod solitary_modifier;
pub(in crate::parser) mod stray_closer;
mod stub_worries;
mod subst;
mod subst_source;
mod trans;
mod unit_tree;
mod unterminated;

// Items used by external callers inside crate::parser (comparison.rs, token_body.rs,
// reduction.rs, ident.rs, primary/mod.rs).  Visibility matches the original regex.rs.
pub(in crate::parser) use adverbs::validate_rule_body;
pub(in crate::parser) use call_args::{
    paren_arg_expr, paren_call_args, parse_bounded_call_arg_list, parse_call_arg_list,
    parse_capture_arg_list, reject_loose_infix_after_arg, sigilless_item_assign_arg,
};
pub(in crate::parser) use lit::regex_lit;
pub(in crate::parser) use perl5_vars::refuse_in_declaration as refuse_perl5_vars_in_declaration;
pub(in crate::parser) use scan::scan_to_delim;
pub use subst::{subst_compound_rhs, subst_compound_thunk};
pub use subst_source::{
    SubstFlags, match_adverb_exprs, parse_adverb_argument, regex_execution_value,
    rx_execution_value, subst_pattern_source,
};

// Items used by primary/mod.rs (sibling module).
pub(super) use lit::{topic_method_call, version_lit};
pub(in crate::parser) use unit_tree::regex_tree_in_unit;
pub(in crate::parser) use unterminated::unclosed_declaration;
