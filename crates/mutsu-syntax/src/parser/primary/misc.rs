//! Misc primary parsing: facade re-exporting themed submodules.
//!
//! Split from the original monolithic `misc.rs`. Each submodule owns a
//! cohesive group of free functions; this facade preserves every function's
//! original visibility through explicit named re-exports so external callers
//! (`misc::<name>`) keep working unchanged.

mod anon_decl;
mod anon_package;
mod colonpair;
mod declaration_scan;
mod hash;
mod lambda;
#[cfg(test)]
mod lambda_tests;
mod reduction;
mod topic_scan;

pub(super) use anon_decl::{
    anon_class_expr, anon_class_expr_scoped, anon_grammar_expr, grammar_expr, indirect_method_call,
    mark_anon_package_decl,
};
pub use anon_decl::{
    mark_anon_package_stmt, next_anon_class_name, next_anon_grammar_name, next_anon_role_name,
    prepend_does_header,
};
pub(super) use lambda::capture_literal;
pub(in crate::parser) use lambda::{arrow_lambda, arrow_without_block};
pub(super) use reduction::reduction_op;

pub(in crate::parser) use anon_decl::{anon_role_expr, anon_role_expr_scoped};
pub use anon_package::package_term;
pub use colonpair::signature_literal_expr;
pub(in crate::parser) use colonpair::{
    colonpair_expr, negated_pair_value, wrap_colonpair_sink_source,
};
pub(in crate::parser) use lambda::{
    block_or_hash_expr, braces_are_hash_composer, double_closure_error, parse_block_body,
    parse_block_body_routine, parse_block_body_routine_with_params, parse_prefix_block,
    refuse_you_are_here,
};
pub(in crate::parser) use reduction::{reduction_call_style_expr, user_short_circuit_infix};

/// Simple whitespace consumer that doesn't use PResult (infallible).
pub(super) fn ws_inner(input: &str) -> (&str, ()) {
    match crate::parser::helpers::ws(input) {
        Ok((r, _)) => (r, ()),
        Err(_) => (input, ()),
    }
}
