//! Variable parsing facade: re-exporting themed submodules.
//!
//! Split from the original monolithic `var.rs` (1329 lines). Each submodule
//! owns a cohesive group of free functions; this facade preserves every
//! function's original visibility through explicit named re-exports so external
//! callers (`var::<name>` and `crate::parser::primary::var::<name>`) keep
//! working unchanged.  `primary/mod.rs` is untouched.
//!
//! - ident.rs      (138)  — identifier + pseudo-package utilities
//! - adverb.rs     (113)  — adverb-suffix + bracket-value parsing
//! - perl5.rs      (172)  — Perl 5 compatibility detection
//! - scalar.rs     (292)  — $-sigil parser + dollar-paren-block
//! - sigil_vars.rs (399)  — @/%/& sigil parsers + operator code-ref

mod adverb;
mod compile_time;
mod ident;
mod perl5;
mod scalar;
mod self_call;
mod sigil_vars;

// ── pub(crate): accessible from anywhere in the crate ──────────────────────
pub use adverb::{parse_adverb_value_pub, parse_anon_adverb_value};
pub(in crate::parser) use compile_time::folded;
pub(crate) use compile_time::unit_constant;
pub use ident::{
    is_identifier_spelling, is_pseudo_package, parse_ident_with_hyphens,
    parse_qualified_ident_with_hyphens,
};
pub(in crate::parser) use ident::{
    parse_qualified_ident_prefix_with_hyphens, refuse_dynamic_in_package, refuse_dynamic_parameter,
};
pub use perl5::{brace_deref_text, is_brace_contextualizer};
pub use perl5::{perl5_var_error, perl5_var_in_string};
pub use scalar::fresh_anon_state_name;
pub(in crate::parser) use scalar::parse_symbolic_deref_segments;
pub(in crate::parser) use scalar::{bare_dollar_is_assign_target, mint_anon_state_name};
pub use sigil_vars::is_known_word_infix;

// ── pub(super): accessible from parser::primary (the parent of `var`)
//    and all its descendants via `crate::parser::primary::var::` paths ──────
pub(super) use scalar::{parse_var_name_from_str, statement_sequence};
pub(in crate::parser) use sigil_vars::doc_var_error;
pub use sigil_vars::fresh_anon_array_name;

macro_rules! source_variable {
    ($name:ident, $module:ident) => {
        pub fn $name(input: &str) -> crate::parser::parse_result::PResult<'_, crate::ast::Expr> {
            $module::$name(input)
                .map(|(rest, expr)| (rest, crate::ast::Expr::source_identifier(expr, input)))
        }
    };
}

source_variable!(scalar_var, scalar);
source_variable!(array_var, sigil_vars);
source_variable!(hash_var, sigil_vars);
source_variable!(code_var, sigil_vars);
