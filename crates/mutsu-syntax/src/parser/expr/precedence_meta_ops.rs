//! Precedence-level expression parsers and meta-operator helpers: facade
//! re-exporting themed submodules.
//!
//! The original monolithic `precedence_meta_ops.rs` has been split into:
//! - `meta_bracket`: bracket/meta-op utilities (parse_meta_op, BracketInfix, etc.)
//! - `set_ops`:      set operator parsing
//! - `hyper_concat`: hyper expression parsing + concat_expr / replication_expr
//! - `hyper_spelling`: hyper operator markers / base-op extraction
//! - `reverse_assoc`: the reversed operators (`R~`, `R==`) of every level
//! - `arith`:        additive, multiplicative, power expression parsers

mod arith;
mod autoincrement_chain;
mod hyper_concat;
mod hyper_spelling;
mod infix_term;
pub(in crate::parser::expr) mod meta_bracket;
mod reverse_assoc;
mod set_ops;

// Re-exports preserving original pub(super) visibility
pub(super) use arith::{
    additive_expr, multiplicative_expr, power_expr, power_expr_continue, power_expr_tight,
};
pub(super) use hyper_concat::concat_expr;
pub use hyper_concat::hyper_assignment_after;
pub(super) use hyper_concat::loose_hyper_tail;
pub(in crate::parser) use infix_term::parse_infix_term_op;
pub(super) use infix_term::{InfixTermOp, infix_term_call};
pub(super) use meta_bracket::{
    BracketInfix, block_newline_terminates, cannot_meta_error,
    cannot_meta_loose_bracket_assign_error, cannot_meta_ternary_error, op_str_to_token_kind,
    parse_bracket_hyper_op, parse_bracket_infix_op, parse_meta_op,
};
pub use meta_bracket::{
    cannot_meta_because, declared_infix_word_at, is_known_infix,
    op_str_to_token_kind as infix_spelling_to_token, parse_meta_op as parse_meta_op_spelling,
    strip_sequence_op,
};
pub(in crate::parser) use meta_bracket::{
    is_looser_than_assignment, parse_bracket_infix_op as bracket_infix_at,
};
pub(in crate::parser) use reverse_assoc::is_list_associative;
pub(super) use reverse_assoc::{
    ReverseLevel, Shifted, reject_list_op_after_reversed, reversed_between, reversed_infix,
    reversed_spelling_at,
};
pub(super) use set_ops::{
    mixin_value_adverb, redeclared_infix, redeclared_set_algebra, set_algebra_at,
};
pub use set_ops::{negated_glyph_relation, set_relation_tail, starts_with_set_infix_op};
