use super::super::helpers::{is_ident_char, ws};
use super::super::parse_result::{PError, PResult, merge_expected_messages, parse_char, parse_tag};
use super::super::stmt::assign::{
    compound_assign_op_from_name, compound_assigned_value_expr, parse_assign_expr_or_comma,
    parse_compound_assign_op, parse_custom_compound_assign_op, parse_meta_compound_assign_op,
    short_circuit_compound_assign_expr,
};

use crate::ast::Expr;
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

use super::contains_whatever;
use super::operators::*;
use super::precedence_meta_ops::{
    BracketInfix, InfixTermOp, additive_expr, cannot_meta_error,
    cannot_meta_loose_bracket_assign_error, cannot_meta_ternary_error, concat_expr,
    infix_term_call, multiplicative_expr, op_str_to_token_kind, parse_bracket_hyper_op,
    parse_bracket_infix_op, parse_infix_term_op, parse_meta_op, power_expr, set_relation_tail,
    strip_sequence_op,
};

mod assign;
pub(in crate::parser) mod brace_goal;
mod chain_cmp;
mod comparison;
mod custom_infix;
mod errors;
mod feed;
mod list_infix;
mod list_infix_loop;
mod list_infix_top;
mod logic;
mod logic2;
mod logic_worry;
mod loose_list;
mod operands;
pub(in crate::parser) mod operator_adverb;
mod sequential_comma;
mod structural;
pub(in crate::parser) mod term_adverb;
mod ternary;

// ---- Re-exports preserving each public function's original visibility ----
pub(super) use custom_infix::{
    declared_membership_glyph, infix_adverbs, is_declared_custom_infix_word, item_infixes_after,
    pair_value_infixes_after, parse_custom_infix_word, redeclared_core_infix, refuse_missing_level,
    try_custom_infix_word, undeclared_spelling, with_declared_between,
};
pub(in crate::parser) use list_infix::{
    declared_sequence_call, declared_sequence_op, excludes_an_end, sequence_operands,
    top_list_infix,
};
pub(in crate::parser) use operands::power_operand;
pub(super) use operands::{loose_prefix_operand, multiplicative_operand};
pub(super) use ternary::{
    conditional_mode, conditional_no_assign, ternary, ternary_mode, ternary_no_assign,
};
// These take `pub(super)` types (ComparisonOp/FeedOp), so re-export at the same
// visibility to avoid leaking a more-private type (private_interfaces).
pub(super) use chain_cmp::{parse_comparison_op, parse_negated_meta_comparison_op};
pub(in crate::parser) use feed::{feed_tail, starts_with_feed};
pub(super) use ternary::is_structural_comparison_op;
pub(super) use ternary::reject_diffy_assign_meta;

pub(in crate::parser) use ternary::call_arg_expr;

pub use feed::{feed_leftmost_operand_mut, lift_feed_in_list, list_or_feed};
pub(in crate::parser) use loose_list::{end_with_comma, first_loose_operand, join_inside_loose};
pub use loose_list::{lift_declared_infixes, lift_loose_infixes};

// ---- Internal cross-submodule helper re-exports (so `use super::*` reaches them) ----
pub use crate::rakuast::{assign_to_target_expr, unwrap_grouped_lvalue};
pub use assign::{
    bracketed_assignment, build_compound_assign_target_expr, parse_assignment_rhs_mode,
    parse_compound_assign_rhs_mode, routine_assignment, single_target_list_lvalue_expr,
};
pub use chain_cmp::{make_chain_cmp, wrap_smartmatch_rhs};
pub use comparison::comparison_expr_mode;
pub use custom_infix::{ListInfixOperand, parse_flipflop_infix};
pub use errors::{at_comma_list, at_expression};
pub use errors::{
    cannot_meta_assign_diffy_error, check_range_precedence_worry, check_self_referential_assign,
    conditional_precedence_too_loose_error, conditional_second_part_gobbled_error,
    conditional_second_part_invalid_error, non_associative_error, non_associative_pair_error,
    non_list_associative_error, operand_sigil, syntax_exception,
};
pub use list_infix::{attach_trailing_adverbs, sequence_only_expr};
pub use list_infix_loop::{parse_list_infix_loop, parse_list_infix_loop_with_operand};
pub use list_infix_top::{item_expr, list_infix_after, list_infix_top};
pub use logic::{assign_not_expr_mode, word_logical_after_pair, word_logical_tail};
pub use logic2::{
    and_and_expr_mode, conditional_operand, is_loose_not_or_so_prefix, junctive_expr, not_expr_mode,
};
pub use structural::{reject_structural_after, structural_comparison_expr_mode, structural_expr};
pub use ternary::comparison_nonassoc_key;

#[cfg(test)]
mod tests {
    use crate::parser::expr::expression;

    #[test]
    fn mixed_cross_and_sequence_are_non_list_associative() {
        let err = expression("4 X+> 1...2").unwrap_err();
        assert!(err.messages.iter().any(|msg| {
            msg.as_ref()
                .contains("Only identical operators may be list associative")
        }));
    }
}
