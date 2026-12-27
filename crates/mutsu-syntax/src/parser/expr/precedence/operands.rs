use super::*;

/// The operand of a prefix operator declared at `level`, looser than `*`: all
/// that binds tighter than the operator.
// Cost: O(n), n = length of the operand.
pub fn loose_prefix_operand(input: &str, level: i32) -> PResult<'_, Expr> {
    use crate::parser::expr::operators::ExprMode;
    use crate::parser::stmt::simple::*;
    match level {
        _ if level < PREC_COMMA && !brace_goal::ends_at_comma() => list_operand(input, level),
        _ if level < PREC_OR_OR => conditional_operand(input, ExprMode::Full),
        _ if level < PREC_AND_AND => and_and_expr_mode(input, ExprMode::Full),
        _ if level < PREC_CHAINING => comparison_expr_mode(input, ExprMode::Full),
        _ if level < PREC_STRUCTURAL => structural_expr(input),
        _ if level < PREC_JUNCTIVE_OR => junctive_expr(input),
        _ if level <= PREC_CONCAT => concat_expr(input),
        _ => additive_expr(input),
    }
}

/// The operand of a prefix operator declared at `level`, looser than the comma:
/// a comma list, with the list infixes and the word logicals that are tighter
/// than the operator.
// Cost: O(n), n = length of the operand.
fn list_operand(input: &str, level: i32) -> PResult<'_, Expr> {
    use crate::parser::expr::operators::ExprMode;
    use crate::parser::stmt::assign::{comma_list_of, parse_comma_or_expr_no_word_logical};
    use crate::parser::stmt::simple::*;
    if level < PREC_WORD_AND {
        super::logic::word_logicals_tighter_than(input, level)
    } else if level < PREC_SEQUENCE {
        parse_comma_or_expr_no_word_logical(input)
    } else {
        comma_list_of(input, false, |s| {
            super::assign::list_infix_operand(s, ExprMode::Full)
        })
    }
}

/// Parse an operand at multiplicative level.
pub fn multiplicative_operand(input: &str) -> PResult<'_, Expr> {
    multiplicative_expr(input)
}

/// Parse an operand at power level.
pub fn power_operand(input: &str) -> PResult<'_, Expr> {
    power_expr(input)
}
