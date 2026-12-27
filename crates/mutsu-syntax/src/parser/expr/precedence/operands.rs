use super::*;

/// The operand of a prefix operator declared at `level`, looser than `*`: all
/// that binds tighter than the operator.
// Cost: O(n), n = length of the operand.
pub fn loose_prefix_operand(input: &str, level: i32) -> PResult<'_, Expr> {
    use crate::parser::expr::operators::ExprMode;
    use crate::parser::stmt::simple::*;
    match level {
        _ if level < PREC_OR_OR => conditional_operand(input, ExprMode::Full),
        _ if level < PREC_AND_AND => and_and_expr_mode(input, ExprMode::Full),
        _ if level < PREC_CHAINING => comparison_expr_mode(input, ExprMode::Full),
        _ if level < PREC_STRUCTURAL => structural_expr(input),
        _ if level < PREC_JUNCTIVE_OR => junctive_expr(input),
        _ if level <= PREC_CONCAT => concat_expr(input),
        _ => additive_expr(input),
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
