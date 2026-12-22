mod anon_regex;
pub use anon_regex::fold_line_in_code_blocks;
pub(in crate::parser) mod anon_sub;
pub mod circumfix;
mod identifier_call;
mod listop;
mod loop_control;
pub mod predicates;
mod supply;
pub use anon_sub::{
    anon_method_expr, anon_method_expr_declared, bind_invocant_aliases, folded_invocant,
    method_literal_params,
};
mod statement_terminator;
mod term_literals;
mod term_symbols;

pub(super) use circumfix::declared_circumfix_op;
pub(super) fn identifier_or_call(
    input: &str,
) -> crate::parser::parse_result::PResult<'_, crate::ast::Expr> {
    identifier_call::identifier_or_call(input)
        .map(|(rest, expr)| (rest, crate::ast::Expr::source_identifier(expr, input)))
}
pub use identifier_call::slipped_control_stmt;
pub use identifier_call::sub_after_keyword;
pub use listop::{TEST_CALLSITE_LINE_KEY, callsite_line_arg, stamp_call_site_markers};
pub(in crate::parser) use listop::{
    colon_starts_colonpair, export_term_or_call, expr_is_colonpair, make_call_expr,
    try_adjacent_colonpair_arg, try_parse_no_paren_invocant_colon_call,
};
pub(in crate::parser) use loop_control::{control_flow_slip_args, loop_control_listop_arg_start};
pub use loop_control::{is_loop_control_label, loop_control_expr};
pub(in crate::parser) use predicates::{is_infix_word_op, is_keyword};
pub(in crate::parser) use term_literals::begin_value;
pub(super) use term_literals::{class_literal, keyword_literal, whatever};
pub(super) use term_symbols::{declared_term_symbol, imported_value_term};
