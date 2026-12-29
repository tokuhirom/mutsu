mod anon_regex;
pub use anon_regex::fold_line_in_code_blocks;
pub(in crate::parser) mod anon_sub;
pub(in crate::parser) mod bare_core_routine;
pub mod circumfix;
mod identifier_call;
pub mod infix_after_listop;
mod listop;
pub(in crate::parser) mod listop_head;
pub(in crate::parser) mod lone_keyword;
mod loop_control;
pub mod predicates;
mod qualified_call;
mod supply;
pub use anon_sub::{
    anon_method_expr, anon_method_expr_declared, is_synthetic_receiver, method_literal_params,
    names_receiver,
};
mod statement_terminator;
mod term_literals;
mod term_symbols;
pub mod unknown_name;

pub(super) use circumfix::declared_circumfix_op;
pub(in crate::parser) use term_literals::starts_with_type_smiley;
pub(super) fn identifier_or_call(
    input: &str,
) -> crate::parser::parse_result::PResult<'_, crate::ast::Expr> {
    identifier_call::identifier_or_call(input)
        .map(|(rest, expr)| (rest, crate::ast::Expr::source_identifier(expr, input)))
        .map(|(rest, expr)| (rest, keep_written_call_name(expr, input)))
}
/// A call `expr` of an extended name read at `input`, remembering the name's
/// colonpairs as written when a parenthesized one made the canonical name
/// (`a:x(3)` calls `a:x<3>`), for a parse that keeps spellings.
// Cost: O(1) unless the parse keeps spellings and the name is extended, then
// O(n), n = the name's length, plus the lookup of the declared name.
fn keep_written_call_name(expr: crate::ast::Expr, input: &str) -> crate::ast::Expr {
    use crate::ast::{Expr, spelled};
    let (Expr::Call { name, .. } | Expr::UserRoutineCall { name, .. }) = &expr else {
        return expr;
    };
    if !spelled::kept() || !name.as_str().contains(':') {
        return expr;
    }
    let written = crate::parser::stmt::ident_pub(input)
        .ok()
        .and_then(|(rest, base)| crate::parser::stmt::declared_paren_name(&base, input, rest))
        .filter(|(_, canonical)| name.as_str() == canonical)
        .map(|(after, _)| Box::from(&input[..input.len() - after.len()]));
    match written {
        Some(written) => Expr::spelled(expr, || spelled::Spelling::CallName(written)),
        None => expr,
    }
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
