//! What a statement starts with, which decides the parsers worth trying.

use super::simple;
use crate::ast::Stmt;

/// The word a statement starts with, as `keyword` delimits one (the longest
/// run of identifier bytes), or `None` while an `L10N` vocabulary may let
/// `keyword` match another spelling, which turns the gating off.
// Cost: O(w), w = length of the leading word.
pub(super) fn statement_lead_word(input: &str) -> Option<&str> {
    if simple::l10n_active() {
        return None;
    }
    let len = input
        .bytes()
        .take_while(|&b| crate::parser::helpers::is_ident_char(Some(b)))
        .count();
    Some(&input[..len])
}

/// A statement that starts with an ASCII digit is an expression: no
/// declaration or control statement does (ADR-23291 D5). `None` when it starts
/// otherwise or does not parse; the statement table then runs and its errors
/// make the diagnosis.
// Cost: O(n), n = length of the expression.
pub(super) fn digit_led_expression<'a>(
    input: &'a str,
    lead: Option<&str>,
) -> Option<(&'a str, Stmt)> {
    if lead.is_none() || !input.as_bytes().first().is_some_and(u8::is_ascii_digit) {
        return None;
    }
    simple::expr_stmt(input).ok()
}
