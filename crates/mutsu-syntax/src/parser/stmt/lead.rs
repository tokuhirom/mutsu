//! What a statement starts with, which decides the parsers worth trying.

use super::simple;
use crate::ast::Stmt;

/// Check the leading keyword of a statement, including one in a semilist.
// Cost: O(w + d), w = leading word length, d = open scopes.
pub(in crate::parser) fn check_statement_lead(input: &str) -> Result<(), super::PError> {
    if let Some(word) = statement_lead_word(input) {
        crate::parser::primary::ident::lone_keyword::refuse_glued(word, &input[word.len()..])?;
    }
    Ok(())
}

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

/// The leading words of a statement parser that is always tried.
pub(super) const ANY: &[&str] = &[];

/// Those of one that starts with a word, whichever it is.
pub(super) const WORD: &[&str] = &["<word>"];

/// Whether the statement `input`, whose leading word is `lead`, cannot be read by
/// a parser of the table with the leading words `leads`.
// Cost: O(k), k = `leads`.
pub(super) fn skips_parser(input: &str, lead: Option<&str>, leads: &[&str]) -> bool {
    let Some(lead) = lead else {
        return false;
    };
    if leads == WORD {
        return input.starts_with(['$', '@', '%']);
    }
    !leads.is_empty() && !leads.contains(&lead)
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
