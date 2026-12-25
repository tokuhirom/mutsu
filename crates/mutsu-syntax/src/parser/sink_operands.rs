//! Where the sink worry points in the operand of a short-circuit operator
//! (`say 1 and 3`): a term there has no span of its own, so it is looked up
//! in the text of its statement.

use super::sink_describe::describe_literal_with_src;
use super::sink_warn::{describe_useless, emit_at, source_span, warn_expr_sink};
use crate::ast::{Expr, LitView};
use crate::token_kind::TokenKind;

/// Report what is useless in `value`, the operand the sunk short-circuit
/// operator `operator` yields.
// Cost: O(n), n = the size of `value` (plus the statement's text).
pub(super) fn warn_short_circuit_value(operator: &TokenKind, value: &Expr, line: i64) {
    let elements = match value {
        Expr::ArrayLiteral(elements) if !elements.is_empty() => elements.as_slice(),
        single => std::slice::from_ref(single),
    };
    let mut place = Place::of_operand(operator, elements);
    for element in elements {
        let found = place.as_mut().and_then(|place| place.take(element));
        match (describe_useless(element), found) {
            (Some(desc), Some((spelled, at))) => {
                let desc = match element {
                    Expr::Literal(v) => describe_literal_with_src(v, &spelled),
                    _ => Some(desc),
                };
                if let Some(desc) = desc {
                    emit_at(desc, false, line, Some(at));
                }
            }
            _ => warn_expr_sink(element, false, line),
        }
    }
}

/// A place in the text of the statement being walked.
struct Place {
    text: String,
    /// The unit offset of `text`.
    from: u32,
    at: usize,
}

impl Place {
    /// Where the operand of `operator`, which starts with `elements`, is
    /// written: nothing when the statement holds more than one such text
    /// (`say 1 and 3 if $a and 3`).
    // Cost: O(n), n = the statement's text.
    fn of_operand(operator: &TokenKind, elements: &[Expr]) -> Option<Self> {
        let symbol = short_circuit_symbol(operator)?;
        let span = source_span();
        let text = super::primary::span_text::span_text(span)?;
        let first = elements.first()?;
        let mut starts = text.match_indices(symbol).filter_map(|(at, _)| {
            let after = &text[at + symbol.len()..];
            let operand = after.trim_start();
            spelling(first, operand)?;
            Some(text.len() - operand.len())
        });
        let at = starts.next()?;
        if starts.next().is_some() {
            return None;
        }
        Some(Self {
            text,
            from: span.from,
            at,
        })
    }

    /// The spelling of `element` when it is written here, with the unit offset
    /// a worry about it points at, and move behind it and its comma.
    // Cost: O(l), l = length of the element's text.
    fn take(&mut self, element: &Expr) -> Option<(String, u32)> {
        let rest = &self.text[self.at..];
        let spelled = spelling(element, rest)?.to_string();
        // Rakudo points into a quoted string.
        let quote = usize::from(spelled.starts_with(['"', '\'', '<']));
        let at = self.from + u32::try_from(self.at + quote).ok()?;
        let behind = rest[spelled.len()..].trim_start();
        let next = behind.strip_prefix(',').unwrap_or(behind).trim_start();
        self.at = self.text.len() - next.len();
        Some((spelled, at))
    }
}

/// The start of `text` that spells the literal or variable `element`.
// Cost: O(l), l = length of the spelling.
fn spelling<'a>(element: &Expr, text: &'a str) -> Option<&'a str> {
    match element {
        Expr::Literal(v) => match v.view() {
            LitView::Str(s) => [('"', '"'), ('\'', '\''), ('<', '>')]
                .iter()
                .find(|(open, close)| {
                    text.strip_prefix(*open)
                        .and_then(|inner| inner.strip_prefix(s))
                        .is_some_and(|rest| rest.starts_with(*close))
                })
                .map(|_| &text[..s.len() + 2]),
            LitView::Int(value) => number(text).filter(|digits| {
                // Another radix or `1_000` is taken as it is.
                digits.parse::<i64>().map_or(true, |n| n == value)
            }),
            _ => None,
        },
        Expr::LiteralSrc(_, source) => text.starts_with(&**source).then(|| &text[..source.len()]),
        Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) => {
            let name = element.sigiled_var_name()?;
            let rest = text.strip_prefix(name.as_str())?;
            let ends = !rest.starts_with(|c: char| c.is_alphanumeric() || matches!(c, '_' | '-'));
            ends.then(|| &text[..name.len()])
        }
        _ => None,
    }
}

/// The integer literal `text` starts with.
// Cost: O(l), l = length of the literal.
fn number(text: &str) -> Option<&str> {
    let end = text
        .find(|c: char| !c.is_ascii_alphanumeric() && c != '_')
        .unwrap_or(text.len());
    let digits = &text[..end];
    digits
        .starts_with(|c: char| c.is_ascii_digit())
        .then_some(digits)
}

/// How a short-circuit operator is written.
// Cost: O(1).
fn short_circuit_symbol(op: &TokenKind) -> Option<&'static str> {
    Some(match op {
        TokenKind::AndAnd => "&&",
        TokenKind::OrOr => "||",
        TokenKind::SlashSlash => "//",
        TokenKind::AndWord => " and ",
        TokenKind::OrWord => " or ",
        TokenKind::AndThen => " andthen ",
        TokenKind::OrElse => " orelse ",
        TokenKind::NotAndThen => " notandthen ",
        _ => return None,
    })
}
