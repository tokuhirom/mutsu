//! The arguments of a declaration's type (`my R[1] $x`), which Rakudo reads
//! while it compiles: only literals, types and lists of them have a value then.

use crate::ast::spelled::{KeepSpellings, Spelling};
use crate::ast::{Expr, LitView, Literal};
use crate::parser::parse_result::PError;
use crate::token_kind::TokenKind;

/// Refuses the declaration's type at the start of `input`: a `::?NAME` that
/// does not exist, or an argument that has to be computed (`P[1 + 2]`).
// Cost: O(n), n = length of the type.
pub(in crate::parser::stmt) fn refuse_type(input: &str) -> Result<(), PError> {
    super::type_constraint::refuse_unknown_pseudo_type(input)?;
    let name_end = input
        .find(|c: char| !(c.is_alphanumeric() || matches!(c, '_' | '-' | '\'' | ':')))
        .unwrap_or(input.len());
    let brackets = &input[name_end..];
    if name_end == 0 || !brackets.starts_with('[') {
        return Ok(());
    }
    let class = crate::parser::stmt::class::parse_optional_bracket_suffix;
    let Ok((rest, _)) = class(brackets) else {
        return Ok(());
    };
    let written = &brackets[..brackets.len() - rest.len()];
    // A comma list and several statements both lower to ArrayLiteral.
    // Keep their spelling just for this check, including nested lists.
    let _sections = written.contains(';').then(|| KeepSpellings::enter(true));
    match crate::parser::stmt::class::parse_bracket_arg_exprs(written.trim_end()) {
        Some(arguments) if arguments.iter().any(is_computed) => Err(PError::comp_adhoc_at(
            "Cannot do compile time parameterization with these args".to_string(),
            input,
        )),
        _ => Ok(()),
    }
}

/// Whether Rakudo has no value for the type argument `argument` while it
/// compiles.
// Cost: O(n), n = size of `argument`.
// ast-walkers: allow -- only the elements of a literal list count, an unknown
// kind of term is left to the run time.
fn is_computed(argument: &Expr) -> bool {
    match argument {
        Expr::Binary {
            left,
            op: TokenKind::FatArrow,
            ..
        } => !matches!(left.as_ref(), Expr::Literal(key) if key.as_str().is_some()),
        Expr::Binary { .. }
        | Expr::Unary { .. }
        | Expr::MethodCall { .. }
        | Expr::PositionalPair(_)
        | Expr::Whatever
        | Expr::StringInterpolation(_)
        | Expr::BracketArray(..)
        | Expr::Hash(..) => true,
        Expr::Call { name, .. } => matches!(name.as_str(), "now" | "time" | "rand"),
        Expr::Literal(value) => is_negative(value) || matches!(value.view(), LitView::Complex(..)),
        Expr::Grouped(inner) => is_computed(inner),
        Expr::Spelled(spelled) => match &spelled.spelling {
            Spelling::ParenSections(sections) if sections.len() != 1 => true,
            _ => is_computed(&spelled.expr),
        },
        Expr::ArrayLiteral(elements) => elements.is_empty() || elements.iter().any(is_computed),
        Expr::Index { target, index, .. } if matches!(target.as_ref(), Expr::BareWord(_)) => {
            is_computed(index)
        }
        _ => false,
    }
}

/// Whether `value` is a number written with a minus, a prefix operator.
// Cost: O(1).
fn is_negative(value: &Literal) -> bool {
    match value.view() {
        LitView::Int(number) => number < 0,
        LitView::Num(number) => number < 0.0,
        LitView::Rat(number, _) => number < 0,
        _ => false,
    }
}
