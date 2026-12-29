//! The argument of a class's `is repr(...)`, which Rakudo evaluates while it
//! compiles the declaration.

use crate::ast::{Expr, LitView};
use crate::compile_time_loader::TraitTarget;
use crate::parser::helpers::{parse_trait_angle_arg, skip_balanced_parens, ws};
use crate::parser::parse_result::{PError, PResult};
use crate::parser::stmt::decl::default_trait::{run_at_parse, value_at_parse, value_left};
use crate::parser::stmt::decl::has_decl::constant_string;

/// The name in `is repr('CUnion')` or `is repr<CUnion>`, `input` following the
/// trait's name.
// Cost: O(n), n = length of the argument.
pub(in crate::parser) fn repr_name(input: &str) -> PResult<'_, Option<String>> {
    if input.starts_with('<') {
        let (rest, name) = parse_trait_angle_arg(input)?;
        return Ok((ws(rest)?.0, Some(name)));
    }
    if !input.starts_with('(') {
        return Err(PError::comp_adhoc_at(
            "is repr(...) trait needs a parameter".to_string(),
            input,
        ));
    }
    if let Some(computed) = computed_repr(input)? {
        return Ok(computed);
    }
    let name = input.strip_prefix('(').map(|inner| {
        let end = inner.find(')').unwrap_or(inner.len());
        let name = inner[..end].trim().trim_matches('\'').trim_matches('"');
        name.to_string()
    });
    Ok((ws(skip_balanced_parens(input))?.0, name))
}

/// [`repr_name`] of an argument in parentheses that is no plain string. `None`
/// when its value is not known now, or when the argument is a variable, which
/// is refused.
// Cost: O(n) besides the run, n = length of the argument.
fn computed_repr(input: &str) -> Result<Option<(&str, Option<String>)>, PError> {
    let argument = ws(&input[1..])?.0;
    if argument.starts_with(['$', ')']) {
        return Ok(None);
    }
    let Ok((after, value)) = crate::parser::expr::expression(argument) else {
        crate::parser::stmt::sub::refuse_broken_argument(argument)?;
        return Ok(None);
    };
    let value = ungrouped(value);
    if argument.starts_with(['"', '\'']) && matches!(value, Expr::Literal(_)) {
        // Judged with the class, see `refuse_repr`.
        if ws(after)?.0.starts_with(')') {
            return Ok(None);
        }
    }
    let after_value = ws(after)?.0;
    let Some(rest) = after_value.strip_prefix(')') else {
        let closed = skip_balanced_parens(input);
        let inner = &input[1..input.len() - closed.len()];
        return match (after_value.starts_with(','), inner.strip_suffix(')')) {
            (true, Some(inner)) => Err(not_a_name("List", &format!("({inner})"), input)),
            _ => Ok(None),
        };
    };
    let written = argument[..argument.len() - after.len()].trim_end();
    let target = TraitTarget::Variable;
    let value = match value {
        // A constant, or the name of a type.
        Expr::BareWord(_) => run_at_parse(argument, value.clone(), value, target)?,
        Expr::ArrayLiteral(_) => return Err(not_a_name("List", &listed(written), input)),
        Expr::PositionalPair(_)
        | Expr::Binary {
            op: crate::token_kind::TokenKind::FatArrow,
            ..
        } => return Err(not_a_name("Pair", written, input)),
        _ => value_at_parse(argument, after, value, target)?,
    };
    let name = match text_of(&value) {
        Some(name) => name,
        None => match value_left(&value) {
            // `is repr(Str)` names the default.
            Some(value) if value.type_name() == "Str" => return Ok(None),
            Some(value) => return Err(not_a_name(&value.type_name(), written, input)),
            None => return Ok(None),
        },
    };
    if crate::ast::repr_name::known_repr(&name).is_none() {
        let message = format!("Lookup by name of unknown REPR: {name}");
        return Err(PError::comp_adhoc_at(message, input));
    }
    Ok(Some((ws(rest)?.0, Some(name))))
}

/// `expr` without the parentheses around it and the note of its spelling.
// Cost: O(d), d = depth of the parentheses.
fn ungrouped(mut expr: Expr) -> Expr {
    loop {
        expr = match expr {
            Expr::Grouped(inner) => *inner,
            Expr::Spelled(spelled) => spelled.expr,
            other => return other,
        };
    }
}

/// The words of `<a b>` as `.raku` shows them, and any other list as written.
// Cost: O(n), n = length of `written`.
fn listed(written: &str) -> String {
    let words = written
        .strip_prefix('<')
        .and_then(|inner| inner.strip_suffix('>'));
    match words {
        Some(words) => {
            let words: Vec<String> = words
                .split_whitespace()
                .map(|word| format!("\"{word}\""))
                .collect();
            format!("({})", words.join(", "))
        }
        None => written.to_string(),
    }
}

/// The string `value` is, if it is one.
// Cost: O(n), n = length of the string.
fn text_of(value: &Expr) -> Option<String> {
    if let Some(text) = constant_string(value) {
        return Some(text);
    }
    let value = value_left(value)?;
    let is_text = value.type_name() == "Str" && !matches!(value.view(), LitView::Package(_));
    is_text.then(|| value.to_string_value())
}

/// The error for an argument of type `type_name`, written `shown`.
// Cost: O(n), n = length of `shown`.
fn not_a_name(type_name: &str, shown: &str, input: &str) -> PError {
    let message = format!(
        "Type check failed in binding to parameter '$repr'; expected Str but got {type_name} ({shown})"
    );
    PError::comp_adhoc_at(message, input)
}
