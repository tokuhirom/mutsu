//! The shape behind the name of a declared array or hash (`@a[2;3]`, `%h{Str}`).

use super::constant_subset::inline_subset_term;
use super::helpers::parse_array_shape_suffix;
use super::refused_variable::refusal;
use crate::ast::Expr;
use crate::parser::parse_result::{PError, PResult};
use crate::parser::stmt::sub::parse_type_constraint_expr;

/// Refuses a second shape tight behind the first (`my @a[2][3]`).
// Cost: O(n), n = length of the second shape.
fn refuse_second_shape(rest: &str) -> Result<(), PError> {
    let after = match rest.as_bytes().first() {
        Some(b'[') => parse_array_shape_suffix(rest).map_or(rest, |(after, _)| after),
        Some(b'{') => closing_brace(rest).map_or(rest, |end| &rest[end + 1..]),
        _ => return Ok(()),
    };
    Err(refusal(
        "X::Comp::AdHoc",
        "Multiple shapes not yet understood",
        &[("payload", "Multiple shapes not yet understood")],
        after,
    ))
}

/// The dimensions of the array declared before `rest`, which starts with `[`.
/// `[;]` declares no shape; `[]` one without a dimension, which fails when the
/// array is made.
// Cost: O(n), n = length of the shape.
pub(super) fn array_shape(rest: &str) -> PResult<'_, Option<Vec<Expr>>> {
    let without_dimension = rest[1..].trim_start().starts_with(']');
    let (after, dims) = parse_array_shape_suffix(rest)?;
    refuse_second_shape(after)?;
    Ok((
        after,
        (without_dimension || !dims.is_empty()).then_some(dims),
    ))
}

/// Where the `}` that closes the `{` at the start of `rest` is.
// Cost: O(n), n = length of the shape.
fn closing_brace(rest: &str) -> Option<usize> {
    let mut depth = 0usize;
    rest.char_indices().find_map(|(at, c)| {
        match c {
            '{' => depth += 1,
            '}' => depth = depth.checked_sub(1)?,
            _ => {}
        }
        (c == '}' && depth == 0).then_some(at)
    })
}

/// The key types of the hash declared at `declared`, where `rest` behind its
/// name starts with their `{`; `None` when no key types are written there.
// Cost: O(n), n = length of the shape.
pub(super) fn hash_key_types<'a>(declared: &str, rest: &'a str) -> PResult<'a, Option<String>> {
    if !rest.starts_with('{') || rest.starts_with("{{") {
        return Ok((rest, None));
    }
    let Some(end) = closing_brace(rest) else {
        return Ok((rest, None));
    };
    let after = &rest[end + 1..];
    refuse_second_shape(after)?;
    let written = rest[1..end].trim();
    let written = written.strip_suffix(';').unwrap_or(written).trim_end();
    if !written.split(';').all(names_a_type) {
        let refused = "Invalid hash shape; type expected";
        return Err(refusal(
            "X::Comp::AdHoc",
            refused,
            &[("payload", refused)],
            declared,
        ));
    }
    let types = enclosed(written).unwrap_or(written);
    let types = crate::parser::stmt::sub_param::drop_empty_type_arguments(types.to_string());
    Ok((after, Some(types)))
}

/// What is in the parentheses that all of `written` stands in.
// Cost: O(n), n = length of the text.
fn enclosed(written: &str) -> Option<&str> {
    let inner = written.strip_prefix('(')?.strip_suffix(')')?.trim();
    (!inner.contains(['(', ')'])).then_some(inner)
}

/// Whether `name` is a constant with a literal value (`constant X = 5`), the
/// value of an enum, or a sigilless variable or parameter.
// Cost: O(s), s = open scopes.
fn names_a_value(name: &str) -> bool {
    use crate::parser::stmt::simple;
    simple::lookup_literal_constant(name).is_some()
        || simple::is_user_declared_enum_value(name)
        || simple::names_a_run_time_term(name)
}

/// Whether one dimension of a hash shape is written as a type, or declares one.
// Cost: O(n), n = length of the dimension.
fn names_a_type(dimension: &str) -> bool {
    let dimension = dimension.trim();
    let dimension = enclosed(dimension).unwrap_or(dimension);
    if dimension.ends_with("::") || names_a_value(dimension) {
        return false;
    }
    if let Some((rest, _)) = parse_type_constraint_expr(dimension)
        && rest.trim().is_empty()
    {
        return true;
    }
    dimension
        .strip_prefix("subset")
        .is_some_and(|subset| inline_subset_term(subset).is_ok())
        || dimension.starts_with("constant ")
}
