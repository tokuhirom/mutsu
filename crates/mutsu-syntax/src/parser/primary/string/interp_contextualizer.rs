//! `"@(EXPR)[]"` / `"%(EXPR)<k>"` / `"&(EXPR)(ARGS)"` interpolation, and the
//! same over a variable (`"@$x[]"`, `"%$h<k>"`, `"&$f(ARGS)"`): a list, hash
//! or code contextualizer interpolates in a double-quoted string only
//! when a postfix follows it, exactly as a bare `@name` / `%name` / `&name`
//! does. Without one (`"@(1,2)"`) rakudo leaves the text literal.
use crate::ast::Expr;

use super::helpers::literal_str;
use super::interp_helpers::{try_parse_interp_call, try_parse_interp_method_call};

/// Whether `rest` starts with the sigil of an `@::name` / `%::Pkg::name`.
// Cost: O(1).
pub(super) fn starts_leading_colon_name(rest: &str) -> bool {
    rest.strip_prefix(['@', '%'])
        .and_then(|name| name.strip_prefix("::"))
        .is_some_and(|name| name.starts_with(crate::parser::helpers::is_raku_identifier_start))
}

/// Interpolate a contextualizer at the head of `rest`, which starts at its
/// `@`, `%` or `&` sigil followed by `(` or by a sigiled variable. The operand is parsed by the same
/// term parsers an ordinary expression uses, so `"@(1..2)[]"` builds the
/// `Contextualizer::List` that `@(1..2)[]` builds outside a string. Returns
/// the input after the consumed postfix chain, or `None` to leave the text
/// literal.
pub(super) fn try_contextualizer_interp<'a, F>(
    rest: &'a str,
    parts: &mut Vec<Expr>,
    current: &mut String,
    parse_postcircumfix_index: F,
) -> Option<&'a str>
where
    F: Fn(&'a str, Expr) -> (Expr, &'a str),
{
    use crate::parser::primary::{container, var};
    let parsed = match rest.as_bytes() {
        [b'@', b'(', ..] => container::list_context_paren_expr(rest),
        [b'%', b'(', ..] => container::percent_hash_literal(rest)
            .or_else(|_| container::hash_context_paren_expr(rest)),
        [b'&', b'(', ..] => var::code_var(rest),
        [b'@', b':', ..] if starts_leading_colon_name(rest) => var::array_var(rest),
        [b'%', b':', ..] if starts_leading_colon_name(rest) => var::hash_var(rest),
        [sigil, ..] if super::interp_item_context::starts_item_context(rest) => match sigil {
            b'@' => var::array_var(rest),
            b'%' => var::hash_var(rest),
            b'&' => var::code_var(rest),
            _ => return None,
        },
        _ => return None,
    };
    let (after_term, expr) = match parsed {
        Ok(read) => read,
        Err(error) => {
            if error.is_fatal() {
                super::interp_error::refuse(error);
            } else {
                // Rakudo reads the brackets before it asks for the postfix.
                super::interp_error::refuse_brackets(&rest[1..]);
            }
            return None;
        }
    };
    if after_term.starts_with("->") {
        super::interp_error::refuse(crate::parser::expr::arrow_postfix_error(after_term));
        return None;
    }
    // A zen slice (`[]`, `.[]`, `{}`, `<>`) is the whole value, as after an
    // interpolated `@name` / `%name`.
    let zen = ["[]", ".[]", "{}", ".{}", "<>", ".<>"]
        .iter()
        .find_map(|z| after_term.strip_prefix(z));
    let (expr, after_zen) = match zen {
        Some(r) => (Expr::ZenSlice(Box::new(expr)), r),
        None => (expr, after_term),
    };
    let (expr, remainder) = parse_postcircumfix_index(after_zen, expr);
    let (expr, remainder) = try_parse_interp_call(remainder, expr);
    let (expr, remainder) = try_parse_interp_method_call(remainder, expr);
    if remainder.len() == after_term.len() {
        return None;
    }
    if !current.is_empty() {
        parts.push(Expr::Literal(literal_str(std::mem::take(current))));
    }
    parts.push(expr);
    Some(remainder)
}
