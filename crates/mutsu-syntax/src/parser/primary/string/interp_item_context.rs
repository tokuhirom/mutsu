//! `"$@a"` / `"$%h"` / `"$$x"` / `"$&f"` / `"$@(1, 2)"` interpolation: `$`
//! before another sigiled term is the item contextualizer over it, inside a
//! string as outside one, as is the itemizer `"$[1, 2]"`. `"$::x"` and
//! `"$::('x')"` are lookups by name.
use crate::ast::Expr;
use crate::parser::helpers::is_raku_identifier_start;

use super::helpers::literal_str;
use super::interp_error::refuse;
use super::interp_helpers::{try_parse_interp_call, try_parse_interp_method_call};
use super::interp_var::index::parse_postcircumfix_index;

/// Whether `rest` starts with a sigil over another sigiled term. A `$` run that names
/// nothing (`"cost $%"`, `"$@-"`) is a bare dollar, but `$$` always is a term:
/// without a name it is the PID variable of Perl 5, which the term parser
/// refuses.
// Cost: O(n), n = the sigils in a row.
pub(super) fn starts_item_context(rest: &str) -> bool {
    if rest.starts_with("$[") {
        return true;
    }
    if let Some(name) = rest.strip_prefix("$::") {
        return name.starts_with(|c: char| c == '(' || is_raku_identifier_start(c));
    }
    let name = rest.trim_start_matches(['$', '@', '%', '&']);
    let sigils = &rest[..rest.len() - name.len()];
    if sigils.len() < 2 {
        return false;
    }
    if sigils.ends_with("$$") {
        return true;
    }
    let mut chars = name.chars();
    match chars.next() {
        Some('(' | '[' | '{') => true,
        Some('*' | '?' | '!' | '^' | '.') => chars.next().is_some_and(is_raku_identifier_start),
        Some(':') => name[1..]
            .trim_start_matches(':')
            .starts_with(|c: char| c == '(' || is_raku_identifier_start(c)),
        Some('<' | '/' | '¢') => sigils.ends_with('$'),
        Some(c) => is_raku_identifier_start(c) || (sigils.ends_with('$') && c.is_ascii_digit()),
        None => false,
    }
}

/// Interpolate the contextualized term at the head of `rest`, which starts at
/// its `$`, with the postfix chain after it. Returns the input left over, or
/// `None` when no such term is there.
// Cost: that of parsing the term and its postfix chain.
pub(super) fn try_item_context_interp<'a>(
    rest: &'a str,
    parts: &mut Vec<Expr>,
    current: &mut String,
) -> Option<&'a str> {
    if !starts_item_context(rest) {
        return None;
    }
    let (after, expr) = match crate::parser::primary::primary(rest) {
        Ok(read) => read,
        Err(error) => {
            if error.is_fatal() {
                refuse(error);
            }
            return None;
        }
    };
    if !current.is_empty() {
        parts.push(Expr::Literal(literal_str(std::mem::take(current))));
    }
    let (expr, after) = parse_postcircumfix_index(after, expr);
    let (expr, after) = try_parse_interp_call(after, expr);
    let (expr, after) = try_parse_interp_method_call(after, expr);
    parts.push(expr);
    Some(after)
}
