//! `"&name(ARGS)"` interpolation: a code variable interpolates only as a call.
use crate::ast::Expr;
use crate::symbol::Symbol;

use super::helpers::literal_str;
use super::interp_args::interp_call_args;
use super::interp_helpers::{try_parse_interp_call, try_parse_interp_method_call};

/// Interpolate `&name(ARGS)`, `&name.method(ARGS)` or `&name[INDEX]` at the
/// head of `rest` (which starts at the `&`), followed by the same postfix chain
/// an interpolated variable takes (`"&short-name($id).subst('::','-',:g)"`
/// calls `.subst` on the result, as in raku). `&?ROUTINE` and `&?BLOCK` are
/// such names too, and so is a qualified `&A::f`. Without a bracket at its end `&name` is literal text.
pub(super) fn try_code_call_interp<'a, F>(
    rest: &'a str,
    parts: &mut Vec<Expr>,
    current: &mut String,
    parse_postcircumfix_index: F,
) -> Option<&'a str>
where
    F: Fn(&'a str, Expr) -> (Expr, &'a str),
{
    let var_rest = rest.strip_prefix('&')?;
    let twigil = usize::from(var_rest.starts_with('?'));
    let end = var_rest[twigil..]
        .find(|c: char| !c.is_alphanumeric() && c != '_' && c != '-')
        .map_or(var_rest.len(), |end| twigil + end);
    let name = &var_rest[..end];
    let after_name = &var_rest[end..];
    // `"&A::f()"`, `"&::('f')()"`: the code object of the qualified name.
    let qualified = after_name.starts_with("::");
    let (after_name, target) = if qualified {
        super::super::var::code_var(rest).ok()?
    } else {
        (after_name, Expr::CodeVar(name.to_string()))
    };
    // `"&code.name()"`, `"&code[0]"`: the chain is on the code object itself (a
    // paren-less `&code.name` stays literal text). `&?ROUTINE` is an object
    // also where it is called.
    if qualified || (end > twigil && (twigil == 1 || !after_name.starts_with('('))) {
        let (expr, remainder) = parse_postcircumfix_index(after_name, target);
        let (expr, remainder) = try_parse_interp_call(remainder, expr);
        let (expr, remainder) = try_parse_interp_method_call(remainder, expr);
        if remainder.len() == after_name.len() {
            return None;
        }
        if !current.is_empty() {
            parts.push(Expr::Literal(literal_str(std::mem::take(current))));
        }
        parts.push(expr);
        return Some(remainder);
    }
    let (args, after) = interp_call_args(after_name)?;
    let call = Expr::Call {
        name: Symbol::intern(name),
        args,
        listop: false,
    };
    let (expr, remainder) = parse_postcircumfix_index(after, call);
    let (expr, remainder) = try_parse_interp_method_call(remainder, expr);
    if !current.is_empty() {
        parts.push(Expr::Literal(literal_str(std::mem::take(current))));
    }
    parts.push(expr);
    Some(remainder)
}
