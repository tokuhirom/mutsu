//! The argument list of a call inside a string (`"$f(1, 2)"`, `"&f(...)"`,
//! `"$x.m(...)"`).

use super::interp_error;
use crate::ast::Expr;
use crate::parser::helpers::ws;

/// The arguments of the call whose `(` `input` starts with, and the text after
/// its `)`: the list a call outside a string takes, read by the same parser, so
/// nested brackets, quotes, slips and named arguments mean the same. `None`
/// when there is no `(`, and for a list rakudo refuses, whose error is filed.
// Cost: O(n), n = length of the list.
pub(super) fn interp_call_args(input: &str) -> Option<(Vec<Expr>, &str)> {
    let inner = input.strip_prefix('(')?;
    let read = || {
        let (inner, _) = ws(inner)?;
        let (rest, args) = crate::parser::primary::parse_call_arg_list(inner)?;
        let (rest, _) = ws(rest)?;
        match rest.strip_prefix(')') {
            Some(after) => Ok((args, after)),
            None => Err(crate::parser::primary::container::fail_goal_error_at(
                "argument list",
                "')'",
                Some(rest),
            )),
        }
    };
    match read() {
        Ok(read) => Some(read),
        Err(error) if error.is_fatal() => {
            interp_error::refuse(error);
            None
        }
        Err(_) if interp_error::refuse_brackets(input) => None,
        Err(_) => {
            interp_error::refuse(crate::parser::primary::container::fail_goal_error_at(
                "argument list",
                "')'",
                Some(inner),
            ));
            None
        }
    }
}
