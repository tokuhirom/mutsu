//! Call argument list parsing and related helpers.

use crate::ast::Expr;
use crate::parser::expr::{expression, listop_arg_expr_list_infix};
use crate::parser::fat_arrow::FatArrow;
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult, parse_char};

/// Parse a single argument in colon method-call syntax (.method: arg1, arg2).
/// Tries colonpair first (:name, :$var, :!flag, :0port), then a list-prefix
/// expression. The list-prefix parse (not a full expression) is what stops the
/// argument before the loose word-logical operators `and`/`or`/`andthen`/… which
/// are looser than the colon-method comma list, so `.contains: 'a' and .contains:
/// 'b'` is `(.contains: 'a') and (.contains: 'b')`, not `.contains('a' and …)`.
///
/// The list-infix operators (`Z`/`X`/meta-ops/infix funcs) bind TIGHTER than
/// that comma, so the parsed argument is extended with them — otherwise
/// `blob32.new: $H Z+ $M` reads as `(blob32.new: $H) Z+ $M`.
pub(super) fn parse_colon_method_arg(input: &str) -> PResult<'_, Expr> {
    if input.starts_with(':')
        && !input.starts_with("::")
        && let Ok(result) = crate::parser::primary::misc::colonpair_expr(input)
    {
        return Ok(result);
    }
    listop_arg_expr_list_infix(input)
}

pub(super) fn has_unescaped_statement_boundary(input: &str) -> bool {
    let mut escaped = false;
    for ch in input.chars() {
        if escaped {
            escaped = false;
            continue;
        }
        if ch == '\\' {
            escaped = true;
            continue;
        }
        if ch == ';' || ch == '\n' {
            return true;
        }
    }
    false
}

/// Convert semicolon-separated groups into Array args.
fn semicolon_groups_to_args(groups: Vec<Vec<Expr>>, _empty: Vec<Expr>) -> Vec<Expr> {
    groups
        .into_iter()
        .map(|g| {
            if g.len() == 1 {
                // Single-element group: wrap in array for consistency
                Expr::ArrayLiteral(g)
            } else {
                Expr::ArrayLiteral(g)
            }
        })
        .collect()
}

/// A list-infix operator (`Z`, `X`, `minmax`, a user infix `is equiv<Z>`) is
/// looser than the comma separating call arguments, so it owns the whole
/// comma level: `f(0, 1 Z 2, 3)` is `f((0, 1) Z (2, 3))`, one argument, just as
/// for a listop call or a parenthesized list (#9405).
fn finish_call_arg_group(args: Vec<Expr>) -> Vec<Expr> {
    crate::parser::primary::lift_list_infix_in_arg_list(args)
}

/// An argument that compound-assigns to a sigilless term (`is(foo -= 1, 255, ...)`).
/// `try_parse_assign_expr` only knows sigiled targets, and the full expression
/// grammar gives a compound assignment a list RHS (`foo -= (1, 255, ...)`), so
/// parse it the way a listop argument is parsed: item assignment, comma-blind
/// RHS (#9551). Declines unless the argument is exactly that assignment.
pub(in crate::parser) fn sigilless_item_assign_arg(input: &str) -> Option<(&str, Expr)> {
    let word_len = input
        .bytes()
        .take_while(|&b| crate::parser::helpers::is_ident_char(Some(b)))
        .count();
    if word_len == 0
        || !crate::parser::stmt::simple::is_user_declared_value_term(&input[..word_len])
    {
        return None;
    }
    let (rest, expr) = crate::parser::expr::call_arg_expr(input).ok()?;
    // Only a compound assignment: a plain `=` to a sigilless name is *list*
    // assignment in rakudo (`f(foo = 3, 4)` stores `(3, 4)`), which the
    // ordinary expression parse already does.
    let is_assign = matches!(&expr, Expr::CompoundAssign { .. });
    let trimmed = rest.trim_start();
    let at_boundary = trimmed.is_empty()
        || trimmed.starts_with(',')
        || trimmed.starts_with(')')
        || trimmed.starts_with(';');
    (is_assign && at_boundary).then_some((rest, expr))
}

/// One argument of a parenthesized argument list. Rakudo's `arglist` is
/// `EXPR('e=')`: everything down to the list infixes, but not the loose
/// word-logicals (`and`/`or`/`xor`/`andthen`/`orelse`/`notandthen`, #18140)
/// or the feeds (`==>`/`<==`/`==>>`/`<<==`, #18628), which therefore end the
/// argument. An argument the list-infix-level
/// parse cannot read at all is read as a full expression, as before.
// Cost: O(n), n = length of the argument.
pub(in crate::parser) fn paren_arg_expr(input: &str) -> PResult<'_, Expr> {
    reject_statement_as_argument(input)?;
    crate::parser::expr::arglist_item_expr(input).or_else(|_| expression(input))
}

/// A word that leads a statement modifier (`f(if $x { 1 })`) starts no
/// argument: it ends the list, whose `)` is missing there.
// Cost: O(s), s = enclosing scopes.
fn reject_statement_as_argument(input: &str) -> Result<(), PError> {
    let leads =
        crate::parser::stmt::modifier::leading_modifier_keyword(input).is_some_and(|word| {
            // A localized keyword has a length of its own and is left alone.
            input
                .get(word.len()..)
                .filter(|_| input.starts_with(word))
                .is_some_and(|rest| {
                    rest.starts_with(char::is_whitespace)
                        && !rest.trim_start().starts_with_fat_arrow()
                })
        });
    if leads {
        return Err(crate::parser::primary::container::fail_goal_error_at(
            "argument list",
            "')'",
            Some(input),
        ));
    }
    Ok(())
}

/// A loose word-logical or a feed right after an argument of a parenthesized
/// argument list can be neither part of the argument nor followed by the closing `)`:
/// rakudo's "Unable to parse expression in argument list; couldn't find final
/// ')'" (`X::Comp::FailGoal`). `rest` is the input after the argument and its
/// whitespace.
// Cost: O(1).
pub(in crate::parser) fn reject_loose_infix_after_arg(rest: &str) -> Result<(), PError> {
    let feed = ["==>>", "<<==", "==>", "<=="]
        .iter()
        .any(|op| rest.starts_with(op));
    if feed || crate::parser::expr::starts_with_loose_word_logical(rest) {
        return Err(crate::parser::primary::container::fail_goal_error_at(
            "argument list",
            "')'",
            Some(rest),
        ));
    }
    Ok(())
}

/// The parenthesized argument list `(a, b)` at the start of `input`.
// Cost: that of parsing the arguments.
pub(in crate::parser) fn paren_call_args(input: &str) -> PResult<'_, Vec<Expr>> {
    let (rest, _) = parse_char(input, '(')?;
    let (rest, _) = ws(rest)?;
    let (rest, args) = parse_call_arg_list(rest)?;
    let (rest, _) = ws(rest)?;
    let (rest, _) = parse_char(rest, ')')?;
    Ok((rest, args))
}

/// Parse comma-separated call arguments inside parens.
/// Semicolons act as list-associative separators: each `;`-delimited group
/// is collected into an `Array` node, producing one arg per group.
pub(in crate::parser) fn parse_call_arg_list(input: &str) -> PResult<'_, Vec<Expr>> {
    use crate::parser::unclosed::{ARGUMENT_LIST, inside};
    inside(ARGUMENT_LIST, input, || {
        call_goal(|| parse_arg_list(input, true, true))
    })
}

/// [`parse_call_arg_list`] for a short, bounded `input` (a regex subrule
/// call's argument text, parsed when the rule body is first lowered): the
/// sequence-argument attempt, which parses the leading arguments once more
/// before the ordinary parse, is skipped when `input` holds no sequence
/// operator at all. Every sequence operator spells `...` or `…`, so the
/// attempt could only have declined. That attempt was two thirds of a
/// large grammar's argument-list parsing (#17640). The scan is O(n) in
/// `input`, which is why only a bounded caller may use this.
// Cost: O(n), n = length of `input`.
pub(in crate::parser) fn parse_bounded_call_arg_list(input: &str) -> PResult<'_, Vec<Expr>> {
    let sequences = input.contains("...") || input.contains('\u{2026}');
    use crate::parser::unclosed::{ARGUMENT_LIST, inside};
    inside(ARGUMENT_LIST, input, || {
        call_goal(|| parse_arg_list(input, true, sequences))
    })
}

/// The contents of a capture literal `\(...)`: an argument list in every
/// respect but one -- rakudo reads its items as full expressions, so a loose
/// word-logical stays inside (`\(1 and 2)` is `\(2)`).
// Cost: O(n), n = length of the list.
pub(in crate::parser) fn parse_capture_arg_list(input: &str) -> PResult<'_, Vec<Expr>> {
    parse_arg_list(input, false, true)
}

/// Run `parse` over a call's arguments, which end at a `{` (#22962).
// Cost: O(1) besides `parse`.
fn call_goal<T>(parse: impl FnOnce() -> T) -> T {
    crate::parser::expr::precedence::brace_goal::in_parens(parse)
}

/// [`parse_call_arg_list`]; `call` says whether the items end before a loose
/// word-logical ([`paren_arg_expr`]) or are full expressions.
fn parse_arg_list(input: &str, call: bool, try_sequence: bool) -> PResult<'_, Vec<Expr>> {
    fn arg_expr(input: &str, call: bool) -> PResult<'_, Expr> {
        if call {
            paren_arg_expr(input)
        } else {
            expression(input)
        }
    }
    fn parse_call_arg_expr(input: &str, call: bool) -> PResult<'_, Expr> {
        let (rest, expr) = if let Some(result) =
            crate::parser::primary::container::colonpair_run_item(input, ')')
        {
            result
        } else if let Ok(result) = crate::parser::primary::misc::reduction_call_style_expr(input) {
            // `[+](1,2)` is only a term: an infix may follow it inside the
            // argument (`say([+](1,2) + 1)`, #9328). Keep the reduction
            // alone only when the full expression parse reads no further.
            match arg_expr(input, call) {
                Ok(full) if full.0.len() < result.0.len() => full,
                _ => result,
            }
        } else if let Some(result) = sigilless_item_assign_arg(input) {
            result
        } else if let Ok((rest, assign_expr)) =
            crate::parser::stmt::assign::try_parse_assign_expr(input)
        {
            // Only take the assignment fast path when it reaches an argument
            // boundary. Otherwise a parenthesized assignment like `($x = 10)`
            // can be consumed too early inside a larger expression.
            let trimmed = rest.trim_start();
            if trimmed.is_empty()
                || trimmed.starts_with(',')
                || trimmed.starts_with(')')
                || trimmed.starts_with(';')
            {
                // `f(@a = 1, 2)`: a list assignment takes the comma list.
                // `f((@a = 1), 2)`: the parentheses end it.
                let (rest, assign_expr) = if input.starts_with('(') {
                    (rest, assign_expr)
                } else {
                    crate::parser::stmt::assign::with_assigned_list(rest, assign_expr)?
                };
                (
                    rest,
                    crate::parser::stmt::keep_written_parens(input, assign_expr),
                )
            } else {
                arg_expr(input, call)?
            }
        } else {
            arg_expr(input, call)?
        };
        // Handle compound assignment on non-variable expressions in argument position
        // (e.g., `* *= 2` creates WhateverCode that mutates via compound assign).
        let (rest_ws, _) = crate::parser::helpers::ws(rest)?;
        if call {
            reject_loose_infix_after_arg(rest_ws)?;
        }
        if let Some((stripped, op)) = crate::parser::stmt::assign::parse_compound_assign_op(rest_ws)
        {
            let (r, _) = crate::parser::helpers::ws(stripped)?;
            let (r, rhs) = expression(r)?;
            let mut compound_expr = Expr::Binary {
                left: Box::new(expr),
                op: op.token_kind(),
                right: Box::new(rhs),
                form: Default::default(),
            };
            // Apply WhateverCode wrapping (e.g., `* *= 2` -> WhateverCode lambda)
            if crate::parser::expr::should_wrap_whatevercode(&compound_expr) {
                compound_expr = Expr::curry(compound_expr);
            }
            return Ok((r, compound_expr));
        }
        Ok((
            rest,
            crate::parser::expr::wrap_finished_expr_at(expr, input, rest),
        ))
    }

    if input.starts_with(')') {
        return Ok((input, Vec::new()));
    }
    // A sequence operator (`...`/`…`) is looser than comma, so `f(a, b ... limit)`
    // is ONE sequence argument (seed `a, b`), not `a` plus `b ... limit`. Absorb the
    // whole comma level into a single sequence, matching the parenthesized-list parser.
    if try_sequence && let Some(result) = crate::parser::primary::try_parse_sequence_arg_list(input)
    {
        let (rest, seq) = result?;
        return Ok((rest, vec![seq]));
    }
    // A LEADING semicolon starts with an empty group: `f(;x)` is the
    // two-slice list ((), (x,)) — rakudo's LoL argument form
    // (integration/weird-errors.t 11 EVALs `say(;:[])`).
    let (input, first_group, leading_semicolon) = if let Some(after) = input.strip_prefix(';') {
        let (after, _) = ws(after)?;
        // The second slice starts with an ordinary argument unless it is empty
        // or a colonpair run (which the loop below reads): `ArrayHash.new(;$m)`.
        if after.starts_with([')', ';']) || (after.starts_with(':') && !after.starts_with("::")) {
            (after, Vec::new(), true)
        } else {
            let (after, first) = parse_call_arg_expr(after, call)?;
            (after, vec![first], true)
        }
    } else {
        let (input, first) = parse_call_arg_expr(input, call)?;
        (input, vec![first], false)
    };
    let mut current_group = first_group;
    let mut groups: Vec<Vec<Expr>> = Vec::new();
    let mut has_semicolon = leading_semicolon;
    if leading_semicolon {
        groups.push(Vec::new());
    }
    let mut rest = input;
    loop {
        let (r, _) = ws(rest)?;
        if r.starts_with(';') && !r.starts_with(";;") {
            // Semicolon separator: finish current group, start new one
            has_semicolon = true;
            groups.push(std::mem::take(&mut current_group));
            let r = &r[1..];
            let (r, _) = ws(r)?;
            if r.starts_with(')') {
                // Trailing semicolon before the close paren still OPENS one more
                // slice, which stays empty. An argument-list `;` is a separator
                // between whole argument lists (rakudo's `semiarglist`), not a
                // statement terminator, and an `arglist` may match nothing — so
                // `f(1;2;)` passes THREE arguments, the last being the empty
                // list. (Contrast the parenthesized *term* `(1;2;)`, a statement
                // list whose final `;` is just a terminator — that is
                // `container::paren`'s job and stays two elements.)
                groups.push(Vec::new());
                return Ok((r, semicolon_groups_to_args(groups, current_group)));
            }
            let (r, arg) = parse_call_arg_expr(r, call)?;
            current_group.push(arg);
            rest = r;
            continue;
        }
        // Adjacent colonpairs without commas: foo(:a :b :c) or foo(:a:b:c)
        if r.starts_with(':')
            && !r.starts_with("::")
            && let Ok((r2, arg)) = crate::parser::primary::misc::colonpair_expr(r)
        {
            current_group.push(arg);
            rest = r2;
            continue;
        }
        if !r.starts_with(',') {
            if has_semicolon {
                groups.push(std::mem::take(&mut current_group));
                return Ok((r, semicolon_groups_to_args(groups, current_group)));
            }
            return Ok((r, finish_call_arg_group(current_group)));
        }
        let (r, _) = parse_char(r, ',')?;
        let (r, _) = ws(r)?;
        if r.starts_with(')') {
            if has_semicolon {
                groups.push(std::mem::take(&mut current_group));
                return Ok((r, semicolon_groups_to_args(groups, current_group)));
            }
            return Ok((r, finish_call_arg_group(current_group)));
        }
        let (r, arg) = parse_call_arg_expr(r, call)?;
        current_group.push(arg);
        rest = r;
    }
}
