use crate::ast::Expr;
use crate::parser::expr::{call_arg_expr, expression, extend_listop_arg_list_infix};
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult, merge_expected_messages};
use crate::parser::primary::current_line_number;
use crate::parser::primary::ident::predicates::is_stmt_modifier_ahead;
use crate::symbol::Symbol;

pub const TEST_CALLSITE_LINE_KEY: &str = "__mutsu_test_callsite_line";
pub const CALLFRAME_LINE_KEY: &str = "__callframe_line";

/// The call-site marker `__mutsu_test_callsite_line => LINE` the parser stamps
/// onto a call so the callee can report the caller's line. One builder for the
/// parser's call forms and for `rakuast::lower`, which puts the marker back on
/// a call whose RakuAST node never carried it.
// Cost: O(1).
pub fn callsite_line_arg(line: i64) -> Expr {
    Expr::Binary {
        left: Box::new(Expr::Literal(crate::ast::Literal::str(
            TEST_CALLSITE_LINE_KEY.to_string(),
        ))),
        op: crate::token_kind::TokenKind::FatArrow,
        right: Box::new(Expr::Literal(crate::ast::Literal::int(line))),
        form: Default::default(),
    }
}

/// A categorical operator name in term position is a routine call. Its
/// unparenthesized arguments follow the same listop grammar as a named sub;
/// with no following argument it is a zero-argument call, not a code value.
pub fn operator_term_call<'a>(rest: &'a str, input: &'a str, name: Symbol) -> PResult<'a, Expr> {
    let (spaced, _) = ws(rest)?;
    if !std::ptr::eq(rest, spaced)
        && !is_stmt_modifier_ahead(spaced)
        && let Ok((after, call)) = make_call_expr_from_listop_args(spaced, input, name.resolve())
    {
        return Ok((after, call));
    }
    Ok((
        rest,
        Expr::Call {
            name,
            args: vec![],
            listop: false,
        },
    ))
}

pub fn attach_test_callsite_line(name: &str, input: &str, mut args: Vec<Expr>) -> Vec<Expr> {
    stamp_call_site_markers(name, current_line_number(input), &mut args);
    args
}

/// Stamp onto a call of `name` at `line` the internal arguments that tell the
/// callee where it was called from: the call-site line of a `Test` assertion
/// and the frame line of `callframe` / `caller`. One rule for the parser and
/// for `rakuast::lower`, which restores them on a tree that never carried any.
// Cost: O(1) amortized.
pub fn stamp_call_site_markers(name: &str, line: i64, args: &mut Vec<Expr>) {
    if crate::parser::stmt::simple::is_test_assertion_callable(name) {
        args.push(callsite_line_arg(line));
    }
    // `caller` is not a Raku core routine (mutsu's native one is an
    // extension), so a user-declared or imported `caller` (P5caller) takes
    // over the call and must not receive the internal call-site argument.
    let user_caller = name == "caller"
        && (crate::parser::stmt::simple::is_imported_function(name)
            || crate::parser::stmt::simple::is_user_declared_sub(name));
    if (name == "callframe" || name == "caller") && !user_caller {
        args.push(Expr::Binary {
            left: Box::new(Expr::Literal(crate::ast::Literal::str(
                CALLFRAME_LINE_KEY.to_string(),
            ))),
            op: crate::token_kind::TokenKind::FatArrow,
            right: Box::new(Expr::Literal(crate::ast::Literal::int(line))),
            form: Default::default(),
        });
    }
}

pub fn make_call_expr(name: String, input: &str, args: Vec<Expr>) -> Expr {
    let call_args = attach_test_callsite_line(&name, input, args);
    if (matches!(
        name.as_str(),
        "push" | "pop" | "shift" | "unshift" | "append" | "prepend" | "splice"
    ) || name == "caller"
        || matches!(
            name.as_str(),
            "say" | "put" | "print" | "note" | "die" | "fail"
        )
        // What the compiler rewrites when the core routine is meant
        // (`own_list_routines.rs`, `mop_macro_call.rs`).
        || matches!(
            name.as_str(),
            "values" | "pairs" | "kv" | "list" | "reverse" | "sort" | "unique" | "squish"
                | "slip" | "map"
                | "WHAT" | "HOW" | "WHO" | "WHICH" | "WHERE" | "DEFINITE" | "REPR"
        )
        // The built-in `item` takes one argument: any other call is a user's.
        || (name == "item" && call_args.len() == 1))
        && (crate::parser::stmt::simple::is_imported_function(&name)
            || crate::parser::stmt::simple::is_user_declared_sub(&name))
    {
        return Expr::UserRoutineCall {
            name: Symbol::intern(&name),
            args: call_args,
            listop: false,
        };
    }
    Expr::Call {
        name: Symbol::intern(&name),
        args: call_args,
        listop: false,
    }
}

/// A call written as a listop, without parentheses (`foo 1, 2`, a bare `foo`):
/// [`make_call_expr`] with the spelling recorded for the RakuAST boundary.
pub fn make_listop_expr(name: String, input: &str, args: Vec<Expr>) -> Expr {
    match make_call_expr(name, input, args) {
        Expr::Call { name, args, .. } => Expr::Call {
            name,
            args,
            listop: true,
        },
        Expr::UserRoutineCall { name, args, .. } => Expr::UserRoutineCall {
            name,
            args,
            listop: true,
        },
        other => other,
    }
}

/// Wrap the zero-arg call a BARE imported-routine name (`t;`, `t.hi`) parsed
/// to, so a sigilless term a run-time `sub EXPORT` hook installs under the same
/// name can win over it at run time (#9339) — in Raku a bare `t` names the
/// term, and only `t()` calls the routine.
///
/// Only in a compunit that imported through such a hook (the
/// `term_keywords_shadowable` taint of #9047), and only for a name the static
/// scan learned from an import: a routine the importing file declares itself
/// is its own lexical and is still simply called. Everywhere else the call is
/// returned untouched.
pub fn export_term_or_call(name: &str, call: Expr) -> Expr {
    if crate::parser::stmt::simple::term_keywords_shadowable()
        && crate::parser::stmt::simple::is_imported_function(name)
        && !crate::parser::stmt::simple::is_user_declared_sub(name)
    {
        return Expr::ExportTermOrCall {
            name: Symbol::intern(name),
            call: Box::new(call),
        };
    }
    call
}

/// Parse expression listop arguments: comma-separated full expressions.
/// Stops at statement modifiers, semicolons, and closing brackets.
pub fn parse_expr_listop_args(input: &str, name: String) -> PResult<'_, Expr> {
    // The arguments end at a `{` (#22962).
    crate::parser::expr::precedence::brace_goal::ending_at_brace(|| {
        parse_expr_listop_args_inner(input, name)
    })
}

fn parse_expr_listop_args_inner(input: &str, name: String) -> PResult<'_, Expr> {
    // Raku listop `slip ...` takes a single expression argument, which may
    // itself be a comma expression (e.g. `slip (2,3), 4`).
    if name == "slip" {
        let (r, first) = expression(input).map_err(|err| PError {
            messages: merge_expected_messages("expected listop argument expression", &err.messages),
            remaining_len: err.remaining_len.or(Some(input.len())),
            exception: err.exception,
        })?;
        let mut exprs = vec![first];
        let mut r = r;
        loop {
            let (r2, _) = ws(r)?;
            if !r2.starts_with(',') || r2.starts_with(",,") {
                break;
            }
            let r2 = &r2[1..];
            let (r2, _) = ws(r2)?;
            if r2.is_empty()
                || r2.starts_with(';')
                || r2.starts_with('}')
                || r2.starts_with(')')
                || r2.starts_with(']')
                || is_stmt_modifier_ahead(r2)
            {
                break;
            }
            let (r2, expr) = expression(r2).map_err(|err| PError {
                messages: merge_expected_messages(
                    "expected listop argument expression after ','",
                    &err.messages,
                ),
                remaining_len: err.remaining_len.or(Some(r2.len())),
                exception: err.exception,
            })?;
            exprs.push(expr);
            r = r2;
        }
        let arg = if exprs.len() == 1 {
            exprs.remove(0)
        } else {
            Expr::ArrayLiteral(exprs)
        };
        return Ok((r, make_listop_expr(name, input, vec![arg])));
    }

    // Each argument parses at list-prefix precedence (`call_arg_expr`), exactly
    // like the builtin listops (`grep`/`map`/...). The loose word-logicals
    // (`and`/`or`/`andthen`/`orelse`/`xor`) are LOOSER than a list prefix, so they
    // terminate the argument list rather than being swallowed into the last
    // argument: `is-deeply $x, $y, 'desc' orelse .fail` is
    // `(is-deeply $x, $y, 'desc') orelse .fail`, not `is-deeply $x, $y, ('desc'
    // orelse .fail)`. Parsing with the full `expression` took the latter reading
    // and silently dropped the right operand's side effects.
    //
    // The list-infix operators (Z/X/meta/infix funcs) bind TIGHTER than the
    // listop's comma, so each argument is extended with them after the base
    // parse (`flat @a Z @b` is `flat(@a Z @b)`); feeds stay outside the call.
    // A sequence operator (`...`/`…`) is looser than comma, so `say a, b ... limit`
    // is ONE sequence argument (seed `a, b`), not `a` plus `b ... limit`. Absorb the
    // whole comma level like the parenthesized-list parser does.
    if let Some(result) = crate::parser::primary::try_parse_sequence_arg_list(input) {
        let (r, seq) = result?;
        return Ok((r, make_listop_expr(name, input, vec![seq])));
    }

    let (r, first) = call_arg_expr(input).map_err(|err| PError {
        messages: merge_expected_messages("expected listop argument expression", &err.messages),
        remaining_len: err.remaining_len.or(Some(input.len())),
        exception: err.exception,
    })?;
    let (r, first) = extend_listop_arg_list_infix(r, input, first)?;
    let (r, invocant_colon_call) = try_parse_no_paren_invocant_colon_call(&name, first.clone(), r)?;
    if let Some(method_call) = invocant_colon_call {
        return Ok((r, method_call));
    }
    let mut args = vec![first];
    let mut r = r;
    loop {
        let (r2, _) = ws(r)?;
        // Adjacent colonpairs without commas: `ok :a :b, 'desc'` / `ok :a:b, 'desc'`.
        if let Some((r3, arg)) = try_adjacent_colonpair_arg(r2) {
            args.push(arg);
            r = r3;
            continue;
        }
        if !r2.starts_with(',') || r2.starts_with(",,") {
            reject_two_terms_boundary(r, r2)?;
            break;
        }
        let r2 = &r2[1..];
        let (r2, _) = ws(r2)?;
        // Trailing comma: a Raku listop swallows a comma with no following
        // argument (`f $x,` == `f($x)`), so consume it into the call's arg list
        // rather than leaving it for the outer parser to read as a list comma
        // (which would nest the call result: `my @b = f $x,` becoming
        // `@b = (f($x),)`).
        if r2.is_empty()
            || r2.starts_with(';')
            || r2.starts_with('}')
            || r2.starts_with(')')
            || r2.starts_with(']')
            || is_stmt_modifier_ahead(r2)
        {
            r = r2;
            break;
        }
        let (r2, arg) = call_arg_expr(r2).map_err(|err| PError {
            messages: merge_expected_messages(
                "expected listop argument expression after ','",
                &err.messages,
            ),
            remaining_len: err.remaining_len.or(Some(r2.len())),
            exception: err.exception,
        })?;
        let (r2, arg) = extend_listop_arg_list_infix(r2, input, arg)?;
        args.push(arg);
        r = r2;
    }
    // A top-level list-infix meta-op (`Z`/`X`) or `minmax` is LOOSER than the
    // comma separating listop arguments, so it owns the whole comma level:
    // `say 100, 200 Z+ 42, 23` is `say((100,200) Z+ (42,23))`. The per-argument
    // parse above left the meta-op bound only to its neighbouring element; lift
    // it across the full argument list, mirroring the parenthesized-list
    // finalizer (and `try_parse_sequence_arg_list` for the sequence operator).
    let args = crate::parser::primary::lift_list_infix_in_arg_list(args);
    Ok((r, make_listop_expr(name, input, args)))
}

/// Detect "two terms in a row" at the point a listop argument list is about
/// to stop consuming (`f 1 1`, `f "a" "b"`): the just-finished argument is
/// directly followed on the same line by another unambiguous term, with no
/// comma, infix operator, or other legitimate continuation between them.
/// `after_ws` is `before_ws` with leading whitespace stripped; the gap
/// between them tells us whether a newline separated the two (a plausible
/// new statement, not flagged here — mirrors the same exemption in
/// `simple_expr_stmt/core.rs` and the `my`-initializer boundary check).
fn reject_two_terms_boundary<'a>(before_ws: &'a str, after_ws: &'a str) -> PResult<'a, ()> {
    let gap = &before_ws[..before_ws.len() - after_ws.len()];
    let separated_by_newline = gap.contains('\n') || gap.contains('\r');
    if !separated_by_newline
        && !after_ws.is_empty()
        && !after_ws.starts_with(';')
        && !after_ws.starts_with('}')
        && !after_ws.starts_with(')')
        && !after_ws.starts_with(']')
        && !is_stmt_modifier_ahead(after_ws)
        && crate::parser::expr::parse_word_logical_op(after_ws).is_none()
        && crate::parser::term_boundary::starts_with_unambiguous_term(after_ws)
    {
        return Err(PError::fatal_at(
            "Confused. Two terms in a row".to_string(),
            after_ws,
        ));
    }
    Ok((before_ws, ()))
}

pub fn try_parse_no_paren_invocant_colon_call<'a>(
    name: &str,
    first_arg: Expr,
    rest_after_first_arg: &'a str,
) -> PResult<'a, Option<Expr>> {
    let (r_ws, _) = ws(rest_after_first_arg)?;
    if !r_ws.starts_with(':') || r_ws.starts_with("::") || r_ws.starts_with(":=") {
        return Ok((rest_after_first_arg, None));
    }
    // If the first arg is a colonpair (FatArrow Pair like :r, :!d, :name(val)),
    // a following ':' is another colonpair, not an invocant colon. Likewise if
    // the colon itself opens a colonpair (`:r`, `:!d`, `:$var`).
    if expr_is_colonpair(&first_arg) || colon_starts_colonpair(r_ws) {
        return Ok((rest_after_first_arg, None));
    }
    // A comma has ended the first argument, in whatever form it is written: the
    // colon belongs to the listop around this one (`comb sum 1000 R, 2000: 2`).
    if joins_by_comma(&first_arg) {
        return Ok((rest_after_first_arg, None));
    }
    let after_colon = &r_ws[1..];
    let (mut r, _) = ws(after_colon)?;

    if let Some(after_comma) = r.strip_prefix(',') {
        let (after_ws, _) = ws(after_comma)?;
        r = after_ws;
    }

    let mut args = Vec::new();
    if !(r.is_empty()
        || r.starts_with(';')
        || r.starts_with('}')
        || r.starts_with(')')
        || r.starts_with(']')
        || is_stmt_modifier_ahead(r))
    {
        let (r2, first_method_arg) = expression(r).map_err(|err| PError {
            messages: merge_expected_messages(
                "expected method argument after invocant colon",
                &err.messages,
            ),
            remaining_len: err.remaining_len.or(Some(r.len())),
            exception: err.exception,
        })?;
        args.push(first_method_arg);
        r = r2;
        loop {
            let (r2, _) = ws(r)?;
            if !r2.starts_with(',') {
                break;
            }
            let r2 = &r2[1..];
            let (r2, _) = ws(r2)?;
            if r2.is_empty()
                || r2.starts_with(';')
                || r2.starts_with('}')
                || r2.starts_with(')')
                || r2.starts_with(']')
                || is_stmt_modifier_ahead(r2)
            {
                break;
            }
            let (r2, arg) = expression(r2).map_err(|err| PError {
                messages: merge_expected_messages(
                    "expected method argument after ','",
                    &err.messages,
                ),
                remaining_len: err.remaining_len.or(Some(r2.len())),
                exception: err.exception,
            })?;
            args.push(arg);
            r = r2;
        }
    }

    Ok((
        r,
        Some(Expr::MethodCall {
            target: Box::new(first_arg),
            name: Symbol::intern(name),
            args,
            modifier: None,
            quoted: false,
            sugar: false,
        }),
    ))
}

pub fn parse_listop_arg(input: &str) -> PResult<'_, Expr> {
    if is_stmt_modifier_ahead(input) {
        return Err(PError::expected("listop argument"));
    }

    // The arguments end at a `{` (#22962).
    crate::parser::expr::precedence::brace_goal::ending_at_brace(|| call_arg_expr(input))
}

/// A colonpair that directly follows another argument with no comma between
/// them (`f :a :b, $x`, `f :a:b, $x`) is a further argument of the *same* call,
/// and the argument list continues past it — `f(:a, :b, $x)`.
///
/// Every no-paren argument-list loop must consult this before deciding that a
/// missing comma ends the list. Where it was missing, only the first colonpair
/// became an argument and the remaining adjacent ones were glued onto the call
/// afterwards by the postfix call-adverb rule in `expr/postfix/loop_.rs`. That
/// rule can only append arguments to an already-finished call — it cannot
/// resume the listop's argument list — so the following comma was left to the
/// enclosing list-expression parser and `f :a:b, $x` silently parsed as the
/// two-element list `(f(:a, :b), $x)` instead of one call.
pub fn try_adjacent_colonpair_arg(input: &str) -> Option<(&str, Expr)> {
    if !input.starts_with(':') || input.starts_with("::") {
        return None;
    }
    parse_listop_arg(input).ok()
}

/// Does the `:` at the head of `at_colon` open a colonpair (`:r`, `:!d`,
/// `:$var`) rather than an *invocant* colon (`f $obj: @args`,
/// `say $*OUT: "hi"`)?
///
/// The two are told apart by what directly follows the colon: a colonpair binds
/// its name or sigil tightly with no space, while an invocant colon is followed
/// by whitespace, the end of the argument list, or a non-name term. Every place
/// that reads a `:` after a completed argument as an invocant colon must ask
/// this first, or `f :a:b, $x` is misread as `(:a).f(b, $x)`.
pub fn colon_starts_colonpair(at_colon: &str) -> bool {
    let Some(after_colon) = at_colon.strip_prefix(':') else {
        return false;
    };
    if after_colon.starts_with(':') {
        return false;
    }
    after_colon.chars().next().is_some_and(|c| {
        c.is_alphabetic() || c == '_' || c == '!' || c == '$' || c == '@' || c == '%' || c == '&'
    })
}

/// Whether the loosest operator of `expr` is a comma made an infix of its own:
/// `R,`, `[,]`, `«,»`.
// Cost: O(|operator|).
fn joins_by_comma(expr: &Expr) -> bool {
    match expr {
        Expr::MetaOp { meta, op, .. } => meta == "R" && op.trim_start_matches('R') == ",",
        Expr::HyperOp { op, .. } => op == ",",
        Expr::InfixFunc { name, .. } => name == ",",
        _ => false,
    }
}

/// Is this expression a colonpair (`:a`, `:!d`, `:name(val)`), which the parser
/// represents as a fatarrow `Binary`? A `:` that follows one is necessarily the
/// start of another colonpair, never an invocant colon.
pub fn expr_is_colonpair(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::Binary {
            op: crate::token_kind::TokenKind::FatArrow,
            ..
        }
    )
}

pub fn make_call_expr_from_listop_args<'a>(
    rest: &'a str,
    input: &'a str,
    name: String,
) -> PResult<'a, Expr> {
    // A sequence operator (`...`/`…`) is looser than comma, so `say a, b ... limit`
    // is ONE sequence argument (seed `a, b`). Absorb the whole comma level like the
    // parenthesized-list parser. (Guarded against the `meth: args` invocant-colon
    // form below by requiring the list to actually contain a sequence operator.)
    if let Some(result) = crate::parser::primary::try_parse_sequence_arg_list(rest) {
        let (r, seq) = result?;
        // Only when no invocant colon follows — a `name arg: ...` form is a method
        // call, handled by the normal path.
        let (r_ws, _) = ws(r)?;
        if !r_ws.starts_with(':') || r_ws.starts_with("::") {
            return Ok((r, make_listop_expr(name, input, vec![seq])));
        }
    }

    let (r, first) = parse_listop_arg(rest).map_err(|err| PError {
        messages: merge_expected_messages("expected listop argument expression", &err.messages),
        remaining_len: err.remaining_len.or(Some(rest.len())),
        exception: err.exception,
    })?;
    // A list-infix operator (Z/X/meta/infix func) binds tighter than the comma
    // separating listop arguments, so it is absorbed into the argument here
    // (`f @a Z @b` is `f(@a Z @b)`); the whole comma level is then lifted below.
    let (r, first) = extend_listop_arg_list_infix(r, input, first)?;
    let (r, invocant_colon_call) = try_parse_no_paren_invocant_colon_call(&name, first.clone(), r)?;
    if let Some(method_call) = invocant_colon_call {
        return Ok((r, method_call));
    }
    let mut args = vec![first];
    let mut r = r;
    loop {
        let (r2, _) = ws(r)?;
        // Adjacent colonpairs without commas: foo :a :b :c or foo :a:b:c
        if let Some((r3, arg)) = try_adjacent_colonpair_arg(r2) {
            args.push(arg);
            r = r3;
            continue;
        }
        if !r2.starts_with(',') || r2.starts_with(",,") {
            reject_two_terms_boundary(r, r2)?;
            break;
        }
        let r2 = &r2[1..];
        let (r2, _) = ws(r2)?;
        // Trailing comma: consume it into the call (see parse_expr_listop_args).
        if r2.is_empty()
            || r2.starts_with(';')
            || r2.starts_with('}')
            || r2.starts_with(')')
            || r2.starts_with(']')
            || is_stmt_modifier_ahead(r2)
        {
            r = r2;
            break;
        }
        let (r2, arg) = parse_listop_arg(r2).map_err(|err| PError {
            messages: merge_expected_messages(
                "expected listop argument expression after ','",
                &err.messages,
            ),
            remaining_len: err.remaining_len.or(Some(r2.len())),
            exception: err.exception,
        })?;
        let (r2, arg) = extend_listop_arg_list_infix(r2, input, arg)?;
        args.push(arg);
        r = r2;
    }
    // A top-level list-infix meta-op (`Z`/`X`) or `minmax` is LOOSER than the
    // comma separating listop arguments, so it owns the whole comma level:
    // `f 1, 2 X 3, 4` is `f((1,2) X (3,4))`. The per-argument parse above left
    // the meta-op bound only to its neighbouring element; lift it across the
    // full argument list, mirroring `parse_expr_listop_args`.
    let args = crate::parser::primary::lift_list_infix_in_arg_list(args);
    Ok((r, make_listop_expr(name, input, args)))
}
