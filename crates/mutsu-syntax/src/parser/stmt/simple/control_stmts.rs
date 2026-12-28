use super::*;
use crate::parser::primary::ident::infix_after_listop::refuse_spaced_comma;

/// The listop invocant colon, for the listops that have a dedicated *statement*
/// parser (`die`/`fail`/`take`/`take-rw`/`return`) instead of going through the
/// generic no-paren listop path.
///
/// Raku's invocant colon makes the first argument the invocant, so `die $x:` is
/// `$x.die` and `take $x:` is `$x.take` — exactly what
/// `try_parse_no_paren_invocant_colon_call` already builds for every other
/// listop. These parsers each consumed their argument with a plain `expression`
/// call, which stops *before* the colon, so `die "boom":` did not parse at all
/// and `return $x:` silently dropped the colon. Routing them through the same
/// helper keeps one rule for the whole family (#8141).
///
/// Returns `Some(stmt)` together with the remaining input when the colon is
/// really an invocant colon; `None` (and the input untouched) otherwise.
fn try_invocant_colon_stmt<'a>(name: &str, arg: &Expr, rest: &'a str) -> PResult<'a, Option<Stmt>> {
    let (rest, method_call) =
        crate::parser::primary::ident::try_parse_no_paren_invocant_colon_call(
            name,
            arg.clone(),
            rest,
        )?;
    Ok((rest, method_call.map(Stmt::Expr)))
}

/// Parse `return` statement.
pub fn return_stmt(input: &str) -> PResult<'_, Stmt> {
    // A routine call when a lexical routine shadows the keyword (`sub
    // return($x) { ... }; return 3`). Leave it to expression parsing.
    if is_user_declared_sub("return") && keyword("return", input).is_some() {
        return Err(PError::expected("return statement"));
    }
    // If "return" is a declared term symbol (e.g. sigilless variable \return),
    // don't parse it as the return keyword.
    if keyword("return", input).is_some()
        && match_user_declared_term_symbol(input).is_some_and(|(name, _, _)| name == "return")
    {
        return Err(PError::expected("return statement"));
    }
    let rest = keyword("return", input).ok_or_else(|| PError::expected("return statement"))?;
    // `return()` -- an argument list attached with NO space -- is a zero-argument
    // call, so it returns `Nil` exactly like a bare `return`. `return ()` (with a
    // space) is different: the `()` is a term, an empty list, passed as the
    // argument, and the routine returns `()`. Rakudo splits the two on the
    // whitespace, so this test has to run before `ws` eats it.
    if let Some(after_open) = rest.strip_prefix('(') {
        let (inner, _) = ws(after_open)?;
        if let Some(after_close) = inner.strip_prefix(')') {
            let (after_close, _) = ws(after_close)?;
            if is_stmt_modifier_keyword(after_close) {
                return parse_statement_modifier(
                    after_close,
                    Stmt::Return(Expr::Literal(crate::ast::Literal::NIL)),
                );
            }
            let (after_close, _) = opt_char(after_close, ';');
            return Ok((
                after_close,
                Stmt::Return(Expr::Literal(crate::ast::Literal::NIL)),
            ));
        }
    }
    let (rest, _) = ws(rest)?;
    if is_stmt_modifier_keyword(rest) {
        return parse_statement_modifier(
            rest,
            Stmt::Return(Expr::Literal(crate::ast::Literal::NIL)),
        );
    }
    if rest.starts_with(';') || rest.is_empty() || rest.starts_with('}') {
        let (rest, _) = opt_char(rest, ';');
        return Ok((rest, Stmt::Return(Expr::Literal(crate::ast::Literal::NIL))));
    }
    // Parse the return value at a precedence that stops before the loose
    // word-logicals (`and`/`or`/`andthen`/...): they are looser than `return`, so
    // `return True and False` is `(return True) and False`. The `return` fires
    // with `True`; `and False` is dead code (control has already transferred).
    let (rest, expr) = parse_comma_or_expr_item_no_word_logical(rest).map_err(|err| PError {
        messages: merge_expected_messages("expected return value expression", &err.messages),
        remaining_len: err.remaining_len.or(Some(rest.len())),
        exception: err.exception,
    })?;
    // A trailing word-logical applies to the `return` call itself:
    // `(return 1) and 2`. Its right side never runs (control has left), but
    // the tree keeps it, as rakudo's does: the statement is the infix over a
    // `return` call in expression position.
    {
        let (r, _) = ws(rest)?;
        if crate::parser::expr::starts_with_loose_word_logical(r)
            || crate::parser::expr::starts_with_feed(r)
        {
            // `return 1, 2 and 3` passes the list's items as arguments.
            let args = match expr {
                Expr::ArrayLiteral(items) => items,
                other => vec![other],
            };
            let call = Expr::Call {
                name: crate::symbol::Symbol::intern("return"),
                args,
                listop: true,
            };
            // The call is the infix's placed left operand (`return 1`).
            crate::parser::term_origins::note(
                &call,
                crate::parser::primary::source_span(input, rest),
            );
            let (r, whole) =
                crate::parser::stmt::word_logical_split::wrap_trailing_word_logical_expr(r, call)?;
            return parse_statement_modifier(r, Stmt::Expr(whole));
        }
    }
    // `return $x:` is the listop invocant colon: `$x.return`, which returns `$x`
    // from the enclosing routine. Dispatch the method rather than dropping the
    // colon, so this spelling follows the same rule as every other listop
    // (#8141) — `Mu.return` transfers control exactly as `return $x` does, and
    // the return-type check still fires at the routine boundary.
    // (Geo::Ellipsoid::Utils writes `return $x:`.)
    let (after_invocant, invocant_stmt) = try_invocant_colon_stmt("return", &expr, rest)?;
    if let Some(stmt) = invocant_stmt {
        return parse_statement_modifier(after_invocant, stmt);
    }
    // A written `Nil` argument is not a bare `return` (RakuAST keeps it).
    let expr = if matches!(&expr, Expr::Literal(v) if v.is_nil()) {
        Expr::spelled(expr, || crate::ast::spelled::Spelling::WrittenNil)
    } else {
        expr
    };
    let stmt = Stmt::Return(expr);
    parse_statement_modifier(rest, stmt)
}

/// `next()` / `last()` / `redo()` are call syntax for the same no-argument
/// loop-control statement as the bare keyword. Consume a literal empty
/// argument list here (optionally with inner whitespace/comments) so it is
/// not left behind as a separate, phantom `()` statement: without this, the
/// parser saw `next` as one statement and a stray empty-list literal as the
/// next, which the sink-context warning pass then flagged with a spurious
/// "Useless use of () in sink context" even though `next()`'s control
/// transfer means that phantom statement never actually runs (#8610). A
/// non-empty parenthesized form (e.g. `last(LABEL)`, a real call with a
/// `Label` argument) is left untouched.
/// Whether `input` opens a non-empty parenthesized argument list
/// (`next(FOO)`), which is the routine form rather than the statement.
fn has_call_args(input: &str) -> bool {
    input.starts_with('(') && consume_empty_call_parens(input).len() == input.len()
}

/// Whether `rest` (after `kw` and whitespace) opens a listop argument
/// (`last $res`), which is the routine form rather than the statement.
fn has_listop_arg(input: &str, kw: &str, rest: &str) -> bool {
    keyword(kw, input).is_some_and(|after_kw| {
        crate::parser::primary::ident::loop_control_listop_arg_start(after_kw, rest)
    })
}

fn consume_empty_call_parens(input: &str) -> &str {
    let Some(after_paren) = input.strip_prefix('(') else {
        return input;
    };
    let Ok((after_ws, _)) = ws(after_paren) else {
        return input;
    };
    match after_ws.strip_prefix(')') {
        Some(rest) => rest,
        None => input,
    }
}

/// Parse `last` / `next` / `redo`.
pub fn last_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("last", input).ok_or_else(|| PError::expected("last statement"))?;
    // A routine of that name in scope (own or imported: ParaSeq exports `last`) shadows
    // the loop-control statement, bare or called.
    if is_user_declared_sub("last") {
        return Err(PError::expected("last statement"));
    }
    refuse_spaced_comma(rest)?;
    let (rest, _) = ws(rest)?;
    // `last |c` passes a slipped argument list and `last(LABEL)` a `Label`
    // value: the expression form owns both.
    if rest.starts_with('|') || has_call_args(rest) || has_listop_arg(input, "last", rest) {
        return Err(PError::expected("last statement"));
    }
    // Check for label: last LABEL
    if rest.starts_with(crate::parser::helpers::is_raku_identifier_start)
        && let Ok((r, label)) = ident(rest)
        && is_loop_label_name(&label)
    {
        return parse_statement_modifier(r, Stmt::Last(Some(label)));
    }
    let rest = consume_empty_call_parens(rest);
    parse_statement_modifier(rest, Stmt::Last(None))
}

pub fn next_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("next", input).ok_or_else(|| PError::expected("next statement"))?;
    // A routine of that name in scope (own or imported: ParaSeq exports `last`) shadows
    // the loop-control statement, bare or called.
    if is_user_declared_sub("next") {
        return Err(PError::expected("next statement"));
    }
    refuse_spaced_comma(rest)?;
    let (rest, _) = ws(rest)?;
    // `next |c` passes a slipped argument list and `next(LABEL)` a `Label`
    // value: the expression form owns both.
    if rest.starts_with('|') || has_call_args(rest) || has_listop_arg(input, "next", rest) {
        return Err(PError::expected("next statement"));
    }
    // Check for label: next LABEL
    if rest.starts_with(crate::parser::helpers::is_raku_identifier_start)
        && let Ok((r, label)) = ident(rest)
        && is_loop_label_name(&label)
    {
        return parse_statement_modifier(r, Stmt::Next(Some(label)));
    }
    let rest = consume_empty_call_parens(rest);
    parse_statement_modifier(rest, Stmt::Next(None))
}

pub fn redo_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("redo", input).ok_or_else(|| PError::expected("redo statement"))?;
    // A routine of that name in scope (own or imported: ParaSeq exports `last`) shadows
    // the loop-control statement, bare or called.
    if is_user_declared_sub("redo") {
        return Err(PError::expected("redo statement"));
    }
    refuse_spaced_comma(rest)?;
    let (rest, _) = ws(rest)?;
    // `redo |c` passes a slipped argument list and `redo(LABEL)` a `Label`
    // value: the expression form owns both.
    if rest.starts_with('|') || has_call_args(rest) || has_listop_arg(input, "redo", rest) {
        return Err(PError::expected("redo statement"));
    }
    // Check for label: redo LABEL
    if rest.starts_with(crate::parser::helpers::is_raku_identifier_start)
        && let Ok((r, label)) = ident(rest)
        && is_loop_label_name(&label)
    {
        return parse_statement_modifier(r, Stmt::Redo(Some(label)));
    }
    let rest = consume_empty_call_parens(rest);
    parse_statement_modifier(rest, Stmt::Redo(None))
}

/// Parse `goto` statement.
pub fn goto_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("goto", input).ok_or_else(|| PError::expected("goto statement"))?;
    let (rest, _) = ws1(rest)?;
    // Bare identifier labels are treated as label names, not variable lookups.
    if let Ok((r, label)) = ident(rest) {
        return parse_statement_modifier(
            r,
            Stmt::Goto(Expr::Literal(crate::ast::Literal::str(label))),
        );
    }
    let (rest, expr) = expression(rest)?;
    parse_statement_modifier(rest, Stmt::Goto(expr))
}

/// Parse `die` statement.
pub fn die_stmt(input: &str) -> PResult<'_, Stmt> {
    let (rest, is_fail) = if let Some(r) = keyword("fail", input) {
        (r, true)
    } else {
        let r = keyword("die", input).ok_or_else(|| PError::expected("die/fail statement"))?;
        (r, false)
    };
    // A `sub`/`multi sub` named `die`/`fail`, declared here or imported (the
    // `Die` distribution exports `multi sub die(Cool:D $ where .ends-with("\n"))`),
    // shadows the builtin in its lexical scope. Bail out so statement dispatch
    // falls through to the general listop-call parser, which resolves the name
    // like any other call (and falls back to the builtin when no user candidate
    // matches) — exactly what the expression form of `die`/`fail` already does.
    let listop_name = if is_fail { "fail" } else { "die" };
    if is_user_declared_sub(listop_name) || is_imported_function(listop_name) {
        return Err(PError::expected("die/fail shadowed by user sub"));
    }
    // `die(...)` with the parenthesis right after the name is a call: the
    // general call parser takes it, which keeps `die("S")` apart from
    // `die ("S")` (RakuAST: `Call::Name` over the arguments, not over a
    // parenthesised one).
    // `fail(...)` stays `Stmt::Fail` -- its opcode records the failure's
    // origin backtrace, which the call form does not -- with its arguments
    // kept as written for RakuAST (`Call::Name`, not `fail ("S")`).
    if !is_fail && rest.starts_with('(') {
        return Err(PError::expected("die call"));
    }
    if is_fail && let Some(after) = rest.strip_prefix('(') {
        let (r, _) = ws(after)?;
        let (r, args) = crate::parser::primary::parse_call_arg_list(r)?;
        let (r, _) = ws(r)?;
        if let Some(r) = r.strip_prefix(')') {
            if args.is_empty() {
                let error = crate::ast::spelled::implicit_error("Failed");
                return parse_statement_modifier(r, Stmt::Fail(error));
            }
            let failed = match args.as_slice() {
                [only] => only.clone(),
                _ => Expr::ArrayLiteral(args.clone()),
            };
            let expr = Expr::spelled(failed, || {
                crate::ast::spelled::Spelling::ControlCallArgs(args)
            });
            return parse_statement_modifier(r, Stmt::Fail(expr));
        }
    }
    let (rest, _) = ws(rest)?;
    // `die`/`fail` with no argument: followed by `;`, end, `}`, or a statement modifier
    let no_arg = rest.starts_with(';')
        || rest.is_empty()
        || rest.starts_with('}')
        || is_stmt_modifier_keyword(rest);
    if no_arg {
        let (rest, _) = opt_char(rest, ';');
        // `die`/`fail` with no argument should reuse current `$!` when present.
        let default = if is_fail { "Failed" } else { "Died" };
        let error = crate::ast::spelled::implicit_error(default);
        let stmt = if is_fail {
            Stmt::Fail(error)
        } else {
            Stmt::Die(error)
        };
        return parse_statement_modifier(rest, stmt);
    }
    // Like `return`, `die`/`fail` transfer control before a trailing loose
    // word-logical would run: `die X and Y` is `(die X) and Y`, so `die` throws
    // (or `fail` returns a Failure) with `X` and the tail is dead code. Parse the
    // argument no-word-logical and consume (discard) any trailing tail.
    let rest_before_arg = rest;
    let (rest, expr) = parse_comma_or_expr_item_no_word_logical(rest)?;
    // `die <x y>` is ONE List argument, `die "x", "y"` is two: both parse to an
    // `ArrayLiteral`, so mark a lone bare list as a group when no comma follows
    // its first item.
    let expr = if !is_fail
        && match &expr {
            Expr::ArrayLiteral(_) => true,
            Expr::Spelled(spelled) => matches!(spelled.expr, Expr::ArrayLiteral(_)),
            _ => false,
        }
        && let Ok((after_first, _)) =
            crate::parser::expr::expression_no_word_logical(rest_before_arg)
        && !ws(after_first).is_ok_and(|(r, _)| r.starts_with(','))
    {
        Expr::Grouped(Box::new(expr))
    } else if matches!(
        &expr,
        Expr::Unary {
            op: crate::token_kind::TokenKind::Pipe,
            ..
        }
    ) {
        // `die |@parts` slips its elements in as separate arguments, so it is
        // the comma form (`die "a", "b"`, joined), not one List argument
        // (`die @parts`, spaced) (#21719).
        Expr::ArrayLiteral(vec![expr])
    } else {
        expr
    };
    // `die $x:` / `fail $x:` is the listop invocant colon: `$x.die` / `$x.fail`.
    // Neither method exists on `Str`, so Rakudo raises X::Method::NotFound —
    // which is the whole point. Dropping the colon and dying with `$x` instead
    // would turn a loud parse error into a quiet wrong answer.
    let (after_invocant, invocant_stmt) = try_invocant_colon_stmt(listop_name, &expr, rest)?;
    if let Some(stmt) = invocant_stmt {
        return parse_statement_modifier(after_invocant, stmt);
    }
    let rest = {
        let (r, _) = ws(rest)?;
        if crate::parser::expr::starts_with_loose_word_logical(r) {
            let (r, _dead) = crate::parser::expr::word_logical_tail_pub(
                r,
                Expr::Literal(crate::ast::Literal::NIL),
            )?;
            r
        } else {
            rest
        }
    };
    let stmt = if is_fail {
        Stmt::Fail(expr)
    } else {
        Stmt::Die(expr)
    };
    parse_statement_modifier(rest, stmt)
}

/// A trailing comma in a `take` argument (`take X,`) parses as a one-element
/// comma list. Raku treats `take X,` as `take X` (the trailing comma is a
/// separator, not a list constructor), so unwrap the lone element — otherwise
/// `take ['x', $a, $b],` would gather the wrapper `(['x', $a, $b],)` instead of
/// the array itself. (`take X, Y` keeps its multi-element list.)
fn unwrap_single_trailing_comma(expr: crate::ast::Expr) -> crate::ast::Expr {
    match expr {
        crate::ast::Expr::ArrayLiteral(mut items) if items.len() == 1 => items.pop().unwrap(),
        other => other,
    }
}

/// Parse `take` or `take-rw` statement.
pub fn take_stmt(input: &str) -> PResult<'_, Stmt> {
    // `my sub take($x) { … }; take 1` calls the sub.
    for name in ["take-rw", "take"] {
        if keyword(name, input).is_some()
            && (is_user_declared_sub(name) || is_imported_function(name))
        {
            return Err(PError::expected("take shadowed by user sub"));
        }
    }
    // Try `take-rw` first (longer match wins)
    if let Some(rest) = keyword("take-rw", input)
        && let Ok((rest, _)) = ws1(rest)
    {
        if let Some(done) = take_without_operand("take-rw", rest) {
            return done;
        }
        let (rest, expr) = crate::parser::stmt::assign::parse_comma_or_expr_no_word_logical(rest)?;
        let expr = unwrap_single_trailing_comma(expr);
        // `take-rw $x:` is the listop invocant colon: `$x.take-rw`.
        let (after_invocant, invocant_stmt) = try_invocant_colon_stmt("take-rw", &expr, rest)?;
        if let Some(stmt) = invocant_stmt {
            return parse_statement_modifier(after_invocant, stmt);
        }
        let (r, _) = ws(rest)?;
        if crate::parser::expr::starts_with_loose_word_logical(r) {
            return take_logical_tail(input, r, "take-rw", expr);
        }
        // `take-rw`: is_rw=true. The compiler captures the source container so the
        // gathered value keeps container identity (`=:=`) with the original lvalue.
        return parse_statement_modifier(rest, Stmt::Take(expr, crate::ast::TakeKind::Rw));
    }
    let rest = keyword("take", input).ok_or_else(|| PError::expected("take statement"))?;
    let (rest, _) = ws1(rest)?;
    if let Some(done) = take_without_operand("take", rest) {
        return done;
    }
    // `take` is value-producing and binds tighter than the loose word-logicals:
    // `take X and Y` is `(take X) and Y`. Capture X once because it may have
    // side effects, then use that same taken value to drive the short-circuit.
    let (rest, expr) = crate::parser::stmt::assign::parse_comma_or_expr_no_word_logical(rest)?;
    let expr = unwrap_single_trailing_comma(expr);
    // `take $x:` is the listop invocant colon: `$x.take`.
    let (after_invocant, invocant_stmt) = try_invocant_colon_stmt("take", &expr, rest)?;
    if let Some(stmt) = invocant_stmt {
        return parse_statement_modifier(after_invocant, stmt);
    }
    let (r, _) = ws(rest)?;
    if crate::parser::expr::starts_with_loose_word_logical(r) {
        return take_logical_tail(input, r, "take", expr);
    }
    parse_statement_modifier(rest, Stmt::Take(expr, crate::ast::TakeKind::Take))
}

/// `take for LIST` / `take-rw if COND`: `name` without an argument under the
/// statement modifier at `rest`, which rakudo compiles (and dies on at run
/// time, "take without parameters doesn't make sense", as the call does here)
/// (#20457). `None` when no modifier follows.
// Cost: that of the parse of the modifier.
fn take_without_operand<'a>(name: &str, rest: &'a str) -> Option<PResult<'a, Stmt>> {
    [
        "for", "while", "until", "given", "when", "with", "without", "if", "unless",
    ]
    .iter()
    .any(|kw| keyword(kw, rest).is_some())
    .then(|| {
        let call = Expr::Call {
            name: Symbol::intern(name),
            args: Vec::new(),
            listop: true,
        };
        parse_statement_modifier(rest, Stmt::Expr(call))
    })
}

/// `take VALUE and TAIL`: the loose operators apply to the `take` call, so
/// `take 1 and 2 or 3` is `(take(1) and 2) or 3`. `input` is the statement and
/// `tail` starts at the first operator.
// Cost: O(n), n = length of the tail.
fn take_logical_tail<'a>(
    input: &'a str,
    tail: &'a str,
    name: &str,
    value: Expr,
) -> PResult<'a, Stmt> {
    let args = match value {
        Expr::ArrayLiteral(items) if !items.is_empty() => items,
        value => vec![value],
    };
    let call = Expr::Call {
        name: Symbol::intern(name),
        args,
        listop: true,
    };
    let (rest, expr) = crate::parser::expr::word_logical_tail_pub(tail, call)?;
    if crate::parser::stmt::modifier::is_stmt_modifier_keyword(rest.trim_start()) {
        crate::parser::primary::sunk_spans::note_modified(input, rest);
    }
    parse_statement_modifier(rest, Stmt::Expr(expr))
}

/// The block of `CATCH`, `CONTROL` or `QUIT`, which take no statement, after
/// the keyword of `input` that ends at `rest`. A type or a term of that name is
/// no keyword.
// Cost: O(w + d), w = white space at `rest`, d = the open scopes.
fn block_of_keyword<'a>(input: &'a str, rest: &'a str) -> Result<&'a str, PError> {
    let (next, _) = ws(rest)?;
    let spaced = next.len() < rest.len() || next.is_empty();
    let name = &input[..input.len() - rest.len()];
    let operand = !next.starts_with("->") && next.starts_with(['{', '-', '<', '=']);
    if spaced && !super::is_declared_symbol_name(name) && !operand {
        return Err(crate::parser::stmt::missing_block_error(None, next));
    }
    Ok(next)
}

/// Parse CATCH/CONTROL blocks.
pub fn catch_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("CATCH", input).ok_or_else(|| PError::expected("CATCH block"))?;
    let rest = block_of_keyword(input, rest)?;
    let (rest, body) = block(rest)?;
    Ok((rest, Stmt::Catch(body)))
}

pub fn control_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("CONTROL", input).ok_or_else(|| PError::expected("CONTROL block"))?;
    let rest = block_of_keyword(input, rest)?;
    let (rest, body) = block(rest)?;
    Ok((rest, Stmt::Control(body)))
}

/// Parse phasers: BEGIN, END, etc.
pub fn phaser_stmt(input: &str) -> PResult<'_, Stmt> {
    phaser_with_modifier(input, false)
}

/// A phaser where a term goes: an infix after its block takes it as the left
/// operand (`POST { 1 } and 1`).
pub fn phaser_term(input: &str) -> PResult<'_, Stmt> {
    phaser_with_modifier(input, true)
}

fn phaser_with_modifier(input: &str, as_term: bool) -> PResult<'_, Stmt> {
    let (rest, (bare, stmt)) = unmodified_phaser(input, as_term)?;
    // `LEAVE .close with 1 if 1`: the statement took the first modifier, the
    // phaser takes the next. After a `;` a new statement starts.
    if bare && input[..input.len() - rest.len()].trim_end().ends_with(';') {
        return Ok((rest, stmt));
    }
    crate::parser::stmt::same_line_modifier(rest, stmt)
}

/// Whether `stmt` is `my ($a, $b) := ...`.
// Cost: O(1).
fn binds_a_list(stmt: &Stmt) -> bool {
    use crate::ast::parsed::ParsedStmt;
    matches!(stmt, Stmt::Ast(node) if matches!(
        node.as_ref(),
        ParsedStmt::SignatureDecl(decl) if decl.init.as_ref().is_some_and(|init| init.is_binding)
    ))
}

/// A phaser without the modifier after it, and whether it was written over a
/// statement rather than a block.
///
/// `BEGIN { ... } for ^3`: a statement modifier after a block-form phaser
/// governs only the statement's value (the phaser's result), so its topic or
/// condition still runs, while the phaser is installed unconditionally and
/// runs as it always does -- a `BEGIN` once at compile time, a `FIRST` once
/// per loop, a `LEAVE` on every exit, whatever the modifier says (#18148).
/// The modifier lowering keeps the phaser beside the modifier over an empty
/// statement. A bare-form phaser's statement already took its own modifier
/// (`BEGIN say "x" for ^2`).
fn unmodified_phaser(input: &str, as_term: bool) -> PResult<'_, (bool, Stmt)> {
    // `DOC BEGIN`/`DOC CHECK`/`DOC INIT`: a statement prefix over a phaser
    // that only `--doc` runs.
    if let Some(r) = keyword("DOC", input) {
        let (r, _) = ws1(r)?;
        let (r, (bare, phaser)) =
            super::begin_at_parse::with_doc_phaser_parse(|| unmodified_phaser(r, as_term))?;
        if !matches!(
            phaser,
            Stmt::Phaser {
                kind: PhaserKind::Begin | PhaserKind::Check | PhaserKind::Init,
                ..
            }
        ) {
            return Err(PError::expected("DOC BEGIN, DOC CHECK or DOC INIT"));
        }
        return Ok((r, (bare, Stmt::DocPhaser(Box::new(phaser)))));
    }
    let (rest, kind) = if let Some(r) = keyword("BEGIN", input) {
        (r, PhaserKind::Begin)
    } else if let Some(r) = keyword("CHECK", input) {
        (r, PhaserKind::Check)
    } else if let Some(r) = keyword("INIT", input) {
        (r, PhaserKind::Init)
    } else if let Some(r) = keyword("END", input) {
        (r, PhaserKind::End)
    } else if let Some(r) = keyword("ENTER", input) {
        (r, PhaserKind::Enter)
    } else if let Some(r) = keyword("LEAVE", input) {
        (r, PhaserKind::Leave)
    } else if let Some(r) = keyword("KEEP", input) {
        (r, PhaserKind::Keep)
    } else if let Some(r) = keyword("UNDO", input) {
        (r, PhaserKind::Undo)
    } else if let Some(r) = keyword("FIRST", input) {
        (r, PhaserKind::First)
    } else if let Some(r) = keyword("NEXT", input) {
        (r, PhaserKind::Next)
    } else if let Some(r) = keyword("LAST", input) {
        (r, PhaserKind::Last)
    } else if let Some(r) = keyword("PRE", input) {
        (r, PhaserKind::Pre)
    } else if let Some(r) = keyword("POST", input) {
        (r, PhaserKind::Post)
    } else if let Some(r) = keyword("QUIT", input) {
        (r, PhaserKind::Quit)
    } else if let Some(r) = keyword("CLOSE", input) {
        (r, PhaserKind::Close)
    } else if let Some(r) = keyword("TEMP", input) {
        // `TEMP { ... }` is the temporization phaser. It is NYI in Rakudo: the
        // block is parsed but its body is never executed (and no restoration is
        // performed), so `TEMP {{ $x = $y }}` is effectively a no-op. Match that
        // behavior — consume the block and emit nothing — rather than running the
        // block inline (which `BareWord("TEMP")` + a bare `{ ... }` block would
        // do, wrongly executing the body).
        if r.starts_with('(') {
            // `TEMP(...)` is a call, not the phaser — see the `(`-check below.
            return Err(PError::expected("phaser keyword"));
        }
        let (r, _) = ws(r)?;
        let bare = !r.starts_with('{');
        let (r, _body) = if !bare {
            block(r)?
        } else {
            let (r, s) = statement(r)?;
            (r, vec![s])
        };
        return Ok((r, (bare, Stmt::Block(Vec::new()))));
    } else {
        return Err(PError::expected("phaser keyword"));
    };
    // `POST($x)` — the keyword immediately followed by `(`, with no space — is a
    // call to a routine of that name, not a phaser. Raku decides on the space:
    // `BEGIN (1+2)` is the phaser over a parenthesised statement, `BEGIN(1+2)`
    // is an (undeclared) call. HTTP::Request::Common's exported `POST`/`PUT`
    // subs recurse as `POST($uri, ...)`, which mutsu swallowed as a POST phaser
    // — the routine silently returned Nil.
    if rest.starts_with('(') {
        return Err(PError::expected("phaser keyword"));
    }
    crate::parser::primary::ident::lone_keyword::refuse_glued(
        &input[..input.len() - rest.len()],
        rest,
    )?;
    let (rest, _) = if kind == PhaserKind::Quit {
        (block_of_keyword(input, rest)?, ())
    } else {
        ws(rest)?
    };
    // `X::Phaser::PrePost.condition` is the *verbatim source text* of the
    // phaser's argument — the block with its braces (`{ $x ~~ Int }`), or the
    // bare statement of the `PRE 0` form, exactly as written across however
    // many lines. No deparse of the AST can reproduce that, so the slice is
    // taken here, where the source is still in hand.
    let condition_src = rest;
    let bare = !rest.starts_with('{');
    let brace = rest;
    let (rest, body) = if rest.starts_with('{') {
        let (after, body) = block(rest)?;
        // `INIT { 1 } andthen 2`, `BEGIN { 1 } == 1`: the phaser is the
        // infix's left operand, which the expression statement reads (#22962,
        // #23182). Decided before a `BEGIN` runs, which must happen once.
        if !as_term && block_is_operand(after) {
            return Err(PError::expected("statement (phaser is an infix operand)"));
        }
        (after, body)
    } else {
        let (r, s) = statement(rest)?;
        if matches!(kind, PhaserKind::First | PhaserKind::Post) && binds_a_list(&s) {
            let phaser = input[..input.len() - rest.len()].trim_end();
            return Err(PError::fatal_at(
                format!(
                    "X::Comp::AdHoc: Cannot bind a list of variables in a {phaser} statement, \
                     only in a {phaser} block"
                ),
                input,
            ));
        }
        // A statement-form LOOP phaser shares the enclosing block's lexical
        // scope: `NEXT (state $best) max= $_;` declares `$best` in the loop
        // body, visible to a `LAST` in the same block (advent2012-day15.t).
        // The phaser's `bare` field says so; `expand_loop_phasers` splices
        // the statement inline instead of wrapping it in a scoped Block.
        (r, vec![s])
    };
    // `BEGIN $*RAKU.version` (and `$*PERL.version`) is a compile-time constant
    // equal to the language version of the current compilation unit. The parser
    // knows the active `use v6.X` version, so fold it to a Version literal here.
    // BEGIN of a pure constant has no side effects, so the phaser wrapper is
    // dropped — the value flows through directly (e.g. as a sub's return value).
    if kind == PhaserKind::Begin
        && body.len() == 1
        && let Stmt::Expr(e) = &body[0]
        && let Some(v) = fold_compile_time_version(e)
    {
        return Ok((rest, (bare, Stmt::Expr(Expr::Literal(v)))));
    }
    if kind == PhaserKind::Begin {
        crate::parser::heredoc_timing::check_begin(input, rest, &body)?;
    }
    // A unit-level `BEGIN` may run now, as on rakudo (ADR-17558 slice 5).
    let mut ran_left = None;
    if kind == PhaserKind::Begin {
        let at = crate::parser::primary::unit_offset_of(brace);
        let run = || super::begin_at_parse::run_unit_begin_at(&body, bare, at);
        match super::begin_at_parse::at_line_of(input, run) {
            super::begin_at_parse::UnitBegin::Ran(replay) if replay.is_empty() => {
                return Ok((rest, (bare, Stmt::Block(Vec::new()))));
            }
            // What it left in the unit's variables, for the prologue to write
            // into them at this position (ADR-17558 §7.17).
            super::begin_at_parse::UnitBegin::Ran(replay) => {
                let replay = Stmt::Phaser {
                    spans: None,
                    kind: PhaserKind::Begin,
                    body: replay,
                    condition: None,
                    end_index: None,
                    bare: false,
                    scope: 0,
                };
                return Ok((rest, (bare, replay)));
            }
            // A module's that a cache hit would not replay keeps its body
            // beside the replay (ADR-21056 A2).
            super::begin_at_parse::UnitBegin::RanReplayUnsafe(replay) => {
                let phaser = Stmt::Phaser {
                    spans: None,
                    kind: PhaserKind::Begin,
                    body: vec![Stmt::BeginRanAtParse {
                        body: body.clone(),
                        replay: Some(replay),
                    }],
                    condition: None,
                    end_index: None,
                    bare,
                    scope: 0,
                };
                return Ok((rest, (bare, phaser)));
            }
            // A bare `BEGIN my $x = ...` stays the unit's declaration.
            super::begin_at_parse::UnitBegin::Declared(decl) => {
                return Ok((rest, (bare, *decl)));
            }
            // A `Str.AST` unit keeps it, marked as run (ADR-18342 D3).
            super::begin_at_parse::UnitBegin::RanKept(left, value) => {
                ran_left = Some((left, value))
            }
            super::begin_at_parse::UnitBegin::Failed(message) => {
                return Err(PError::fatal_at(message, input));
            }
            super::begin_at_parse::UnitBegin::Kept => {}
        }
    }
    let condition = matches!(kind, PhaserKind::Pre | PhaserKind::Post).then(|| {
        let consumed = condition_src.len() - rest.len();
        crate::symbol::Symbol::intern(&condition_src[..consumed])
    });
    // rakudo installs an END when the compiler walks past its declaration, so
    // the number it gets here — a strictly source-order counter — is what
    // orders it against the compunit's other ENDs at exit.
    // A module's ENDs are ordered by load order, never by this source index,
    // and a cached module AST does not carry it; a cacheable module parse
    // leaves it unset too, so a fresh parse and a cache hit compile alike
    // (ADR-11756 §2.3).
    let end_index = (matches!(kind, PhaserKind::End) && !crate::anon_names::in_content_unit())
        .then(crate::ast::next_end_phaser_index);
    // Where its block was written (ADR-10723 Stage 2).
    let spans = (!bare).then(|| {
        Box::new(crate::parser::stmt::control::parsed_block::block_spans(
            brace, brace, rest, &body,
        ))
    });
    let phaser = Stmt::Phaser {
        spans,
        kind,
        body,
        condition,
        end_index,
        bare,
        scope: 0,
    };
    let phaser = match ran_left {
        Some((left, value)) => Stmt::BeginRan {
            begin: Box::new(phaser),
            left,
            value,
        },
        None => phaser,
    };
    Ok((rest, (bare, phaser)))
}

/// Fold `$*RAKU.version` / `$*PERL.version` to a Version literal of the current
/// compilation unit's language version. These reflect the `use v6.X` pragma in
/// effect and are constant per compunit.
fn fold_compile_time_version(expr: &Expr) -> Option<crate::ast::Literal> {
    let Expr::MethodCall {
        target, name, args, ..
    } = expr
    else {
        return None;
    };
    if !args.is_empty() || name.resolve() != "version" {
        return None;
    }
    let Expr::Var(v) = &**target else {
        return None;
    };
    if v != "*RAKU" && v != "*PERL" {
        return None;
    }
    Some(crate::ast::Literal::version(&current_language_version()))
}

/// Built-in infix operators, spelled as a word, that can never begin a new
/// Raku statement — so finding one immediately after a statement-leading
/// `{ ... }` means the block is that operator's left operand, not a complete
/// bare-block statement (`{ ... } or die`, `{ ... } eq $x`). Restricted to
/// words `expression()`'s speculative custom-infix match already refuses to
/// treat as an ad-hoc operator (`is_reserved_infix_word`) — an ordinary call
/// name like `say` is NOT here, so a bare block followed by one on the same
/// line (`{ $x++; } say $x;`) still parses as two statements. `andthen`,
/// `orelse` and `notandthen` are genuine operators too but are not in that
/// reserved list (their own dedicated parser runs before the speculative
/// match would ever see them), so they are added explicitly.
const BUILTIN_INFIX_WORDS: &[&str] = &[
    "and",
    "or",
    "xor",
    "andthen",
    "orelse",
    "notandthen",
    "min",
    "max",
    "cmp",
    "coll",
    "unicmp",
    "leg",
    "eq",
    "ne",
    "lt",
    "gt",
    "le",
    "ge",
    "eqv",
    "ff",
    "fff",
    "after",
    "before",
    "gcd",
    "lcm",
    "x",
    "xx",
    "o",
];

/// True when `input` begins, at this exact position, with an infix operator —
/// either one of the built-in word forms above or a user-declared custom
/// infix (symbol or word form). Used by `block_stmt` to detect that a leading
/// `{ ... }` is really the left operand of a following operator
/// (`{ $x--; } zork 25;`, where `infix:<zork>` takes a `&closure` first
/// parameter, or `{ ... } or die`) rather than a complete bare-block
/// statement.
fn starts_with_infix_operand_marker(input: &str) -> bool {
    if match_user_declared_infix_symbol_op(input).is_some() {
        return true;
    }
    if BUILTIN_INFIX_WORDS
        .iter()
        .any(|kw| keyword(kw, input).is_some())
    {
        return true;
    }
    let first = match input.chars().next() {
        Some(c) if c.is_alphabetic() || c == '_' => c,
        _ => return false,
    };
    let mut end = first.len_utf8();
    for ch in input[end..].chars() {
        if ch.is_alphanumeric() || ch == '_' || ch == '-' {
            end += ch.len_utf8();
        } else {
            break;
        }
    }
    is_user_defined_infix(&input[..end])
}

/// Whether the `}` before `rest` closes the first operand of a longer
/// expression on the same line rather than a statement: an infix (`{ $_ } == 1`,
/// `{ 1 }, { 2 }`,
/// `BEGIN { 1 } // 2`, `{ $_ } ?? 1 !! 2`, `{ $_ } Z 1`) or a postfix glued to it
/// (`{ 1 }[0]`, `{ 1 }».abs`).
// Cost: O(k), k = the infixes in scope.
pub(in crate::parser::stmt) fn block_is_operand(rest: &str) -> bool {
    // Unspace glues what follows it.
    let glued = crate::parser::helpers::consume_unspace(rest);
    if glued.starts_with(['[', '{', '(', '\u{00AB}', '\u{00BB}'])
        || glued.starts_with(">>.")
        || crate::parser::expr::parse_superscript_exp(glued).is_some()
        || (glued.starts_with('i') && keyword("i", glued).is_some())
        || (glued.len() < rest.len() && (glued.starts_with("++") || glued.starts_with("--")))
    {
        return true;
    }
    let r = glued.trim_start_matches([' ', '\t']);
    starts_with_infix_operand_marker(r)
        || r.starts_with("??")
        || keyword("X", r).is_some()
        || keyword("Z", r).is_some()
        || keyword("but", r).is_some()
        || keyword("does", r).is_some()
        || (r.starts_with('.') && !r.starts_with(".."))
        // `{ 1 } = 3` is refused when it runs.
        || (r.starts_with('=') && !r.starts_with("=>"))
        || crate::core_infix_names::longest_core_symbolic_infix(r).is_some()
}

/// Parse a block statement: { ... }
/// If the block is followed by `.method(...)`, treat it as a block expression
/// with postfix operators (e.g. `{ $^a }.assuming(123)()`).
pub fn block_stmt(input: &str) -> PResult<'_, Stmt> {
    // The onlystar term `{*}` is an expression (a dispatch call), not a bare
    // block: leave it to the expression statement (#10746).
    if input.starts_with("{*}") {
        return Err(PError::expected("statement ({*} is a term)"));
    }
    // Try to parse as a hash expression first (e.g. `{:a(4)}`, `{a => 1}`)
    // A composer with a non-pair element (`{ a => 1, ($x ?? (b => 2) !!
    // Empty) }`) comes back as a `HashComposer` contextualizer rather than an
    // `Expr::Hash`; it is still a hash, not a block (MCP's `initialize`
    // response).
    if let Ok((rest, hash_expr)) = crate::parser::primary::misc::block_or_hash_expr(input)
        && (matches!(hash_expr, Expr::Hash(..))
            || matches!(
                hash_expr,
                Expr::Contextualizer {
                    kind: crate::ast::ContextKind::HashComposer,
                    ..
                }
            ))
    {
        // A statement-leading hash literal may carry postfix operators
        // (`{a => 1}.keys`, `{a => 1}<b>`, `{a => 1}.map(...)`). Without this the
        // hash terminated the statement and a following `.keys` was mis-parsed as
        // a new `$_.keys` statement. `postfix_expr_continue` is a no-op when no
        // postfix follows, so a bare `{a => 1}` statement is unchanged.
        let (rest, expr) = crate::parser::expr::postfix_expr_continue(rest, hash_expr)?;
        // A comma or an infix operator on the same line makes the hash the
        // first operand of a longer expression (`{a => 1}, {b => 2}` as a
        // routine's last statement is a two-element list), so leave the whole
        // statement to `simple::expr_stmt`, which parses the hash as a term.
        // Stopping here split it into two statements and dropped the first.
        let (r_ws, _) = ws(rest)?;
        let ws_before_next = &rest[..rest.len() - r_ws.len()];
        // A symbolic infix counts too (`{ a => 1 }{$t} // 0`): a hash is a
        // term, so anything on its line but a statement end or a modifier
        // continues the expression, as after a called block below.
        if !ws_before_next.contains('\n')
            && (r_ws.starts_with(',')
                || starts_with_infix_operand_marker(r_ws)
                || (!r_ws.is_empty()
                    && !r_ws.starts_with([';', '}', ')'])
                    && !is_stmt_modifier_keyword(r_ws)))
        {
            return Err(PError::expected("statement (hash is an operand)"));
        }
        return parse_statement_modifier(rest, Stmt::Expr(expr));
    }
    let (rest, block) = crate::parser::stmt::control::parsed_block(
        input,
        input,
        crate::ast::parsed::BlockParams::None,
    )?;
    let (r_ws, _) = ws(rest)?;
    // Check for postfix operators on the block:
    // - `.method(...)` after optional whitespace on the same line
    // - `()` immediately after the block (no newline between `}` and `(`)
    // A `}` at the end of its line ends the statement, so a `.method` on the
    // next line is a new statement calling the method on `$_`
    // (`{ ... }\n.return with $no`), not a call on the block.
    // Unspace glues a method call to the block, across a line break too.
    let glued = crate::parser::helpers::consume_unspace(rest);
    let unspaced = glued.len() < rest.len();
    let after_block = if unspaced { glued } else { r_ws };
    let has_postfix_dot = after_block.starts_with('.')
        && !after_block.starts_with("..")
        && (unspaced || !rest[..rest.len() - r_ws.len()].contains('\n'));
    let has_immediate_call = rest.starts_with('(')
        || (rest.starts_with([' ', '\t'])
            && rest.trim_start_matches([' ', '\t']).starts_with('(')
            && !rest.contains('\n'));
    if has_postfix_dot || has_immediate_call {
        // A block literal, so it compiles as a closure value, not inline code.
        // Handles `{ ... }.method(...)` and `{ ... }()` (immediate closure call).
        let block_expr = crate::ast::make_anon_sub(block.body);
        let (rest, expr) = crate::parser::expr::postfix_expr_continue(rest, block_expr)?;
        // Anything but a statement end or modifier on the same line continues
        // the expression (`{ 42 }() orelse ...`): the call result is an infix
        // operand. Let `simple::expr_stmt` parse the whole expression rather
        // than stopping here and leaving the operator as a stray statement
        // (#10257).
        let (after_ws, _) = ws(rest)?;
        if !rest[..rest.len() - after_ws.len()].contains('\n')
            && !after_ws.is_empty()
            && !after_ws.starts_with([';', '}', ')', ','])
            && !is_stmt_modifier_keyword(after_ws)
        {
            return Err(PError::expected(
                "statement (block call is an infix operand)",
            ));
        }
        return parse_statement_modifier(rest, Stmt::Expr(expr));
    }
    // An infix operator immediately follows, on the same line: `{ ... }` is
    // the operator's left operand, not a complete statement. Fail this parse
    // so `statement()` falls through to `simple::expr_stmt`, which re-parses
    // `{ ... }` as a term via `block_or_hash_expr` and continues into the
    // infix expression.
    if block_is_operand(rest) {
        return Err(PError::expected("statement (block is an infix operand)"));
    }
    // Without a statement modifier the block is a statement of its own, built
    // in its RakuAST shape (ADR-10723 Stage 2).
    let (after, stmt) = parse_statement_modifier(rest, Stmt::Block(Vec::new()))?;
    if matches!(&stmt, Stmt::Block(body) if body.is_empty()) {
        let stmt =
            crate::parser::stmt::control::finish(crate::ast::parsed::ParsedStmt::BareBlock(block))
                .map_err(PError::from_runtime)?;
        return Ok((after, stmt));
    }
    parse_statement_modifier(rest, Stmt::Block(block.body))
}

/// Known function names that get Stmt::Call treatment at statement level.
/// Test/Test::Util functions are NOT listed here — they are registered dynamically
/// via `register_module_exports()` when `use Test` / `use Test::Util` is parsed.
pub const KNOWN_CALLS: &[&str] = &[
    "dd", "exit", "proceed", "succeed", "done", "emit", "push", "pop", "shift", "unshift",
    "append", "prepend", "elems", "chars", "defined", "warn", "leave", "EVAL", "EVALFILE",
];

/// Check if a name is a known statement-level function call.
pub fn is_known_call(name: &str) -> bool {
    // Keywords must never be treated as function calls, even if a module
    // accidentally registers them as imported functions (e.g. via regex
    // fallback scanning of string literals in source).
    if crate::parser::primary::ident::is_keyword(name) {
        return false;
    }
    KNOWN_CALLS.contains(&name) || is_imported_function(name)
}

/// Return true when parsing this known call as a standalone statement would
/// truncate a larger expression (e.g. `defined($x) ?? 1 !! 2`).
fn known_call_is_expression_prefix(input: &str, rest_after_call: &str) -> bool {
    let Ok((rest_after_call, _)) = ws(rest_after_call) else {
        return false;
    };
    if rest_after_call.is_empty()
        || rest_after_call.starts_with(';')
        || rest_after_call.starts_with('}')
    {
        return false;
    }
    if is_stmt_modifier_keyword(rest_after_call) {
        return false;
    }
    // `f(1), g() if $c`: a comma after the (parenthesised) call makes the call
    // the first item of a list expression, so the statement modifier governs
    // the whole list rather than only the trailing item. `expression` does not
    // consume the comma, so it is checked here.
    if rest_after_call.starts_with(',') {
        return true;
    }
    if let Ok((expr_rest, _)) = expression(input) {
        return expr_rest.len() < rest_after_call.len();
    }
    false
}

/// Parse a known function call as statement.
pub fn known_call_stmt(input: &str) -> PResult<'_, Stmt> {
    let (rest, name) = ident(input)?;
    // A slang's `identifier` / `name` token (Slangify's Piersing fixture) reads
    // the name BEFORE the known-call lookup below, so a user sub shadowing a
    // known/imported name with a longer name of its own (`sub pass?(|c) {...}`)
    // is not mistaken for a call to the shorter builtin (`pass`) with the `?`
    // left dangling for the argument parser to misinterpret.
    let mut name = name;
    let rest = super::extend_slang_name(super::NameSite::Term, input, &mut name, rest)?;
    if !is_known_call(&name) {
        return Err(PError::expected("known function call"));
    }
    // A sigilless term in scope (`sub g(\dimension) { dimension }`, `my \x`)
    // names the term, not an imported routine of the same name: only
    // `name(...)` calls the routine, so this statement is an expression.
    if !rest.starts_with('(')
        && match_user_declared_term_symbol(input)
            .is_some_and(|(term, len, callable)| !callable && len == name.len() && term == name)
    {
        return Err(PError::expected("known function call"));
    }
    let had_ws = rest.starts_with(' ') || rest.starts_with('\t') || rest.starts_with('\n');
    // A `<` glued to the name is a key subscript on the call result
    // (`T<cpu>` is `T()<cpu>`), left to the expression parser.
    if !had_ws && rest.starts_with('<') && !rest.starts_with("<=") && !rest.starts_with("<<") {
        return Err(PError::expected("known function call"));
    }
    if matches!(name.as_str(), "proceed" | "succeed") {
        refuse_spaced_comma(rest)?;
    }
    let (rest, _) = ws(rest)?;
    if name == "int" && had_ws && !is_user_declared_sub("int") {
        return Err(PError::expected("known function call"));
    }

    // Special handling for proceed/succeed with no args
    // `proceed |c` / `succeed |c`: the slipped argument list of the call form.
    if matches!(name.as_str(), "proceed" | "succeed")
        && rest.starts_with('|')
        && let (after, Some(slip)) = crate::parser::primary::ident::control_flow_slip_args(rest)?
    {
        let flow = if name == "proceed" {
            Stmt::Proceed
        } else {
            Stmt::Succeed
        };
        let stmt = crate::parser::primary::ident::slipped_control_stmt(&name, slip, flow);
        return parse_statement_modifier(after, stmt);
    }
    // A bare `proceed` / `succeed` takes a statement modifier like any other
    // statement (`proceed unless .done;`, Spit's `Spit::Repo`).
    if name == "proceed" && !is_user_declared_sub("proceed") {
        return parse_statement_modifier(rest, Stmt::Proceed);
    }
    if name == "succeed" {
        // `succeed EXPR` should call the builtin function with payload;
        // only bare `succeed` maps to the control-flow statement form.
        if rest.is_empty() || rest.starts_with(';') || is_stmt_modifier_keyword(rest) {
            return parse_statement_modifier(rest, Stmt::Succeed);
        }
    }
    // A lexical `&done` (a `my &done`, or a `&done`/`:&done` Callable param —
    // see the `any_callable_param` registration in sub_decl.rs) shadows the
    // `done` control-flow keyword, just like any other declared name shadows
    // a builtin. Only take the react/supply-completion reading when no such
    // declaration is in scope. See
    // todo/tickets/code-lexical-does-not-shadow-a-builtin.md.
    if name == "done" && !is_user_declared_sub("done") {
        // `done()` is the explicit call form (it takes no payload). Consume the
        // empty argument list so a trailing statement modifier applies to the
        // whole `done`, not to a stray `()` term: `done() if $_ == 3` must parse
        // as `(done()) if $_ == 3`, not `done; () if $_ == 3`.
        let rest = if !had_ws && rest.starts_with('(') {
            let after = skip_balanced_parens(rest);
            let (after, _) = ws(after)?;
            after
        } else {
            rest
        };
        // `done VALUE` is shorthand for `emit VALUE; done`. Keep the payload
        // as a separate statement so supply's existing lowering can rewrite
        // both operations to the current emitter. Parenthesised `done()` is
        // deliberately still the no-payload control-flow form above.
        if had_ws
            && !rest.is_empty()
            && !rest.starts_with(';')
            && !rest.starts_with('}')
            && !is_stmt_modifier_keyword(rest)
        {
            let (rest, value) =
                crate::parser::stmt::assign::parse_comma_or_expr_no_word_logical(rest)?;
            return parse_statement_modifier(
                rest,
                crate::parser::stmt::control::parsed_block::finish_total(
                    crate::ast::parsed::ParsedStmt::DoneValue(value),
                ),
            );
        }
        // Support statement modifiers like `done if $v >= 2`
        return parse_statement_modifier(rest, Stmt::ReactDone);
    }

    // A parenthesised call (`foo(...)`) whose result is immediately followed by a
    // postfix method chain or subscript (`foo(...).bar`, `foo(...)[0]`) is an
    // *expression*, not a statement-level call: parsing it here would drop the
    // postfix (e.g. `make-temp-file(:content($_)).open` losing `.open`). Bail so
    // the expression-statement parser handles the whole postfix chain.
    let is_paren_call = !had_ws && rest.starts_with('(');
    if is_paren_call {
        let after_call = skip_balanced_parens(rest);
        let after_call = after_call.trim_start();
        if (after_call.starts_with('.') && !after_call.starts_with(".."))
            || after_call.starts_with('[')
        {
            return Err(PError::expected("known function call"));
        }
    }

    // A bare zero-arg call immediately followed (no whitespace) by a postfix
    // method chain or subscript (`make-temp-file.open(:w)`, `make-temp-file[0]`)
    // is `make-temp-file().open(:w)` — an *expression*, not a topic-method-call
    // listop argument. Without this bail, `parse_stmt_call_args` below greedily
    // parses the leading `.open(...)` as `$_.open(...)` and feeds it as an
    // argument (`make-temp-file($_.open(:w))`). Raku requires whitespace between a
    // listop name and a `.method` topic argument, so only bail when the dot
    // abuts the name. Let the expression-statement parser own the postfix chain.
    if !had_ws && ((rest.starts_with('.') && !rest.starts_with("..")) || rest.starts_with('[')) {
        return Err(PError::expected("known function call"));
    }

    // In Raku, `foo(args)` (no space) = paren call, but `foo (expr)` (space) = listop call.
    // When there was whitespace before `(`, treat `(` as expression grouping, not call parens.
    // Under the slang spaced-call mode (ADR-0026, Slang::Tuxic's
    // `term:sym<identifier>` override) `is ($a, $b, $desc)` IS a paren call:
    // the parenthesized contents bind as the argument list.
    let spaced_paren_call =
        had_ws && rest.starts_with('(') && crate::parser::stmt::simple::slang_spaced_call();
    // `foo(1)` / `foo()` spell their parentheses; `foo 1`, `foo (1)` and a bare
    // `foo` do not (raku's `Call::Name::WithoutParentheses`).
    let listop = !(rest.starts_with('(') && (!had_ws || spaced_paren_call));
    let (rest, args) = if had_ws && !spaced_paren_call {
        parse_stmt_call_args_no_paren(rest).map_err(|err| PError {
            messages: merge_expected_messages("expected known call arguments", &err.messages),
            remaining_len: err.remaining_len.or(Some(rest.len())),
            exception: err.exception,
        })?
    } else {
        parse_stmt_call_args_paren(rest).map_err(|err| PError {
            messages: merge_expected_messages("expected known call arguments", &err.messages),
            remaining_len: err.remaining_len.or(Some(rest.len())),
            exception: err.exception,
        })?
    };
    let mut args = args;
    // Test assertion calls (e.g. `is [1], [1], 'desc'`) can start with bracketed
    // arguments and be mistaken for an expression prefix. Keep them as calls —
    // unless the arguments were parenthesized, which delimits them: then
    // `nok($x) xx 2` (Terminal::LineEditor) is an expression like any other.
    if (!is_test_assertion_callable(&name) || is_paren_call)
        && (KNOWN_CALLS.contains(&name.as_str()) || is_imported_function(&name))
        && known_call_is_expression_prefix(input, rest)
    {
        // A known/imported call that is the left operand of a larger expression
        // (`has-interp($s) ?? A !! B`, `foo($x) ~~ Bool`, `bar() && baz`) must be
        // parsed by the expression-statement parser, not truncated to a bare
        // statement call here. Imported functions were previously excluded, so a
        // trailing ternary/`~~`/`&&` after an imported call was dropped.
        return Err(PError::expected("known function call"));
    }
    if is_test_assertion_callable(&name) {
        args.push(crate::ast::CallArg::Named {
            name: "__mutsu_test_callsite_line".to_string(),
            value: Some(Expr::Literal(crate::ast::Literal::int(
                crate::parser::primary::current_line_number(input),
            ))),
            form: Default::default(),
        });
    }
    // A trailing low-precedence word infix (`ok(...) or say "NO"`) means the
    // call is the LEFT OPERAND of a larger expression — this statement-level
    // parse would silently drop the ` or ...` tail (it is not a statement
    // modifier). Bail to the expression-statement parser, which builds the
    // full Binary.
    {
        let (after_ws, _) = ws(rest)?;
        if ["or", "and", "andthen", "orelse", "notandthen"]
            .iter()
            .any(|kw| keyword(kw, after_ws).is_some())
        {
            return Err(PError::expected("known function call"));
        }
    }
    if listop && args.is_empty() {
        let expr = crate::parser::primary::ident::export_term_or_call(
            &name,
            Expr::Call {
                name: Symbol::intern(&name),
                args: Vec::new(),
                listop: true,
            },
        );
        if matches!(expr, Expr::ExportTermOrCall { .. }) {
            return parse_statement_modifier(rest, Stmt::Expr(expr));
        }
    }
    let shadows_listop = matches!(
        name.as_str(),
        "push" | "pop" | "shift" | "unshift" | "append" | "prepend" | "splice"
    ) && (is_imported_function(&name) || is_user_declared_sub(&name));
    let stmt = if shadows_listop
        && args
            .iter()
            .all(|arg| matches!(arg, crate::ast::CallArg::Positional(_)))
    {
        Stmt::Expr(Expr::UserRoutineCall {
            name: Symbol::intern(&name),
            listop,
            args: args
                .into_iter()
                .filter_map(|arg| match arg {
                    crate::ast::CallArg::Positional(expr) => Some(expr),
                    _ => None,
                })
                .collect(),
        })
    } else {
        Stmt::Call {
            name: Symbol::intern(&name),
            args,
            listop,
        }
    };
    parse_statement_modifier(rest, stmt)
}
