use super::adverb::{
    scan_subscript_adverbs, subscript_adverbs_expr, supports_postfix_call_adverbs,
};
use super::call_method::{
    ParsedBracketIndex, QuotedMethodName, append_call_arg, auto_invoke_bareword_method_target,
    is_postfix_operator_boundary, parse_bracket_indices_inner, parse_called_quoted_method_name,
    parse_custom_postfix_operator, parse_prefix_as_postfix, parse_private_method_name,
    parse_quoted_method_name,
};
use super::dot_assign::{
    atomic_elem_update, atomic_operator_call, atomic_var_name, parse_dot_assign,
};
use super::helpers::{
    colonpair_adverb_follows, extract_negative_literal, extract_range_negative_end,
    is_angle_subscript_key_char, make_negative_subscript_error, postfix_may_be_declared,
    reject_modified_non_identifier, reject_mop_macro_misuse, reject_undeclared_postfix,
};
use crate::ast::{Expr, HyperSliceAdverb, Stmt};
use crate::parser::expr::operators::{
    PrefixUnaryOp, parse_postfix_update_op, parse_prefix_unary_op,
};
use crate::parser::expr::{expression, expression_no_sequence, listop_arg_expr_list_infix};
use crate::parser::helpers::{consume_unspace, is_ident_char, split_angle_words, ws};
use crate::parser::parse_result::{PError, PResult, parse_char, take_while1};
use crate::parser::primary::ident::predicates::next_is_bareword_fat_arrow_pair;
use crate::parser::primary::{colonpair_expr, parse_block_body, parse_call_arg_list, primary};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

thread_local! {
    /// The precedence level of the user-defined *prefix* operator whose operand is
    /// currently being parsed, if any.
    ///
    /// A user-defined postfix normally binds to the term it follows, so the postfix loop
    /// consumes it right there. The one exception is a postfix declared `is looser(...)`
    /// than a prefix that is still waiting for its operand: `'foo1'3'bar1'` must be
    /// `('foo1' 3)'bar1'`, so the postfix has to be left for the prefix branch to apply
    /// after it has built its call. This records that pending prefix so the postfix loop
    /// can tell the two situations apart — without it, the loop skipped *every*
    /// precedence-annotated postfix, and a plain term (`4.7k`) then found no one to
    /// consume it at all.
    static PENDING_PREFIX_LEVEL: std::cell::Cell<Option<i32>> = const { std::cell::Cell::new(None) };
    /// The same for a BUILT-IN prefix (`-`, `+`, `!`, `~`, `?`, ...) waiting for
    /// its operand. Kept apart from [`PENDING_PREFIX_LEVEL`] because that one
    /// also moves trailing colonpair adverbs onto the prefix call, which a
    /// built-in `Unary` node cannot carry; this one only defers a user postfix
    /// declared looser than the prefix (`-1@` with
    /// `postfix:<@> is looser(&infix:<->)` is `(-1)@`, as in raku).
    static PENDING_BUILTIN_PREFIX_LEVEL: std::cell::Cell<Option<i32>> =
        const { std::cell::Cell::new(None) };
}

/// Run `f` while parsing the operand of a user-defined prefix operator at `level`.
fn with_pending_prefix_level<T>(level: Option<i32>, f: impl FnOnce() -> T) -> T {
    let saved = PENDING_PREFIX_LEVEL.with(|c| c.replace(level));
    let saved_builtin = PENDING_BUILTIN_PREFIX_LEVEL.with(|c| c.replace(None));
    let out = f();
    PENDING_PREFIX_LEVEL.with(|c| c.set(saved));
    PENDING_BUILTIN_PREFIX_LEVEL.with(|c| c.set(saved_builtin));
    out
}

/// Run `f` while parsing the operand of a built-in prefix operator.
fn with_pending_builtin_prefix_level<T>(f: impl FnOnce() -> T) -> T {
    let saved = PENDING_BUILTIN_PREFIX_LEVEL
        .with(|c| c.replace(Some(crate::parser::stmt::simple::PREC_PREFIX)));
    let out = f();
    PENDING_BUILTIN_PREFIX_LEVEL.with(|c| c.set(saved));
    out
}

/// Run `f` with no pending prefix context. Parens/brackets open a fresh
/// nesting context: a postfix or adverb inside them binds within the group,
/// never to a prefix operator waiting outside (`!($foo.bar() :adv)` adverbs
/// `.bar()`, not `prefix:<!>`).
pub fn without_pending_prefix<T>(f: impl FnOnce() -> T) -> T {
    with_pending_prefix_level(None, || {
        crate::parser::expr::precedence::brace_goal::with_comma_goal(false, f)
    })
}

/// Whether `r` starts with a colonpair that a call in front of it can take.
// Cost: O(1).
fn starts_adverb(r: &str) -> bool {
    r.starts_with(':') && !r.starts_with("::") && !r.starts_with(":(")
}

/// Whether `r`, what follows a method's name, starts with a colon that brings
/// arguments (`.m: 1`, `.m :key`), and not `::` or a bind (`$o.m := 3`, which
/// names no container). A signature (`.m:(3)`) is an adverb, which no call takes.
// Cost: O(1).
fn starts_colon_args(r: &str) -> bool {
    r.starts_with(':') && !r.starts_with("::") && !r.starts_with(":=") && !r.starts_with(":(")
}

/// `lazy(...)`: a parenthesis right after a prefix word makes it a call of a
/// routine of that name, which only a declaration of the user's provides
/// (#23324).
// Cost: O(1).
fn called_with_parens(input: &str, name: &str) -> bool {
    input[name.len()..].starts_with('(')
}

/// The operand of `not(...)` / `so(...)`, `input` starting at the parenthesis.
/// What the plain expression cannot read is read as a parenthesized term
/// (`so(@a[0, 1] := 1, 2)`). `None` for an argument list that is not one plain
/// argument (`so(1, 2)`, `so(|@a)`): it is an ordinary call's.
// Cost: O(n), n = length of the operand.
fn prefix_call_operand(input: &str) -> PResult<'_, Option<Expr>> {
    let (inner, _) = parse_char(input, '(')?;
    let (inner, _) = ws(inner)?;
    let plain = expression(inner).and_then(|(r, expr)| {
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ')')?;
        let is_slip = matches!(&expr, Expr::Unary { op, .. } if *op == TokenKind::Pipe);
        Ok((r, (!is_slip).then_some(expr)))
    });
    plain.or_else(|error| {
        let (r, expr) = crate::parser::primary::container::paren_expr(input).map_err(|_| error)?;
        let is_list = match &expr {
            Expr::Grouped(inner) => matches!(**inner, Expr::ArrayLiteral(_)),
            Expr::ArrayLiteral(_) => true,
            _ => false,
        };
        Ok((r, (!is_list).then_some(expr)))
    })
}

/// Parse the operand of a `lazy`/`eager`/`hyper` statement prefix: like
/// `return`'s `parse_comma_or_expr`, these bind looser than the comma
/// operator, so `lazy 3,4,5` must wrap the *entire* list `(3,4,5)` rather
/// than just the first term (which `expression_no_sequence` alone would
/// parse, leaving the trailing `,4,5` to be misread as siblings by whatever
/// list the prefix expression itself sits in).
fn parse_prefix_listop_operand(input: &str) -> PResult<'_, Expr> {
    // The sequence operators are looser than comma, so `lazy 1, 2 ... 100`
    // takes the WHOLE sequence as the operand (`lazy ((1, 2) ... 100)`), not
    // just the comma list of seeds.
    if let Some(result) = crate::parser::primary::try_parse_sequence_arg_list(input) {
        return result;
    }
    let (rest, first) = expression_no_sequence(input)?;
    let (r, _) = ws(rest)?;
    if !r.starts_with(',') || r.starts_with(",,") {
        return Ok((rest, first));
    }
    let (r, _) = parse_char(r, ',')?;
    let (r, _) = ws(r)?;
    if r.starts_with(';') || r.is_empty() || r.starts_with(['}', ')', ']']) {
        return Ok((r, Expr::ArrayLiteral(vec![first])));
    }
    let mut items = vec![first];
    let (mut r, second) = expression_no_sequence(r)?;
    items.push(second);
    loop {
        let (r2, _) = ws(r)?;
        if !r2.starts_with(',') {
            return Ok((r2, Expr::ArrayLiteral(items)));
        }
        let (r2, _) = parse_char(r2, ',')?;
        let (r2, _) = ws(r2)?;
        if r2.starts_with(';') || r2.is_empty() || r2.starts_with(['}', ')', ']']) {
            return Ok((r2, Expr::ArrayLiteral(items)));
        }
        let (r2, next) = expression_no_sequence(r2)?;
        items.push(next);
        r = r2;
    }
}

/// A run of two or more of the same prefix-ish character at the start of
/// `input`. `^` and `~` are each both a valid *prefix* operator and the first
/// half of an infix (`^^`/`~~`), which is exactly the ambiguity rakudo's
/// message describes. `!!` is not one — `!!1` is an ordinary double negation.
///
/// `?` joined this set once `Z??`/`X??`/`R??`/`S??` (an attempted meta-op over
/// the ternary) got their own `X::Syntax::CannotMeta` diagnosis
/// (`cannot_meta_ternary_error`, checked upstream of every place `Z`/`X`
/// falls back to a bare infix) — see
/// `news/2026-08/metaop-ternary-cannot-meta.md`. Before that, mutsu's metaop
/// scanner fell back to a *bare* `Z` for `Z??`, so the `??` arrived here
/// looking exactly like term position and claiming it broke
/// `roast/S03-operators/ternary.t`'s `Z??`/`X??` case. The same trap in
/// reverse is why `^^` was safe only since the scanner started taking
/// `Z^^`/`X^^`/`R^^` as single infix tokens.
///
/// `???` (the warn-flavoured yada stub) is the wrinkle unique to `?`: it is a
/// real term (rakudo greedily reads all three as the stub, e.g. `????1` is
/// `???` followed by a bogus postfix `?1`, NOT a duplicated prefix), so only a
/// run of *exactly* two `?` counts — unlike `^`/`~`, where any longer run
/// still claims a duplicated prefix.
///
/// Reports the first two characters even when the run is longer (for `^`/`~`):
/// rakudo's `prefixes` for `^^^1` is `"^^"`, not `"^^^"`.
fn duplicated_prefix_run(input: &str) -> Option<&str> {
    let first = input.chars().next()?;
    if first == '?' {
        let len = input.chars().take_while(|&c| c == '?').count();
        return (len == 2).then(|| &input[..2]);
    }
    if !matches!(first, '^' | '~') {
        return None;
    }
    let len = input.chars().take_while(|&c| c == first).count();
    // `^` and `~` are ASCII, so two of them are two bytes.
    (len >= 2).then(|| &input[..2])
}

/// Whether a user prefix operator at `level` binds tighter than `**` (declared
/// `is tighter(&infix:<**>)`), so its operand is a single term. The default
/// prefix level is a symbolic unary's, which is looser than `**`.
fn binds_tighter_than_power(level: i32) -> bool {
    level > crate::parser::stmt::simple::PREC_POWER
        && level != crate::parser::stmt::simple::PREC_PREFIX
}

pub(in crate::parser::expr) fn prefix_expr(input: &str) -> PResult<'_, Expr> {
    // Every built-in prefix below starts with a symbol or a letter, so before a
    // digit only a declared one can stand.
    if input.starts_with(|c: char| c.is_ascii_digit())
        && !crate::parser::expr::USER_PREFIX_STARTS.may_start(input)
    {
        return crate::parser::expr::precedence_meta_ops::power_expr(input);
    }
    // A loose `not`/`so` as the operand of a tighter infix keeps its own loose
    // operand, as in rakudo: `" not" xx not b(1)` is `" not" xx (not b(1))`,
    // and `3 + not 0 + 1` is `3 + (not (0 + 1))`.
    if crate::parser::expr::precedence::is_loose_not_or_so_prefix(input) {
        return crate::parser::expr::precedence::not_expr_mode(
            input,
            crate::parser::expr::operators::ExprMode::Full,
        );
    }
    // `^`, `~` and `?` are each both a prefix operator AND the first half of an
    // infix (`^^`/`~~`/`??`), so a doubled one in *term* position is ambiguous
    // and rakudo refuses it by name: `X::Syntax::DuplicatedPrefix`, carrying the
    // run in `prefixes` (roast/S03-operators/misc.t matches on it). Without this
    // mutsu happily read `^^5` as `^(^5)` — a different program.
    //
    // This only became safe once the metaop scanner claimed `Z^^`/`X^^`/`R^^`
    // as single infix tokens: while it took only the `Z`, the `^^` arrived here
    // in what looked like term position and this check rejected valid code
    // (`todo/tickets/duplicated-prefix-needs-metaop-aware-placement.md`). `??`
    // needed the same care in reverse: `Z??`/`X??`/`R??`/`S??` are caught by
    // `cannot_meta_ternary_error` inside the list-infix loop (as
    // `X::Syntax::CannotMeta`, since the ternary can't be metaopped at all)
    // BEFORE the meta letter is ever consumed as a bare `Z`/`X` infix — so a
    // lone `??` never reaches here looking like term position in the first
    // place, and `duplicated_prefix_run` below is free to claim it.
    if let Some(prefixes) = duplicated_prefix_run(input) {
        return Err(PError::from_typed(
            crate::ast::compile_error::CompileError::duplicated_prefix(prefixes),
        )
        .or_at(&input[prefixes.len()..]));
    }
    // A single `!` prefix in front of the run is still the same ambiguity, and
    // it cannot be resolved by recursing into `prefix_expr` on the tail:
    // `parse_prefix_unary_op` deliberately refuses to take the `!` of `!~~`
    // (so the infix `!~~` survives at infix position), which left
    // `555 ~~!~~ 666` -- rakudo's own `roast/S03-operators/misc.t` case --
    // reported as the generic parse-error blob. rakudo names the run itself
    // (`prefixes => "~~"`, not `"!~~"`), so report the tail.
    if let Some(after_bang) = input.strip_prefix('!')
        && !input.starts_with("!!")
        && let Some(prefixes) = duplicated_prefix_run(after_bang)
    {
        return Err(PError::from_typed(
            crate::ast::compile_error::CompileError::duplicated_prefix(prefixes),
        )
        .or_at(&after_bang[prefixes.len()..]));
    }
    if let Some(rest) = input.strip_prefix("++⚛") {
        let (rest, expr) = postfix_expr(rest)?;
        if let Some(call) = atomic_operator_call("prefix:<++⚛>", &expr) {
            return Ok((rest, call));
        }
        return Ok((
            rest,
            Expr::Unary {
                op: TokenKind::PlusPlus,
                expr: Box::new(expr),
                word: false,
            },
        ));
    }
    if let Some(rest) = input.strip_prefix("--⚛") {
        let (rest, expr) = postfix_expr(rest)?;
        if let Some(call) = atomic_operator_call("prefix:<--⚛>", &expr) {
            return Ok((rest, call));
        }
        return Ok((
            rest,
            Expr::Unary {
                op: TokenKind::MinusMinus,
                expr: Box::new(expr),
                word: false,
            },
        ));
    }
    if let Some(rest) = input.strip_prefix('⚛') {
        let (rest, expr) = postfix_expr(rest)?;
        if let Some(name) = atomic_var_name(&expr) {
            return Ok((rest, crate::ast::atomic_op::fetch_var(name)));
        }
        if let Some(call) = atomic_elem_update("atomic-fetch", &expr) {
            return Ok((rest, call));
        }
        return Ok((rest, expr));
    }

    if let Some(after_open) = input.strip_prefix('(')
        && let Some(end) = after_open.find(')')
    {
        let raw_op = &after_open[..end];
        let op = raw_op.trim();
        let after = &after_open[end + 1..];
        if !op.is_empty()
            && op == raw_op
            && op
                .chars()
                .all(|c| !c.is_whitespace() && !c.is_alphanumeric() && c != '_' && c != '\'')
            && !op.chars().any(|c| matches!(c, '$' | '@' | '%' | '&'))
            && !op
                .chars()
                .any(|c| matches!(c, '(' | ')' | '[' | ']' | '{' | '}' | '<' | '>' | '"'))
            && after.chars().next().is_some_and(char::is_whitespace)
            // The spelling alone does not make this a prefix operator: only a
            // declaration does. Without this check every punctuation-only
            // parenthesised term followed by a space was eaten as a call to an
            // operator nobody declared, so Raku's own `(*)` — a parenthesised
            // `Whatever` — failed to parse wherever a space followed it
            // (`method shape() { (*,) }`, issue #7988), and the failure was a
            // demand for the operand that `prefix:<(*)>` would have taken.
            && crate::parser::stmt::simple::is_user_declared_prefix_sub(&format!("({})", op))
        {
            let (after, _) = ws(after)?;
            let (after, arg) = prefix_expr(after)?;
            return Ok((
                after,
                Expr::Call {
                    name: Symbol::intern(&format!("prefix:<({})>", op)),
                    args: vec![arg],
                    listop: false,
                },
            ));
        }
    }

    // `->` is the pointy-lambda declarator, not the user-defined `-` prefix
    // operator followed by `>`.  A custom `prefix:<->` (Red::Operators is one
    // real example) must not consume the leading `-` before `primary` gets a
    // chance to parse the lambda.
    if !input.starts_with("->")
        && let Some((name, len)) = crate::parser::stmt::simple::match_user_declared_prefix_op(input)
    {
        let after_op = &input[len..];
        // If the text immediately after the operator is a hyper marker (<< or «),
        // fall through to the hyper prefix handler instead of treating as a regular call.
        let is_hyper = after_op.starts_with("<<") || after_op.starts_with('\u{00AB}');
        if is_hyper {
            // `√« @a`: the declared prefix applied to each element.
            let marker_len = if after_op.starts_with('\u{00AB}') {
                '\u{00AB}'.len_utf8()
            } else {
                2
            };
            let (rest, _) = ws(&after_op[marker_len..])?;
            let (rest, arg) = prefix_expr(rest)?;
            let symbol = &input[..len];
            return Ok((rest, crate::rakuast::hyper_prefix_expr(symbol, arg)));
        } else {
            let rest = after_op;
            let (rest, _) = ws(rest)?;
            // Check if this prefix has a custom precedence level
            let prec_level = crate::parser::stmt::simple::lookup_prefix_precedence(&name);
            let own_level = prec_level.unwrap_or(crate::parser::stmt::simple::PREC_PREFIX);
            // While the operand is being parsed, a postfix looser than this prefix must be
            // left alone -- it belongs to the whole prefix call, applied by the loop below.
            let (mut rest, arg) =
                with_pending_prefix_level(Some(own_level), || match prec_level {
                    Some(level) if level <= crate::parser::stmt::simple::PREC_ADDITIVE => {
                        // Looser than additive: grab everything up to additive level
                        crate::parser::expr::precedence::loose_prefix_operand(rest, level)
                    }
                    Some(level) if level <= crate::parser::stmt::simple::PREC_MULTIPLICATIVE => {
                        // Between additive and multiplicative
                        crate::parser::expr::precedence::multiplicative_operand(rest)
                    }
                    Some(level) if level <= crate::parser::stmt::simple::PREC_POWER => {
                        // Between multiplicative and power
                        crate::parser::expr::precedence::power_operand(rest)
                    }
                    Some(level) if binds_tighter_than_power(level) => {
                        // Tighter than `**`: the operand is a single term
                        // (`!1**2` is `(!1)**2`); the `**` is applied to the
                        // whole call below.
                        postfix_expr_tight(rest)
                    }
                    _ => prefix_expr(rest),
                })?;
            // The operand is positional even when it is a colonpair
            // (`s:foo` hands the Pair to `prefix:<s>`, Symbol).
            let arg = crate::parser::primary::ident::circumfix::positional_operand(arg);
            let mut result = Expr::Call {
                name: Symbol::intern(&name),
                args: vec![arg],
                listop: false,
            };
            // A user candidate of a core prefix (`multi prefix:<!>`) is still
            // the operator application in RakuAST (Red's `!$/.defined`).
            if crate::rakuast::user_prefix_overrides_core(&name) {
                result =
                    Expr::spelled(result, || crate::ast::spelled::Spelling::UserPrefixOperator);
            }
            // Apply loose postfix operators (declared `is looser(&prefix:<...>)`)
            loop {
                if let Some((post_name, post_len)) =
                    crate::parser::stmt::simple::match_user_declared_postfix_op(rest)
                {
                    let post_prec =
                        crate::parser::stmt::simple::lookup_postfix_precedence(&post_name);
                    if post_prec.is_some_and(|p| p < own_level) {
                        let after = &rest[post_len..];
                        result = user_postfix_call(&post_name, result);
                        rest = after;
                        continue;
                    }
                }
                break;
            }
            // Trailing colonpair adverbs bind to the whole prefix call
            // (`!$foo.bar() :adv` passes `:adv` to `prefix:<!>`); the operand's
            // postfix loop deferred them here via PENDING_PREFIX_LEVEL.
            loop {
                let (r_ws, _) = ws(rest)?;
                if starts_adverb(r_ws)
                    && let Ok((r_next, adverb)) = colonpair_expr(r_ws)
                    && let Expr::Call { args, .. } = &mut result
                {
                    args.push(adverb);
                    rest = r_next;
                } else {
                    break;
                }
            }
            if prec_level.is_some_and(binds_tighter_than_power) {
                return crate::parser::expr::precedence_meta_ops::power_expr_continue(
                    input, rest, result,
                );
            }
            return Ok((rest, result));
        } // end of !is_hyper else block
    }

    // Hyper prefix metaop: -« expr / -<< expr / +« expr / ?« expr ...
    if let Some((op, len)) = parse_prefix_unary_op(input) {
        let after_op = &input[len..];
        let marker_len = if after_op.starts_with('\u{00AB}') {
            Some('\u{00AB}'.len_utf8())
        } else if after_op.starts_with("<<") {
            Some(2)
        } else {
            None
        };
        if let Some(marker_len) = marker_len
            && let Some(symbol) = op.prefix_symbol()
        {
            let rest = &after_op[marker_len..];
            let (rest, _) = ws(rest)?;
            let (rest, arg) = prefix_expr(rest)?;
            return Ok((rest, crate::rakuast::hyper_prefix_expr(symbol, arg)));
        }
    }

    if let Some((op, len)) = parse_prefix_unary_op(input) {
        // Skip prefix ++ and -- here: they are handled at the autoincrement
        // level inside power_expr, which binds tighter than ** but looser than
        // postfix. This ensures `++$i ** 2` parses as `(++$i) ** 2`.
        if !matches!(op, PrefixUnaryOp::PreInc | PrefixUnaryOp::PreDec) {
            let mut rest = &input[len..];
            if op.consumes_ws() {
                let (r, _) = ws(rest)?;
                rest = r;
            }
            let (rest, expr) = if crate::parser::expr::precedence::is_loose_not_or_so_prefix(rest) {
                // `so` and `not` are prefix operators in raku, and prefixes
                // stack: `!so *` is one prefix chain over the term `*`, whose
                // precedence is that of the LOOSEST prefix in it. Parsing the
                // operand as an ordinary tight prefix expression left `so` to
                // be read as a bare term, after which the `*` of `!so *` was
                // an infix multiply with nothing on its right — a hard parse
                // error on `sub f($a where !so *)` (Linux::NFTables).
                crate::parser::expr::precedence::not_expr_mode(
                    rest,
                    crate::parser::expr::operators::ExprMode::Full,
                )?
            } else if op.parses_postfix_target() {
                with_pending_builtin_prefix_level(|| postfix_expr(rest))?
            } else {
                with_pending_builtin_prefix_level(|| prefix_expr(rest))?
            };
            let mut rest = rest;
            let mut result = Expr::Unary {
                op: op.token_kind(),
                expr: Box::new(expr),
                word: false,
            };
            // A user postfix declared looser than this prefix (`-1@` with
            // `postfix:<@> is looser(&infix:<->)`) applies to the whole
            // prefix expression; the operand's postfix loop left it for here.
            while let Some((post_name, post_len)) =
                crate::parser::stmt::simple::match_user_declared_postfix_op(rest)
                && crate::parser::stmt::simple::lookup_postfix_precedence(&post_name)
                    .is_some_and(|p| p < crate::parser::stmt::simple::PREC_PREFIX)
            {
                result = user_postfix_call(&post_name, result);
                rest = &rest[post_len..];
            }
            return Ok((rest, result));
        }
    }
    // not(expr) — tight-binding form: not followed by ( without space
    if input.starts_with("not(")
        && !crate::parser::stmt::simple::is_user_declared_sub("not")
        && let (r, Some(expr)) = prefix_call_operand(&input[3..])?
    {
        return Ok((
            r,
            Expr::spelled(
                Expr::Unary {
                    op: TokenKind::Bang,
                    expr: Box::new(expr),
                    word: false,
                },
                || crate::ast::spelled::Spelling::PrefixCall,
            ),
        ));
    }
    // so(expr) — tight-binding form: so followed by ( without space
    if input.starts_with("so(")
        && !crate::parser::stmt::simple::is_user_declared_sub("so")
        && let (r, Some(expr)) = prefix_call_operand(&input[2..])?
    {
        return Ok((
            r,
            Expr::spelled(
                Expr::Unary {
                    op: TokenKind::Question,
                    expr: Box::new(expr),
                    word: false,
                },
                || crate::ast::spelled::Spelling::PrefixCall,
            ),
        ));
    }
    // A bareword followed by `=>` is a pair key, whatever else the word means:
    // `(lazy => 1)`, `%(race => 1)` and `f(eager => 1)` are Pair literals, not
    // statement prefixes applied to a stray `=> 1`. The declarator keywords
    // already get this treatment in `identifier_call`, but the four
    // statement-prefix branches below run ahead of it, so they need the same
    // guard — without it those four words were the only ones in the language
    // that could not name a pair outside a `{ ... }` hash composer.
    // The same goes for `eager use M`: `identifier_call` reads the statement.
    let names_a_pair_key = next_is_bareword_fat_arrow_pair(input)
        || crate::parser::primary::ident::predicates::prefixes_scope_statement(input);
    // lazy prefix: wrap inner expression with .lazy method call
    // `lazy` is a statement prefix — it wraps the full following expression
    // (including infix operators like `..`), not just the next prefix term.
    // Special case: `lazy for ...` compiles the for loop with ForMode::Lazy
    // so the body does not execute until the resulting Seq is consumed.
    if !names_a_pair_key
        && input.starts_with("lazy")
        && !is_ident_char(input.as_bytes().get(4).copied())
        && !crate::parser::helpers::continues_with_apostrophe_ident(&input[4..])
        && !called_with_parens(input, "lazy")
        && !crate::parser::primary::ident::predicates::declared_term_shadows_prefix(
            "lazy",
            &input[4..],
        )
    {
        let r = &input[4..];
        crate::parser::primary::ident::lone_keyword::refuse("lazy", input, r)?;
        let (r, _) = ws(r)?;
        // Try to parse as `lazy for ...` first
        if let Ok((r2, stmt)) = crate::parser::stmt::lazy_for_stmt_pub(r) {
            return Ok((r2, Expr::DoStmt(Box::new(stmt))));
        }
        let operand_start = r;
        let (r, expr) = parse_prefix_listop_operand(r)?;
        // `lazy BLOCK` RUNS the block (raku: `lazy { say "run"; 1,2,3 }` prints
        // `run` at once) and marks its *result* lazy, so the block is re-hosted
        // as `do BLOCK` here. Leaving it a closure value would give the prefix
        // the same AST as the method call `{ ... }.lazy`, which must instead
        // die "No such method 'lazy' for invocant of type 'Block'" (#11629).
        let expr = match expr {
            Expr::AnonSub {
                body,
                is_block: true,
                ..
            }
            | Expr::AnonSubParams { body, .. } => Expr::DoBlock {
                body,
                // The braces are the user's own block, merely run inline, so it
                // keeps that block's identity: `lazy { let $x = 2; Nil }`
                // resolves the save here (GH-7635).
                label: None,
                origin: crate::ast::DoBlockOrigin::SourceBlock,
            },
            other => other,
        };
        let (r, expr) = crate::parser::stmt::modifier::prefix_operand_expr(operand_start, r, expr)?;
        return Ok((
            r,
            Expr::MethodCall {
                target: Box::new(expr),
                name: Symbol::intern("lazy"),
                args: vec![],
                modifier: None,
                quoted: false,
                sugar: true,
            },
        ));
    }
    // hyper prefix: `hyper for` is the statement-prefix form (ForMode::Hyper),
    // matching `lazy for`. `hyper LIST` is eager materialization (`.hyper`).
    if !names_a_pair_key
        && input.starts_with("hyper")
        && !is_ident_char(input.as_bytes().get(5).copied())
        && !called_with_parens(input, "hyper")
        && !crate::parser::primary::ident::predicates::declared_term_shadows_prefix(
            "hyper",
            &input[5..],
        )
    {
        let r = &input[5..];
        crate::parser::primary::ident::lone_keyword::refuse("hyper", input, r)?;
        let (r, _) = ws(r)?;
        if let Ok((r2, stmt)) = crate::parser::stmt::hyper_for_stmt_pub(r) {
            return Ok((r2, Expr::DoStmt(Box::new(stmt))));
        }
        let operand_start = r;
        let (r, expr) = parse_prefix_listop_operand(r)?;
        let (r, expr) = crate::parser::stmt::modifier::prefix_operand_expr(operand_start, r, expr)?;
        return Ok((
            r,
            Expr::MethodCall {
                target: Box::new(expr),
                name: Symbol::intern("hyper"),
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: true,
            },
        ));
    }
    // race prefix: `race for` is the statement-prefix form (ForMode::Race).
    // `race LIST` wraps the operand in `.race`, same as `hyper LIST`.
    if !names_a_pair_key
        && input.starts_with("race")
        && !is_ident_char(input.as_bytes().get(4).copied())
        && !called_with_parens(input, "race")
        && !crate::parser::primary::ident::predicates::declared_term_shadows_prefix(
            "race",
            &input[4..],
        )
    {
        let r = &input[4..];
        crate::parser::primary::ident::lone_keyword::refuse("race", input, r)?;
        let (r, _) = ws(r)?;
        if let Ok((r2, stmt)) = crate::parser::stmt::race_for_stmt_pub(r) {
            return Ok((r2, Expr::DoStmt(Box::new(stmt))));
        }
        let operand_start = r;
        let (r, expr) = parse_prefix_listop_operand(r)?;
        let (r, expr) = crate::parser::stmt::modifier::prefix_operand_expr(operand_start, r, expr)?;
        return Ok((
            r,
            Expr::MethodCall {
                target: Box::new(expr),
                name: Symbol::intern("race"),
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: true,
            },
        ));
    }
    // eager prefix: force lazy evaluation
    if !names_a_pair_key
        && input.starts_with("eager")
        && !is_ident_char(input.as_bytes().get(5).copied())
        && !called_with_parens(input, "eager")
        && !crate::parser::primary::ident::predicates::declared_term_shadows_prefix(
            "eager",
            &input[5..],
        )
    {
        let r = &input[5..];
        crate::parser::primary::ident::lone_keyword::refuse("eager", input, r)?;
        let (r, _) = ws(r)?;
        let operand_start = r;
        // `eager { 1 } = 3` assigns to what the block answers.
        if r.starts_with('{')
            && let Ok((after, body)) = crate::parser::primary::misc::parse_prefix_block(r)
            && ws(after).is_ok_and(|(next, _)| {
                next.starts_with('=') && !next.starts_with("==") && !next.starts_with("=>")
            })
        {
            let block = Expr::DoBlock {
                body,
                label: None,
                origin: crate::ast::DoBlockOrigin::SourceBlock,
            };
            return Ok((after, Expr::Eager(Box::new(block))));
        }
        let (r, expr) = parse_prefix_listop_operand(r)?;
        let (r, expr) = crate::parser::stmt::modifier::prefix_operand_expr(operand_start, r, expr)?;
        // `eager { 1 }`: the block is the prefix's blorst, which runs (#22962).
        let expr = match expr {
            Expr::AnonSub {
                body,
                is_block: true,
                is_rw: false,
                is_raw: false,
                ..
            } if operand_start.starts_with('{') => Expr::DoBlock {
                body,
                label: None,
                origin: crate::ast::DoBlockOrigin::SourceBlock,
            },
            other => other,
        };
        return Ok((r, Expr::Eager(Box::new(expr))));
    }
    // ^expr — upto operator: ^5 means 0..^5
    // Use power_expr_tight so that `^2**64` parses as `^(2**64)` (** binds
    // tighter than ^), while `^10 .batch(3)` still parses as `(^10).batch(3)`
    // because whitespace-dotty is excluded from the tight variant.
    if input.starts_with('^') && !input.starts_with("^..") {
        // `^«@a`: the hyper of the prefix, one range for each element.
        if let Some(operand) = input[1..]
            .strip_prefix('\u{00AB}')
            .or_else(|| input[1..].strip_prefix("<<"))
        {
            let (operand, _) = ws(operand)?;
            let (rest, arg) = prefix_expr(operand)?;
            return Ok((rest, crate::rakuast::hyper_prefix_expr("^", arg)));
        }
        // Allow optional whitespace after prefix ^: both `^10` and `^ 10` are valid.
        let rest = input[1..].trim_start_matches([' ', '\t']);
        let parsed_operand = if crate::parser::expr::precedence::is_loose_not_or_so_prefix(rest) {
            prefix_expr(rest)
        } else {
            crate::parser::expr::precedence_meta_ops::power_expr_tight(rest)
                .or_else(|_| prefix_expr(rest))
        };
        if let Ok((rest, expr)) = parsed_operand {
            let mut node = Expr::Binary {
                left: Box::new(Expr::Literal(crate::ast::Literal::int(0))),
                op: TokenKind::DotDotCaret,
                right: Box::new(expr.clone()),
                form: crate::ast::BinaryForm::CaretPrefix,
            };
            // ^* is WhateverCode: given N, returns ^N (unlike 0..^* which is a Range)
            if crate::parser::expr::contains_whatever(&expr)
                || crate::parser::expr::is_whatever(&expr)
            {
                node = Expr::curry(node);
            }
            return postfix_expr_continue(rest, node);
        }
    }
    // Hyper-prefix slip forms: |<< expr / |>> expr.
    let unicode_hyper_slip = input
        .strip_prefix("|«")
        .and_then(|rest| rest.chars().next())
        .is_some_and(|c| matches!(c, '$' | '@' | '%' | '&' | '('));
    if input.starts_with("|<<") || input.starts_with("|>>") || unicode_hyper_slip {
        let marker_len = if input.starts_with("|«") {
            1 + '«'.len_utf8()
        } else {
            3
        };
        let (rest, _) = ws(&input[marker_len..])?;
        let (rest, expr) = prefix_expr(rest)?;
        return Ok((rest, crate::rakuast::hyper_prefix_expr("|", expr)));
    }
    // |expr — slip/flatten prefix.
    //
    // Contextualizers stack, so a second `|` takes the first as its operand:
    // `||(5)` is `|(|(5))` and is a one-element Slip, exactly as `|(5)` is.
    // `&&(...)` already reads that way (`code_var`); the `|` half was missing,
    // which made a term-position `||` unparsable. There is no ambiguity with the
    // infix `||`: an infix is only ever looked for once a term has been parsed,
    // so a `||` reached here has no left operand and cannot be one.
    // A declared term spelled with one (`sub term:<|AB|>`) is longer.
    if let Some(after_pipe) = input.strip_prefix('|')
        && crate::parser::stmt::simple::match_user_declared_term_symbol(input).is_none()
    {
        let (rest, _) = ws(after_pipe)?;
        let (rest, expr) = prefix_expr(rest)?;
        return Ok((
            rest,
            Expr::Unary {
                op: TokenKind::Pipe,
                expr: Box::new(expr),
                word: false,
            },
        ));
    }
    crate::parser::expr::precedence_meta_ops::power_expr(input)
}

/// Like `postfix_expr` but does NOT allow whitespace-separated dotty method
/// calls.  Used for operands of tight prefix operators like `^` so that
/// `^10 .batch(3)` parses as `(^10).batch(3)` rather than `^(10.batch(3))`.
fn postfix_expr_tight(input: &str) -> PResult<'_, Expr> {
    let (rest, (expr, postfixed)) = postfix_expr_inner(input, false)?;
    if postfixed {
        crate::parser::primary::note_origin(input, rest, &expr);
    }
    Ok((rest, expr))
}

/// Public wrapper for `postfix_expr_tight`, used by `power_expr_tight`.
pub(in crate::parser::expr) fn postfix_expr_tight_pub(input: &str) -> PResult<'_, Expr> {
    postfix_expr_tight(input)
}

/// Continue applying postfix operations (including whitespace-dotty) to an
/// already-parsed expression.  Used after prefix operators like `^` to allow
/// `^10 .method` to call `.method` on the range result.
pub(in crate::parser) fn postfix_expr_continue(input: &str, expr: Expr) -> PResult<'_, Expr> {
    postfix_expr_loop(input, expr, true)
}

/// [`postfix_expr_continue`], told where the term started so it can see whether
/// the term's own parser consumed the whitespace before the remainder — the
/// distinction `brace_is_postcircumfix` needs to tell `gather EXPR { ... }`
/// (a block) from `EXPR{ ... }` (a subscript).
pub(in crate::parser) fn postfix_expr_continue_from<'a>(
    term_start: &str,
    rest: &'a str,
    expr: Expr,
) -> PResult<'a, Expr> {
    let ends_with_ws =
        consumed_span(term_start, rest).is_some_and(|c| c.ends_with(char::is_whitespace));
    postfix_expr_loop_from(
        rest,
        expr,
        true,
        (false, false),
        ends_with_ws,
        Some(term_start),
    )
}

/// Postfix: method calls (.method), indexing ([]), ++, --
pub(super) fn postfix_expr(input: &str) -> PResult<'_, Expr> {
    let (rest, (expr, postfixed)) = postfix_expr_inner(input, true)?;
    if postfixed {
        crate::parser::primary::note_origin(input, rest, &expr);
    }
    Ok((rest, expr))
}

/// The term, and whether the postfix loop moved the remainder past what
/// `primary` read: when it did not, the term is the one `primary` already
/// noted at the same range.
fn postfix_expr_inner(input: &str, allow_ws_dot: bool) -> PResult<'_, (Expr, bool)> {
    let (rest, expr) = primary(input)?;
    let primary_rest = rest.as_ptr();

    // Raku's line-ending-block rule: a closing `}` that is the last thing on
    // its line terminates the statement, so a `.method` on the NEXT line is a
    // new (topic) statement, not a chained call. `supply { ... }\n.append(...)`
    // inside a `given` must call `.append` on the topic (Cro's serializer
    // tests do exactly this); a `}`-final hash composer behaves the same in
    // rakudo, while a `)`-final call keeps chaining across the newline.
    let consumed = consumed_span(input, rest);
    let brace_state = consumed.map_or((false, false), brace_newline_state);
    // Several term parsers consume their own trailing whitespace (an inline
    // `my $x`, the `gather EXPR` statement prefix); record it so a following
    // `{ ... }` is still recognised as a separate block, not a subscript.
    let ends_with_ws = consumed.is_some_and(|c| c.ends_with(char::is_whitespace));
    let (rest, expr) = postfix_expr_loop_from(
        rest,
        expr,
        allow_ws_dot,
        brace_state,
        ends_with_ws,
        Some(input),
    )?;
    Ok((rest, (expr, rest.as_ptr() != primary_rest)))
}

/// The span of `input` consumed to reach `rest`, IF `rest` really is a suffix
/// slice of `input` — checked by pointer provenance, not byte lengths. A
/// sub-parser can hand back a remainder from elsewhere in the source (the
/// heredoc reader resumes after the terminator line, e.g. `q:to /结束/;`), and
/// a `input.len() - rest.len()` subtraction then lands mid-char and panics.
pub(in crate::parser) fn consumed_span<'a>(input: &'a str, rest: &str) -> Option<&'a str> {
    let start = input.as_ptr() as usize;
    let rest_start = rest.as_ptr() as usize;
    if rest_start >= start && rest_start + rest.len() == start + input.len() {
        Some(&input[..rest_start - start])
    } else {
        None
    }
}

/// For a just-consumed source span: `(ends in \`}\`, that \`}\` was already
/// followed by a newline inside the span)`. The parser sometimes consumes the
/// trailing whitespace (newline included) together with the block, so the
/// newline may sit either inside the consumed span or ahead in the remainder.
pub(in crate::parser) fn brace_newline_state(consumed: &str) -> (bool, bool) {
    let trimmed = consumed.trim_end();
    let brace = trimmed.ends_with('}');
    let newline_after = consumed[trimmed.len()..].contains('\n');
    (brace, newline_after)
}

/// Build the `X::Comp::Group` raku raises for `<digit>.` with no fraction
/// digit and nothing that could start a postfix after the dot. rakudo
/// collects this as a sorrow (`X::Syntax::Number::IllegalDecimal`) plus a
/// panic it leads to (`roast/S32-exceptions/misc.t`'s
/// `throws-like '5.', X::Comp::Group, sorrows => sub (@s) { @s[0] ~~
/// X::Syntax::Number::IllegalDecimal }` checks exactly this shape), not a
/// lone typed exception.
///
/// Having rejected `5.` as a number, rakudo retries the trailing `.` as a
/// method-call postfix, finds no method name, and panics with
/// `X::Syntax::Malformed` carrying `what => 'postfix call'`. The group's own
/// `.message` is the sorrow's message and the panic's message joined by a
/// newline (`"Decimal point must be followed by digit\nMalformed postfix
/// call"`), matching rakudo exactly.
/// The decimal-point diagnosis on its own, with no follow-up panic.
///
/// rakudo bundles the sorrow with a panic only when the retry of the leftover
/// `.` *also* fails. When the rest still forms a valid postfix — a method name
/// after whitespace (`42. i`, `42. foo`) or the `.:name` reified-operator
/// postfix (`42.:all`) — the sorrow is the compiler's single complaint, so it
/// collapses to a lone `X::Syntax::Number::IllegalDecimal` rather than an
/// `X::Comp::Group` (verified against `raku` for all four spellings).
fn illegal_decimal_point_sorrow() -> PError {
    const MSG: &str = "Decimal point must be followed by digit";
    PError::from_typed(crate::ast::compile_error::CompileError::typed_msg(
        "X::Syntax::Number::IllegalDecimal",
        MSG,
    ))
}

/// The error for a decimal point ahead of `rest` that no digit follows and
/// that is no method call either.
// Cost: O(1).
fn illegal_decimal_point_error(rest: &str) -> PError {
    const MSG: &str = "Decimal point must be followed by digit";
    let sorrow = crate::ast::compile_error::CompileError::make_exception(
        "X::Syntax::Number::IllegalDecimal",
        &[(
            "message",
            crate::ast::compile_error::ErrAttr::str(MSG.to_string()),
        )],
    );
    // `1. + 2` is taken for the concatenation of Perl.
    let panic = if rest.starts_with(char::is_whitespace) {
        crate::ast::compile_error::CompileError::obsolete(". to concatenate strings", "~")
    } else {
        crate::ast::compile_error::CompileError::make_exception(
            "X::Syntax::Malformed",
            &[
                (
                    "message",
                    crate::ast::compile_error::ErrAttr::str("Malformed postfix call".to_string()),
                ),
                (
                    "what",
                    crate::ast::compile_error::ErrAttr::str("postfix call".to_string()),
                ),
            ],
        )
    };
    let group_message = format!("{MSG}\n{}", panic.message());
    PError::comp_group_with_panic(
        sorrow.ahead_of_end(rest.len()),
        false,
        panic.ahead_of_end(rest.len()),
        group_message,
    )
}

/// Whether a `{` sitting at the head of the postfix loop's remainder is a
/// postcircumfix `{ }` subscript on the term just parsed.
///
/// In Raku the rule is purely lexical: `{` **glued** to a term (no intervening
/// whitespace) is `postcircumfix:<{ }>`, and whitespace before it makes it a
/// separate block. Normally the remainder itself carries that distinction —
/// with a space the remainder starts with the space, not with `{`. But several
/// of mutsu's term parsers eat their own trailing whitespace (an inline
/// `my $x` declaration, the `gather EXPR` statement prefix, ...), and for those
/// the space has already vanished by the time we look. `term_ends_with_ws` is
/// the just-consumed span's own answer to "did I end on whitespace", which
/// restores the distinction for every such parser at once.
///
/// This used to be an ever-growing allow-list of `Expr` shapes instead, which
/// meant every new term shape reaching this point silently lost its subscript
/// (the `{...}` was left behind as a disconnected block statement, not an
/// error) until someone hit it and appended the variant by hand: `Binary`,
/// `Ternary`, `Hash`, `Whatever` and the hyper-method-call variants were each
/// added that way. Do NOT reintroduce a shape list here.
fn brace_is_postcircumfix(expr: &Expr, term_ends_with_ws: bool) -> bool {
    // An inline `my`/`our`/`state` declaration is never subscripted directly in
    // expression context even when the whitespace check cannot see the space
    // (`while my $done {...}`); write `(my %h){key}` for that, which arrives
    // here as the parenthesized term.
    !term_ends_with_ws
        && !matches!(expr, Expr::DoStmt(s) if matches!(s.as_ref(), Stmt::VarDecl { .. }))
}

/// Build the expression for an empty angle subscript (`<>`, `«»`, or `<<>>`).
///
/// All three spellings are zen slices when their contents contain no words.
/// The adverbs are postfixes on the resulting collection, so consume them here
/// together with the zen slice. A zen slice is the same operation whatever its
/// brackets (`$x<>` is `$x[]`): it decontainerizes the value.
fn parse_zen_angle(expr: Expr, rest: &str) -> (Expr, &str) {
    let indexed_expr = match &expr {
        Expr::HashVar(_) => expr,
        _ if crate::ast::spelled::kept() => Expr::ZenSlice(Box::new(expr)),
        _ => Expr::zen_angle(expr),
    };
    let indexed_expr = Expr::spelled(indexed_expr, || {
        crate::ast::spelled::Spelling::ZenBrackets('<')
    });
    let zen_adverb = [
        (":kv", "kv"),
        (":k", "keys"),
        (":v", "values"),
        (":p", "pairs"),
    ]
    .into_iter()
    .find(|(adv, _)| {
        rest.starts_with(adv) && !is_ident_char(rest.as_bytes().get(adv.len()).copied())
    });
    if let Some((adv, method)) = zen_adverb {
        return (
            Expr::MethodCall {
                target: Box::new(indexed_expr),
                name: Symbol::intern(method),
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: false,
            },
            &rest[adv.len()..],
        );
    }
    (indexed_expr, rest)
}

fn postfix_expr_loop(rest: &str, expr: Expr, allow_ws_dot: bool) -> PResult<'_, Expr> {
    postfix_expr_loop_from(rest, expr, allow_ws_dot, (false, false), false, None)
}

/// `chain_start`, when known, is where the term the postfixes apply to was
/// written: each partial chain (`@a.map(...)` of `@a.map(...).sum`) is a term
/// of its own, noted from there (ADR-10723 Stage 2).
fn postfix_expr_loop_from<'a>(
    mut rest: &'a str,
    mut expr: Expr,
    allow_ws_dot: bool,
    brace_state: (bool, bool),
    ends_with_ws: bool,
    chain_start: Option<&str>,
) -> PResult<'a, Expr> {
    let (mut brace_final, mut newline_after_brace) = brace_state;
    // Whether the span consumed to produce the CURRENT `expr` ended on
    // whitespace — see `brace_is_postcircumfix`. Recomputed alongside
    // `brace_final` below as each postfix op moves the term along.
    let mut term_ends_with_ws = ends_with_ws;
    let mut last_iter_start: Option<&str> = None;
    // Set when the previous iteration consumed a `.` and rewound to a
    // subscript opener. `Type{...}` is the object-constructor shorthand but
    // `Type.{...}` is a postcircumfix call on the type object (roast's
    // `Mu.{'a'}`), so the dot has to reach the branch that tells them apart.
    let mut dotted_subscript = false;
    // `TERM .meth`: the method call the previous iteration parsed after
    // whitespace is the dotty infix `.` (`Spelling::DottyInfixCall`), and so
    // is every `.meth` chained onto it (`$a .foo.bar`).
    let mut pending_dotty = false;
    let mut dotty_chain = false;
    // Iterations left until the `.^meth` call a hyper `».^meth` handed back
    // has been parsed (`Spelling::HyperMetaMethod`).
    let mut hyper_meta_wait = 0u8;
    loop {
        if hyper_meta_wait > 0 {
            hyper_meta_wait -= 1;
            if hyper_meta_wait == 0
                && matches!(
                    expr.peel_spelled(),
                    Expr::MethodCall {
                        modifier: Some('^'),
                        ..
                    }
                )
            {
                expr = Expr::spelled(expr, || crate::ast::spelled::Spelling::HyperMetaMethod);
            }
        }
        if std::mem::take(&mut pending_dotty) {
            expr = dotty_infix_call(expr);
        }
        let came_from_dot = std::mem::take(&mut dotted_subscript);
        if let (Some(start), Some(_)) = (chain_start, last_iter_start) {
            crate::parser::primary::note_origin(start, rest, &expr);
        }
        // A postfix op consumed in the previous iteration moves the
        // "does the expression end in `}` at end of line" state along:
        // `.map({...})` ends in `)` (keeps chaining), `.map: {...}` ends in
        // `}` (statement ends at the newline).
        if let Some(prev) = last_iter_start
            && let Some(consumed) = consumed_span(prev, rest)
            && !consumed.is_empty()
        {
            (brace_final, newline_after_brace) = brace_newline_state(consumed);
            term_ends_with_ws = consumed.ends_with(char::is_whitespace);
        }
        last_iter_start = Some(rest);
        // Most terms end here: a closer, or the infix of a glued operand.
        if crate::parser::expr::no_postfix_at(rest) {
            break;
        }
        // Allow whitespace before dotty postfix call in expression context:
        // e.g. `^3 .map: { ... }`.
        if allow_ws_dot {
            let (r_ws, _) = ws(rest)?;
            if r_ws.starts_with('.') && !r_ws.starts_with("..") {
                // A `}`-final expression followed by a newline ended its
                // statement (see `postfix_expr_inner`) — do not chain. The
                // newline is either already inside the consumed span or in
                // the whitespace being skipped here.
                let crossed_newline =
                    newline_after_brace || rest[..rest.len() - r_ws.len()].contains('\n');
                // A `}` closing a subscript (`%h{...}`) is not a block
                // boundary, so the chain continues across the newline.
                if !(brace_final && crossed_newline) || super::helpers::is_subscript_expr(&expr) {
                    if r_ws.len() != rest.len() {
                        dotty_chain = true;
                    }
                    rest = r_ws;
                }
            }
        }
        if dotty_chain && rest.starts_with('.') && !rest.starts_with("..") {
            pending_dotty = true;
        }

        // Unspace: backslash + optional whitespace/comments collapses to nothing,
        // allowing `foo\ .method`, `foo\.method`, `foo\ (args)`, `foo\(args)`,
        // `foo\#`(comment).method`, etc.
        if rest.starts_with('\\') {
            let scan = consume_unspace(rest);
            // `$x\ms`: a backslash right before a declared postfix (#22962).
            let scan = if std::ptr::eq(scan, rest)
                && crate::parser::stmt::simple::match_user_declared_postfix_op(&rest[1..]).is_some()
            {
                &rest[1..]
            } else {
                scan
            };
            if !std::ptr::eq(scan, rest) {
                // Only consume unspace if followed by a postfix operator
                if (scan.starts_with('.') && !scan.starts_with(".."))
                    || scan.starts_with('(')
                    || scan.starts_with('[')
                    || scan.starts_with('{')
                    || (scan.starts_with('<') && !scan.starts_with("<="))
                    || scan.starts_with('\u{00AB}')
                    || scan.starts_with(',')
                    || (scan.starts_with(':') && !scan.starts_with("::"))
                    || scan.starts_with("++")
                    || scan.starts_with("--")
                    || scan.starts_with(">>")
                    || scan.starts_with('\u{00BB}')
                    // A declared postfix operator, symbolic or a word
                    // (`$tree\ data-root`).
                    || crate::parser::stmt::simple::match_user_declared_postfix_op(scan).is_some()
                    || crate::parser::stmt::simple::match_user_declared_postcircumfix_op(scan)
                        .is_some()
                    // A superscript power or the `i` postfix (`$x\ ²`,
                    // `$x\ i`, #22962).
                    || scan.starts_with(['²', '³', '¹', '⁰', '⁴', '⁵', '⁶', '⁷', '⁸', '⁹', '⁻', '⁺'])
                    || (scan.starts_with('i') && !is_ident_char(scan.as_bytes().get(1).copied()))
                {
                    // Unspace deliberately glues the postfix onto the term, so
                    // the whitespace it just skipped must NOT count as a gap.
                    term_ends_with_ws = false;
                    rest = scan;
                }
            }
        }
        // `$obj->method` is the Perl 5 arrow, and Raku rejects it outright. The
        // rule is purely lexical and the diagnosis says so itself: whitespace
        // before the `->` delimits a POINTY BLOCK, so only an arrow glued to
        // the term is the obsolete postfix. Normally the remainder carries that
        // distinction — with a space it starts with the space, not with `->` —
        // but term parsers that eat their own trailing whitespace (a bare
        // listop: `for flat (1,2) X (3,4) -> $x, $y {...}`) have already erased
        // it by the time we look, which turned a perfectly good pointy block
        // into this error. `term_ends_with_ws` is the consumed span's own answer
        // to "did I end on whitespace", the same restoration
        // `brace_is_postcircumfix` relies on.
        if rest.starts_with("->")
            && !term_ends_with_ws
            && crate::parser::stmt::simple::match_user_declared_postfix_op(rest).is_none()
        {
            return Err(super::helpers::arrow_postfix_error(rest));
        }
        // A subscript adverb (`:exists`, `:!exists`, `:delete`, `:k`, ...) on a
        // bare named match capture (`$<foo>:exists`) is sugar for
        // `$/<foo>:exists`. The `<foo>` was already consumed while
        // parsing the `$<foo>` term, so the adverb never reached the `<...>`
        // subscript branch — rewrite the capture to the equivalent `$/{'foo'}`
        // index target here so the shared exists-adverb machinery applies.
        if let Expr::CaptureVar(name) = &expr
            && super::adverb::starts_with_subscript_adverb(rest)
        {
            let target = Expr::Index {
                target: Box::new(Expr::Var("/".to_string())),
                index: Box::new(Expr::Literal(crate::ast::Literal::str(name.clone()))),
                is_positional: false,
                spelling: Default::default(),
            };
            if let Some((r, pairs)) = scan_subscript_adverbs(rest) {
                expr = Expr::spelled(subscript_adverbs_expr(target, pairs), || {
                    crate::ast::spelled::Spelling::CaptureAdverbs
                });
                rest = r;
                continue;
            }
        }
        // `$0:exists` / `$1:!exists` on a positional match capture is sugar for
        // `$/[0]:exists`, the same rewrite as for `$<foo>` above.
        if let Expr::Var(name) = &expr
            && !name.is_empty()
            && name.bytes().all(|b| b.is_ascii_digit())
            && super::adverb::starts_with_subscript_adverb(rest)
            && let Ok(position) = name.parse::<i64>()
        {
            let target = Expr::Index {
                target: Box::new(Expr::Var("/".to_string())),
                index: Box::new(Expr::Literal(crate::ast::Literal::int(position))),
                is_positional: true,
                spelling: Default::default(),
            };
            if let Some((r, pairs)) = scan_subscript_adverbs(rest) {
                expr = Expr::spelled(subscript_adverbs_expr(target, pairs), || {
                    crate::ast::spelled::Spelling::CaptureAdverbs
                });
                rest = r;
                continue;
            }
        }
        // Superscript power in method-call syntax: `2.²` == `2²` == `2 ** 2`
        // (also `.³`, `.⁻¹`, ...). Must run before the general `.method`
        // dispatch below, which would otherwise treat `²` as a method name.
        if let Some(after_dot) = rest.strip_prefix('.')
            && let Some((exp, len)) = parse_superscript_exp(after_dot)
        {
            rest = &after_dot[len..];
            expr = Expr::Binary {
                left: Box::new(expr),
                op: crate::token_kind::TokenKind::StarStar,
                right: Box::new(Expr::Literal(exp)),
                form: Default::default(),
            };
            continue;
        }
        // Method call: .method or .method(args) or .method: args
        // Also handles modifiers: .?method, .!method
        // Also handles: .^method (meta-method)
        // Also handles call-on: .(args)
        if rest.starts_with('.') && !rest.starts_with("..") {
            // Whitespace immediately after dot has special rules:
            // - If the target is a numeric literal, `<digit>. <non-digit>` is
            //   a decimal-point error: "Decimal point must be followed by digit".
            // - Otherwise `. ++` / `. --` is the obsolete Perl 5 postfix form.
            let after_dot_raw = &rest[1..];
            //   Only an integer can take a decimal point: `1.5. abs` and
            //   `½.=abs` are method calls (#23182).
            let dot_target_is_integer_literal = matches!(
                expr,
                Expr::Literal(ref lit) if matches!(lit.view(), crate::ast::LitView::Int(_))
            );
            // `<digit>.` with nothing after the dot that could ever begin a
            // postfix construct (end of input, a statement/expression
            // terminator, `=` — `.=` needs an identifier method name, never a
            // literal target — or a bare `:` itself followed by another dead
            // end — `.:name`/`.:<op>`/`.:[...]`/`.:«op»` are all legitimate
            // reified-operator postfixes, roast/S02-literals/numeric.t, so only
            // a `:` that leads nowhere counts) is unambiguously raku's
            // "Decimal point must be followed by digit" error rather than a
            // method-call attempt.
            const DEAD_END: [char; 6] = [';', ',', ')', ']', '}', '\n'];
            // `<digit>.` here can never continue as a decimal fraction, so
            // rakudo's "Decimal point must be followed by digit" sorrow always
            // fires. What differs is whether it arrives ALONE or bundled with a
            // follow-up panic: rakudo retries the leftover `.` as a postfix, and
            // when that retry SUCCEEDS — a method name after whitespace
            // (`42. i`, `42. foo`), or the `.:name` reified-operator postfix
            // (`42.:all`) — the sorrow is its only complaint and is thrown by
            // itself. Everything else (`42.`, `42.,`, `42.:`, `42.:1`) panics as
            // well and becomes an X::Comp::Group.
            // A dot after whitespace (`1 . abs`) is the dotty infix, never a
            // decimal point.
            if dot_target_is_integer_literal && !pending_dotty {
                let ident_start =
                    |s: &str| s.starts_with(crate::parser::helpers::is_raku_identifier_start);
                let after_ws = after_dot_raw.trim_start_matches([' ', '\t']);
                let recovers_as_postfix = (after_ws.len() != after_dot_raw.len()
                    && ident_start(after_ws))
                    || after_dot_raw.strip_prefix(':').is_some_and(ident_start);
                if recovers_as_postfix {
                    return Err(illegal_decimal_point_sorrow().or_at(after_dot_raw));
                }
                // `.:<op>` / `.:«op»` / `.:[…]` are the reified-operator postfix
                // spellings (`42.:<->` is -42, roast/S02-literals/numeric.t) and
                // `.::Pkg::meth` is the class-qualified method call
                // (roast/S12-methods/qualified.t), so a `:` opening one of those
                // is not a dead end. Any other `:` leads nowhere, which is the
                // panic that makes this a group.
                let colon_leads_nowhere =
                    after_dot_raw.strip_prefix(':').is_some_and(|after_colon| {
                        !after_colon.starts_with(['<', '\u{00AB}', '[', ':'])
                    });
                if after_dot_raw.is_empty()
                    || after_dot_raw.starts_with(DEAD_END)
                    || after_dot_raw.starts_with('=')
                    || colon_leads_nowhere
                {
                    return Err(illegal_decimal_point_error(after_dot_raw).or_at(after_dot_raw));
                }
            }
            // `1.2.3`, `$x.5`: a method name starts with no digit. The `_` of
            // `10_.0` is no term.
            if after_dot_raw.starts_with(|c: char| c.is_ascii_digit())
                && !matches!(&expr, Expr::BareWord(word) if word == "_")
            {
                return Err(if pending_dotty {
                    PError::malformed(
                        "postfix call (only basic method calls that exclusively use a dot can be detached)",
                        after_dot_raw,
                    )
                } else {
                    PError::malformed("postfix call", after_dot_raw)
                });
            }
            if after_dot_raw.starts_with(' ') || after_dot_raw.starts_with('\t') {
                if dot_target_is_integer_literal && !pending_dotty {
                    return Err(illegal_decimal_point_error(after_dot_raw).or_at(after_dot_raw));
                }
                let trimmed = after_dot_raw.trim_start_matches([' ', '\t']);
                if trimmed.starts_with("++") || trimmed.starts_with("--") {
                    return Err(PError::fatal(
                        "X::Obsolete: Unsupported use of . postfix operator; \
                         in Raku please use .++ or .-- without whitespace"
                            .to_string(),
                    ));
                }
                // Perl 5 string concatenation: `$a . $b`, `"a" . "b"`, `1 . 3`.
                // A method call may have whitespace before its name (`$x . uc`),
                // but only when the name is an identifier. When the dot is
                // followed by whitespace and then a *term* that can never be a
                // method name -- a string literal, a number, or a sigiled
                // variable -- it is the obsolete Perl 5 `.` concatenation
                // operator. (Indirect method calls like `$x.$name` have no space
                // after the dot, so they are unaffected.)
                if trimmed.starts_with(['"', '\'', '$', '@', '%'])
                    || trimmed.starts_with(|c: char| c.is_ascii_digit())
                {
                    return Err(PError::obsolete_at(
                        ". to concatenate strings",
                        "~",
                        after_dot_raw,
                    ));
                }
            }
            expr = auto_invoke_bareword_method_target(expr);
            let r = &rest[1..];
            // Consume unspace after dot: `.\ method` or `.\ (args)`
            let r = consume_unspace(r);
            // `.=` mutating method call in expression context. A bareword that
            // names no sigilless term is a type object (`Foo .= new`): the
            // assignment dies as on rakudo, in a statement and in a nested
            // expression alike (`say(Foo .= new)`). A sigilless term (`my \foo`)
            // is a variable: its `foo.=m` parses like `$x.=m`, so it also works
            // as a call argument (`is(foo.=ror(2), ...)`, #9551).
            if r.starts_with('=') && !r.starts_with("==") {
                if let Ok((r_final, new_expr)) = parse_dot_assign(&r[1..], expr) {
                    expr = new_expr;
                    rest = r_final;
                    continue;
                }
                // parse_dot_assign consumed expr, so we cannot break normally.
                // This path should be unreachable in practice since .= is always
                // followed by a valid method name if the parser got here.
                return Err(PError::expected("method name after '.='"));
            }
            // Allow `.>>...` / `.»...` chains by deferring to the dedicated hyper
            // postfix parser below.
            if r.starts_with(">>") || r.starts_with('\u{00BB}') {
                rest = r;
                continue;
            }
            // `.[...]`, `.{...}`, `.<...>`, `.<<...>>` and `.«...»` are the
            // DOTTED SPELLING of the very same postcircumfix subscripts, so
            // rewind to the opener and let the undotted branches below parse
            // them. They used to be restated here as weaker copies, and every
            // capability the copies lacked was silently missing after a dot:
            // semicolon dimensions (`$c.[0; 1]` flattened to one list index),
            // the zen slice `.<>`, nested-angle keys (`%h.<a<b>>`) and the
            // interpolating `<<...>>` / `«...»` spellings. The `.` just
            // consumed is part of the span the loop measures, so the term no
            // longer "ends with whitespace" and `.{...}` still reads as a
            // subscript rather than a block.
            // A declared postcircumfix after the dot, likewise (`$x.⟦ 1 ⟧`,
            // #22962).
            if r.starts_with(['[', '{', '<', '\u{00AB}'])
                || crate::parser::stmt::simple::match_user_declared_postcircumfix_op(r).is_some()
            {
                dotted_subscript = true;
                rest = r;
                continue;
            }
            // Check for call-on syntax: .(args)
            if r.starts_with('(') {
                let (r, _) = parse_char(r, '(')?;
                let (r, _) = ws(r)?;
                let (r, args) = parse_call_arg_list(r)?;
                let (r, _) = ws(r)?;
                let (r, _) = parse_char(r, ')')?;
                reject_called_double_closure(&expr, rest)?;
                expr = Expr::CallOn {
                    target: Box::new(expr),
                    args,
                };
                rest = r;
                continue;
            }
            // Dot postfix update shorthand: .++ / .--
            // Equivalent to applying postfix update to the current expression.
            if let Some((op, len)) = parse_postfix_update_op(r) {
                expr = Expr::PostfixOp {
                    op: op.token_kind(),
                    expr: Box::new(expr),
                };
                rest = &r[len..];
                continue;
            }
            // Check for modifier: .?method, .^method, .+method, .*method
            let (r, modifier) = if let Some(stripped) = r.strip_prefix('?') {
                (stripped, Some('?'))
            } else if let Some(stripped) = r.strip_prefix('^') {
                (stripped, Some('^'))
            } else if let Some(stripped) = r.strip_prefix('+') {
                (stripped, Some('+'))
            } else if r.starts_with('*') && !r.starts_with("**") {
                (&r[1..], Some('*'))
            } else {
                (r, None)
            };
            if let Some(m) = modifier {
                reject_modified_non_identifier(m, r)?;
            }
            if r.starts_with('$') || r.starts_with('@') || r.starts_with('%') || r.starts_with('&')
            {
                let (r, name_expr) = primary(r)?;
                let r = consume_unspace(r);
                if r.starts_with('(') {
                    let (r, _) = parse_char(r, '(')?;
                    let (r, _) = ws(r)?;
                    let (r, args) = parse_call_arg_list(r)?;
                    let (r, _) = ws(r)?;
                    let (r, _) = parse_char(r, ')')?;
                    expr = Expr::DynamicMethodCall {
                        target: Box::new(expr),
                        name_expr: Box::new(name_expr),
                        args,
                        modifier,
                        quoted: false,
                    };
                    rest = r;
                    continue;
                }
                let (r2, _) = ws(r)?;
                if starts_colon_args(r2) {
                    let r3 = &r2[1..];
                    let (r3, _) = ws(r3)?;
                    let (r3, first_arg) = expression(r3)?;
                    let mut args = vec![first_arg];
                    let mut r_inner = r3;
                    loop {
                        let (r4, _) = ws(r_inner)?;
                        if starts_adverb(r4)
                            && let Ok((r5, next)) = colonpair_expr(r4)
                        {
                            args.push(next);
                            r_inner = r5;
                            continue;
                        }
                        if !r4.starts_with(',') {
                            break;
                        }
                        let r4 = &r4[1..];
                        let (r4, _) = ws(r4)?;
                        let (r4, next) = expression(r4)?;
                        args.push(next);
                        r_inner = r4;
                    }
                    expr = Expr::DynamicMethodCall {
                        target: Box::new(expr),
                        name_expr: Box::new(name_expr),
                        args,
                        modifier,
                        quoted: false,
                    };
                    rest = r_inner;
                    continue;
                }
                expr = Expr::DynamicMethodCall {
                    target: Box::new(expr),
                    name_expr: Box::new(name_expr),
                    args: Vec::new(),
                    modifier,
                    quoted: false,
                };
                rest = r;
                continue;
            }
            // Prefix-as-postfix: .:<op> / .:«op» / .:<<op>> / .:["op"]
            // Applies prefix operator as postfix: 42.:<-> == -42
            if let Some(r_colon) = r.strip_prefix(':')
                && let Some((r_after, op_name)) = parse_prefix_as_postfix(r_colon)
            {
                expr = Expr::Call {
                    name: Symbol::intern(&format!("prefix:<{op_name}>")),
                    args: vec![expr],
                    listop: false,
                };
                rest = r_after;
                continue;
            }
            // Parse qualified method name with leading `::`, e.g. `.::Int::abs`
            // `.::` with no name is a syntax error (X::Syntax::Malformed)
            if let Some(r_after_colons) = r.strip_prefix("::") {
                if let Ok((r2, first_part)) = take_while1(r_after_colons, |c: char| {
                    c.is_alphanumeric() || c == '_' || c == '-'
                }) {
                    let mut qualified = first_part.to_string();
                    let mut r2 = r2;
                    while let Some(after_colons) = r2.strip_prefix("::") {
                        if let Ok((r3, part)) = take_while1(after_colons, |c: char| {
                            c.is_alphanumeric() || c == '_' || c == '-'
                        }) {
                            qualified.push_str("::");
                            qualified.push_str(part);
                            r2 = r3;
                        } else {
                            break;
                        }
                    }
                    let name = Symbol::intern(&qualified);
                    let r2_unspace = consume_unspace(r2);
                    if r2_unspace.starts_with('(') {
                        let (r3, _) = parse_char(r2_unspace, '(')?;
                        let (r3, _) = ws(r3)?;
                        let (r3, args) = parse_call_arg_list(r3)?;
                        let (r3, _) = ws(r3)?;
                        let (r3, _) = parse_char(r3, ')')?;
                        expr = Expr::MethodCall {
                            target: Box::new(expr),
                            name,
                            args,
                            modifier,
                            quoted: false,
                            sugar: false,
                        };
                        rest = r3;
                        continue;
                    }
                    // No-arg qualified method call
                    expr = Expr::MethodCall {
                        target: Box::new(expr),
                        name,
                        args: Vec::new(),
                        modifier,
                        quoted: false,
                        sugar: false,
                    };
                    rest = r2;
                    continue;
                } else {
                    return Err(PError::malformed(
                        "class-qualified postfix call",
                        r_after_colons,
                    ));
                }
            }
            // Parse method name
            // Allow whitespace between dot and method name: `$x . abs` or `$x. abs`
            let r = ws(r).map_or(r, |(r_ws, _)| r_ws);
            let name_start = r;
            if let Ok((r, parsed_name)) = crate::parser::primary::var::parse_ident_with_hyphens(r) {
                let mut method_name = parsed_name.to_string();
                if let Some(canonical) = crate::parser::stmt::simple::l10n_alias(&method_name) {
                    method_name = canonical;
                }
                let mut trailing_postfix: Option<TokenKind> = None;
                if !r.starts_with('(') {
                    if method_name.ends_with("++") && method_name.len() > 2 {
                        method_name.truncate(method_name.len() - 2);
                        trailing_postfix = Some(TokenKind::PlusPlus);
                    } else if method_name.ends_with("--") && method_name.len() > 2 {
                        method_name.truncate(method_name.len() - 2);
                        trailing_postfix = Some(TokenKind::MinusMinus);
                    }
                }
                // Check for qualified method name: C::x (e.g., .Parent::x)
                let (r, name) = if r.starts_with("::") {
                    let mut qualified = method_name;
                    let mut r = r;
                    while let Some(after_colons) = r.strip_prefix("::") {
                        if let Ok((r2, part)) =
                            crate::parser::primary::var::parse_ident_with_hyphens(after_colons)
                        {
                            qualified.push_str("::");
                            qualified.push_str(part);
                            r = r2;
                        } else {
                            // `C.WHO::<a>`: a trailing `::` is an empty last
                            // part, and the call is qualified by `WHO` (#22962).
                            qualified.push_str("::");
                            r = after_colons;
                            break;
                        }
                    }
                    (r, Symbol::intern(&qualified))
                } else {
                    (r, Symbol::intern(&method_name))
                };
                // An extended method name (`.b:<x>`, the accessor of `has
                // $.b:<x>`): a key-less colonpair glued to the name is part of
                // it, not a colon argument list (#20465).
                let (r, name) = match r
                    .strip_prefix(':')
                    .and_then(crate::parser::primary::var::parse_anon_adverb_value)
                {
                    Some((canonical, after)) => (
                        after,
                        Symbol::intern(&format!("{}:{canonical}", name.resolve())),
                    ),
                    None => (r, name),
                };
                let mop_name = name.resolve();
                reject_mop_macro_misuse(modifier, &mop_name, false, name_start)?;
                // Detect illegal space between method name and parens
                let mut r = r;
                if (r.starts_with(' ') || r.starts_with('\t')) && !r.starts_with('\\') {
                    let after_ws = r.trim_start_matches([' ', '\t']);
                    // A `(...)`-delimited set/baggy infix operator after a method
                    // call (`@a.Set (|) @b.Set`, `$x.Bag (+) $y.Bag`) is an
                    // *operator*, not a space-separated call-arg list. Leave it
                    // for the infix parser instead of erroring on the space.
                    let is_set_infix_op =
                        crate::parser::expr::precedence_meta_ops::starts_with_set_infix_op(
                            after_ws,
                        );
                    if after_ws.starts_with('(') && !is_set_infix_op {
                        // A slang's `methodop` token (Slang::Tuxic's) may take
                        // `.method (args)` as a call with the parenthesized
                        // arguments: it runs on the slang host.
                        if crate::parser::stmt::simple::slang_methodop_takes_spaced_args(
                            name_start, after_ws,
                        )? {
                            r = after_ws;
                        } else {
                            return Err(PError::expected_at(
                                "Confused. no space allowed between method name and the left parenthesis",
                                r,
                            ));
                        }
                    }
                }
                // Handle unspace between method name and parens: .method\ (args)
                let r = consume_unspace(r);
                // Check for args in parens
                if r.starts_with('(') {
                    let (r, _) = parse_char(r, '(')?;
                    let (r, _) = ws(r)?;
                    let (r, args) = parse_call_arg_list(r)?;
                    let (r, _) = ws(r)?;
                    let (r, _) = parse_char(r, ')')?;
                    reject_mop_macro_misuse(modifier, &mop_name, !args.is_empty(), name_start)?;
                    expr = Expr::MethodCall {
                        target: Box::new(expr),
                        name,
                        args,
                        modifier,
                        quoted: false,
                        sugar: false,
                    };
                    rest = r;
                    continue;
                }
                // Check for colon-arg syntax: .method: arg, arg2
                // OR adverb syntax: .method :key (space before colon means colon-pair)
                let has_space_before_colon =
                    r.starts_with(' ') || r.starts_with('\t') || r.starts_with('\n');
                let (r2, _) = ws(r)?;
                if starts_colon_args(r2) {
                    // A sequence operator (`...`/`…`) is looser than comma, so a
                    // colon-arg list `.m: a, b ... limit` is ONE sequence argument
                    // (seed `a, b`). Absorb the whole comma level, matching the
                    // parenthesized-list parser. (Only for the no-space colon-arg
                    // form; a space before `:` is an adverb colon-pair.)
                    if !has_space_before_colon {
                        let after_colon = &r2[1..];
                        let (after_colon, _) = ws(after_colon)?;
                        if let Some(result) =
                            crate::parser::primary::try_parse_sequence_arg_list(after_colon)
                        {
                            let (r_seq, seq) = result?;
                            reject_mop_macro_misuse(modifier, &mop_name, true, name_start)?;
                            expr = Expr::MethodCall {
                                target: Box::new(expr),
                                name,
                                args: vec![seq],
                                modifier,
                                quoted: false,
                                sugar: false,
                            };
                            rest = r_seq;
                            continue;
                        }
                    }
                    // If there was space before ':', treat as adverb (colon-pair)
                    let mut args = Vec::new();
                    let r3 = if has_space_before_colon {
                        let (r3, first_arg) = colonpair_expr(r2)?;
                        args.push(first_arg);
                        r3
                    } else if colonpair_adverb_follows(r2) {
                        // A bareword/variable colonpair immediately after the
                        // method name (no space) is an adverbial named argument,
                        // e.g. `$obj.git:so`, `.grep:Str`, `.foo:bar(3)`, `.m:$x`.
                        // Raku parses `.method:adverb` as a colonpair, not a
                        // colon-listop positional. Block/typed-hash/array forms
                        // (`.map:{...}`, `.method:[...]`, `.method:<...>`) are
                        // excluded by `colonpair_adverb_follows`, so they keep the
                        // listop reading below.
                        let (r_cp, cp) = colonpair_expr(r2)?;
                        args.push(cp);
                        r_cp
                    } else {
                        let r3 = &r2[1..];
                        let (r3, _) = ws(r3)?;
                        // A colon-call whose argument list is empty is just a
                        // plain zero-argument call: raku parses `say 4.log:   ;`
                        // exactly like `say 4.log;`. The list is empty whenever
                        // the next token cannot start a term — a statement
                        // terminator, the close of the enclosing block/group, or
                        // end of input. (A following infix such as `,` is still
                        // an error, and falls through to the term parser below so
                        // the usual "expected a term" diagnostic is produced.)
                        // A statement modifier leaves it empty too (`$a.abs: if 1`).
                        if r3.is_empty()
                            || r3.starts_with([';', '}', ')', ']'])
                            || crate::parser::stmt::modifier::is_stmt_modifier_after_trailing_comma(
                                r3,
                            )
                        {
                            r3
                        } else {
                            // A colon-method arg list (`.m: a, b`) is a comma-list at
                            // listop precedence, so each element stops before the loose
                            // word-logical ops (`andthen`/`and`/`or`): `.m: $x andthen $y`
                            // is `(.m: $x) andthen $y`, not `.m($x andthen $y)`.
                            let (r3, first_arg) = listop_arg_expr_list_infix(r3)?;
                            args.push(first_arg);
                            r3
                        }
                    };
                    let mut r_inner = r3;
                    loop {
                        let (r4, _) = ws(r_inner)?;
                        if starts_adverb(r4)
                            && let Ok((r5, next)) = colonpair_expr(r4)
                        {
                            args.push(next);
                            r_inner = r5;
                            continue;
                        }
                        // A space-separated adverb (`$sth.row :hash`) binds only
                        // adverbs; the comma after it belongs to whatever list
                        // encloses the call, so `is-deeply $sth.row :hash,
                        // $want, 'desc'` passes two arguments to `is-deeply`,
                        // not to `.row`. Only the colon-call form (`.m: a, b`)
                        // takes the list.
                        if has_space_before_colon || !r4.starts_with(',') {
                            break;
                        }
                        let r4 = &r4[1..];
                        let (r4, _) = ws(r4)?;
                        // Handle a trailing comma before a statement terminator
                        // (`;` / `}`), the close of an enclosing group (`)` / `]`),
                        // or a statement modifier — Raku allows `(obj.m: 1, 2,)`,
                        // `[obj.m: 1, 2,]` and `obj.m: 1, unless $x` alike: the
                        // comma is an empty list slot and what follows belongs to
                        // the enclosing group or statement, not to the arg list.
                        // (`self.set-from-file: $!browser, #`[ $.debug ] unless
                        // $driver;` — WebDriver2.)
                        if r4.starts_with([';', '}', ')', ']'])
                            || r4.is_empty()
                            || crate::parser::stmt::modifier::is_stmt_modifier_after_trailing_comma(
                                r4,
                            )
                        {
                            r_inner = r4;
                            break;
                        }
                        let (r4, next) = listop_arg_expr_list_infix(r4)?;
                        args.push(next);
                        r_inner = r4;
                    }
                    reject_mop_macro_misuse(modifier, &mop_name, !args.is_empty(), name_start)?;
                    expr = Expr::MethodCall {
                        target: Box::new(expr),
                        name,
                        args: crate::parser::primary::lift_list_infix_in_arg_list(args),
                        modifier,
                        quoted: false,
                        sugar: false,
                    };
                    rest = r_inner;
                    continue;
                }
                // No-arg method call
                let mut method_expr = Expr::MethodCall {
                    target: Box::new(crate::parser::expr::prime_before_non_currying(
                        expr,
                        name.resolve().as_str(),
                    )),
                    name,
                    args: Vec::new(),
                    modifier,
                    quoted: false,
                    sugar: false,
                };
                if let Some(op) = trailing_postfix {
                    method_expr = Expr::PostfixOp {
                        op,
                        expr: Box::new(method_expr),
                    };
                }
                expr = method_expr;
                rest = r;
                continue;
            }
            // Quoted method name: .'method'() or ."$name"()
            // Quoted method names require parenthesized arguments.
            if let Some((r, qname)) = parse_called_quoted_method_name(r)? {
                let (r, _) = parse_char(r, '(')?;
                let (r, _) = ws(r)?;
                let (r, args) = parse_call_arg_list(r)?;
                let (r, _) = ws(r)?;
                let (r, _) = parse_char(r, ')')?;
                match qname {
                    QuotedMethodName::Static(name) => {
                        expr = Expr::MethodCall {
                            target: Box::new(expr),
                            name: Symbol::intern(&name),
                            args,
                            modifier,
                            quoted: true,
                            sugar: false,
                        };
                    }
                    QuotedMethodName::Dynamic(name_expr) => {
                        expr = Expr::DynamicMethodCall {
                            target: Box::new(expr),
                            name_expr: Box::new(name_expr),
                            args,
                            modifier,
                            quoted: true,
                        };
                    }
                }
                rest = r;
                continue;
            }
            // Dynamic method name via sigiled expression: .$meth or .$meth(...)
            if r.starts_with('$') || r.starts_with('@') || r.starts_with('%') || r.starts_with('&')
            {
                if r.starts_with("$(") || r.starts_with("&(") {
                    let r_name = &r[2..];
                    let (r_name, _) = ws(r_name)?;
                    let (r_name, name_expr) = expression(r_name)?;
                    let (r_name, _) = ws(r_name)?;
                    let (r_name, _) = parse_char(r_name, ')')?;
                    let (r_name, _) = ws(r_name)?;
                    if r_name.starts_with('(') {
                        let (r_name, _) = parse_char(r_name, '(')?;
                        let (r_name, _) = ws(r_name)?;
                        let (r_name, args) = parse_call_arg_list(r_name)?;
                        let (r_name, _) = ws(r_name)?;
                        let (r_name, _) = parse_char(r_name, ')')?;
                        expr = Expr::DynamicMethodCall {
                            target: Box::new(expr),
                            name_expr: Box::new(name_expr),
                            args,
                            modifier,
                            quoted: false,
                        };
                        rest = r_name;
                        continue;
                    }
                    expr = Expr::DynamicMethodCall {
                        target: Box::new(expr),
                        name_expr: Box::new(name_expr),
                        args: Vec::new(),
                        modifier,
                        quoted: false,
                    };
                    rest = r_name;
                    continue;
                }
                // `.&{ ... }`: the callee is an inline block, called with the
                // invocant like `.&(-> $x { ... })`.
                let (r_name, name_expr) = if r.starts_with("&{") {
                    crate::parser::primary::primary(&r[1..])?
                } else {
                    crate::parser::primary::primary(r)?
                };
                let (r_name, _) = ws(r_name)?;
                if r_name.starts_with('(') {
                    let (r_name, _) = parse_char(r_name, '(')?;
                    let (r_name, _) = ws(r_name)?;
                    let (r_name, args) = parse_call_arg_list(r_name)?;
                    let (r_name, _) = ws(r_name)?;
                    let (r_name, _) = parse_char(r_name, ')')?;
                    expr = Expr::DynamicMethodCall {
                        target: Box::new(expr),
                        name_expr: Box::new(name_expr),
                        args,
                        modifier,
                        quoted: false,
                    };
                    rest = r_name;
                    continue;
                }
                expr = Expr::DynamicMethodCall {
                    target: Box::new(expr),
                    name_expr: Box::new(name_expr),
                    args: Vec::new(),
                    modifier,
                    quoted: false,
                };
                rest = r_name;
                continue;
            }
            if let Some((op, len)) = parse_custom_postfix_operator(r) {
                let after = &r[len..];
                if is_postfix_operator_boundary(after) {
                    if !postfix_may_be_declared(&op) {
                        return Err(PError::malformed("postfix call", r));
                    }
                    expr = Expr::Call {
                        name: Symbol::intern(&format!("postfix:<{op}>")),
                        args: vec![expr],
                        listop: false,
                    };
                    rest = after;
                    continue;
                }
            }
            // `say 5 . ` ends in what Perl concatenates with; `(5 .)`, and a dot
            // that is the last character, miss the name.
            let next = r.trim_start();
            if next.is_empty() && !r.is_empty() {
                return Err(PError::obsolete_at(". to concatenate strings", "~", next));
            }
            if r.is_empty() || r.starts_with([';', ')', ']', '}']) {
                let detached = if !pending_dotty {
                    ""
                } else {
                    " (only basic method calls that exclusively use a dot can be detached)"
                };
                return Err(PError::fatal_at(
                    format!("X::Syntax::Malformed: Malformed postfix call{detached}"),
                    r,
                ));
            }
            return Err(PError::expected_at("method name", r));
        }

        // Private method call: target!Type::method(args) / target!method(args)
        // Also supports quoted names: target!"method"() / target!'method'()
        if rest.starts_with('!') && !rest.starts_with("!=") {
            if let Some((postfix_name, postfix_len)) =
                crate::parser::stmt::simple::match_user_declared_postfix_op(rest)
            {
                let private_name_len = parse_private_method_name(&rest[1..])
                    .map(|(remaining, _)| rest.len() - 1 - remaining.len())
                    .unwrap_or(0);
                // A declared postfix whose token consumes the whole private
                // method spelling wins the tie, as in Rakudo's longest-token
                // parse: `4!zz` is postfix:<!zz> when that operator exists.
                if postfix_len > private_name_len {
                    expr = user_postfix_call(&postfix_name, expr);
                    rest = &rest[postfix_len..];
                    continue;
                }
            }
            let after_bang = &rest[1..];
            if let Some((r, name)) = parse_private_method_name(after_bang) {
                let name = Symbol::intern(&name);
                crate::parser::private_calls::note(after_bang, name);
                // A slang's `methodop` token covers the `!` dotty too (rakudo's
                // `privop` is `'!' <methodop>`): `self!method (args)` may be a
                // private method call with the parenthesized args (Text::CSV's
                // `self!ready (0, $cf)` under Slang::Tuxic).
                let r = if !r.starts_with('(') && (r.starts_with(' ') || r.starts_with('\t')) {
                    let after_ws = r.trim_start_matches([' ', '\t']);
                    if after_ws.starts_with('(')
                        && crate::parser::stmt::simple::slang_methodop_takes_spaced_args(
                            after_bang, after_ws,
                        )?
                    {
                        after_ws
                    } else {
                        r
                    }
                } else {
                    r
                };
                if r.starts_with('(') {
                    let (r, _) = parse_char(r, '(')?;
                    let (r, _) = ws(r)?;
                    let (r, args) = parse_call_arg_list(r)?;
                    let (r, _) = ws(r)?;
                    let (r, _) = parse_char(r, ')')?;
                    expr = Expr::MethodCall {
                        target: Box::new(expr),
                        name,
                        args,
                        modifier: Some('!'),
                        quoted: false,
                        sugar: false,
                    };
                    rest = r;
                    continue;
                }
                // Check for colon-arg syntax: !method: arg, arg2
                let (r2, _) = ws(r)?;
                if starts_colon_args(r2) {
                    let r3 = &r2[1..];
                    let (r3, _) = ws(r3)?;
                    let (r3, first_arg) = listop_arg_expr_list_infix(r3)?;
                    let mut args = vec![first_arg];
                    let mut r_inner = r3;
                    loop {
                        let (r4, _) = ws(r_inner)?;
                        if !r4.starts_with(',') {
                            break;
                        }
                        let r4 = &r4[1..];
                        let (r4, _) = ws(r4)?;
                        // Handle a trailing comma before a statement terminator
                        // (`;` / `}`), the close of an enclosing group (`)` / `]`),
                        // or a statement modifier — Raku allows `(obj.m: 1, 2,)`,
                        // `[obj.m: 1, 2,]` and `obj.m: 1, unless $x` alike: the
                        // comma is an empty list slot and what follows belongs to
                        // the enclosing group or statement, not to the arg list.
                        // (`self.set-from-file: $!browser, #`[ $.debug ] unless
                        // $driver;` — WebDriver2.)
                        if r4.starts_with([';', '}', ')', ']'])
                            || r4.is_empty()
                            || crate::parser::stmt::modifier::is_stmt_modifier_after_trailing_comma(
                                r4,
                            )
                        {
                            r_inner = r4;
                            break;
                        }
                        let (r4, next) = listop_arg_expr_list_infix(r4)?;
                        args.push(next);
                        r_inner = r4;
                    }
                    expr = Expr::MethodCall {
                        target: Box::new(expr),
                        name,
                        args: crate::parser::primary::lift_list_infix_in_arg_list(args),
                        modifier: Some('!'),
                        quoted: false,
                        sugar: false,
                    };
                    rest = r_inner;
                    continue;
                }
                expr = Expr::MethodCall {
                    target: Box::new(expr),
                    name,
                    args: Vec::new(),
                    modifier: Some('!'),
                    quoted: false,
                    sugar: false,
                };
                rest = r;
                continue;
            }
            // Try quoted method name: self!"method"() / self!'method'()
            if let Some((r, qname)) = parse_quoted_method_name(after_bang)
                && r.starts_with('(')
            {
                let (r, _) = parse_char(r, '(')?;
                let (r, _) = ws(r)?;
                let (r, args) = parse_call_arg_list(r)?;
                let (r, _) = ws(r)?;
                let (r, _) = parse_char(r, ')')?;
                match qname {
                    QuotedMethodName::Static(name) => {
                        expr = Expr::MethodCall {
                            target: Box::new(expr),
                            name: Symbol::intern(&name),
                            args,
                            modifier: Some('!'),
                            quoted: true,
                            sugar: false,
                        };
                    }
                    QuotedMethodName::Dynamic(name_expr) => {
                        expr = Expr::DynamicMethodCall {
                            target: Box::new(expr),
                            name_expr: Box::new(name_expr),
                            args,
                            modifier: Some('!'),
                            quoted: true,
                        };
                    }
                }
                rest = r;
                continue;
            }
        }

        // Postfix symbolic lookup: expr::(key) -> expr.WHO{key}
        if let Some(after_scope) = rest.strip_prefix("::(") {
            let (r, _) = ws(after_scope)?;
            let (r, key_expr) = expression(r)?;
            let (r, _) = ws(r)?;
            let (r, _) = parse_char(r, ')')?;
            let who = Expr::MethodCall {
                target: Box::new(expr),
                name: Symbol::intern("WHO"),
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: false,
            };
            expr = Expr::Index {
                target: Box::new(who),
                index: Box::new(key_expr),
                is_positional: false,
                spelling: Default::default(),
            };
            rest = r;
            continue;
        }

        // User-declared postcircumfix operators: `expr⌊arg⌋` →
        // `postcircumfix:<⌊ ⌋>(expr, arg)`.
        //
        // Tried BEFORE the built-in `(...)` / `[...]` / `{...}` / `<...>`
        // subscripts, under the longest-token rule: `'0123456789'[- 1..3, 8]`
        // with `postcircumfix:<[- ]>` declared opens with the two-character
        // `[-`, which beats the built-in one-character `[` subscript. A
        // one-character opener that IS a built-in subscript opener ties, and the
        // built-in keeps it (mutsu does not let a user redefine the core
        // `postcircumfix:<[ ]>`), so those fall through untouched.
        if let Some((name, open_len, close_delim)) =
            crate::parser::stmt::simple::match_user_declared_postcircumfix_op(rest)
            && !(open_len == 1 && rest.starts_with(['(', '[', '{', '<']))
        {
            let open = &rest[..open_len];
            let r = &rest[open_len..];
            let (r, _) = ws(r)?;
            let mut args = vec![expr.clone()];
            // The bracket content is ONE argument parsed at comma (list)
            // precedence, not a positional argument list: rakudo reports the
            // call `'0123456789'[- 1..3, 8]` as `postcircumfix:<[- ]>(Str:D,
            // List:D)` — a single `(1..3, 8)` List, which is what makes the
            // operator's `+@indices` single-arg-rule slurpy see `[1..3, 8]`.
            // Parsing it with plain `expression()` stopped at the comma and
            // dropped everything after it.
            let r = if r.starts_with(close_delim.as_str()) {
                r
            } else {
                let (r2, arg) = crate::parser::stmt::assign::parse_comma_or_expr(r)?;
                // A lone `a => 1` is data, not a named argument.
                args.push(crate::parser::primary::ident::circumfix::positional_operand(arg));
                r2
            };
            let (r, _) = ws(r)?;
            if let Some(after) = r.strip_prefix(close_delim.as_str()) {
                expr = Expr::Call {
                    name: Symbol::intern(&name),
                    args,
                    listop: false,
                };
                rest = after;
                continue;
            }
            // Opener matched and an argument parsed, but the closing delimiter is
            // missing (e.g. `$a⟨5;`): the custom postcircumfix bracket is committed,
            // so this is a hard parse failure — X::Comp::FailGoal carrying the
            // operator's `dba` (`postcircumfix:sym<open close>`) and its `goal`.
            let dba = format!("postcircumfix:sym<{} {}>", open, close_delim);
            let goal = format!("'{}'", close_delim);
            return Err(crate::parser::primary::fail_goal_error_at(
                &dba,
                &goal,
                Some(r),
            ));
        }

        // CallOn: expr(args) — invoke any callable expression.
        if rest.starts_with('(') {
            let (r, _) = parse_char(rest, '(')?;
            let (r, _) = ws(r)?;
            let (r, args) = parse_call_arg_list(r)?;
            let (r, _) = ws(r)?;
            let (r, _) = parse_char(r, ')')?;
            reject_called_double_closure(&expr, rest)?;
            expr = Expr::CallOn {
                target: Box::new(expr),
                args,
            };
            rest = r;
            continue;
        }

        // Array indexing: [expr] or zen slice [] or multislice [a;b;c]
        if rest.starts_with('[') {
            let r = &rest[1..];
            let (r, _) = ws(r)?;
            // Zen slice: expr[] — returns expr unchanged (identity on lists)
            if let Some(after) = r.strip_prefix(']') {
                let (r_adv, _) = ws(after)?;
                // Binding to an array zen slice (`@a[] := ...`) is illegal; keep
                // the ZenSlice wrapper so the bind site can raise
                // X::Bind::ZenSlice instead of silently dropping the subscript.
                if r_adv.starts_with(":=") || r_adv.starts_with("::=") {
                    expr = Expr::ZenSlice(Box::new(expr));
                    rest = after;
                    continue;
                }
                // `@a[]:k` / `:v` / `:kv` / `:p` (and `:delete`): a zen slice
                // carrying a subscript adverb returns all keys/values just like
                // the whatever slice `@a[*]:adverb`, so model the empty subscript
                // as a Whatever index and let the adverb block below build the
                // adverb node. Without this the `[]` would be
                // dropped and the adverb mis-parsed as a colonpair argument.
                if scan_subscript_adverbs(r_adv).is_some() {
                    // A zen slice carrying an adverb behaves like the whatever
                    // slice for VALUES (all keys/values), so model the empty
                    // subscript as a Whatever index. Use a `Literal(Whatever)`
                    // (which evaluates to the same `Whatever`) rather than
                    // bare `Expr::Whatever` so the X::Adverb error path can tell a
                    // *zen* slice (`@a[]` → ".what" = "zen slice") apart from a
                    // *whatever* slice (`@a[*]` → "whatever slice").
                    expr = Expr::Index {
                        target: Box::new(expr),
                        index: Box::new(Expr::Literal(crate::ast::Literal::WHATEVER)),
                        is_positional: true,
                        spelling: Default::default(),
                    };
                    rest = after;
                    continue;
                }
                // A bare zen slice (`$a[]`) decontainerizes — keep the node so
                // the compiler can emit the deitemization (it is NOT a plain
                // identity for an itemized scalar-held array).
                expr = Expr::ZenSlice(Box::new(expr));
                rest = after;
                continue;
            }
            // Check for || syntax: @a[|| @indices]
            // || takes a list and treats each element as a dimension separator.
            // Before 6.e it is two `|` prefixes: a slip of the list.
            if r.starts_with("||")
                && !r.starts_with("|||")
                && crate::parser::current_language_version_starts_with("6.e")
            {
                let r2 = &r[2..];
                let (r2, _) = ws(r2)?;
                // Parse comma-separated list of dimension expressions
                let (r2, first) = expression(r2)?;
                let (mut r2, _) = ws(r2)?;
                let mut items = vec![first];
                while r2.starts_with(',') && !r2.starts_with(",,") {
                    let r3 = &r2[1..];
                    let (r3, _) = ws(r3)?;
                    if r3.starts_with(']') {
                        r2 = r3;
                        break;
                    }
                    let (r3, item) = expression(r3)?;
                    items.push(item);
                    let (r3, _) = ws(r3)?;
                    r2 = r3;
                }
                let (r2, _) = parse_char(r2, ']')?;
                let list_expr = if items.len() == 1 {
                    items.remove(0)
                } else {
                    Expr::ArrayLiteral(items)
                };
                expr = Expr::MultiDimIndex {
                    target: Box::new(expr),
                    is_positional: true,
                    dimensions: vec![list_expr],
                };
                rest = r2;
                continue;
            }
            let (r, parsed) = parse_bracket_indices_inner(r)?;
            let (r, _) = ws(r)?;
            let (r, _) = parse_char(r, ']')?;
            match parsed {
                ParsedBracketIndex::Single(ref index) => {
                    // Raku forbids explicit negative integer subscripts like @a[-1].
                    // Users must use *-1 instead.
                    // rakudo's grammar `sorry`s it: the parse goes on and the
                    // compile phase reports it (see `soft_sorry`).
                    if let Some(neg_val) = extract_negative_literal(index) {
                        crate::parser::soft_sorry::push(
                            make_negative_subscript_error(&neg_val),
                            rest.len(),
                        );
                    }
                    // Also forbid ranges ending in negative literals: @a[0..-1]
                    if let Some(neg_val) = extract_range_negative_end(index) {
                        crate::parser::soft_sorry::push(
                            make_negative_subscript_error(&neg_val),
                            rest.len(),
                        );
                    }
                    let ParsedBracketIndex::Single(index) = parsed else {
                        unreachable!()
                    };
                    let spelling = if came_from_dot
                        && (matches!(&expr, Expr::BareWord(_)) || expr.is_type_literal())
                    {
                        crate::ast::IndexSpelling::DottedBareword
                    } else {
                        Default::default()
                    };
                    expr = Expr::Index {
                        target: Box::new(expr),
                        index: Box::new(index),
                        is_positional: true,
                        spelling,
                    };
                }
                ParsedBracketIndex::MultiDim(dimensions) => {
                    expr = Expr::MultiDimIndex {
                        target: Box::new(expr),
                        is_positional: true,
                        dimensions,
                    };
                }
            }
            rest = r;
            continue;
        }

        // Hash indexing with angle brackets: %hash<key>, $hash<key>, @a[0]<key>, etc.
        // Only match when content is a simple word key (alphanumeric, no operators)
        // A tightly-bound `<...>` after a term is always a subscript — including
        // `<=>` / `<=foo>` (key `=` / `=foo`), which Rakudo also reads as a
        // subscript, never the `<=`/`<=>` infix (those need surrounding space).
        if rest.starts_with('<') && !rest.starts_with("<<") {
            let r = &rest[1..];
            // Find the balanced closing `>`, allowing nested `<...>` inside the
            // key: Rakudo balances angle brackets in an angle-word subscript, so
            // `%h<a<b>>` has the key `a<b>` and `%EXPORT<&trait_mod:<is>>` the key
            // `&trait_mod:<is>`. A plain `<foo>` closes at the first `>` as before.
            let mut depth = 1i32;
            let mut balanced_end = None;
            for (i, b) in r.bytes().enumerate() {
                match b {
                    b'<' => depth += 1,
                    b'>' => {
                        depth -= 1;
                        if depth == 0 {
                            balanced_end = Some(i);
                            break;
                        }
                    }
                    _ => {}
                }
            }
            let Some(end) = balanced_end else {
                crate::parser::unclosed::quote(crate::parser::unclosed::WORD_SUBSCRIPT, r);
                return Err(PError::expected_at("closing '>'", r));
            };
            let content = &r[..end];
            // A key with a nested (balanced) `<` is a single literal key: it is
            // not word-split and its characters are not validated as simple key
            // chars (angle brackets are not otherwise valid key chars).
            let nested_angle = content.contains('<');
            let keys = split_angle_words(content);
            let is_zen_angle = keys.is_empty();
            if !nested_angle
                && !is_zen_angle
                && keys
                    .iter()
                    .any(|key| key.is_empty() || !key.chars().all(is_angle_subscript_key_char))
            {
                return Err(PError::expected_at("angle index key", r));
            }
            let r = &r[end + 1..];
            // Angle-word subscript keys are val()-allomorphic like standalone
            // `<...>` words (see the `.<...>` postfix above). A nested-angle
            // key (`%h<a<b>>`) is a single literal Str key as before.
            let index_expr = if nested_angle {
                Expr::Literal(crate::ast::Literal::str(content.to_string()))
            } else if keys.len() == 1 {
                Expr::Literal(crate::parser::angle_word_literal(keys[0]))
            } else {
                Expr::ArrayLiteral(
                    keys.into_iter()
                        .map(|k| Expr::Literal(crate::parser::angle_word_literal(k)))
                        .collect(),
                )
            };
            let (indexed_expr, r) = if is_zen_angle {
                parse_zen_angle(expr, r)
            } else {
                (
                    Expr::Index {
                        target: Box::new(expr),
                        index: Box::new(index_expr),
                        is_positional: false,
                        spelling: crate::ast::IndexSpelling::Angle,
                    },
                    r,
                )
            };
            expr = indexed_expr;
            rest = r;
            continue;
        }

        // Guillemet postcircumfix subscript: expr«key» (equivalent to expr<key> with interpolation)
        // Must be checked before hyper ops consume «op» as infix hyper operator.
        if rest.starts_with('\u{00AB}') {
            let r = &rest['\u{00AB}'.len_utf8()..];
            if let Some(end) = crate::parser::primary::word_list_end(r, "«", "»") {
                let content = &r[..end];
                let r = &r[end + '\u{00BB}'.len_utf8()..];
                let (indexed_expr, r) = if split_angle_words(content).is_empty() {
                    parse_zen_angle(expr, r)
                } else {
                    (
                        Expr::Index {
                            target: Box::new(expr),
                            index: Box::new(crate::parser::primary::spelled_subscript_index_expr(
                                content, '«',
                            )?),
                            is_positional: false,
                            spelling: crate::ast::IndexSpelling::Angle,
                        },
                        r,
                    )
                };
                expr = indexed_expr;
                rest = r;
                continue;
            }
        }

        // ASCII `<<...>>` postcircumfix subscript: expr<<key>> — the ASCII twin of `«key»`,
        // an interpolating word-quote subscript (e.g. `%h<<$key>>`, `%h<<a b>>`). Must be
        // checked here (tight, no leading whitespace) before the outer expression parser
        // treats `<<` as an infix hyper operator (which requires surrounding whitespace).
        if rest.starts_with("<<") {
            let r = &rest[2..];
            if let Some(end) = crate::parser::primary::word_list_end(r, "<<", ">>") {
                let content = &r[..end];
                let r = &r[end + 2..];
                let (indexed_expr, r) = if split_angle_words(content).is_empty() {
                    parse_zen_angle(expr, r)
                } else {
                    (
                        Expr::Index {
                            target: Box::new(expr),
                            index: Box::new(crate::parser::primary::spelled_subscript_index_expr(
                                content, '<',
                            )?),
                            is_positional: false,
                            spelling: crate::ast::IndexSpelling::Angle,
                        },
                        r,
                    )
                };
                expr = indexed_expr;
                rest = r;
                continue;
            }
        }

        // Object constructor shorthand: Type{ :named(...) } / Type{ key => value, ... }.
        // Treat this as Type.new(...) for package/type barewords.
        // But NOT for sigilless variables (term symbols like \h), which should use
        // hash subscript semantics instead. Also NOT for `self` which uses hash subscript.
        // Also NOT for known routines: `routes{'/'}` is a hash subscript on the
        // call result (raku binds a no-whitespace `{` as postcircumfix), so a
        // declared or imported sub falls through to the Index arm below.
        if rest.starts_with('{')
            && !came_from_dot
            && matches!(&expr, Expr::BareWord(name) if {
                name != "self"
                && crate::parser::stmt::simple::match_user_declared_term_symbol(name).is_none()
                && !crate::parser::stmt::simple::is_user_declared_sub(name)
                && !crate::parser::is_imported_function(name)
            })
        {
            let r = &rest[1..];
            let (r, _) = ws(r)?;
            let (r, args) = if r.starts_with('}') {
                (r, Vec::new())
            } else {
                parse_call_arg_list(r)?
            };
            let (r, _) = ws(r)?;
            let (r, _) = parse_char(r, '}')?;
            expr = Expr::MethodCall {
                target: Box::new(expr),
                name: Symbol::intern("new"),
                args,
                modifier: None,
                quoted: false,
                sugar: false,
            };
            rest = r;
            continue;
        }

        // Hash hyperslice: %hash{**}:adverb. Before 6.e `**` is a key like
        // any other value.
        if rest.starts_with("{**}")
            && crate::parser::current_language_version_starts_with("6.e")
            && brace_is_postcircumfix(&expr, term_ends_with_ws)
        {
            let r = &rest[4..];
            let (r_adv, _) = ws(r)?;
            // The candidates ask for the adverb's name alone: `:!k` is `:k`.
            let negated = r_adv.strip_prefix(":!").map(|name| format!(":{name}"));
            let negation = usize::from(negated.is_some());
            let written = r_adv;
            let r_adv = negated.as_deref().unwrap_or(r_adv);
            let (adverb, r) = if r_adv.starts_with(":deepkv")
                && !is_ident_char(r_adv.as_bytes().get(7).copied())
            {
                (HyperSliceAdverb::DeepKv, &written[negation + 7..])
            } else if r_adv.starts_with(":deepk")
                && !is_ident_char(r_adv.as_bytes().get(6).copied())
            {
                (HyperSliceAdverb::DeepK, &written[negation + 6..])
            } else if r_adv.starts_with(":tree") && !is_ident_char(r_adv.as_bytes().get(5).copied())
            {
                (HyperSliceAdverb::Tree, &written[negation + 5..])
            } else if r_adv.starts_with(":kv") && !is_ident_char(r_adv.as_bytes().get(3).copied()) {
                (HyperSliceAdverb::Kv, &written[negation + 3..])
            } else if r_adv.starts_with(":k") && !is_ident_char(r_adv.as_bytes().get(2).copied()) {
                (HyperSliceAdverb::K, &written[negation + 2..])
            } else if r_adv.starts_with(":v") && !is_ident_char(r_adv.as_bytes().get(2).copied()) {
                (HyperSliceAdverb::V, &written[negation + 2..])
            } else if r_adv.starts_with(":p") && !is_ident_char(r_adv.as_bytes().get(2).copied()) {
                // The core operator takes no `:p`; it answers the values.
                (HyperSliceAdverb::V, &written[negation + 2..])
            } else if (r_adv.starts_with(":exists") || r_adv.starts_with(":delete"))
                && !is_ident_char(r_adv.as_bytes().get(7).copied())
            {
                // Nor these two.
                (HyperSliceAdverb::V, &written[negation + 7..])
            } else {
                (HyperSliceAdverb::V, r)
            };
            expr = Expr::HyperSlice {
                target: Box::new(expr),
                adverb,
            };
            rest = r;
            continue;
        }

        // Hash dimension splat: %hash{||@keys} or %hash{|| <a b>, "d"} — the
        // single list expression supplies the semicolon dimensions. Parses to a
        // one-dimension `MultiDimIndex` (mirroring the array-side `@a[||@i]`),
        // which the runtime spreads via `expand_pipe_multidim_dims`; the plain
        // lvalue rewrite (`MultiDimIndexAssign`) and subscript adverbs then
        // apply unchanged.
        if rest.starts_with("{||")
            && crate::parser::current_language_version_starts_with("6.e")
            && brace_is_postcircumfix(&expr, term_ends_with_ws)
        {
            let r = &rest[3..];
            let (r, _) = ws(r)?;
            let (r, first) = expression_no_sequence(r)?;
            let (r, _) = ws(r)?;
            // Check for comma-separated list of dimension keys
            let keys_expr = if r.starts_with(',') {
                let mut items = vec![first];
                let mut r = r;
                while r.starts_with(',') {
                    let (r2, _) = parse_char(r, ',')?;
                    let (r2, _) = ws(r2)?;
                    if r2.starts_with('}') {
                        r = r2;
                        break;
                    }
                    let (r2, item) = expression_no_sequence(r2)?;
                    items.push(item);
                    let (r2, _) = ws(r2)?;
                    r = r2;
                }
                let (r2, _) = parse_char(r, '}')?;
                expr = Expr::MultiDimIndex {
                    target: Box::new(expr),
                    is_positional: false,
                    dimensions: vec![Expr::ArrayLiteral(items)],
                };
                rest = r2;
                continue;
            } else {
                first
            };
            let (r, _) = parse_char(r, '}')?;
            expr = Expr::MultiDimIndex {
                target: Box::new(expr),
                is_positional: false,
                dimensions: vec![keys_expr],
            };
            rest = r;
            continue;
        }

        // Hash indexing with braces: %hash{"key"}, %hash{$var}, @a[0]{"key"}, etc.
        // Also handles sigilless variables (BareWord) that are declared term symbols,
        // and literal values (e.g. 5{'c'} which should produce a Failure).
        if rest.starts_with('{') && brace_is_postcircumfix(&expr, term_ends_with_ws) {
            let r = &rest[1..];
            let (r, _) = ws(r)?;
            // Empty hash subscript (%h{}) is a zen slice — returns the hash itself
            // (which iterates as pairs), unlike %h{*} which returns values.
            // However, %h{}:exists and %h{}:delete need Index{Whatever} for adverb handling.
            if let Some(r) = r.strip_prefix('}') {
                let (r_adv, _) = ws(r)?;
                // `%h{}` followed by ANY subscript adverb (`:exists`/`:delete`,
                // `:k`/`:v`/`:kv`/`:p` and their negations/args, or an unknown
                // `:foo`) is kept as Index{Whatever} so the shared adverb-parsing
                // loop below handles the slice semantics and X::Adverb validation.
                // A bare `%h{}` with no adverb stays a ZenSlice.
                if scan_subscript_adverbs(r_adv).is_some() {
                    // Keep as Index with Whatever so adverb processing works
                    expr = Expr::Index {
                        target: Box::new(expr),
                        index: Box::new(Expr::Literal(crate::ast::Literal::WHATEVER)),
                        is_positional: false,
                        spelling: Default::default(),
                    };
                    rest = r;
                    continue;
                }
                expr = Expr::spelled(Expr::ZenSlice(Box::new(expr)), || {
                    crate::ast::spelled::Spelling::ZenBrackets('{')
                });
                rest = r;
                continue;
            }
            let (r, parsed) = {
                let (r, parsed) = parse_bracket_indices_inner(r)?;
                let (r, _) = ws(r)?;
                let (r, _) = parse_char(r, '}')?;
                (r, parsed)
            };
            match parsed {
                ParsedBracketIndex::MultiDim(dimensions) => {
                    expr = Expr::MultiDimIndex {
                        target: Box::new(expr),
                        is_positional: false,
                        dimensions,
                    };
                    rest = r;
                    continue;
                }
                ParsedBracketIndex::Single(index) => {
                    expr = Expr::Index {
                        target: Box::new(expr),
                        index: Box::new(index),
                        is_positional: false,
                        spelling: Default::default(),
                    };
                }
            }
            rest = r;
            continue;
        }

        // Adverbs on a subscript (`@a[0]:exists`, `%h<a>:delete:k`, `@a[1] :foo`):
        // the colonpairs written after it, kept as the postcircumfix's own.
        if matches!(&expr, Expr::Index { .. } | Expr::MultiDimIndex { .. }) {
            let (r_adv, _) = ws(rest)?;
            if let Some((r_after, pairs)) = scan_subscript_adverbs(r_adv) {
                super::adverb::reject_type_application_adverb(&expr, rest)?;
                expr = subscript_adverbs_expr(expr, pairs);
                rest = r_after;
                continue;
            }
        }

        // Hyper method call: »/>> followed by .method or method name
        // Also hyper postfix: » followed by superscript digits (e.g. »²)
        // Hyper `.=`: `@a».=abs`.
        if let Some(after) = rest
            .strip_prefix("».=")
            .or_else(|| rest.strip_prefix(">>.="))
            && !after.starts_with(['=', '>'])
        {
            (rest, expr) = super::dot_assign::parse_hyper_dot_assign(after, expr)?;
            continue;
        }
        if rest.starts_with('\u{00BB}') || rest.starts_with(">>") {
            let after_hyper = if rest.starts_with('\u{00BB}') {
                &rest['\u{00BB}'.len_utf8()..]
            } else {
                &rest[2..]
            };
            let after_hyper = consume_unspace(after_hyper);
            // Hyper `.=` assignment: `@a».=abs`, also as an argument
            // (`say @a».=abs`, #22962).
            if let Some(after_eq) = after_hyper.strip_prefix(".=") {
                if !matches!(
                    expr,
                    Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::Index { .. }
                ) {
                    break;
                }
                let (r, _) = ws(after_eq)?;
                let (r, method_name) = crate::parser::primary::var::parse_ident_with_hyphens(r)?;
                let (r, args) = if r.starts_with('(') {
                    let (r, _) = parse_char(r, '(')?;
                    let (r, _) = ws(r)?;
                    let (r, args) = parse_call_arg_list(r)?;
                    let (r, _) = ws(r)?;
                    let (r, _) = parse_char(r, ')')?;
                    (r, args)
                } else {
                    (r, Vec::new())
                };
                let call = Expr::HyperMethodCall {
                    target: Box::new(expr.clone()),
                    name: Symbol::intern(method_name),
                    args,
                    modifier: None,
                    quoted: false,
                };
                expr = crate::parser::stmt::assign::written_dotty_assignment(expr, call);
                rest = r;
                continue;
            }
            // Hyper postfix update: expr>>++ / expr>>-- / expr>>.++ / expr>>.--
            {
                let (update_input, dot_prefix) =
                    if let Some(stripped) = after_hyper.strip_prefix('.') {
                        (stripped, 1)
                    } else {
                        (after_hyper, 0)
                    };
                if let Some((op, len)) = parse_postfix_update_op(update_input) {
                    let name = match op.token_kind() {
                        TokenKind::PlusPlus => "postfix:<++>",
                        TokenKind::MinusMinus => "postfix:<-->",
                        _ => unreachable!("postfix update parser returned unexpected token"),
                    };
                    expr = Expr::HyperMethodCall {
                        target: Box::new(expr),
                        name: Symbol::intern(name),
                        args: Vec::new(),
                        modifier: None,
                        quoted: false,
                    };
                    rest = &after_hyper[dot_prefix + len..];
                    continue;
                }
            }
            // Check for hyper + superscript exponent: »²
            if let Some((exp, len)) = parse_superscript_exp(after_hyper) {
                rest = &after_hyper[len..];
                expr = Expr::spelled(
                    Expr::HyperOp {
                        op: "**".to_string(),
                        left: Box::new(expr),
                        right: Box::new(Expr::Literal(exp)),
                        dwim_left: false,
                        dwim_right: true,
                    },
                    || crate::ast::spelled::Spelling::SuperscriptPower,
                );
                continue;
            }
            // Hyper indexing: expr»[idx] / expr».[idx] (or >> forms) => expr».AT-POS(idx)
            let hyper_index_input = after_hyper
                .strip_prefix(".[")
                .map(|r| (r, true))
                .or_else(|| after_hyper.strip_prefix('[').map(|r| (r, false)));
            if let Some((r, _dotted)) = hyper_index_input {
                let (r, _) = ws(r)?;
                if let Some(after) = r.strip_prefix(']') {
                    // An empty hyper subscript decontainerizes each element;
                    // `@header>>[].flat` is the idiom used by
                    // Data::StaticTable to flatten a selected row.  The plain
                    // `[]` form is represented by `ZenSlice`, but the hyper
                    // form needs a per-element operation so it cannot be a
                    // no-op here.
                    expr = Expr::HyperMethodCall {
                        target: Box::new(expr),
                        name: Symbol::intern("__mutsu_hyper_zen"),
                        args: Vec::new(),
                        modifier: None,
                        quoted: false,
                    };
                    rest = after;
                    continue;
                }
                let (r, parsed) = parse_bracket_indices_inner(r)?;
                let (r, _) = ws(r)?;
                let (r, _) = parse_char(r, ']')?;
                // A semicolon-separated multi-dim index (`».[1;1]`) must pass
                // each dimension as its own AT-POS argument so that per-item
                // dispatch performs nested/true-multidim indexing (matching
                // the non-hyper `@a[1;1]` -> MultiDimIndex desugaring),
                // instead of indexing with a single ArrayLiteral key.
                let args = match parsed {
                    ParsedBracketIndex::Single(index) => vec![index],
                    ParsedBracketIndex::MultiDim(dimensions) => dimensions,
                };
                expr = Expr::HyperMethodCall {
                    target: Box::new(expr),
                    name: Symbol::intern(if args.len() == 1 {
                        "postcircumfix:<[ ]>"
                    } else {
                        "AT-POS"
                    }),
                    args,
                    modifier: None,
                    quoted: false,
                };
                rest = r;
                continue;
            }
            // A zen angle slice `»<>` / `».<>` is the hyper zen `»{}`.
            if let Some(after) = after_hyper
                .strip_prefix(".<>")
                .or_else(|| after_hyper.strip_prefix("<>"))
            {
                expr = hyper_zen_key_slice(expr);
                rest = after;
                continue;
            }
            // Hyper associative indexing: expr»{key} / expr».{key} (or >> forms)
            // => expr».AT-KEY(key). Mirrors the AT-POS block above but with braces.
            let hyper_key_input = after_hyper
                .strip_prefix(".{")
                .or_else(|| after_hyper.strip_prefix('{'));
            if let Some(r) = hyper_key_input {
                let (r, _) = ws(r)?;
                if let Some(after) = r.strip_prefix('}') {
                    expr = hyper_zen_key_slice(expr);
                    rest = after;
                    continue;
                }
                let (r, parsed) = parse_bracket_indices_inner(r)?;
                let (r, _) = ws(r)?;
                let (r, _) = parse_char(r, '}')?;
                let args = match parsed {
                    ParsedBracketIndex::Single(index) => vec![index],
                    ParsedBracketIndex::MultiDim(dimensions) => dimensions,
                };
                expr = Expr::HyperMethodCall {
                    target: Box::new(expr),
                    name: Symbol::intern(if args.len() == 1 {
                        "postcircumfix:<{ }>"
                    } else {
                        "AT-KEY"
                    }),
                    args,
                    modifier: None,
                    quoted: false,
                };
                rest = r;
                continue;
            }
            // Hyper postfix with user-declared postfix operator: »??? / >>???
            // Only match when NOT preceded by dot (dotted form is a method call)
            if !after_hyper.starts_with('.')
                && let Some((full_name, consumed)) =
                    crate::parser::stmt::simple::match_user_declared_postfix_op(after_hyper)
            {
                expr = Expr::HyperMethodCall {
                    target: Box::new(expr),
                    name: Symbol::intern(&full_name),
                    args: Vec::new(),
                    modifier: None,
                    quoted: false,
                };
                rest = &after_hyper[consumed..];
                continue;
            }

            super::helpers::reject_hyper_without_postfix(after_hyper)?;

            // Check for ».method / >>.method and modifier forms like ».?method, ».+method, »!Type::meth.
            let had_dot = after_hyper.starts_with('.');
            let r = after_hyper
                .strip_prefix('.')
                .map_or(after_hyper, consume_unspace);
            // `».^meth` / `>>.^meth` does NOT distribute: `».` hypers ordinary
            // method calls, and rakudo applies the metamethod to the CONTAINER
            // (`my @a = Int, Str; @a>>.^name` is `"Array"`, not
            // `["Int", "Str"]`). The other introspection dotties mutsu already
            // treats this way (`».WHAT`/`».HOW`/`».VAR`/`».DEFINITE` all answer
            // about the container in both implementations); only the `.^` form
            // was distributing. Hand the `.^meth` back to the plain dotted-call
            // branch at the top of this loop, with `expr` untouched, so it
            // compiles exactly as the hyper-less spelling would.
            if had_dot
                && let Some(after_caret) = r.strip_prefix('^')
                && after_caret.chars().next().is_some_and(|c| {
                    c.is_alphanumeric() || matches!(c, '_' | '$' | '@' | '%' | '&')
                })
            {
                rest = after_hyper;
                hyper_meta_wait = 2;
                continue;
            }
            // Hyper dotted postfix update: >>.++ / >>.--
            if let Some((op, len)) = parse_postfix_update_op(r) {
                let name = match op.token_kind() {
                    TokenKind::PlusPlus => "postfix:<++>",
                    TokenKind::MinusMinus => "postfix:<-->",
                    _ => unreachable!("postfix update parser returned unexpected token"),
                };
                expr = Expr::HyperMethodCall {
                    target: Box::new(expr),
                    name: Symbol::intern(name),
                    args: Vec::new(),
                    modifier: None,
                    quoted: false,
                };
                rest = &r[len..];
                continue;
            }
            // Only consume a modifier character if followed by a valid method name
            // start (alphanumeric, _, $, @, %, &, ", <, (). This avoids
            // misinterpreting user-defined postfix operators like ??? where the
            // leading ? is not a modifier.
            let modifier_followed_by_name = |stripped: &str| -> bool {
                stripped.chars().next().is_some_and(|c| {
                    c.is_alphanumeric()
                        || matches!(c, '_' | '$' | '@' | '%' | '&' | '"' | '<' | '(')
                })
            };
            let (r, modifier) = if let Some(stripped) = r.strip_prefix('?') {
                if modifier_followed_by_name(stripped) {
                    (stripped, Some('?'))
                } else {
                    (r, None)
                }
            } else if let Some(stripped) = r.strip_prefix('^') {
                if modifier_followed_by_name(stripped) {
                    (stripped, Some('^'))
                } else {
                    (r, None)
                }
            } else if let Some(stripped) = r.strip_prefix('+') {
                if modifier_followed_by_name(stripped) {
                    (stripped, Some('+'))
                } else {
                    (r, None)
                }
            } else if r.starts_with('*') && !r.starts_with("**") {
                let stripped = &r[1..];
                if modifier_followed_by_name(stripped) {
                    (stripped, Some('*'))
                } else {
                    (r, None)
                }
            } else if let Some(stripped) = r.strip_prefix('!') {
                if modifier_followed_by_name(stripped) {
                    (stripped, Some('!'))
                } else {
                    (r, None)
                }
            } else {
                (r, None)
            };

            // Hyper postcircumfix call-on: >>.(args) — invoke each element as a callable
            if r.starts_with('(') {
                let (r, _) = parse_char(r, '(')?;
                let (r, _) = ws(r)?;
                let (r, args) = parse_call_arg_list(r)?;
                let (r, _) = ws(r)?;
                let (r, _) = parse_char(r, ')')?;
                expr = Expr::spelled(
                    Expr::HyperMethodCall {
                        target: Box::new(expr),
                        name: Symbol::intern("CALL-ME"),
                        args,
                        modifier,
                        quoted: false,
                    },
                    || crate::ast::spelled::Spelling::HyperCallTerm,
                );
                rest = r;
                continue;
            }

            // Hyper postcircumfix key lookup: >>.<a>
            if r.starts_with('<')
                && !r.starts_with("<=")
                && !r.starts_with("<<")
                && !r.starts_with("<=>")
            {
                let r2 = &r[1..];
                if let Some(end) = r2.find('>') {
                    let content = &r2[..end];
                    let keys = split_angle_words(content);
                    if !keys.is_empty()
                        && keys.iter().all(|key| {
                            !key.is_empty() && key.chars().all(is_angle_subscript_key_char)
                        })
                    {
                        // val()-allomorphic keys, matching the plain `<...>`
                        // subscript above.
                        let args = if keys.len() == 1 {
                            vec![Expr::Literal(crate::parser::angle_word_literal(keys[0]))]
                        } else {
                            vec![Expr::ArrayLiteral(
                                keys.into_iter()
                                    .map(|k| Expr::Literal(crate::parser::angle_word_literal(k)))
                                    .collect(),
                            )]
                        };
                        // `».<a b>` slices each element (`.{'a','b'}`); a bare
                        // `AT-KEY` would look up the list as one key.
                        let slice = args.len() == 1 && matches!(args[0], Expr::ArrayLiteral(_));
                        // The raw text stays on the key so the RakuAST view can
                        // tell `».<a b>` from an explicit `».AT-KEY("a")`.
                        let args = args
                            .into_iter()
                            .map(|arg| {
                                Expr::spelled(arg, || {
                                    crate::ast::spelled::Spelling::Words(content.into())
                                })
                            })
                            .collect();
                        expr = Expr::HyperMethodCall {
                            target: Box::new(expr),
                            name: Symbol::intern(if slice {
                                "postcircumfix:<{ }>"
                            } else {
                                "AT-KEY"
                            }),
                            args,
                            modifier,
                            quoted: false,
                        };
                        rest = &r2[end + 1..];
                        continue;
                    }
                }
            }

            // User-declared postfix operator in dotted form (».??? / >>.???) is
            // only allowed for *non-wordy* (symbolic) operators. A wordy postfix
            // like `foo` in dotted form is a plain method call (and throws
            // X::Method::NotFound if no such method exists), per S03:
            // `@a».???` calls `postfix:<???>`, but `@a».foo` looks up a method.
            if modifier.is_none()
                && let Some((full_name, consumed)) =
                    crate::parser::stmt::simple::match_user_declared_postfix_op(r)
            {
                let inner = full_name
                    .strip_prefix("postfix:<")
                    .and_then(|s| s.strip_suffix('>'))
                    .unwrap_or("");
                let is_wordy = inner
                    .chars()
                    .next()
                    .is_some_and(|c| c.is_alphabetic() || c == '_')
                    && inner
                        .chars()
                        .all(|c| c.is_alphanumeric() || c == '_' || c == '-');
                if !is_wordy {
                    expr = Expr::HyperMethodCall {
                        target: Box::new(expr),
                        name: Symbol::intern(&full_name),
                        args: Vec::new(),
                        modifier: None,
                        quoted: false,
                    };
                    rest = &r[consumed..];
                    continue;
                }
                // Wordy postfix in dotted form: fall through to method-name
                // parsing so it dispatches as a method call.
            }

            // Hyper with quoted method name: ».""() / »."name"() / »."{expr}"()
            if let Some((r_after, qname)) = parse_called_quoted_method_name(r)? {
                let (r_after, _) = ws(r_after)?;
                let (r_final, args) = if r_after.starts_with('(') {
                    let (r2, _) = parse_char(r_after, '(')?;
                    let (r2, _) = ws(r2)?;
                    let (r2, a) = parse_call_arg_list(r2)?;
                    let (r2, _) = ws(r2)?;
                    let (r2, _) = parse_char(r2, ')')?;
                    (r2, a)
                } else {
                    (r_after, vec![])
                };
                match qname {
                    QuotedMethodName::Static(mname) => {
                        expr = Expr::HyperMethodCall {
                            target: Box::new(expr),
                            name: Symbol::intern(&mname),
                            args,
                            modifier,
                            quoted: true,
                        };
                    }
                    QuotedMethodName::Dynamic(name_expr) => {
                        expr = Expr::HyperMethodCallDynamic {
                            target: Box::new(expr),
                            name_expr: Box::new(name_expr),
                            args,
                            modifier,
                        };
                    }
                }
                rest = r_final;
                continue;
            }

            // Static method names (includes private owner qualification in `!Type::method`)
            let parsed_static_name = if modifier == Some('!') {
                parse_private_method_name(r)
            } else {
                take_while1(r, |c: char| c.is_alphanumeric() || c == '_' || c == '-')
                    .ok()
                    .map(|(rr, name)| (rr, name.to_string()))
            };
            // Qualified method name: C::x (e.g., `».Any::elems`), mirroring the
            // non-hyper `.method` parse above. Skipped for `!Type::method`
            // (already fully qualified by `parse_private_method_name`).
            let parsed_static_name = if modifier != Some('!') {
                parsed_static_name.map(|(r, mut qualified)| {
                    let mut r = r;
                    while let Some(after_colons) = r.strip_prefix("::") {
                        if let Ok((r2, part)) = take_while1(after_colons, |c: char| {
                            c.is_alphanumeric() || c == '_' || c == '-'
                        }) {
                            qualified.push_str("::");
                            qualified.push_str(part);
                            r = r2;
                        } else {
                            break;
                        }
                    }
                    (r, qualified)
                })
            } else {
                parsed_static_name
            };
            if let Some((r, name)) = parsed_static_name {
                let name = crate::parser::stmt::simple::l10n_alias(&name).unwrap_or(name);
                // Bare (non-dotted) hyper postfix on a builtin wordy postfix
                // operator (currently just `i`, e.g. `@a»i`) calls the
                // *operator* (`&postfix:<i>`), not a method — `i` is not a
                // real dispatchable method (`@a».i` correctly throws
                // X::Method::NotFound). Mirrors the non-hyper `4\i` vs `4.i`
                // distinction (`strip_imaginary_suffix` in `primary/number.rs`).
                let name = if !had_dot && modifier.is_none() && name == "i" {
                    Symbol::intern("postfix:<i>")
                } else {
                    Symbol::intern(&name)
                };
                if r.starts_with('(') {
                    let (r, _) = parse_char(r, '(')?;
                    let (r, _) = ws(r)?;
                    let (r, args) = parse_call_arg_list(r)?;
                    let (r, _) = ws(r)?;
                    let (r, _) = parse_char(r, ')')?;
                    expr = Expr::HyperMethodCall {
                        target: Box::new(expr),
                        name,
                        args,
                        modifier,
                        quoted: false,
                    };
                    rest = r;
                    continue;
                }
                // Colon-arg syntax: »name: arg, arg2 (no space before the colon).
                // A space before ':' means an adverb (colon-pair) argument instead.
                let has_space_before_colon =
                    r.starts_with(' ') || r.starts_with('\t') || r.starts_with('\n');
                let (r_cln, _) = ws(r)?;
                if starts_colon_args(r_cln) {
                    let (r3, first_arg) = if has_space_before_colon {
                        colonpair_expr(r_cln)?
                    } else {
                        let r3 = &r_cln[1..];
                        let (r3, _) = ws(r3)?;
                        listop_arg_expr_list_infix(r3)?
                    };
                    let mut args = vec![first_arg];
                    let mut r_inner = r3;
                    loop {
                        let (r4, _) = ws(r_inner)?;
                        if starts_adverb(r4)
                            && let Ok((r5, next)) = colonpair_expr(r4)
                        {
                            args.push(next);
                            r_inner = r5;
                            continue;
                        }
                        // As for the plain method call above: a space-separated
                        // adverb takes no positional list after the comma.
                        if has_space_before_colon || !r4.starts_with(',') {
                            break;
                        }
                        let r4 = &r4[1..];
                        let (r4, _) = ws(r4)?;
                        if r4.starts_with(';') || r4.starts_with('}') || r4.is_empty() {
                            r_inner = r4;
                            break;
                        }
                        let (r4, next) = listop_arg_expr_list_infix(r4)?;
                        args.push(next);
                        r_inner = r4;
                    }
                    expr = Expr::HyperMethodCall {
                        target: Box::new(expr),
                        name,
                        args: crate::parser::primary::lift_list_infix_in_arg_list(args),
                        modifier,
                        quoted: false,
                    };
                    rest = r_inner;
                    continue;
                }
                expr = Expr::HyperMethodCall {
                    target: Box::new(expr),
                    name,
                    args: Vec::new(),
                    modifier,
                    quoted: false,
                };
                rest = r;
                continue;
            }

            // Quoted method names: »."foo"(...), ».+"$method"(...)
            if let Some((r, qname)) = parse_called_quoted_method_name(r)? {
                let (r, _) = parse_char(r, '(')?;
                let (r, _) = ws(r)?;
                let (r, args) = parse_call_arg_list(r)?;
                let (r, _) = ws(r)?;
                let (r, _) = parse_char(r, ')')?;
                match qname {
                    QuotedMethodName::Static(name) => {
                        expr = Expr::HyperMethodCall {
                            target: Box::new(expr),
                            name: Symbol::intern(&name),
                            args,
                            modifier,
                            quoted: true,
                        };
                    }
                    QuotedMethodName::Dynamic(name_expr) => {
                        expr = Expr::HyperMethodCallDynamic {
                            target: Box::new(expr),
                            name_expr: Box::new(name_expr),
                            args,
                            modifier,
                        };
                    }
                }
                rest = r;
                continue;
            }

            // Dynamic method name via sigiled expression: ».$meth, ».&code(...)
            if r.starts_with('$') || r.starts_with('@') || r.starts_with('%') || r.starts_with('&')
            {
                if r.starts_with("$(") || r.starts_with("&(") {
                    let r_name = &r[2..];
                    let (r_name, _) = ws(r_name)?;
                    let (r_name, name_expr) = expression(r_name)?;
                    let (r_name, _) = ws(r_name)?;
                    let (r_name, _) = parse_char(r_name, ')')?;
                    // Only an argument list may follow whitespace; otherwise the
                    // whitespace belongs to the next infix (`».&(…) <<*>> @w`).
                    let r_before_ws = r_name;
                    let (r_name, _) = ws(r_name)?;
                    if r_name.starts_with('(') {
                        let (r_name, _) = parse_char(r_name, '(')?;
                        let (r_name, _) = ws(r_name)?;
                        let (r_name, args) = parse_call_arg_list(r_name)?;
                        let (r_name, _) = ws(r_name)?;
                        let (r_name, _) = parse_char(r_name, ')')?;
                        expr = Expr::HyperMethodCallDynamic {
                            target: Box::new(expr),
                            name_expr: Box::new(name_expr),
                            args,
                            modifier,
                        };
                        rest = r_name;
                        continue;
                    }
                    expr = Expr::HyperMethodCallDynamic {
                        target: Box::new(expr),
                        name_expr: Box::new(name_expr),
                        args: Vec::new(),
                        modifier,
                    };
                    rest = r_before_ws;
                    continue;
                }
                let (r_name, name_expr) = crate::parser::primary::primary(r)?;
                // As above: `».&f <<*>> @w` is `(».&f) <<*>> @w`, so the
                // whitespace is not consumed unless an argument list follows.
                let r_before_ws = r_name;
                let (r_name, _) = ws(r_name)?;
                if r_name.starts_with('(') {
                    let (r_name, _) = parse_char(r_name, '(')?;
                    let (r_name, _) = ws(r_name)?;
                    let (r_name, args) = parse_call_arg_list(r_name)?;
                    let (r_name, _) = ws(r_name)?;
                    let (r_name, _) = parse_char(r_name, ')')?;
                    expr = Expr::HyperMethodCallDynamic {
                        target: Box::new(expr),
                        name_expr: Box::new(name_expr),
                        args,
                        modifier,
                    };
                    rest = r_name;
                    continue;
                }
                expr = Expr::HyperMethodCallDynamic {
                    target: Box::new(expr),
                    name_expr: Box::new(name_expr),
                    args: Vec::new(),
                    modifier,
                };
                rest = r_before_ws;
                continue;
            }
        }

        // Atomic postfix updates: $x⚛++ / $x⚛--
        if let Some(after_atomic) = rest.strip_prefix("⚛++") {
            rest = after_atomic;
            if let Some(call) = atomic_operator_call("postfix:<⚛++>", &expr) {
                expr = call;
            } else {
                expr = Expr::PostfixOp {
                    op: TokenKind::PlusPlus,
                    expr: Box::new(expr),
                };
            }
            continue;
        }
        if let Some(after_atomic) = rest.strip_prefix("⚛--") {
            rest = after_atomic;
            if let Some(call) = atomic_operator_call("postfix:<⚛-->", &expr) {
                expr = call;
            } else {
                expr = Expr::PostfixOp {
                    op: TokenKind::MinusMinus,
                    expr: Box::new(expr),
                };
            }
            continue;
        }

        // Postfix ++ and --, unless a longer declared postfix starts with one
        // (`sub postfix:<++z>`).
        if let Some((op, len)) = parse_postfix_update_op(rest)
            && crate::parser::stmt::simple::match_user_declared_postfix_op(rest)
                .is_none_or(|(_, declared)| declared <= len)
        {
            // A user-declared `postfix:<++>`/`postfix:<-->` makes the operator a
            // multi whose candidate set includes the native implementation, so
            // emit a call and let runtime dispatch rank the two (the native side
            // is `core_increment_candidate_wins`). Without a user declaration
            // there is nothing to rank and the dedicated opcode stays.
            let symbol = if matches!(op, crate::parser::expr::operators::PostfixUpdateOp::Inc) {
                "++"
            } else {
                "--"
            };
            if crate::parser::stmt::simple::is_user_declared_postfix_sub(symbol) {
                rest = &rest[len..];
                expr = user_postfix_call(&format!("postfix:<{}>", symbol), expr);
                continue;
            }
            rest = &rest[len..];
            expr = Expr::PostfixOp {
                op: op.token_kind(),
                expr: Box::new(expr),
            };
            continue;
        }

        // Custom postfix operator call: $x§ -> postfix:<§>($x)
        // Set when a declared postfix is left for the pending prefix to apply; the
        // generic operator-character scan below must not take it either.
        let mut postfix_deferred = false;
        if let Some((name, len)) = crate::parser::stmt::simple::match_user_declared_postfix_op(rest)
        {
            let after = &rest[len..];
            // A word character after the operator normally means we matched inside a longer
            // identifier, not an operator. But two alphabetic postfixes can chain (`4.0kV`
            // is `postfix:<V>(postfix:<k>(4.0))`), so a following *declared* postfix is a
            // real boundary.
            let ident_continuation = after
                .as_bytes()
                .first()
                .copied()
                .is_some_and(|b| is_ident_char(Some(b)))
                && crate::parser::stmt::simple::match_user_declared_postfix_op(after).is_none();
            if !ident_continuation {
                // A postfix declared looser than the user-defined prefix whose operand we
                // are currently inside belongs to the whole prefix call, so leave it for the
                // prefix branch. Outside such an operand there is nothing looser to wait
                // for, and the postfix binds to the term it follows -- which is how a plain
                // `4.7k` (postfix:<k> is tighter(&infix:<*>)) gets consumed at all.
                let post_prec = crate::parser::stmt::simple::lookup_postfix_precedence(&name);
                let pending = PENDING_PREFIX_LEVEL
                    .with(|c| c.get())
                    .or_else(|| PENDING_BUILTIN_PREFIX_LEVEL.with(|c| c.get()));
                let defer_to_prefix = match (post_prec, pending) {
                    (Some(p), Some(prefix_level)) => p < prefix_level,
                    _ => false,
                };
                if defer_to_prefix {
                    // Don't consume this postfix here; let it be consumed at prefix level
                    postfix_deferred = true;
                } else {
                    expr = user_postfix_call(&name, expr);
                    rest = after;
                    continue;
                }
            }
        }

        // `1× 2`: a core infix glued to its left operand is no undeclared
        // postfix (#23182).
        if !postfix_deferred
            && crate::core_infix_names::longest_core_symbolic_infix(rest).is_none()
            && let Some((op, len)) = parse_custom_postfix_operator(rest)
        {
            let after = &rest[len..];
            if is_postfix_operator_boundary(after) {
                if postfix_may_be_declared(&op) {
                    expr = user_postfix_call(&format!("postfix:<{op}>"), expr);
                    rest = after;
                    continue;
                }
                reject_undeclared_postfix(rest)?;
            }
        }

        // Postfix call adverbs: call():k, call():x(42), call():{ ... }
        // Parse as additional arguments on the preceding call/method-call expression.
        // Inside a user-defined prefix operator's operand the adverb belongs to
        // the *whole* prefix call (`!$foo.bar() :adv` adverbs `prefix:<!>`, while
        // `!($foo.bar() :adv)` adverbs `.bar()`), so leave it for the prefix
        // branch to collect after it has built its call.
        if PENDING_PREFIX_LEVEL.with(|c| c.get()).is_none() && supports_postfix_call_adverbs(&expr)
        {
            let (r_adv, _) = ws(rest)?;
            if starts_adverb(r_adv) {
                let after_colon = &r_adv[1..];
                let (after_colon, _) = ws(after_colon)?;
                if after_colon.starts_with('{') {
                    let (r_next, body) = parse_block_body(after_colon)?;
                    if append_call_arg(
                        &mut expr,
                        Expr::AnonSub {
                            body,
                            is_rw: false,
                            is_raw: false,
                            is_block: true,
                            doc: Default::default(),
                        },
                    ) {
                        rest = r_next;
                        continue;
                    }
                } else if let Ok((r_next, adverb_expr)) = colonpair_expr(r_adv)
                    && append_call_arg(&mut expr, adverb_expr)
                {
                    rest = r_next;
                    continue;
                }
            }
        }

        // Postfix i (imaginary number): (expr)i or (expr)\i → Complex(0, expr)
        // The \i form uses unspace to separate the postfix from the preceding token
        // (e.g. Inf\i avoids being parsed as the identifier "Infi"). This is the
        // `&postfix:<i>` *operator*, not a dispatchable method — `(expr).i` (the
        // dotted method-call form) correctly throws X::Method::NotFound, so this
        // compiles to a function call rather than `Expr::MethodCall`.
        if rest.starts_with("\\i") && !is_ident_char(rest.as_bytes().get(2).copied()) {
            rest = &rest[2..];
            expr = Expr::Call {
                name: Symbol::intern("postfix:<i>"),
                args: vec![expr],
                listop: false,
            };
            continue;
        }
        if rest.starts_with('i') && !is_ident_char(rest.as_bytes().get(1).copied()) {
            rest = &rest[1..];
            expr = Expr::Call {
                name: Symbol::intern("postfix:<i>"),
                args: vec![expr],
                listop: false,
            };
            continue;
        }

        // A vulgar fraction as a postfix: `1½` is `1 + ½` (rakudo's
        // `Postfix::Vulgar`).
        if let Some(c) = rest.chars().next()
            && let Some((n, d)) = crate::ucd::numeric::vulgar_fraction_value(c)
        {
            rest = &rest[c.len_utf8()..];
            expr = Expr::spelled(
                Expr::Binary {
                    left: Box::new(expr),
                    op: crate::token_kind::TokenKind::Plus,
                    right: Box::new(Expr::Literal(crate::ast::Literal::rat(n, d))),
                    form: Default::default(),
                },
                || crate::ast::spelled::Spelling::VulgarFraction,
            );
            continue;
        }

        // Superscript digits as postfix exponentiation: x² → x ** 2, x³ → x ** 3
        if let Some((exp, len)) = parse_superscript_exp(rest) {
            rest = &rest[len..];
            expr = Expr::spelled(
                Expr::Binary {
                    left: Box::new(expr),
                    op: crate::token_kind::TokenKind::StarStar,
                    right: Box::new(Expr::Literal(exp)),
                    form: Default::default(),
                },
                || crate::ast::spelled::Spelling::SuperscriptPower,
            );
            continue;
        }

        break;
    }

    if pending_dotty {
        expr = dotty_infix_call(expr);
    }
    Ok((rest, expr))
}

/// `expr`, a method call written after whitespace (or chained onto one),
/// marked as the dotty infix call rakudo's tree has (`Spelling::DottyInfixCall`).
/// Anything else (the dot led to another postfix) stays as it is.
// Cost: O(1).
fn dotty_infix_call(expr: Expr) -> Expr {
    if matches!(expr, Expr::MethodCall { .. }) {
        Expr::spelled(expr, || crate::ast::spelled::Spelling::DottyInfixCall)
    } else {
        expr
    }
}

/// Parse superscript digits as an exponent. Returns (exponent_value, byte_length).
pub(in crate::parser) fn parse_superscript_exp(
    input: &str,
) -> Option<(crate::ast::Literal, usize)> {
    fn superscript_digit(c: char) -> Option<i64> {
        match c {
            '\u{2070}' => Some(0), // ⁰
            '\u{00B9}' => Some(1), // ¹
            '\u{00B2}' => Some(2), // ²
            '\u{00B3}' => Some(3), // ³
            '\u{2074}' => Some(4), // ⁴
            '\u{2075}' => Some(5), // ⁵
            '\u{2076}' => Some(6), // ⁶
            '\u{2077}' => Some(7), // ⁷
            '\u{2078}' => Some(8), // ⁸
            '\u{2079}' => Some(9), // ⁹
            _ => None,
        }
    }
    let mut chars = input.chars();
    let mut len = 0usize;
    let mut sign = 1i64;
    if let Some(first) = chars.clone().next() {
        match first {
            '\u{207A}' => {
                // ⁺
                len += first.len_utf8();
                chars.next();
            }
            '\u{207B}' | '\u{00AF}' => {
                // ⁻ or ¯
                sign = -1;
                len += first.len_utf8();
                chars.next();
            }
            _ => {}
        }
    }
    let first = chars.next()?;
    let mut value = num_bigint::BigInt::from(superscript_digit(first)?);
    len += first.len_utf8();
    for c in chars {
        if let Some(d) = superscript_digit(c) {
            value = value * 10 + d;
            len += c.len_utf8();
        } else {
            break;
        }
    }
    Some((crate::ast::Literal::integer(value * sign), len))
}

/// rakudo's "Malformed double closure": a call applied straight to a block
/// literal whose only statement is a `*`-curry (`{ * + 1 }()`,
/// `({ *.abs })(1)`). The block alone is an ordinary block that returns the
/// WhateverCode (`my $b = { * + 1 }`), as is `do { * + 1 }`; measured on
/// rakudo 2026.09 with its RakuAST frontend.
// Cost: O(1) plus the body check, which looks at a single statement.
fn reject_called_double_closure(target: &Expr, at: &str) -> Result<(), PError> {
    let mut inner = target;
    while let Expr::Grouped(next) = inner {
        inner = next;
    }
    if let Expr::AnonSub {
        body,
        is_block: true,
        ..
    } = inner
        && let Some(err) = crate::parser::primary::misc::double_closure_error(body, at)
    {
        return Err(err);
    }
    Ok(())
}

/// The call of a user postfix operator routine `name` applied as an operator
/// to `operand`: RakuAST keeps it as the operator application
/// (`Spelling::UserPostfixOperator`).
// Cost: O(1).
fn user_postfix_call(name: &str, operand: Expr) -> Expr {
    Expr::spelled(
        Expr::Call {
            name: Symbol::intern(name),
            args: vec![operand],
            listop: false,
        },
        || crate::ast::spelled::Spelling::UserPostfixOperator,
    )
}

/// This module's per-unit thread-locals, for [`crate::parser::unit_state::suspend`].
// Cost: O(1).
pub(in crate::parser) fn suspend_unit_state(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    unit.take_cell(&PENDING_PREFIX_LEVEL, None);
    unit.take_cell(&PENDING_BUILTIN_PREFIX_LEVEL, None);
}

/// A hyper zen key slice `»{}` / `»<>`: Rakudo hands `&postcircumfix:<{ }>`
/// to `nodemap`, which refuses a callable of more than one parameter, so the
/// expression dies at run time with that error.
fn hyper_zen_key_slice(expr: Expr) -> Expr {
    Expr::MethodCall {
        target: Box::new(expr),
        name: Symbol::intern("nodemap"),
        args: vec![Expr::CodeVar("postcircumfix:<{ }>".to_string())],
        modifier: None,
        quoted: false,
        sugar: true,
    }
}
