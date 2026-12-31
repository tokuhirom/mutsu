use crate::ast::Expr;
use crate::parser::expr::operators::{
    enrich_expected_error, parse_additive_op, parse_multiplicative_op,
};
use crate::parser::expr::postfix::{
    postfix_expr_continue_from, postfix_expr_tight_pub, prefix_expr,
};
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult};
use crate::parser::stmt::assign::{parse_compound_assign_op, parse_meta_compound_assign_op};
use crate::token_kind::TokenKind;

use super::autoincrement_chain::refused_postfix;
use super::meta_bracket::{
    BracketInfix, block_newline_terminates, parse_bracket_infix_op, parse_meta_op,
};
use super::reverse_assoc::{
    ReverseLevel, Shifted, declared_after, is_left_power_infix, reversed_between, reversed_infix,
};
use crate::parser::expr::precedence::{non_associative_pair_error, with_declared_between};

/// Try to parse a custom infix word operator at a given precedence range.
/// Returns Some(remaining_input) if a custom infix was parsed, None otherwise.
/// `min_level` is exclusive, `max_level` is inclusive.
pub fn try_custom_infix_at_level<'a>(
    r: &'a str,
    left: &mut Expr,
    min_level: i32,
    max_level: i32,
    operand_parser: fn(&str) -> PResult<'_, Expr>,
) -> Result<Option<&'a str>, PError> {
    // Only an operator with a declared precedence is taken here; the shared
    // custom-infix application then applies its `is assoc` folding (an
    // `is assoc<list> is equiv(&[~])` chain is ONE n-ary call, OneSeq's
    // `@a >>> @b >>> @c`) and trailing adverbs exactly as at every other layer.
    let word = r.strip_prefix('!').unwrap_or(r);
    let Some((name, _)) = crate::parser::expr::precedence::parse_custom_infix_word(word) else {
        return Ok(None);
    };
    if crate::parser::stmt::simple::lookup_custom_infix_precedence(&name).is_none() {
        return Ok(None);
    }
    crate::parser::expr::precedence::try_custom_infix_word(
        r,
        left,
        min_level,
        max_level,
        &operand_parser,
    )
}

/// Classify an operator string by its precedence level.
pub enum OpPrecedence {
    Multiplicative,
    Additive,
    Concatenation,
    Comparison,
    Other,
}

/// Whether a user's infix symbol of `ulen` bytes at the start of `r` is taken
/// before the built-in one of `builtin_len` bytes there (0: none): a longer
/// one is, and so is one that adds candidates to `?|`, `?^` or `?&`, whose
/// built-in form asks no user candidate.
// Cost: O(1).
fn user_symbol_wins(r: &str, ulen: usize, builtin_len: usize) -> bool {
    builtin_len > 0 && (ulen > builtin_len || ulen == builtin_len && r.starts_with('?'))
}

pub fn classify_base_op(op: &str) -> OpPrecedence {
    // Strip all meta prefixes to find the base operator
    let mut s = op;
    while let Some(rest) = s
        .strip_prefix('R')
        .or_else(|| s.strip_prefix("!R"))
        .or_else(|| s.strip_prefix('Z'))
        .or_else(|| s.strip_prefix('X'))
    {
        s = rest;
    }
    match s {
        "*" | "/" | "%" | "gcd" | "lcm" | "~&" | "?&" => OpPrecedence::Multiplicative,
        "+" | "-" | "~|" | "~^" | "?|" | "?^" => OpPrecedence::Additive,
        "~" => OpPrecedence::Concatenation,
        "==" | "!=" | "=:=" | "!=:=" | "<" | ">" | "<=" | ">=" | "<=>" | "===" | "eq" | "ne"
        | "lt" | "gt" | "le" | "ge" | "leg" | "cmp" | "coll" | "unicmp" | "~~" | "%%" => {
            OpPrecedence::Comparison
        }
        _ => OpPrecedence::Other,
    }
}

/// The metaoperator application with bracketed parts (`Z[+]`, `[X~]`) at the start
/// of `input`, when its base operator is of `level`: its meta letter, its
/// operator, and its length. A plain infix in brackets is read where the infix
/// itself is (`operators::bracketed_op`).
// Cost: O(k), k = length of the operator.
pub(super) fn try_bracket_op_at_level(
    input: &str,
    level: &OpPrecedence,
) -> Option<(String, String, usize)> {
    // Try R[op], Z[op], X[op]
    // Skip the list infixes (`Z`, `X`, `RZ+`) — they need list-infix comma handling
    if let Some((meta, op, len)) = parse_meta_op(input)
        && !crate::rakuast::list_infix::is_list_infix_meta(&meta, &op)
        && meta != "R"
    {
        let full_op = format!("{}{}", meta, op);
        if std::mem::discriminant(&classify_base_op(&full_op)) == std::mem::discriminant(level) {
            return Some((meta, op, len));
        }
    }
    // Try [op] bracket infix — but `[op]=` (a bracket meta-op compound
    // assignment like `@a[$i] [+]= 1`) is not an infix operator; leave it for
    // the assignment handler so the trailing `=` is not stranded.
    if crate::parser::stmt::assign::parse_bracket_meta_assign_op(input).is_none()
        && let Some(bracket_infix) = parse_bracket_infix_op(input)
    {
        match &bracket_infix {
            BracketInfix::MetaOp(meta, op, len)
                if meta != "R" && !crate::rakuast::list_infix::is_list_infix_meta(meta, op) =>
            {
                let full_op = format!("{}{}", meta, op);
                if std::mem::discriminant(&classify_base_op(&full_op))
                    == std::mem::discriminant(level)
                {
                    return Some((meta.clone(), op.clone(), *len));
                }
            }
            _ => {}
        }
    }
    None
}

/// The operand of `+`: a product, and the infixes declared between the two.
// Cost: O(n), n = length of the expression.
fn additive_operand(input: &str) -> PResult<'_, Expr> {
    use crate::parser::stmt::simple::{PREC_ADDITIVE, PREC_MULTIPLICATIVE};
    with_declared_between(
        input,
        PREC_ADDITIVE,
        PREC_MULTIPLICATIVE,
        &multiplicative_expr,
    )
}

/// Addition/subtraction: + -
pub fn additive_expr(input: &str) -> PResult<'_, Expr> {
    let (mut rest, mut left) = additive_operand(input)?;
    // Whether `left` is an application this loop built (#18907).
    let mut built_here = false;
    let mut shifted = Shifted::default();
    loop {
        let built_here_before = std::mem::replace(&mut built_here, true);
        let (r, _) = ws(rest)?;
        // No operator of this level, which is tighter than item assignment,
        // can start here (ADR-19807 stage 1).
        if crate::parser::expr::no_tight_infix_at(r) {
            break;
        }
        if block_newline_terminates(input, rest, r, &left) {
            break;
        }
        // Longest-token rule (Raku LTM): a user-declared *symbol* infix that is
        // LONGER than the built-in additive operator starting at this position
        // wins — e.g. `sub infix:<+-*/>` makes `5 +-*/ 2` one operator, not
        // `5 + (-*/2)`. Only applies when the custom operator sits at additive
        // precedence (its declared level, or the default for a trait-less infix),
        // so a `is tighter`/`is looser` custom op is still handled at its own level.
        if let Some((uname, ulen)) =
            crate::parser::stmt::simple::match_user_declared_infix_symbol_op(r)
        {
            let builtin_len = parse_additive_op(r).map(|(_, l)| l).unwrap_or(0);
            let is_additive_level =
                match crate::parser::stmt::simple::lookup_custom_infix_precedence(&uname) {
                    Some(level) => level == crate::parser::stmt::simple::PREC_ADDITIVE,
                    None => true, // trait-less infix defaults to additive precedence
                };
            // Only override when a built-in operator would otherwise grab a
            // PREFIX of the custom symbol (`+` inside `+-*/`). When no built-in
            // matches here (`builtin_len == 0`, e.g. a word operator `rr`), leave
            // it to the normal custom-infix machinery, which honors the operator's
            // associativity/precedence traits.
            if user_symbol_wins(r, ulen, builtin_len) && is_additive_level {
                let r2 = &r[ulen..];
                let (r2, _) = ws(r2)?;
                let (r2, right) = additive_operand(r2).map_err(|err| {
                    enrich_expected_error(err, "expected expression after infix operator", r2.len())
                })?;
                left = Expr::InfixFunc {
                    name: uname,
                    left: Box::new(left),
                    right: vec![right],
                    modifier: None,
                };
                rest = r2;
                continue;
            }
            // The longer user symbol is declared at a LOOSER level
            // (`is equiv(&[~])`): the built-in prefix of it must not be taken
            // here either, or `1 +++ 2` reads as `1 + (++2)`. Stop this layer
            // and let the operator's own level take the whole token.
            if user_symbol_wins(r, ulen, builtin_len) {
                break;
            }
        }
        if let Some(new_rest) = negated_bool_infix(r, &mut left, &["?|", "?^"], &additive_operand)?
        {
            rest = new_rest;
            continue;
        }
        if let Some((op, len)) = parse_additive_op(r) {
            let form = crate::parser::expr::operators::sequential_form(r);
            let r = &r[len..];
            let (r, _) = ws(r)?;
            let (r, right) = additive_operand(r).map_err(|err| {
                enrich_expected_error(err, "expected expression after additive operator", r.len())
            })?;
            left = Expr::Binary {
                left: Box::new(left),
                op: op.token_kind(),
                right: Box::new(right),
                form,
            };
            rest = r;
            continue;
        }
        if let Some(new_rest) = declared_after(
            r,
            &mut left,
            built_here_before,
            &mut shifted,
            ReverseLevel::Additive,
            &additive_operand,
        )? {
            rest = new_rest;
            continue;
        }
        // Custom infix ops at additive level: `is equiv(&infix:<+>)` and — the
        // common case — every trait-less `sub infix:<...>`, whose default
        // precedence in rakudo is additive. Handling them here (rather than at
        // the much looser list-infix layer) is what makes `1 op 2 ~ 3` parse as
        // `(1 op 2) ~ 3` and `1 op 2 ?? "y" !! "n"` as `(1 op 2) ?? "y" !! "n"`.
        {
            use crate::parser::stmt::simple::PREC_ADDITIVE;
            // A *speculative* custom infix word must not span a statement
            // boundary: a bare identifier opening the next line is a new
            // statement, not an infix. An operator the parser has seen declared
            // is unambiguous and does continue the expression, exactly as a
            // symbolic infix on a continuation line already does.
            let crossed_newline = rest[..rest.len() - r.len()].contains('\n');
            if (!crossed_newline
                || crate::parser::expr::precedence::is_declared_custom_infix_word(r))
                && let Some(new_rest) = crate::parser::expr::precedence::try_custom_infix_word(
                    r,
                    &mut left,
                    PREC_ADDITIVE - 1,
                    PREC_ADDITIVE,
                    &additive_operand,
                )?
            {
                rest = new_rest;
                continue;
            }
        }
        // `$a RR+= 2` is an assignment.
        if r.starts_with("RR") && parse_compound_assign_op(r).is_some() {
            break;
        }
        if let Some((_, meta, _)) = parse_meta_compound_assign_op(r)
            && meta == "R"
        {
            break;
        }
        // `R-` / `R/`: right-associative, binding the nearest left operand
        // (#18907).
        if let Some(new_rest) = reversed_infix(
            r,
            &mut left,
            built_here_before,
            &mut shifted,
            ReverseLevel::Additive,
            &additive_operand,
        )? {
            rest = new_rest;
            continue;
        }
        if let Some(new_rest) = super::infix_term::call_infix_run(r, &mut left, additive_operand)? {
            rest = new_rest;
            continue;
        }
        // Try bracket infix at this level: [+], [*], etc.
        if let Some((meta, op, len)) = try_bracket_op_at_level(r, &OpPrecedence::Additive) {
            let r = &r[len..];
            let (r, _) = ws(r)?;
            let (r, right) = additive_operand(r).map_err(|err| {
                enrich_expected_error(
                    err,
                    "expected expression after bracket additive operator",
                    r.len(),
                )
            })?;
            left = Expr::MetaOp {
                meta,
                op,
                left: Box::new(left),
                right: Box::new(right),
            };
            rest = r;
            continue;
        }
        break;
    }
    Ok((rest, shifted.finish(left)))
}

/// Call `prefix_expr` and then apply whitespace-separated dotty method calls.
/// This places ws-dot at a precedence level between prefix/power and multiplicative,
/// so that `-2**2 . abs` parses as `(-(2**2)).abs` (ws-dot looser than prefix and **)
/// while `-1 * -1 . abs` parses as `-1 * ((-1).abs)` (ws-dot tighter than *).
fn prefix_expr_with_ws_dot(input: &str) -> PResult<'_, Expr> {
    let (rest, expr) = prefix_expr(input)?;
    // Raku's line-ending-block rule: an expression whose consumed text ends
    // with `}` at end of line terminates the statement, so a `.method` on the
    // NEXT line is a new (topic) statement, not a chained call
    // (`supply { ... }\n.append-header(...)` inside a `given` — Cro's
    // serializer tests; a `}`-final hash composer behaves the same in rakudo).
    let (brace_final, newline_inside) = crate::parser::expr::postfix::consumed_span(input, rest)
        .map_or(
            (false, false),
            crate::parser::expr::postfix::brace_newline_state,
        );
    // A `}` closing a hash subscript is not a block boundary (#9330).
    if brace_final && !crate::parser::expr::postfix::is_subscript_expr(&expr) {
        let (after_ws, _) = ws(rest)?;
        let crossed_newline = newline_inside || rest[..rest.len() - after_ws.len()].contains('\n');
        if crossed_newline && after_ws.starts_with('.') && !after_ws.starts_with("..") {
            return Ok((rest, expr));
        }
    }
    let (rest, expr) = postfix_expr_continue_from(input, rest, expr)?;
    // A chain continued over whitespace (`(1, 2)\n  .map(...)`) is a term of
    // its own, written from `input` (ADR-10723 Stage 2).
    crate::parser::primary::note_origin(input, rest, &expr);
    Ok((rest, expr))
}

/// An operand of a multiplicative infix: a prefix expression, and the infixes
/// declared just tighter than `*`. Those are looser than a symbolic prefix, so
/// `-2 op 3` is `(-2) op 3` (#23521).
// Cost: O(n), n = length of the operand.
fn multiplicative_operand(input: &str) -> PResult<'_, Expr> {
    use crate::parser::stmt::simple::{PREC_MULTIPLICATIVE, PREC_TIGHTER_THAN_MULTIPLICATIVE};
    with_declared_between(
        input,
        PREC_MULTIPLICATIVE,
        PREC_TIGHTER_THAN_MULTIPLICATIVE,
        &prefix_expr_with_ws_dot,
    )
}

/// The negation of one of the Bool infixes `ops` (`1 !?| 0`) at `r`, applied to
/// `left`; `None` when `r` starts with none.
// Cost: O(n), n = size of the right operand.
fn negated_bool_infix<'a>(
    r: &'a str,
    left: &mut Expr,
    ops: &[&'static str],
    operand: &dyn for<'b> Fn(&'b str) -> PResult<'b, Expr>,
) -> Result<Option<&'a str>, PError> {
    let Some(inner) = r.strip_prefix('!') else {
        return Ok(None);
    };
    let Some(op) = ops.iter().find(|op| inner.starts_with(**op)) else {
        return Ok(None);
    };
    let after = &inner[op.len()..];
    if after.starts_with('=') && !after.starts_with("==") {
        return Ok(None);
    }
    let (after, _) = ws(after)?;
    let (rest, right) = operand(after).map_err(|err| {
        enrich_expected_error(
            err,
            "expected expression after negated operator",
            after.len(),
        )
    })?;
    let negated = Expr::Unary {
        op: TokenKind::Bang,
        expr: Box::new(Expr::Binary {
            left: Box::new(std::mem::replace(
                left,
                Expr::Literal(crate::ast::Literal::NIL),
            )),
            op: TokenKind::Ident(op.to_string()),
            right: Box::new(right),
            form: Default::default(),
        }),
        word: false,
    };
    *left = Expr::spelled(negated, || {
        crate::ast::spelled::Spelling::NegatedSetInfix((*op).into())
    });
    Ok(Some(rest))
}

/// Multiplication/division: * / % div mod gcd lcm
pub fn multiplicative_expr(input: &str) -> PResult<'_, Expr> {
    let (mut rest, mut left) = multiplicative_operand(input)?;
    // Whether `left` is an application this loop built (#18907).
    let mut built_here = false;
    let mut shifted = Shifted::default();
    loop {
        let built_here_before = std::mem::replace(&mut built_here, true);
        let (r, _) = ws(rest)?;
        // No operator of this level, which is tighter than item assignment,
        // can start here (ADR-19807 stage 1).
        if crate::parser::expr::no_tight_infix_at(r) {
            break;
        }
        if block_newline_terminates(input, rest, r, &left) {
            break;
        }
        // Longest-token rule (Raku LTM): a user-declared *symbol* infix that is
        // LONGER than the built-in multiplicative operator starting at this
        // position wins — e.g. `sub infix:<*+>` makes `2 *+ 5` one operator,
        // not `2 * (+5)`. Mirrors the additive-level fix below/above; see
        // `additive_expr` for the full rationale.
        if let Some((uname, ulen)) =
            crate::parser::stmt::simple::match_user_declared_infix_symbol_op(r)
        {
            let builtin_len = parse_multiplicative_op(r).map(|(_, l)| l).unwrap_or(0);
            let is_multiplicative_level =
                match crate::parser::stmt::simple::lookup_custom_infix_precedence(&uname) {
                    Some(level) => level == crate::parser::stmt::simple::PREC_MULTIPLICATIVE,
                    None => true, // trait-less infix defaults to additive precedence, but see below
                };
            if user_symbol_wins(r, ulen, builtin_len) && is_multiplicative_level {
                let r2 = &r[ulen..];
                let (r2, _) = ws(r2)?;
                let (r2, right) = multiplicative_operand(r2).map_err(|err| {
                    enrich_expected_error(err, "expected expression after infix operator", r2.len())
                })?;
                left = Expr::InfixFunc {
                    name: uname,
                    left: Box::new(left),
                    right: vec![right],
                    modifier: None,
                };
                rest = r2;
                continue;
            }
            // The longer user symbol is declared at a LOOSER level
            // (`is equiv(&[~])`): the built-in prefix of it must not be taken
            // here either, or `1 +++ 2` reads as `1 + (++2)`. Stop this layer
            // and let the operator's own level take the whole token.
            if user_symbol_wins(r, ulen, builtin_len) {
                break;
            }
        }
        if let Some(new_rest) = negated_bool_infix(r, &mut left, &["?&"], &multiplicative_operand)?
        {
            rest = new_rest;
            continue;
        }
        if let Some((op, len)) = parse_multiplicative_op(r) {
            let form = crate::parser::expr::operators::sequential_form(r);
            let spelling = crate::parser::expr::precedence::undeclared_spelling(r, len);
            let r = &r[len..];
            let (r, _) = ws(r)?;
            let (r, right) = multiplicative_operand(r).map_err(|err| {
                enrich_expected_error(
                    err,
                    "expected expression after multiplicative operator",
                    r.len(),
                )
            })?;
            left = match spelling {
                Some(name) => Expr::InfixFunc {
                    name: name.to_string(),
                    left: Box::new(left),
                    right: vec![right],
                    modifier: None,
                },
                None => Expr::Binary {
                    left: Box::new(left),
                    op: op.token_kind(),
                    right: Box::new(right),
                    form,
                },
            };
            rest = r;
            continue;
        }
        // Unicode `×`/`÷` when the user declared `infix:<×>`/`infix:<÷>`:
        // `parse_multiplicative_op` deliberately skipped them so the user
        // candidate can win, but they keep their canonical MULTIPLICATIVE
        // precedence (Rakudo: `×` is `equiv(&infix:<*>)`). Emit the operator call
        // here rather than deferring to the generic custom-infix path, which
        // would give a trait-less declaration the wrong (additive) level and
        // strand `×` as "two terms in a row".
        if let Some(sym) = ["\u{00D7}", "\u{00F7}"].into_iter().find(|s| {
            r.starts_with(*s)
                && r.as_bytes().get(s.len()) != Some(&b'=')
                && crate::parser::stmt::simple::is_user_defined_infix(s)
        }) {
            let r2 = &r[sym.len()..];
            let (r2, _) = ws(r2)?;
            let (r2, right) = multiplicative_operand(r2).map_err(|err| {
                enrich_expected_error(err, "expected expression after infix operator", r2.len())
            })?;
            left = Expr::InfixFunc {
                name: sym.to_string(),
                left: Box::new(left),
                right: vec![right],
                modifier: None,
            };
            rest = r2;
            continue;
        }
        // The infixes declared at this level.
        if let Some(new_rest) = declared_after(
            r,
            &mut left,
            built_here_before,
            &mut shifted,
            ReverseLevel::Multiplicative,
            &multiplicative_operand,
        )? {
            rest = new_rest;
            continue;
        }
        if let Some(new_rest) = try_custom_infix_at_level(
            r,
            &mut left,
            crate::parser::stmt::simple::PREC_MULTIPLICATIVE - 1,
            crate::parser::stmt::simple::PREC_MULTIPLICATIVE,
            multiplicative_operand,
        )? {
            rest = new_rest;
            continue;
        }
        // `$a RR+= 2` is an assignment.
        if r.starts_with("RR") && parse_compound_assign_op(r).is_some() {
            break;
        }
        if let Some((_, meta, _)) = parse_meta_compound_assign_op(r)
            && meta == "R"
        {
            break;
        }
        // `R-` / `R/`: right-associative, binding the nearest left operand
        // (#18907).
        if let Some(new_rest) = reversed_infix(
            r,
            &mut left,
            built_here_before,
            &mut shifted,
            ReverseLevel::Multiplicative,
            &multiplicative_operand,
        )? {
            rest = new_rest;
            continue;
        }
        // Try bracket infix at this level: [+], [*], etc.
        if let Some((meta, op, len)) = try_bracket_op_at_level(r, &OpPrecedence::Multiplicative) {
            let r = &r[len..];
            let (r, _) = ws(r)?;
            let (r, right) = multiplicative_operand(r).map_err(|err| {
                enrich_expected_error(
                    err,
                    "expected expression after bracket multiplicative operator",
                    r.len(),
                )
            })?;
            left = Expr::MetaOp {
                meta,
                op,
                left: Box::new(left),
                right: Box::new(right),
            };
            rest = r;
            continue;
        }
        break;
    }
    Ok((rest, shifted.finish(left)))
}

/// Autoincrement prefix: ++expr, --expr
/// Binds tighter than ** (exponentiation) but looser than postfix.
/// e.g. `++$i ** 2` parses as `(++$i) ** 2`.
// ast-walkers: allow -- a recursive-descent parse function, not a walk of a tree
fn autoincrement_expr(
    input: &str,
    base_parser: fn(&str) -> PResult<'_, Expr>,
) -> PResult<'_, Expr> {
    use crate::parser::expr::operators::PrefixUnaryOp;
    use crate::parser::expr::operators::parse_prefix_unary_op;
    if input.starts_with(['+', '-'])
        && let Some((op @ (PrefixUnaryOp::PreInc | PrefixUnaryOp::PreDec), len)) =
            parse_prefix_unary_op(input)
    {
        let rest = &input[len..];
        // Raku allows (but doesn't require) whitespace between a prefix
        // ++/-- and its operand, e.g. `++ $count` is equivalent to
        // `++$count`. Consume it before checking for the hyper-prefix
        // marker or recursing into the operand.
        let (rest, _) = ws(rest)?;
        // Check for hyper prefix: ++<< / --<< / ++« / --«
        {
            let hm_len = if rest.starts_with('\u{00AB}') {
                Some('\u{00AB}'.len_utf8())
            } else if rest.starts_with("<<") {
                Some(2)
            } else {
                None
            };
            if let Some(marker_len) = hm_len {
                let symbol = match op {
                    PrefixUnaryOp::PreInc => "++",
                    PrefixUnaryOp::PreDec => "--",
                    _ => unreachable!(),
                };
                let r = &rest[marker_len..];
                let (r, _) = ws(r)?;
                let (r, arg) = prefix_expr(r)?;
                return Ok((r, crate::rakuast::hyper_prefix_expr(symbol, arg)));
            }
        }
        // Recurse to allow nested ++/-- (e.g. ++++$x)
        let operand = rest;
        let (rest, expr) = match parse_prefix_unary_op(rest) {
            // `---$a` is `--(-$a)`, which fails when it runs, as in rakudo.
            Some((op, _)) if !matches!(op, PrefixUnaryOp::PreInc | PrefixUnaryOp::PreDec) => {
                prefix_expr(rest)?
            }
            _ => autoincrement_expr(rest, base_parser)?,
        };
        if let Some(postfix) = refused_postfix(&operand[..operand.len() - rest.len()], &expr) {
            return Err(non_associative_pair_error(&input[..len], postfix));
        }
        return Ok((
            rest,
            Expr::Unary {
                op: op.token_kind(),
                expr: Box::new(expr),
                word: false,
            },
        ));
    }
    base_parser(input)
}

/// Exponentiation: **
/// Uses tight postfix (no whitespace-separated dotty) so that ws-dot
/// method calls bind looser than `**` and prefix operators.
/// e.g. `-2**2 . abs` parses as `(-(2**2)).abs` = `4`.
pub fn power_expr(input: &str) -> PResult<'_, Expr> {
    power_expr_inner(input, postfix_expr_tight_pub)
}

/// Like `power_expr` but uses tight postfix parsing (no whitespace-separated
/// dotty method calls).  Used as the operand parser for prefix `^` so that
/// `^2**64` correctly parses as `^(2**64)` while `^10 .batch(3)` still parses
/// as `(^10).batch(3)`.
pub fn power_expr_tight(input: &str) -> PResult<'_, Expr> {
    power_expr_inner(input, postfix_expr_tight_pub)
}

fn power_expr_inner(input: &str, base_parser: fn(&str) -> PResult<'_, Expr>) -> PResult<'_, Expr> {
    let (rest, base) = autoincrement_expr(input, base_parser)?;
    power_expr_loop(input, rest, base, false)
}

/// The right operand of `**`, or of an infix declared just looser than it. A
/// term is read with the `**` chain it starts but without such an infix, so
/// that `2 ** 3 op 4` is `(2 ** 3) op 4` (#23521); a prefix operator takes its
/// own operand (`2 ** -3`).
// Cost: O(n), n = length of the operand.
fn exponent_expr(input: &str) -> PResult<'_, Expr> {
    let term = input.starts_with(|c: char| {
        c.is_alphanumeric() || matches!(c, '_' | '$' | '@' | '%' | '(' | '[' | '"' | '\'')
    });
    if !term
        || crate::parser::expr::precedence::is_loose_not_or_so_prefix(input)
        || crate::parser::stmt::simple::match_user_declared_prefix_op(input).is_some()
    {
        return prefix_expr(input);
    }
    let (rest, base) = autoincrement_expr(input, postfix_expr_tight_pub)?;
    power_expr_loop(input, rest, base, true)
}

/// Continue the exponentiation level after an already-parsed operand: a user
/// prefix operator declared tighter than `**` (`sub prefix:<!> is
/// tighter(&infix:<**>)`) is that operand, so `!1**2` is `(!1)**2`.
pub fn power_expr_continue<'a>(input: &'a str, rest: &'a str, base: Expr) -> PResult<'a, Expr> {
    power_expr_loop(input, rest, base, false)
}

/// The right operand of an infix declared at or above the level of `**`: a
/// term, or a prefix operator with all that binds tighter than it
/// (`1 op -2 ** 2` is `1 op (-(2 ** 2))`).
// Cost: that of the operand; a term that is not one is read twice, unless it
// starts with a bracket or a quote, so nested groups are not read again.
fn operand_above_power(input: &str) -> PResult<'_, Expr> {
    match postfix_expr_tight_pub(input) {
        Err(_) if !input.starts_with(['(', '[', '{', '<', '"', '\'']) => exponent_expr(input),
        read => read,
    }
}

/// The loop of the exponentiation level. An `exponent` leaves the infixes
/// declared at or looser than `**` to the chain it is an operand of.
// Cost: O(n), n = length of the chain.
fn power_expr_loop<'a>(
    input: &'a str,
    rest: &'a str,
    base: Expr,
    exponent: bool,
) -> PResult<'a, Expr> {
    let mut rest = rest;
    let mut base = base;
    // Tracks whether `base`'s top-level `**` shape (if any) was built by this
    // loop's own "other" arm below, as opposed to e.g. a parenthesized `(a**b)`
    // group returned by `base_parser`. Only in the former case is it correct to
    // re-associate `base` for right-associativity; a parenthesized group must
    // stay an opaque single operand for a following `** exp`.
    let mut base_is_own_chain = false;
    // Whether `base` is the application of an infix declared at the level of
    // `**` that this loop built. A `**` after it takes its right operand:
    // `2 op 3 ** 2` is `2 op (3 ** 2)`.
    let mut base_is_declared = false;
    // The level of the declared infix that `base` is an application of, when
    // this loop built it: `1 op 2 Rop 3` is `1 op (2 Rop 3)`.
    let mut applied = None;
    // Check for custom infixes at power level (tighter than multiplicative)
    loop {
        let (r, _) = ws(rest)?;
        // No operator of this level, which is tighter than item assignment,
        // can start here (ADR-19807 stage 1).
        if crate::parser::expr::no_tight_infix_at(r) {
            break;
        }
        if block_newline_terminates(input, rest, r, &base) {
            break;
        }
        // Custom infix ops at power level (between symbolic unary and prefix exclusive)
        // (covers is equiv<**>, is looser<**>, is tighter<**>)
        {
            use crate::parser::stmt::simple::{
                PREC_POWER, PREC_PREFIX, PREC_TIGHTER_THAN_MULTIPLICATIVE,
            };
            let tightest = if exponent { PREC_POWER } else { PREC_POWER - 1 };
            let mut taken = try_custom_infix_at_level(
                r,
                &mut base,
                tightest,
                PREC_PREFIX - 1,
                operand_above_power,
            )?;
            base_is_declared = taken.is_some()
                && crate::parser::expr::precedence::parse_custom_infix_word(r).is_some_and(
                    |(name, _)| {
                        crate::parser::stmt::simple::lookup_custom_infix_precedence(&name)
                            == Some(PREC_POWER)
                    },
                )
                || taken.is_none() && base_is_declared;
            if taken.is_none() && !exponent {
                taken = try_custom_infix_at_level(
                    r,
                    &mut base,
                    PREC_TIGHTER_THAN_MULTIPLICATIVE,
                    PREC_POWER - 1,
                    exponent_expr,
                )?;
            }
            if taken.is_none() && crate::parser::expr::any_user_infix() {
                let mut reversed =
                    reversed_between(r, &mut base, applied, (PREC_POWER, PREC_PREFIX), &|s, _| {
                        operand_above_power(s)
                    })?;
                if reversed.is_none() && !exponent {
                    reversed = reversed_between(
                        r,
                        &mut base,
                        applied,
                        (PREC_TIGHTER_THAN_MULTIPLICATIVE, PREC_POWER),
                        &|s, _| exponent_expr(s),
                    )?;
                }
                applied = reversed.map(|(_, level)| level);
                taken = reversed.map(|(rest, _)| rest);
            } else if taken.is_some() {
                applied = crate::parser::expr::precedence::parse_custom_infix_word(r).and_then(
                    |(name, _)| crate::parser::stmt::simple::lookup_custom_infix_precedence(&name),
                );
            }
            if let Some(new_rest) = taken {
                rest = new_rest;
                base_is_own_chain = false;
                continue;
            }
        }
        // Longest-token rule (#11323): a user-declared symbol infix that starts
        // with `**` and is longer (`infix:<**+>`) wins over the built-in `**`.
        // One declared at this level was taken just above; any other is
        // looser, so stop this layer and let its own level take the token
        // (as `multiplicative_expr` does), instead of reading `2 ** (+3)`.
        if r.starts_with("**")
            && let Some((_, ulen)) =
                crate::parser::stmt::simple::match_user_declared_infix_symbol_op(r)
            && ulen > 2
        {
            break;
        }
        // The hyper form of `**` (`»**»`, `«**«`, ...) has `**`'s precedence, tighter
        // than a prefix operator: `^256 »**» 2` is `^(256 »**» 2)`
        // (MIDI::Make's `Pow2`). Hyper operators are otherwise parsed at the
        // concatenation level, after the prefix has bound.
        if let Some((op, dwim_left, dwim_right, len)) = super::hyper_spelling::parse_hyper_op(r)
            && op == "**"
        {
            let (r, _) = ws(&r[len..])?;
            let (r, exp) = prefix_expr(r).map_err(|err| {
                enrich_expected_error(err, "expected expression after hyper operator", r.len())
            })?;
            base = Expr::HyperOp {
                op,
                left: Box::new(base),
                right: Box::new(exp),
                dwim_left,
                dwim_right,
            };
            base_is_own_chain = false;
            rest = r;
            continue;
        }
        let groups_left = is_left_power_infix(r);
        if let Some(new_rest) = reversed_infix(
            r,
            &mut base,
            false,
            &mut Shifted::default(),
            ReverseLevel::Power,
            &|s| {
                if groups_left {
                    operand_above_power(s)
                } else {
                    prefix_expr(s)
                }
            },
        )? {
            rest = new_rest;
            base_is_own_chain = false;
            base_is_declared |= groups_left;
            continue;
        }
        // Leave the compound-assignment form `**=` for the assignment parser so
        // an indexed lvalue (`@a[0] **= 2`) reaches it as the bare operand
        // instead of the `**` here eating the base op and stranding the `=`.
        let power = crate::parser::expr::operators::sequential_meta(r, |inner| {
            (inner.starts_with("**") && !inner.starts_with("**=")).then_some(((), 2))
        })
        .map(|(_, len)| &r[len..])
        .or_else(|| r.strip_prefix("**").filter(|_| !r.starts_with("**=")));
        if let Some(stripped) = power {
            let (r, _) = ws(stripped)?;
            let (r, exp) = exponent_expr(r).map_err(|err| {
                enrich_expected_error(err, "expected exponent expression after '**'", r.len())
            })?; // right-associative, allow prefix on RHS
            if std::mem::take(&mut base_is_declared)
                && let Some(nearest) = super::reverse_assoc::right_operand(&mut base)
            {
                let left = std::mem::replace(nearest, Expr::Literal(crate::ast::Literal::NIL));
                *nearest = Expr::Binary {
                    left: Box::new(left),
                    op: TokenKind::StarStar,
                    right: Box::new(exp),
                    form: Default::default(),
                };
                rest = r;
                continue;
            }
            base = match base {
                Expr::Binary {
                    left,
                    op: TokenKind::StarStar,
                    right,
                    ..
                } if base_is_own_chain => Expr::Binary {
                    left,
                    op: TokenKind::StarStar,
                    right: Box::new(Expr::Binary {
                        left: right,
                        op: TokenKind::StarStar,
                        right: Box::new(exp),
                        form: Default::default(),
                    }),
                    form: Default::default(),
                },
                other => Expr::Binary {
                    left: Box::new(other),
                    op: TokenKind::StarStar,
                    right: Box::new(exp),
                    form: Default::default(),
                },
            };
            base_is_own_chain = true;
            rest = r;
            continue;
        }
        break;
    }
    Ok((rest, base))
}
