use super::*;
use crate::parser::expr::precedence_meta_ops::{
    ReverseLevel, Shifted, reject_list_op_after_reversed, reversed_infix,
};

pub fn not_expr_mode(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    if input.starts_with("not")
        && !is_ident_char(input.as_bytes().get(3).copied())
        && !input[3..].starts_with('(')
        && !followed_by_fat_arrow(&input[3..])
    {
        let r = &input[3..];
        let (r, _) = ws(r)?;
        // Loose unary is looser than item assignment and the conditional, so
        // the operand is a whole item-level expression: `not $x = 42` is
        // `not($x = 42)` and `not A ?? B !! C` is `not(A ?? B !! C)` (#11478).
        let (r, expr) = item_expr(r, mode)?;
        // A declared (or imported) `prefix:<not>` multi takes the call, with the
        // builtin as its fallback for other argument types (Red's
        // `multi prefix:<not>(Red::AST $a)`). The precedence stays the builtin's:
        // a candidate added to `not` does not make it a tight prefix, so
        // `not *.name in <b c>` is still `not(*.name in <b c>)`.
        if crate::parser::stmt::simple::is_user_declared_prefix_sub("not") {
            return Ok((
                r,
                Expr::Call {
                    name: crate::symbol::Symbol::intern("prefix:<not>"),
                    args: vec![expr],
                    listop: true,
                },
            ));
        }
        return Ok((
            r,
            Expr::Unary {
                op: TokenKind::Bang,
                expr: Box::new(expr),
                word: true,
            },
        ));
    }
    if input.starts_with("so")
        && !is_ident_char(input.as_bytes().get(2).copied())
        && !input[2..].starts_with('(')
        && !followed_by_fat_arrow(&input[2..])
    {
        let r = &input[2..];
        let (r, _) = ws(r)?;
        // Loose unary is looser than item assignment and the conditional, so
        // the operand is a whole item-level expression: `so $x = 42` is
        // `so($x = 42)` and `so A ?? B !! C` is `so(A ?? B !! C)` (#11478).
        let (r, expr) = item_expr(r, mode)?;
        return Ok((
            r,
            Expr::Unary {
                op: TokenKind::Question,
                expr: Box::new(expr),
                word: true,
            },
        ));
    }
    flipflop_expr_mode(input, mode)
}

/// Flip-flop operators (`ff`/`fff` and the endpoint-excluding forms) at
/// Raku's *conditional* precedence (`?? !!` level): looser than tight-or
/// (`||`), tight-and (`&&`), and the chaining comparisons (`==` etc.), but
/// tighter than item assignment (`=`) and the comma/list-infix operators. So
/// `$n == 3 ff $n == 6` parses as `($n == 3) ff ($n == 6)`.
pub fn flipflop_expr_mode(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    let (mut rest, mut left) = or_or_expr_mode(input, mode)?;
    let mut current_assoc_key: Option<String> = None;
    loop {
        let (r, _) = ws(rest)?;
        // No operator of this level, which is tighter than item assignment,
        // can start here (ADR-19807 stage 1).
        if crate::parser::expr::no_tight_infix_at(r) {
            break;
        }
        let Some((name, len)) = parse_flipflop_infix(r) else {
            break;
        };
        if let Some(prev) = current_assoc_key.as_deref()
            && prev != name
        {
            return Err(non_list_associative_error(prev, &name));
        }
        let r = &r[len..];
        let (r, _) = ws(r)?;
        let (r, right) = or_or_expr_mode(r, mode).map_err(|err| {
            enrich_expected_error(err, "expected expression after flip-flop operator", r.len())
        })?;
        left = Expr::InfixFunc {
            name: name.clone(),
            left: Box::new(left),
            right: vec![right],
            modifier: None,
        };
        current_assoc_key = Some(name);
        rest = r;
    }
    Ok((rest, left))
}

/// || , ^^ , and //
pub fn or_or_expr_mode(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    let (mut rest, mut left) = and_and_expr_mode(input, mode)?;
    let mut last_list_assoc_op: Option<LogicalOp> = None;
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
        // A user operator declared `is equiv(&infix:<||>)` (or looser/tighter
        // relative to it) sits at this level.
        if (!rest[..rest.len() - r.len()].contains('\n') || is_declared_custom_infix_word(r))
            && let Some(new_rest) = try_custom_infix_word(
                r,
                &mut left,
                crate::parser::stmt::simple::PREC_OR_OR - 1,
                crate::parser::stmt::simple::PREC_OR_OR,
                &|s| and_and_expr_mode(s, mode),
            )?
        {
            rest = new_rest;
            continue;
        }
        if let Some(new_rest) = reversed_infix(
            r,
            &mut left,
            built_here_before,
            &mut shifted,
            ReverseLevel::TightOr,
            &|s| tight_operand(s, mode, and_and_expr_mode),
        )? {
            rest = new_rest;
            continue;
        }
        // Check for negated logical ops first: !|| , !^^
        let (negated, op_result) = if let Some((op, len)) = parse_negated_logical_op(r) {
            if matches!(op, LogicalOp::OrOr | LogicalOp::XorXor) {
                (true, Some((op, len)))
            } else {
                (false, None)
            }
        } else {
            (false, None)
        };
        let (op, len) = if let Some(pair) = op_result {
            pair
        } else if let Some(pair) = parse_or_or_op(r) {
            pair
        } else {
            break;
        };
        reject_list_op_after_reversed(&left, built_here_before, &r[..len])?;
        if matches!(op, LogicalOp::Min | LogicalOp::Max) {
            if let Some(prev) = last_list_assoc_op
                && prev != op
            {
                {
                    let lhs = match prev {
                        LogicalOp::Min => "min",
                        LogicalOp::Max => "max",
                        _ => unreachable!(),
                    };
                    let rhs = match op {
                        LogicalOp::Min => "min",
                        LogicalOp::Max => "max",
                        _ => unreachable!(),
                    };
                    return Err(syntax_exception(
                        "X::Syntax::NonAssociative",
                        format!(
                            "Only identical operators may be list associative; since '{}' and '{}' differ, they are non-associative and you need to clarify with parentheses",
                            lhs, rhs
                        ),
                    ));
                }
            }
            last_list_assoc_op = Some(op);
        }
        super::logic_worry::warn_uncurried_whatever(&left, &r[..len], input);
        let form = crate::parser::expr::operators::sequential_form(r);
        let r = &r[len..];
        let (r, _) = ws(r)?;
        let (r, right) = if mode == ExprMode::Full {
            if is_loose_not_or_so_prefix(r) {
                not_expr_mode(r, mode).map_err(|err| {
                    enrich_expected_error(
                        err,
                        "expected expression after logical operator",
                        r.len(),
                    )
                })?
            } else {
                and_and_expr_mode(r, mode).map_err(|err| {
                    enrich_expected_error(
                        err,
                        "expected expression after logical operator",
                        r.len(),
                    )
                })?
            }
        } else if is_loose_not_or_so_prefix(r) {
            not_expr_mode(r, mode)?
        } else {
            and_and_expr_mode(r, mode)?
        };
        let binary = Expr::Binary {
            left: Box::new(left),
            op: op.token_kind(),
            right: Box::new(right),
            form,
        };
        left = if negated {
            Expr::Unary {
                op: TokenKind::Bang,
                expr: Box::new(binary),
                word: false,
            }
        } else {
            binary
        };
        rest = r;
    }
    Ok((rest, shifted.finish(left)))
}

pub fn is_loose_not_or_so_prefix(input: &str) -> bool {
    (input.starts_with("not")
        && !is_ident_char(input.as_bytes().get(3).copied())
        && !input[3..].starts_with('(')
        && !followed_by_fat_arrow(&input[3..]))
        || (input.starts_with("so")
            && !is_ident_char(input.as_bytes().get(2).copied())
            && !input[2..].starts_with('(')
            && !followed_by_fat_arrow(&input[2..]))
}

/// `not => 1` / `so => 1`: a `=>` autoquotes the word before it, so the word
/// is a Pair key, not the loose prefix operator.
fn followed_by_fat_arrow(rest: &str) -> bool {
    let trimmed = rest.trim_start();
    trimmed.starts_with("=>") && !trimmed.starts_with("==>")
}

/// The right operand of a reversed `&&` or `||`: a loose `not`/`so`, or what
/// the next tighter level reads.
// Cost: O(n), n = length of the operand.
fn tight_operand(
    input: &str,
    mode: ExprMode,
    tighter: fn(&str, ExprMode) -> PResult<'_, Expr>,
) -> PResult<'_, Expr> {
    if is_loose_not_or_so_prefix(input) {
        not_expr_mode(input, mode)
    } else {
        tighter(input, mode)
    }
}

/// &&
pub fn and_and_expr_mode(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    let (mut rest, mut left) = comparison_expr_mode(input, mode)?;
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
        // A user operator declared `is equiv(&infix:<&&>)` (or looser/tighter
        // relative to it) sits at this level.
        if (!rest[..rest.len() - r.len()].contains('\n') && is_declared_custom_infix_word(r))
            && let Some(new_rest) = try_custom_infix_word(
                r,
                &mut left,
                crate::parser::stmt::simple::PREC_AND_AND - 1,
                crate::parser::stmt::simple::PREC_AND_AND,
                &|s| comparison_expr_mode(s, mode),
            )?
        {
            rest = new_rest;
            continue;
        }
        if let Some(new_rest) = reversed_infix(
            r,
            &mut left,
            built_here_before,
            &mut shifted,
            ReverseLevel::TightAnd,
            &|s| tight_operand(s, mode, comparison_expr_mode),
        )? {
            rest = new_rest;
            continue;
        }
        // Check for negated !&&
        let (negated, op, len) = if let Some((op, len)) = parse_negated_logical_op(r) {
            if matches!(op, LogicalOp::AndAnd) {
                (true, op, len)
            } else if let Some((op, len)) = parse_and_and_op(r) {
                (false, op, len)
            } else {
                break;
            }
        } else if let Some((op, len)) = parse_and_and_op(r) {
            (false, op, len)
        } else {
            break;
        };
        super::logic_worry::warn_uncurried_whatever(&left, &r[..len], input);
        let form = crate::parser::expr::operators::sequential_form(r);
        let r = &r[len..];
        let (r, _) = ws(r)?;
        // `A && not B` / `A && so B`: loose unary `not`/`so` on the RHS of a
        // tight operator binds LOOSELY (`A && (not (B ...))`), so delegate to the
        // loose-unary parser instead of the tighter comparison operand.
        let (r, right) = if is_loose_not_or_so_prefix(r) {
            not_expr_mode(r, mode)?
        } else if mode == ExprMode::Full {
            comparison_expr_mode(r, mode).map_err(|err| {
                enrich_expected_error(err, "expected expression after '&&'", r.len())
            })?
        } else {
            comparison_expr_mode(r, mode)?
        };
        let binary = Expr::Binary {
            left: Box::new(left),
            op: op.token_kind(),
            right: Box::new(right),
            form,
        };
        left = if negated {
            Expr::Unary {
                op: TokenKind::Bang,
                expr: Box::new(binary),
                word: false,
            }
        } else {
            binary
        };
        rest = r;
    }
    Ok((rest, shifted.finish(left)))
}

/// Boolean bitwise / junction: ?| ?& ?^ | & ^
pub fn junctive_expr_mode(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    junctive_level(input, mode, false)
}

/// One level of the junction operators. Raku's junctive `&` binds TIGHTER than
/// `|` and `^` (`1 | 2 & 3` is `any(1, all(2, 3))`), so `&` is parsed by the
/// inner level (`and_level`) and the outer level, which handles `|`, `^` and
/// the boolean-bitwise `?|`-style operators, takes the `&` chains as operands.
fn junctive_level(input: &str, mode: ExprMode, and_level: bool) -> PResult<'_, Expr> {
    // The list-infix operators (`Z`/`X`/meta/`...`/feed) are LOOSER than the
    // comma operator and thus looser than the junctions / comparison / range
    // chain reached here; they are handled by the `list_infix_top` layer that
    // sits just below the loose word-logicals. So the junction operand descends
    // straight to the range level in the general expression modes.
    let next_fn: fn(&str) -> PResult<'_, Expr> = match mode {
        ExprMode::Full => range_expr,
        ExprMode::NoSequence => range_expr,
        // An (unparenthesized) call / list-prefix argument binds the sequence
        // operator TIGHTER than the comma that separates arguments, so
        // `none 2 ... 5` is `none(2 ... 5)`, NOT `(none 2) ... 5`. Route the
        // call-arg mode through `sequence_only_expr` so `...`/`...^` are consumed
        // inside the argument; comma and the feed operators stay outside. It
        // deliberately skips the list-infix loop (which would misparse a trailing
        // `==> @b` feed as part of the argument).
        ExprMode::NoSequenceNoFeed => sequence_only_expr,
        ExprMode::ListopArg => range_expr,
    };
    fn operand_of<'a>(
        s: &'a str,
        mode: ExprMode,
        and_level: bool,
        next_fn: fn(&str) -> PResult<'_, Expr>,
    ) -> PResult<'a, Expr> {
        if and_level {
            next_fn(s)
        } else {
            junctive_level(s, mode, true)
        }
    }
    let (mut rest, mut left) = operand_of(input, mode, and_level, next_fn)?;
    let mut last_junction: Option<JunctionInfixOp> = None;
    let level = if and_level {
        ReverseLevel::JunctionAnd
    } else {
        ReverseLevel::JunctionOr
    };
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
        // A `}` that ends its line ends the statement, so a next line opening
        // with `&`/`|`/`^` is a new statement (`&OUR::b := ...`, #9552), exactly
        // as the tighter infix levels already stop for `+`/`~`/...
        if crate::parser::expr::precedence_meta_ops::block_newline_terminates(input, rest, r, &left)
        {
            break;
        }
        // Whether the operator is written glued to the left operand — the one
        // thing that settles `&` between an infix and a `&name` sigil term; see
        // `parse_junction_infix_op_after`.
        //
        // The same holds when the left operand is a complete term rather than
        // a listop name: after `self`, `$x` or `$o.m`, a spaced `&name` is in
        // infix position and cannot start an argument (`self &callback` is an
        // all-junction, GLFW). Only a bareword / call head keeps the sigil
        // reading, so `f &g` still passes `&g` (`self` is a bareword too, but
        // a term, never a listop).
        let glued_left = std::ptr::eq(r, rest)
            || match &left {
                Expr::BareWord(name) => name == "self",
                Expr::Call { .. } => false,
                _ => true,
            };
        // Longest-token rule (Raku LTM): a user-declared *symbol* infix operator
        // that shadows or extends a junction operator (`multi sub infix:<&>`,
        // `infix:<&&&>`) routes to the list-infix layer, which dispatches through
        // the user candidate and can carry a trailing adverb (`$a & $b :adverb`).
        // A built-in junction with no user candidate returns `None` and is
        // unaffected.
        if let Some((_, ulen)) = crate::parser::stmt::simple::match_user_declared_infix_symbol_op(r)
        {
            let jlen = parse_junctive_op(r)
                .map(|(_, l)| l)
                .or_else(|| parse_junction_infix_op_after(r, glued_left).map(|(_, l)| l))
                .unwrap_or(0);
            if jlen > 0 && ulen >= jlen {
                break;
            }
        }
        if let Some(new_rest) =
            reversed_infix(r, &mut left, built_here_before, &mut shifted, level, &|s| {
                operand_of(s, mode, and_level, next_fn)
            })?
        {
            rest = new_rest;
            continue;
        }
        if let Some((op, len)) = parse_junctive_op(r) {
            let form = crate::parser::expr::operators::sequential_form(r);
            let r = &r[len..];
            let (r, _) = ws(r)?;
            let (r, right) = if mode == ExprMode::Full {
                operand_of(r, mode, and_level, next_fn).map_err(|err| {
                    enrich_expected_error(
                        err,
                        "expected expression after junctive operator",
                        r.len(),
                    )
                })?
            } else {
                operand_of(r, mode, and_level, next_fn)?
            };
            left = Expr::Binary {
                left: Box::new(left),
                op: op.token_kind(),
                right: Box::new(right),
                form,
            };
            rest = r;
            continue;
        }
        // Junction infix operators: |, &, ^, and their `S` forms (`S&`, `S|`,
        // `S^`), where the `&` after the `S` cannot be a sigil.
        if let Some((op, len)) = parse_junction_infix_op_after(r, glued_left).or_else(|| {
            crate::parser::expr::operators::sequential_meta(r, |s| {
                parse_junction_infix_op_after(s, true)
            })
        }) && (op == JunctionInfixOp::All) == and_level
        {
            let form = crate::parser::expr::operators::sequential_form(r);
            reject_list_op_after_reversed(&left, built_here_before, &r[..len])?;
            if let Some(prev) = last_junction
                && matches!(
                    (prev, op),
                    (JunctionInfixOp::Any, JunctionInfixOp::One)
                        | (JunctionInfixOp::One, JunctionInfixOp::Any)
                )
            {
                return Err(non_list_associative_error(
                    match prev {
                        JunctionInfixOp::Any => "|",
                        JunctionInfixOp::All => "&",
                        JunctionInfixOp::One => "^",
                    },
                    match op {
                        JunctionInfixOp::Any => "|",
                        JunctionInfixOp::All => "&",
                        JunctionInfixOp::One => "^",
                    },
                ));
            }
            let r = &r[len..];
            let (r, _) = ws(r)?;
            let (r, right) = if mode == ExprMode::Full {
                operand_of(r, mode, and_level, next_fn).map_err(|err| {
                    enrich_expected_error(
                        err,
                        "expected expression after junction operator",
                        r.len(),
                    )
                })?
            } else {
                operand_of(r, mode, and_level, next_fn)?
            };
            left = Expr::Binary {
                left: Box::new(left),
                op: op.token_kind(),
                right: Box::new(right),
                form,
            };
            last_junction = Some(op);
            rest = r;
            continue;
        }
        break;
    }
    Ok((rest, shifted.finish(left)))
}
