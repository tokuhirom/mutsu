use super::*;
use crate::parser::expr::precedence_meta_ops::{
    ReverseLevel, Shifted, loose_hyper_tail, redeclared_set_algebra, reject_list_op_after_reversed,
    reversed_infix, set_algebra_at,
};
use crate::parser::fat_arrow::FatArrow;

pub fn not_expr_mode(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    if input.starts_with("not")
        && crate::parser::stmt::ends_word(&input[3..])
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
        && crate::parser::stmt::ends_word(&input[2..])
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
    let (rest, expr) = flipflop_chain(input, mode)?;
    let expr = super::operator_adverb::give_to_operator(input, rest, expr)?;
    super::term_adverb::refuse_behind_term(input, rest, &expr)?;
    Ok((rest, expr))
}

// Cost: O(n), n = length of the expression.
fn flipflop_chain(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    let (mut rest, mut left) = conditional_operand(input, mode)?;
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
        let (r, right) = conditional_operand(r, mode).map_err(|err| {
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

/// The operand of a flip-flop or a conditional: `||` and what is tighter, and
/// the infixes declared looser than `||`.
// Cost: O(n), n = length of the expression.
pub fn conditional_operand(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    use crate::parser::stmt::simple::{PREC_CONDITIONAL, PREC_OR_OR};
    let tight = |s| {
        with_declared_between(s, PREC_CONDITIONAL, PREC_OR_OR, &|s| {
            or_or_expr_mode(s, mode)
        })
    };
    let (rest, left) = tight(input)?;
    loose_hyper_tail(input, rest, left, &|s| {
        with_declared_between(s, PREC_CONDITIONAL, PREC_OR_OR, &|s| {
            or_or_expr_mode(s, mode)
        })
    })
}

/// The operand of `||`: `&&`, and the infixes declared between the two.
// Cost: O(n), n = length of the expression.
fn or_or_operand(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    use crate::parser::stmt::simple::{PREC_AND_AND, PREC_OR_OR};
    with_declared_between(input, PREC_OR_OR, PREC_AND_AND, &|s| {
        and_and_expr_mode(s, mode)
    })
}

/// The operand of `&&`: a comparison, and the infixes declared between the two.
// Cost: O(n), n = length of the expression.
fn and_and_operand(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    use crate::parser::stmt::simple::{PREC_AND_AND, PREC_CHAINING};
    with_declared_between(input, PREC_AND_AND, PREC_CHAINING, &|s| {
        comparison_expr_mode(s, mode)
    })
}

/// || , ^^ , and //
pub fn or_or_expr_mode(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    let (mut rest, mut left) = or_or_operand(input, mode)?;
    let mut chain = None;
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
                &|s| or_or_operand(s, mode),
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
            &|s| tight_operand(s, mode, or_or_operand),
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
        super::logic_worry::reject_mixed_operators(&mut chain, op, &r[..len])?;
        super::logic_worry::warn_uncurried_whatever(&left, &r[..len], input);
        let form = crate::parser::expr::operators::sequential_form(r);
        let written = r;
        let r = &r[len..];
        let (r, _) = ws(r)?;
        let start = r;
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
                or_or_operand(r, mode).map_err(|err| {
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
            or_or_operand(r, mode)?
        };
        crate::parser::primary::sunk_spans::note_operand(start, r);
        super::operator_adverb::reject_adverb_of_logical(written, op, r)?;
        if matches!(op, LogicalOp::Min | LogicalOp::Max) {
            crate::parser::primary::sunk_spans::note_infix(written, r);
        }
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
        && crate::parser::stmt::ends_word(&input[3..])
        && !input[3..].starts_with('(')
        && !followed_by_fat_arrow(&input[3..]))
        || (input.starts_with("so")
            && crate::parser::stmt::ends_word(&input[2..])
            && !input[2..].starts_with('(')
            && !followed_by_fat_arrow(&input[2..]))
}

/// `not => 1` / `so => 1`: a `=>` autoquotes the word before it, so the word
/// is a Pair key, not the loose prefix operator.
fn followed_by_fat_arrow(rest: &str) -> bool {
    let trimmed = rest.trim_start();
    trimmed.starts_with_fat_arrow() && !trimmed.starts_with("==>")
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
    let (mut rest, mut left) = and_and_operand(input, mode)?;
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
                &|s| and_and_operand(s, mode),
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
            &|s| tight_operand(s, mode, and_and_operand),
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
        let written = r;
        let r = &r[len..];
        let (r, _) = ws(r)?;
        // `A && not B` / `A && so B`: loose unary `not`/`so` on the RHS of a
        // tight operator binds LOOSELY (`A && (not (B ...))`), so delegate to the
        // loose-unary parser instead of the tighter comparison operand.
        let start = r;
        let (r, right) = if is_loose_not_or_so_prefix(r) {
            not_expr_mode(r, mode)?
        } else if mode == ExprMode::Full {
            and_and_operand(r, mode).map_err(|err| {
                enrich_expected_error(err, "expected expression after '&&'", r.len())
            })?
        } else {
            and_and_operand(r, mode)?
        };
        crate::parser::primary::sunk_spans::note_operand(start, r);
        super::operator_adverb::reject_adverb_of_logical(written, op, r)?;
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

/// The operand of the structural infixes: the junction and set operators, and
/// what is tighter.
// Cost: O(n), n = length of the expression.
pub fn junctive_expr(input: &str) -> PResult<'_, Expr> {
    junctive_level(input, false)
}

/// One level of the junction operators (`|`, `^`, `&`) and the set operators
/// that build a set. The junctive-and level (`&`, `(&)`,
/// `(.)`) binds tighter than the junctive-or one (`|`, `^`, `(|)`, `(-)`,
/// ...): `1 | 2 & 3` is `any(1, all(2, 3))`. Both are tighter than the
/// structural infixes, so `1 .. 3 | 5` is `1 .. any(3, 5)` (#24492).
// Cost: O(n), n = length of the expression.
fn junctive_level(input: &str, and_level: bool) -> PResult<'_, Expr> {
    fn operand_of(s: &str, and_level: bool) -> PResult<'_, Expr> {
        use crate::parser::stmt::simple::{PREC_CONCAT, PREC_JUNCTIVE_AND, PREC_JUNCTIVE_OR};
        if and_level {
            with_declared_between(s, PREC_JUNCTIVE_AND, PREC_CONCAT, &concat_expr)
        } else {
            with_declared_between(s, PREC_JUNCTIVE_OR, PREC_JUNCTIVE_AND, &|s| {
                junctive_level(s, true)
            })
        }
    }
    let (mut rest, mut left) = operand_of(input, and_level)?;
    // The operator of the chain so far: this level is list-associative.
    let mut chained: Option<&str> = None;
    let level = if and_level {
        ReverseLevel::JunctiveAnd
    } else {
        ReverseLevel::JunctiveOr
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
            let jlen = parse_junction_infix_op_after(r, glued_left).map_or(0, |(_, len)| len);
            if jlen > 0 && ulen >= jlen {
                break;
            }
        }
        if let Some(new_rest) =
            reversed_infix(r, &mut left, built_here_before, &mut shifted, level, &|s| {
                operand_of(s, and_level)
            })?
        {
            rest = new_rest;
            continue;
        }
        if let Some(new_rest) =
            redeclared_set_algebra(r, &mut left, and_level, &|s| operand_of(s, and_level))?
        {
            rest = new_rest;
            continue;
        }
        // An infix declared `is equiv(&infix:<|>)`.
        let own_level = if and_level {
            crate::parser::stmt::simple::PREC_JUNCTIVE_AND
        } else {
            crate::parser::stmt::simple::PREC_JUNCTIVE_OR
        };
        if let Some(new_rest) =
            try_custom_infix_word(r, &mut left, own_level - 1, own_level, &|s| {
                operand_of(s, and_level)
            })?
        {
            rest = new_rest;
            continue;
        }
        // The set operators: `(|)`, `(-)`, `(^)`, `(+)`; `(&)`, `(.)`.
        if let Some((op, len)) = set_algebra_at(r, and_level) {
            reject_list_op_after_reversed(&left, built_here_before, &r[..len])?;
            let form = crate::parser::expr::operators::sequential_form(r);
            chain_with(&mut chained, &r[..len])?;
            let written = r;
            let (r, _) = ws(&r[len..])?;
            let (r, right) = operand_of(r, and_level).map_err(|err| {
                enrich_expected_error(err, "expected expression after set operator", r.len())
            })?;
            crate::parser::primary::sunk_spans::note_infix(written, r);
            left = Expr::Binary {
                left: Box::new(left),
                op,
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
            chain_with(&mut chained, &r[..len])?;
            let written = r;
            let r = &r[len..];
            let (r, _) = ws(r)?;
            let (r, right) = operand_of(r, and_level).map_err(|err| {
                enrich_expected_error(err, "expected expression after junction operator", r.len())
            })?;
            crate::parser::primary::sunk_spans::note_infix(written, r);
            left = Expr::Binary {
                left: Box::new(left),
                op: op.token_kind(),
                right: Box::new(right),
                form,
            };
            rest = r;
            continue;
        }
        break;
    }
    Ok((rest, shifted.finish(left)))
}

/// Go on with a chain of the list-associative operator `op`; a chain of
/// another operator needs parentheses.
// Cost: O(k), k = length of the operators.
fn chain_with<'a>(chained: &mut Option<&'a str>, op: &'a str) -> Result<(), PError> {
    match chained.replace(op) {
        Some(before) if before != op => Err(non_list_associative_error(before, op)),
        _ => Ok(()),
    }
}
