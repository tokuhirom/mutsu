use super::*;
use crate::chain_compare::{ChainParts, into_chain};
use crate::parser::expr::precedence::errors::not_iffy_operator;
use crate::parser::expr::precedence_meta_ops::{ReverseLevel, Shifted, reversed_infix};

/// Comparison: ==, !=, <, >, <=, >=, eq, ne, lt, gt, le, ge, ~~, !~~, ===, <=>
pub fn comparison_expr_mode(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    let (mut rest, left) = structural_comparison_expr_mode(input, mode)?;
    // The set relations share the chaining level with the comparisons, so
    // either may follow the other (`$x ∈ @a == True`).
    let mut left = Some(left);
    // The last chaining operator, as written: a built-in one takes no adverb.
    let mut chaining: Option<&str> = None;
    // Whether `left` is a comparison this loop built that starts with a
    // reversed link.
    let mut has_reversed = false;
    loop {
        let (r, _) = ws(rest)?;
        // No operator of this level, which is tighter than item assignment,
        // can start here (ADR-19807 stage 1).
        if crate::parser::expr::no_tight_infix_at(r) {
            break;
        }
        // A block-final `}` at the end of a line ends the statement: the
        // next line's `!.defined` is a new statement, not a negated `.`
        // metaop (Email::Address).
        if crate::parser::expr::precedence_meta_ops::block_newline_terminates(
            input,
            rest,
            r,
            left.as_ref().expect("left operand"),
        ) {
            break;
        }
        // A reversed comparison takes the value of the comparisons before it,
        // and the ones after it continue the chain from its right operand:
        // `1 R< 2 < 3` is `1 R< 2 && 2 < 3`, `3 > 2 R< 1` is `(3 > 2) R< 1`
        // (#23355).
        if let Some((r2, link)) = reversed_link(r, mode)? {
            let before = left.take().expect("left operand");
            left = Some(match into_chain(link) {
                Ok(mut link) => {
                    link.operands[0] = before;
                    has_reversed = true;
                    from_chain(link)
                }
                Err(other) => other,
            });
            rest = r2;
            continue;
        }
        let rhs = |s| structural_comparison_expr_mode(s, mode);
        if let Some(r2) = set_relation_tail(r, &mut left, &rhs)? {
            chaining = r.split_whitespace().next();
            // The set relations keep an application of their own.
            has_reversed = false;
            rest = r2;
            continue;
        }
        let before = left.take().expect("left operand");
        let (r2, l2) = if has_reversed {
            comparison_after_reversed(rest, before, mode)?
        } else {
            comparison_tail(rest, before, mode)?
        };
        let progressed = r2.len() != rest.len();
        if progressed {
            chaining = super::chain_cmp::chaining_op_spelling(r);
        }
        rest = r2;
        left = Some(l2);
        if !progressed {
            break;
        }
    }
    let left = left.expect("left operand");
    // A user operator that shadows the comparison takes adverbs.
    if let Some(op) = chaining
        && !matches!(left, Expr::InfixFunc { .. })
    {
        super::chain_cmp::reject_chaining_adverb(rest, op)?;
    }
    Ok((rest, left))
}

/// A reversed comparison and its right operand at `r`: one link of a chain,
/// whose left operand is still a placeholder.
// Cost: O(n), n = length of the operator and operand.
fn reversed_link(r: &str, mode: ExprMode) -> Result<Option<(&str, Expr)>, PError> {
    let mut link = Expr::Literal(crate::ast::Literal::NIL);
    let rest = reversed_infix(
        r,
        &mut link,
        false,
        &mut Shifted::default(),
        ReverseLevel::Chaining,
        &|s| structural_comparison_expr_mode(s, mode),
    )?;
    Ok(rest.map(|rest| (rest, link)))
}

/// The expression of the links in `parts`: one comparison, or a chain.
// Cost: O(1).
fn from_chain(parts: ChainParts) -> Expr {
    let ChainParts { operands, ops } = parts;
    match (<[Expr; 2]>::try_from(operands), ops.as_slice()) {
        (Ok([left, right]), [(op, negated)]) => {
            crate::chain_compare::make_chain_cmp(left, op.clone(), right, *negated)
        }
        (Ok(operands), _) => Expr::ChainedCompare {
            operands: operands.into(),
            ops,
        },
        (Err(operands), _) => Expr::ChainedCompare { operands, ops },
    }
}

/// [`comparison_tail`] after a comparison that holds a reversed link: the
/// links it reads join the chain.
// Cost: as the comparison it parses, plus a copy of the last operand.
fn comparison_after_reversed(rest: &str, left: Expr, mode: ExprMode) -> PResult<'_, Expr> {
    let mut parts = match into_chain(left) {
        Ok(parts) => parts,
        Err(left) => return comparison_tail(rest, left, mode),
    };
    let Some(last) = parts.operands.last().cloned() else {
        return comparison_tail(rest, from_chain(parts), mode);
    };
    let (r, tail) = comparison_tail(rest, last, mode)?;
    if r.len() == rest.len() {
        return Ok((r, from_chain(parts)));
    }
    match into_chain(tail) {
        Ok(tail) => {
            parts.operands.extend(tail.operands.into_iter().skip(1));
            parts.ops.extend(tail.ops);
            Ok((r, from_chain(parts)))
        }
        // The tail is no comparison (`~~ *` primes): it applies to the value.
        Err(_) => comparison_tail(rest, from_chain(parts), mode),
    }
}

/// The comparison operators (if any) that follow an already-parsed `left`
/// operand. A single comparison whose operator a user candidate exactly
/// shadows (`multi infix:<==>`) keeps the comparison's precedence and is the
/// call of that operator, as the declared operator's own path builds it, so
/// the candidate's `is rw` parameters bind the operands' containers.
// Cost: as the comparison it parses, plus one user-operator probe.
fn comparison_tail(rest: &str, left: Expr, mode: ExprMode) -> PResult<'_, Expr> {
    let shadowed = ws(rest).ok().and_then(|(r, _)| {
        let (_, ulen) = crate::parser::stmt::simple::match_user_declared_infix_symbol_op(r)?;
        let (op, len) = parse_comparison_op(r)?;
        (len == ulen).then(|| (op.token_kind(), r[..len].to_string()))
    });
    let (r, expr) = comparison_tail_ops(rest, left, mode)?;
    Ok((r, shadowed_comparison_call(expr, shadowed)))
}

/// `expr` as the call of the user operator that exactly shadows its
/// comparison (`shadowed`: the operator's token and spelling), when it is that
/// one comparison; else `expr` unchanged.
// Cost: O(1).
fn shadowed_comparison_call(expr: Expr, shadowed: Option<(TokenKind, String)>) -> Expr {
    match (expr, shadowed) {
        (
            Expr::Binary {
                left, op, right, ..
            },
            Some((kind, name)),
        ) if op == kind => Expr::InfixFunc {
            name,
            left,
            right: vec![*right],
            modifier: None,
        },
        (expr, _) => expr,
    }
}

fn comparison_tail_ops(rest: &str, mut left: Expr, mode: ExprMode) -> PResult<'_, Expr> {
    fn regex_rhs_needs_more_parsing(rest: &str) -> bool {
        // A method call glued to the literal is a postfix on it too:
        // `$x ~~ / \w /.Bool` (JS::Minify).
        if rest.starts_with('.') && !rest.starts_with("..") {
            return true;
        }
        let Ok((rest, _)) = ws(rest) else {
            return false;
        };
        // A postcircumfix belongs to the regex result, not the enclosing
        // smartmatch.  Re-enter the ordinary RHS parser so it can attach the
        // postfix (`$value ~~ /capture/[0]`), rather than leaving `[0]` for
        // the list-infix parser to mistake for a reduce metaoperator.
        rest.starts_with('[')
            || parse_junctive_op(rest).is_some()
            || parse_junction_infix_op(rest).is_some()
            // `$_ ~~ /a/ + 1`: an operator tighter than the smartmatch.
            || crate::core_infix_names::longest_core_symbolic_infix(rest).is_some_and(|op| {
                matches!(
                    op,
                    "+" | "-" | "\u{2212}" | "~" | "*" | "\u{D7}" | "/" | "\u{F7}" | "%" | "%%" | "**"
                )
            })
            || ["x", "xx", "div", "mod", "but", "does"]
                .iter()
                .any(|word| crate::parser::stmt::keyword(word, rest).is_some())
    }

    let (r, _) = ws(rest)?;
    // `$*IN_REGEX_ASSERTION`: a `>` ends the arguments of `<name: ...>`.
    if crate::parser::infix_stopper::stops_at(r) {
        return Ok((rest, left));
    }
    // Detect Perl 5 =~ and !~ brainos (only when followed by space or m/)
    if r.starts_with("=~") && !r.starts_with("=~=") && !r.starts_with("=:=") {
        let after = &r[2..];
        if after.starts_with(' ')
            || after.starts_with('\t')
            || after.starts_with("m/")
            || after.starts_with("m ")
        {
            return Err(PError::obsolete_at(
                "=~ to do pattern matching",
                "~~",
                after,
            ));
        }
    }
    if r.starts_with("!~") && !r.starts_with("!~~") {
        let after = &r[2..];
        if after.starts_with(' ')
            || after.starts_with('\t')
            || after.starts_with("m/")
            || after.starts_with("m ")
        {
            return Err(PError::obsolete_at(
                "!~ to do negated pattern matching",
                "!~~",
                after,
            ));
        }
    }
    // `5 ! == 3`: the operator follows the `!` directly.
    if let Some(after) = r.strip_prefix('!')
        && (after.is_empty() || after.starts_with(char::is_whitespace) || after.starts_with(';'))
        && crate::parser::stmt::simple::match_user_declared_infix_symbol_op(r).is_none()
    {
        return Err(PError::comp_adhoc_at(
            "Negation metaoperator not followed by valid infix".to_string(),
            after,
        ));
    }
    // `1 ? 2 : 3`: a `:` later in the statement makes it C's conditional.
    if let Some(after) = r.strip_prefix('?')
        && !after.starts_with('?')
        && after.split(';').next().is_some_and(|s| s.contains(':'))
        && crate::parser::stmt::simple::match_user_declared_infix_symbol_op(r).is_none()
    {
        return Err(PError::obsolete_at(
            "? and : for the ternary conditional operator",
            "?? and !!",
            after,
        ));
    }
    // `5 !+ 3`: only an operator that answers a Bool can be negated.
    if let Some((op, kind)) = r.strip_prefix('!').and_then(not_iffy_operator) {
        let message = format!(
            "X::Syntax::CannotMeta: Cannot negate {op} because {kind} operators are not iffy enough"
        );
        return Err(PError::expected_at(message, r));
    }
    // Detect !. which is not a valid metaop
    if r.starts_with("!.") && !r.starts_with("!..") {
        let after = &r[2..];
        let after_trimmed = after.trim_start();
        if after_trimmed.starts_with('"') || after_trimmed.starts_with('\'') {
            return Err(PError::expected_at(
                "X::Obsolete: Unsupported use of !. to concatenate strings; in Raku please use ~",
                r,
            ));
        }
        return Err(PError::expected_at(
            "X::Syntax::CannotMeta: Cannot negate . because it is too fiddly",
            r,
        ));
    }
    // Detect R. metaop misuse.
    if r.starts_with("R.") && !r.starts_with("R..") {
        let after = &r[2..];
        let after_trimmed = after.trim_start();
        if after_trimmed.starts_with('"') || after_trimmed.starts_with('\'') {
            return Err(PError::expected_at(
                "X::Obsolete: Perl . is dead. Please use ~ to concatenate strings.",
                r,
            ));
        }
        return Err(PError::expected_at(
            "X::Syntax::CannotMeta: Cannot reverse the args of . because it is too fiddly",
            r,
        ));
    }
    // Detect X. metaop misuse.
    if r.starts_with("X.") && !r.starts_with("X..") {
        let after = &r[2..];
        let after_trimmed = after.trim_start();
        if after_trimmed.starts_with('"') || after_trimmed.starts_with('\'') {
            return Err(PError::expected_at(
                "X::Obsolete: Perl . is dead. Please use ~ to concatenate strings.",
                r,
            ));
        }
        return Err(cannot_meta_error("cross with", ".", "dotty-infix", r.len()));
    }
    // Detect Z. metaop misuse.
    if r.starts_with("Z.") && !r.starts_with("Z..") {
        let after = &r[2..];
        let after_trimmed = after.trim_start();
        if after_trimmed.starts_with('"') || after_trimmed.starts_with('\'') {
            return Err(PError::expected_at(
                "X::Obsolete: Perl . is dead. Please use ~ to concatenate strings.",
                r,
            ));
        }
        return Err(cannot_meta_error("zip with", ".", "dotty-infix", r.len()));
    }
    // A declared `multi infix:<eq>` (or another core comparison word) keeps the
    // core operator's level, which is this one: it is taken here, not at the
    // additive level every other trait-less declared word defaults to.
    {
        use crate::parser::stmt::simple::{PREC_AND_AND, PREC_STRUCTURAL};
        if let Some(new_rest) = crate::parser::expr::precedence::try_custom_infix_word(
            r,
            &mut left,
            PREC_AND_AND,
            PREC_STRUCTURAL,
            &|s| structural_comparison_expr_mode(s, mode),
        )? {
            return comparison_tail(new_rest, left, mode);
        }
    }
    // `3 ∈ $s` with an `infix:<(elem)>` declared: the core operator, by name.
    if let Some((_, len)) = parse_comparison_op(r)
        && let Some(name) = crate::parser::expr::precedence::undeclared_spelling(r, len)
    {
        let (r, _) = ws(&r[len..])?;
        let (r, right) = structural_comparison_expr_mode(r, mode).map_err(|err| {
            enrich_expected_error(
                err,
                "expected expression after comparison operator",
                r.len(),
            )
        })?;
        let left = Expr::InfixFunc {
            name: name.to_string(),
            left: Box::new(left),
            right: vec![right],
            modifier: None,
        };
        return comparison_tail(r, left, mode);
    }
    // Longest-token rule (Raku LTM): a user-declared *symbol* infix operator that
    // starts here and is LONGER than the comparison operator that would otherwise
    // match (e.g. `infix:<==⨧>` vs `==`) is that infix, not a comparison. Leave it
    // unconsumed so the enclosing list-infix layer parses it. Before the list-infix
    // layer moved above the comparison chain, this collision was resolved for free
    // (the infix was consumed inside the operand chain below comparison).
    if let Some((_, ulen)) = crate::parser::stmt::simple::match_user_declared_infix_symbol_op(r) {
        let cmp_len = parse_comparison_op(r)
            .map(|(_, l)| l)
            .or_else(|| parse_negated_meta_comparison_op(r).map(|(_, l)| l))
            .unwrap_or(0);
        // Only a LONGER user symbol leaves the comparison: one that exactly
        // shadows it (`multi sub infix:<==>`, `multi infix:«<»` as Red exports)
        // adds a candidate to the core operator, which keeps the comparison's
        // precedence (`3 < 1 + 3`) and dispatches to the user candidate when it
        // runs (`user_infix_override`).
        if cmp_len > 0 && ulen > cmp_len {
            return Ok((rest, left));
        }
    }
    if let Some((op, len)) = parse_negated_meta_comparison_op(r) {
        reject_diffy_assign_meta(op, r, len)?;
        let r = &r[len..];
        let (r, _) = ws(r)?;
        let (r, right) = if mode == ExprMode::Full {
            structural_comparison_expr_mode(r, mode).map_err(|err| PError {
                messages: merge_expected_messages(
                    "expected expression after comparison operator",
                    &err.messages,
                ),
                remaining_len: err.remaining_len.or(Some(r.len())),
                exception: err.exception,
            })?
        } else {
            structural_comparison_expr_mode(r, mode)?
        };
        let mut operands = vec![left, right];
        let mut chain_ops: Vec<(TokenKind, bool)> = vec![(op.token_kind(), true)];
        // Support chaining: "a" !after "b" !after "c" → a chain of length 2
        let mut r = r;
        loop {
            let (r2, _) = ws(r)?;
            // Try negated meta comparison for chaining
            if let Some((cop, chain_len)) = parse_negated_meta_comparison_op(r2) {
                reject_diffy_assign_meta(cop, r2, chain_len)?;
                let r2 = &r2[chain_len..];
                let (r2, _) = ws(r2)?;
                let (r2, next_right) = junctive_expr_mode(r2, mode).map_err(|err| PError {
                    messages: merge_expected_messages(
                        "expected expression after chained negated comparison operator",
                        &err.messages,
                    ),
                    remaining_len: err.remaining_len.or(Some(r2.len())),
                    exception: err.exception,
                })?;
                chain_ops.push((cop.token_kind(), true));
                operands.push(next_right);
                r = r2;
                continue;
            }
            // Also try regular comparison for mixed chaining
            if let Some((cop, chain_len)) = parse_comparison_op(r2) {
                reject_diffy_assign_meta(cop, r2, chain_len)?;
                let r2 = &r2[chain_len..];
                let (r2, _) = ws(r2)?;
                let (r2, next_right) = junctive_expr_mode(r2, mode).map_err(|err| PError {
                    messages: merge_expected_messages(
                        "expected expression after chained comparison operator",
                        &err.messages,
                    ),
                    remaining_len: err.remaining_len.or(Some(r2.len())),
                    exception: err.exception,
                })?;
                chain_ops.push((cop.token_kind(), false));
                operands.push(next_right);
                r = r2;
                continue;
            }
            break;
        }
        let result = if chain_ops.len() == 1 {
            make_chain_cmp(
                operands[0].clone(),
                chain_ops[0].0.clone(),
                operands[1].clone(),
                chain_ops[0].1,
            )
        } else {
            // A real chain: keep it as a marker node, expanded by the
            // compiler (see the mixed-chaining path below for the same
            // rationale).
            Expr::ChainedCompare {
                operands,
                ops: chain_ops,
            }
        };
        return Ok((r, result));
    }
    if let Some((op, len)) = parse_comparison_op(r) {
        reject_diffy_assign_meta(op, r, len)?;
        let r = &r[len..];
        let (r, _) = ws(r)?;
        // Start of the (whitespace-trimmed) RHS input — used below to tell a bare
        // `*` operand (`X ~~ *`, which autoprimes to a WhateverCode) apart from a
        // parenthesized `(*)` (a Whatever *value*, which smartmatches to True).
        // Track whether the smartmatch RHS is a regex literal.  When it is,
        // chaining with subsequent comparison operators (eq, ==, …) must be
        // suppressed because the regex literal terminates the smartmatch RHS
        // at its closing delimiter, so `X ~~ /pat/ eq Z` should parse as
        // `(X ~~ /pat/) eq Z` (left-associative), not as a chained comparison.
        let mut rhs_is_regex_lit = false;
        let (r, mut right) = if matches!(op, ComparisonOp::SmartMatch | ComparisonOp::SmartNotMatch)
        {
            if let Ok((rest, expr)) = crate::parser::primary::regex::regex_lit(r) {
                if regex_rhs_needs_more_parsing(rest) {
                    if mode == ExprMode::Full {
                        structural_comparison_expr_mode(r, mode).map_err(|err| {
                            // Preserve fatal errors with structured exceptions (e.g., X::Obsolete)
                            if err.is_fatal() && err.exception.is_some() {
                                return err;
                            }
                            PError {
                                messages: merge_expected_messages(
                                    "expected expression after comparison operator",
                                    &err.messages,
                                ),
                                remaining_len: err.remaining_len.or(Some(r.len())),
                                exception: None,
                            }
                        })?
                    } else {
                        structural_comparison_expr_mode(r, mode)?
                    }
                } else {
                    rhs_is_regex_lit = true;
                    // Read here rather than through `primary`, so noted here.
                    crate::parser::primary::note_origin(r, rest, &expr);
                    (rest, expr)
                }
            } else if mode == ExprMode::Full {
                structural_comparison_expr_mode(r, mode).map_err(|err| {
                    // Preserve fatal errors with structured exceptions (e.g., X::Obsolete)
                    if err.is_fatal() && err.exception.is_some() {
                        return err;
                    }
                    PError {
                        messages: merge_expected_messages(
                            "expected expression after comparison operator",
                            &err.messages,
                        ),
                        remaining_len: err.remaining_len.or(Some(r.len())),
                        exception: None,
                    }
                })?
            } else {
                structural_comparison_expr_mode(r, mode)?
            }
        } else if mode == ExprMode::Full {
            structural_comparison_expr_mode(r, mode).map_err(|err| {
                // Preserve fatal errors with structured exceptions (e.g., X::Obsolete)
                if err.is_fatal() && err.exception.is_some() {
                    return err;
                }
                PError {
                    messages: merge_expected_messages(
                        "expected expression after comparison operator",
                        &err.messages,
                    ),
                    remaining_len: err.remaining_len.or(Some(r.len())),
                    exception: None,
                }
            })?
        } else {
            structural_comparison_expr_mode(r, mode)?
        };
        if matches!(op, ComparisonOp::SmartMatch | ComparisonOp::SmartNotMatch) {
            right = wrap_smartmatch_rhs(right);
            // Wrap LHS WhateverCode subexpressions (e.g. `*.abs ~~ Code`).
            // SmartMatch suppresses top-level WhateverCode wrapping, but the LHS
            // should still be curried when it contains Whatever.
            if crate::parser::expr::should_wrap_whatevercode(&left) {
                if matches!(op, ComparisonOp::SmartNotMatch) {
                    let sm_expr = Expr::Binary {
                        left: Box::new(left),
                        op: op.token_kind(),
                        right: Box::new(right),
                        form: Default::default(),
                    };
                    return Ok((r, Expr::curry(sm_expr)));
                }
                left = Expr::curry(left);
            }
            // Bare `* ~~ Type` curries to WhateverCode `{ $_ ~~ Type }`.
            // Only a TRUE bare `*` operand curries here: `(*) ~~ Type` is a
            // Whatever *value* on the left. The parser records every
            // parenthesization, so the two are already different shapes —
            // `Expr::Whatever` versus `Grouped(Whatever)` — and this no longer
            // has to re-read the consumed source text to tell them apart.
            if matches!(&left, Expr::Whatever) {
                {
                    // ADR-0033 Phase 2 section 2.5: plant a `WhateverCurry`
                    // marker over the un-curried `* ~~ Type` body instead of
                    // eagerly building the closure, so `.AST` can render the
                    // leaf as `RakuAST::WhateverCode::Argument`. `build_closure`
                    // reproduces the same `Lambda { param: "_", .. }` closure
                    // this used to construct by hand.
                    let sm_expr = Expr::Binary {
                        left: Box::new(left),
                        op: op.token_kind(),
                        right: Box::new(right),
                        form: Default::default(),
                    };
                    return Ok((r, Expr::curry(sm_expr)));
                }
            }
            // Bare `X ~~ *` autoprimes to a WhateverCode `-> $a { X ~~ $a }`.
            // A parenthesized `X ~~ (*)` (or a variable holding a Whatever) is a
            // Whatever *value* and must smartmatch to True instead. Same as the
            // LHS above: the recorded parenthesization already distinguishes
            // them, so `Grouped(Whatever)` simply does not match here and
            // reaches the runtime smartmatch, which returns True.
            if matches!(&right, Expr::Whatever) {
                {
                    // ADR-0033 Phase 2 section 2.5: same deferral as the LHS
                    // case above, for `X ~~ *`.
                    let sm_expr = Expr::Binary {
                        left: Box::new(left),
                        op: op.token_kind(),
                        right: Box::new(right),
                        form: Default::default(),
                    };
                    return Ok((r, Expr::curry(sm_expr)));
                }
            }
        }
        // When the smartmatch RHS is a regex literal, do not chain with
        // subsequent comparison operators.  The regex literal terminates the
        // smartmatch and the following operator applies to the match result:
        // `X ~~ /pat/ eq Z` is `(X ~~ /pat/) eq Z`. Carry on with the match as
        // the new left operand — stopping here left `eq Z` behind as a stray
        // statement (#10257).
        if rhs_is_regex_lit {
            return comparison_tail(r, make_chain_cmp(left, op.token_kind(), right, false), mode);
        }
        let mut operands = vec![left, right];
        let mut chain_ops: Vec<(TokenKind, bool)> = vec![(op.token_kind(), false)];
        let mut r = r;
        loop {
            let (r2, _) = ws(r)?;
            if let Some((cop, chain_len)) = parse_negated_meta_comparison_op(r2) {
                if is_structural_comparison_op(cop) {
                    break;
                }
                reject_diffy_assign_meta(cop, r2, chain_len)?;
                let r2 = &r2[chain_len..];
                let (r2, _) = ws(r2)?;
                let (r2, next_right) =
                    structural_comparison_expr_mode(r2, mode).map_err(|err| PError {
                        messages: merge_expected_messages(
                            "expected expression after chained negated comparison operator",
                            &err.messages,
                        ),
                        remaining_len: err.remaining_len.or(Some(r2.len())),
                        exception: err.exception,
                    })?;
                if let (Some(prev), Some(next)) = (
                    comparison_nonassoc_key(&chain_ops.last().expect("chain op").0),
                    comparison_nonassoc_key(&cop.token_kind()),
                ) {
                    return Err(non_associative_error(&format!("{prev} and {next}")));
                }
                chain_ops.push((cop.token_kind(), true));
                operands.push(next_right);
                r = r2;
                continue;
            }
            if let Some((cop, chain_len)) = parse_comparison_op(r2) {
                if is_structural_comparison_op(cop) {
                    break;
                }
                reject_diffy_assign_meta(cop, r2, chain_len)?;
                let r2 = &r2[chain_len..];
                let (r2, _) = ws(r2)?;
                let (r2, next_right) =
                    structural_comparison_expr_mode(r2, mode).map_err(|err| PError {
                        messages: merge_expected_messages(
                            "expected expression after chained comparison operator",
                            &err.messages,
                        ),
                        remaining_len: err.remaining_len.or(Some(r2.len())),
                        exception: err.exception,
                    })?;
                if let (Some(prev), Some(next)) = (
                    comparison_nonassoc_key(&chain_ops.last().expect("chain op").0),
                    comparison_nonassoc_key(&cop.token_kind()),
                ) {
                    return Err(non_associative_error(&format!("{prev} and {next}")));
                }
                let next_right =
                    if matches!(cop, ComparisonOp::SmartMatch | ComparisonOp::SmartNotMatch) {
                        wrap_smartmatch_rhs(next_right)
                    } else {
                        next_right
                    };
                chain_ops.push((cop.token_kind(), false));
                operands.push(next_right);
                r = r2;
                continue;
            }
            break;
        }
        if chain_ops.len() == 1 {
            return Ok((
                r,
                make_chain_cmp(
                    operands[0].clone(),
                    chain_ops[0].0.clone(),
                    operands[1].clone(),
                    chain_ops[0].1,
                ),
            ));
        }
        // A real chain (more than one comparison): keep it as a marker node
        // rather than expanding here. The compiler expands it at compile
        // time (`crate::chain_compare::expand`), which lets `.AST` render it
        // as rakudo's left-nested `ApplyInfix` chain instead of the expanded
        // `&&`/`DoBlock` shape (`todo/tickets/chained-compare-ast-node.md`).
        return Ok((
            r,
            Expr::ChainedCompare {
                operands,
                ops: chain_ops,
            },
        ));
    }

    Ok((rest, left))
}
