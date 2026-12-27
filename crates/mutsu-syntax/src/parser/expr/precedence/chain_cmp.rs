use super::*;

pub fn make_chain_cmp(left: Expr, op: TokenKind, right: Expr, negated: bool) -> Expr {
    let cmp = Expr::Binary {
        left: Box::new(left),
        op,
        right: Box::new(right),
        form: Default::default(),
    };
    if negated {
        Expr::spelled(
            Expr::Unary {
                op: TokenKind::Bang,
                expr: Box::new(cmp),
                word: false,
            },
            || crate::ast::spelled::Spelling::NegatedInfix,
        )
    } else {
        cmp
    }
}

/// `LEFT ~~ RIGHT` (or `!~~`) as the WhateverCode it is when an operand primes
/// it, or the operands of a match that runs at once.
///
/// - A left operand with a `*` in it primes on its own (`*.abs ~~ Code`), and
///   with `!~~` primes the whole match.
/// - A bare `*` on either side primes the match. `(*)` is a Whatever value.
/// - Any other right operand with a `*` is a matcher of its own, except under
///   the `S` metaoperator, whose operands all prime the match.
// Cost: O(n), n = nodes of the operands.
pub(super) fn prime_smartmatch(
    mut left: Expr,
    op: ComparisonOp,
    right: Expr,
    form: crate::ast::BinaryForm,
) -> Result<Expr, Box<(Expr, Expr)>> {
    // Under the `S` metaoperator either operand primes the whole match.
    if form == crate::ast::BinaryForm::Sequential
        && (contains_whatever(&left) || contains_whatever(&right))
    {
        return Ok(Expr::curry(Expr::Binary {
            left: Box::new(left),
            op: op.token_kind(),
            right: Box::new(right),
            form,
        }));
    }
    let right = wrap_smartmatch_rhs(right);
    let mut primed = matches!(left, Expr::Whatever) || matches!(right, Expr::Whatever);
    if crate::parser::expr::should_wrap_whatevercode(&left) {
        if matches!(op, ComparisonOp::SmartNotMatch) {
            primed = true;
        } else {
            left = Expr::curry(left);
        }
    }
    if !primed {
        return Err(Box::new((left, right)));
    }
    Ok(Expr::curry(Expr::Binary {
        left: Box::new(left),
        op: op.token_kind(),
        right: Box::new(right),
        form: Default::default(),
    }))
}

/// The match of a bracketed `[~~]` or `[!~~]`, primed as the bare operator is.
// Cost: O(n), n = nodes of the operands.
pub(super) fn smartmatch(left: Expr, op: ComparisonOp, right: Expr) -> Expr {
    prime_smartmatch(left, op, right, crate::ast::BinaryForm::Infix)
        .unwrap_or_else(|operands| make_chain_cmp(operands.0, op.token_kind(), operands.1, false))
}

pub fn wrap_smartmatch_rhs(right: Expr) -> Expr {
    match right {
        // Keep Pair shape for `%hash ~~ key => !*.foo` by wrapping only value side.
        // The pair keeps how it was written (`:!r`, `:r`, `key => ...`).
        Expr::Binary {
            left,
            op: TokenKind::FatArrow,
            right,
            form,
        } => {
            let value =
                if contains_whatever(&right) && !crate::parser::expr::is_whatever_operand(&right) {
                    Expr::WhateverCurry(right, None)
                } else {
                    *right
                };
            Expr::Binary {
                left,
                op: TokenKind::FatArrow,
                right: Box::new(value),
                form,
            }
        }
        other => {
            if contains_whatever(&other) && !crate::parser::expr::is_whatever_operand(&other) {
                Expr::curry(other)
            } else {
                other
            }
        }
    }
}

/// `left [~~] right`, which curries as `left ~~ right` does: a bare `*` on
/// either side makes the match a `WhateverCode`, and a larger expression of
/// `*` is a `WhateverCode` of its own (#24986).
// Cost: O(n), n = the size of the operands (the Whatever scan).
pub(super) fn bracketed_smartmatch(left: Expr, right: Expr) -> Expr {
    let right = wrap_smartmatch_rhs(right);
    let left = if crate::parser::expr::should_wrap_whatevercode(&left) {
        Expr::curry(left)
    } else {
        left
    };
    let curries = matches!(left, Expr::Whatever) || matches!(right, Expr::Whatever);
    let matched = Expr::Binary {
        left: Box::new(left),
        op: TokenKind::SmartMatch,
        right: Box::new(right),
        form: Default::default(),
    };
    if curries {
        Expr::curry(matched)
    } else {
        matched
    }
}

/// Extract a comparison operator from the start of the input, returning the op and its length.
pub(in crate::parser::expr) fn parse_comparison_op(r: &str) -> Option<(ComparisonOp, usize)> {
    parse_comparison_op_plain(r)
        .or_else(|| crate::parser::expr::operators::sequential_meta(r, parse_comparison_op_plain))
}

fn parse_comparison_op_plain(r: &str) -> Option<(ComparisonOp, usize)> {
    // A block's `}` at end of the previous line terminated the statement, so
    // whatever sits here begins a new one -- `before`/`after`/`eq`/... at this
    // position is a term, not an infix (see `parser::stmt_ending_brace`).
    if crate::parser::stmt_ending_brace::infix_barred_by_stmt_ending_brace(r) {
        return None;
    }
    if let Some((canonical, len)) = crate::parser::stmt::simple::l10n_match_infix(r) {
        let op = match canonical.as_str() {
            "eq" => ComparisonOp::StrEq,
            "ne" => ComparisonOp::StrNe,
            "lt" => ComparisonOp::StrLt,
            "gt" => ComparisonOp::StrGt,
            "le" => ComparisonOp::StrLe,
            "ge" => ComparisonOp::StrGe,
            "leg" => ComparisonOp::Leg,
            "cmp" => ComparisonOp::Cmp,
            "coll" => ComparisonOp::Coll,
            "unicmp" => ComparisonOp::Unicmp,
            "eqv" => ComparisonOp::Eqv,
            "before" => ComparisonOp::Before,
            "after" => ComparisonOp::After,
            _ => return None,
        };
        return Some((op, len));
    }
    // Unicode comparison operators
    if r.starts_with('\u{2A75}') {
        // ⩵ (U+2A75) — numeric equality (alias for ==)
        return Some((ComparisonOp::NumEq, '\u{2A75}'.len_utf8()));
    } else if r.starts_with('\u{2A76}') {
        // ⩶ (U+2A76) — value identity (alias for ===)
        return Some((ComparisonOp::StrictEq, '\u{2A76}'.len_utf8()));
    } else if r.starts_with('\u{2260}') {
        // ≠ (U+2260) — numeric inequality (alias for !=)
        return Some((ComparisonOp::NumNe, '\u{2260}'.len_utf8()));
    } else if r.starts_with('\u{2264}') {
        // ≤ (U+2264) — numeric less-than-or-equal (alias for <=)
        return Some((ComparisonOp::NumLe, '\u{2264}'.len_utf8()));
    } else if r.starts_with('\u{2265}') {
        // ≥ (U+2265) — numeric greater-than-or-equal (alias for >=)
        return Some((ComparisonOp::NumGe, '\u{2265}'.len_utf8()));
    }
    // ≅ (U+2245) — approximately equal
    if r.starts_with('\u{2245}') {
        return Some((ComparisonOp::ApproxEq, '\u{2245}'.len_utf8()));
    }
    if r.starts_with("=~=") {
        return Some((ComparisonOp::ApproxEq, 3));
    }
    if r.starts_with("!=:=") {
        return Some((ComparisonOp::ContainerNe, 4));
    }
    if r.starts_with("=:=") {
        return Some((ComparisonOp::ContainerEq, 3));
    }
    if r.starts_with("===") {
        Some((ComparisonOp::StrictEq, 3))
    } else if r.starts_with("==") && !r.starts_with("===") && !r.starts_with("==>") {
        Some((ComparisonOp::NumEq, 2))
    } else if r.starts_with("!%%") {
        Some((ComparisonOp::NotDivisibleBy, 3))
    } else if r.starts_with("!===") {
        Some((ComparisonOp::StrictNe, 4))
    } else if r.starts_with("!=") {
        Some((ComparisonOp::NumNe, 2))
    } else if r.starts_with("!~~") {
        Some((ComparisonOp::SmartNotMatch, 3))
    } else if r.starts_with("~~") {
        Some((ComparisonOp::SmartMatch, 2))
    } else if r.starts_with("<=>") {
        Some((ComparisonOp::Spaceship, 3))
    } else if r.starts_with("<=") && !r.starts_with("<=>") && !r.starts_with("<==") {
        Some((ComparisonOp::NumLe, 2))
    } else if r.starts_with(">=") {
        Some((ComparisonOp::NumGe, 2))
    } else if r.starts_with('<')
        && !r.starts_with("<<")
        && !r.starts_with("<=")
        // `<->` opens a read-write pointy block (`if $x <-> $y { }`), never `<`.
        && !r.starts_with("<->")
    {
        Some((ComparisonOp::NumLt, 1))
    } else if r.starts_with('>') && !r.starts_with(">>") && !r.starts_with(">=") {
        Some((ComparisonOp::NumGt, 1))
    } else if r.starts_with("eq") && !is_ident_char(r.as_bytes().get(2).copied()) {
        Some((ComparisonOp::StrEq, 2))
    } else if r.starts_with("ne") && !is_ident_char(r.as_bytes().get(2).copied()) {
        Some((ComparisonOp::StrNe, 2))
    } else if r.starts_with("lt") && !is_ident_char(r.as_bytes().get(2).copied()) {
        Some((ComparisonOp::StrLt, 2))
    } else if r.starts_with("gt") && !is_ident_char(r.as_bytes().get(2).copied()) {
        Some((ComparisonOp::StrGt, 2))
    } else if r.starts_with("le") && !is_ident_char(r.as_bytes().get(2).copied()) {
        Some((ComparisonOp::StrLe, 2))
    } else if r.starts_with("ge") && !is_ident_char(r.as_bytes().get(2).copied()) {
        Some((ComparisonOp::StrGe, 2))
    } else if r.starts_with("leg") && !is_ident_char(r.as_bytes().get(3).copied()) {
        Some((ComparisonOp::Leg, 3))
    } else if r.starts_with("cmp") && !is_ident_char(r.as_bytes().get(3).copied()) {
        Some((ComparisonOp::Cmp, 3))
    } else if r.starts_with("coll") && !is_ident_char(r.as_bytes().get(4).copied()) {
        Some((ComparisonOp::Coll, 4))
    } else if r.starts_with("unicmp") && !is_ident_char(r.as_bytes().get(6).copied()) {
        Some((ComparisonOp::Unicmp, 6))
    } else if r.starts_with("eqv") && !is_ident_char(r.as_bytes().get(3).copied()) {
        Some((ComparisonOp::Eqv, 3))
    } else if r.starts_with("before") && !is_ident_char(r.as_bytes().get(6).copied()) {
        Some((ComparisonOp::Before, 6))
    } else if r.starts_with("after") && !is_ident_char(r.as_bytes().get(5).copied()) {
        Some((ComparisonOp::After, 5))
    } else {
        None
    }
}

pub(in crate::parser::expr) fn parse_negated_meta_comparison_op(
    r: &str,
) -> Option<(ComparisonOp, usize)> {
    // `1 S!eq 2`: the sequential metaoperator over the negation.
    if r.starts_with('S') {
        return crate::parser::expr::operators::sequential_meta(
            r,
            parse_negated_meta_comparison_op,
        );
    }
    let inner = r.strip_prefix('!')?;
    let (op, len) = parse_comparison_op(inner)?;
    // Operators that already have their own !-prefixed spelling are not meta-negated forms.
    if matches!(
        op,
        ComparisonOp::NumNe
            | ComparisonOp::NotDivisibleBy
            | ComparisonOp::SmartMatch
            | ComparisonOp::SmartNotMatch
    ) {
        return None;
    }
    Some((op, len + 1))
}

/// The chaining operator written at `r` (`<`, `eq`, `!eqv`'s `eqv`), as
/// rakudo names it when it refuses an adverb; `None` for any other text,
/// including the non-chaining structural operators (`cmp`, `<=>`, `leg`).
// Cost: O(1).
pub(in crate::parser::expr) fn chaining_op_spelling(r: &str) -> Option<&str> {
    // `!=` and `!~~` are operators of their own; any other `!` negates the
    // operator after it (`!===`, `!=:=`), which rakudo names.
    let own = r.starts_with("!~~") || (r.starts_with("!=") && !r[2..].starts_with(['=', ':']));
    let negated = r.strip_prefix('!').filter(|_| !own);
    let at = negated.unwrap_or(r);
    let (op, len) = parse_comparison_op(at)?;
    let chaining = !matches!(
        op,
        ComparisonOp::Spaceship
            | ComparisonOp::Leg
            | ComparisonOp::Cmp
            | ComparisonOp::Coll
            | ComparisonOp::Unicmp
            | ComparisonOp::NotDivisibleBy
    );
    chaining.then(|| &at[..len])
}

/// A colonpair after a comparison chain: a built-in chaining operator takes
/// no adverb, which rakudo refuses at compile time ("You can't adverb
/// &infix:«<»", `X::Syntax::Adverb`) (#18452). `rest` follows the chain;
/// `op` is its last operator as written.
// Cost: O(1).
pub(in crate::parser::expr) fn reject_chaining_adverb(rest: &str, op: &str) -> Result<(), PError> {
    let Ok((after, _)) = ws(rest) else {
        return Ok(());
    };
    let gap = &rest[..rest.len() - after.len()];
    if gap.is_empty()
        || gap.contains('\n')
        || !crate::parser::expr::postfix::colonpair_adverb_follows(after)
    {
        return Ok(());
    }
    let name = super::operator_adverb::operator_name(op);
    // Reported where the adverb starts, as a compile-time error.
    let mut err = crate::parser::primary::container::adverb_not_allowed_error(&name);
    err.remaining_len = Some(after.len());
    Err(err)
}
