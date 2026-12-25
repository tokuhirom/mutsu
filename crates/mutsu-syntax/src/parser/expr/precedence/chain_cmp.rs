use super::*;
use crate::parser::expr::precedence_meta_ops::{ReverseLevel, Shifted, reversed_infix};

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

/// The range operator spelling at the start of `r`, if any. Longest match
/// first, and `...` (the sequence operator) is deliberately not one of these.
fn peek_range_op(r: &str) -> Option<&'static str> {
    for op in ["^..^", "^..", "..^"] {
        if r.starts_with(op) && !(op == "^.." && r.starts_with("^...")) {
            return Some(op);
        }
    }
    if r.starts_with("..") && !r.starts_with("...") {
        return Some("..");
    }
    None
}

/// The range operators are non-associative, so `1..2..3` is a compile error in
/// rakudo (`X::Syntax::NonAssociative`, carrying both spellings) rather than
/// something to parse. `range_expr` builds one range and returns, so the
/// trailing `..3` used to be left unconsumed and the statement failed with the
/// parser's generic "Confused" — a diagnosis that named neither operator.
fn reject_chained_range(after_rhs: &str, left_op: &'static str) -> Result<(), PError> {
    let (r, _) = ws(after_rhs)?;
    match peek_range_op(r) {
        Some(right_op) => Err(non_associative_pair_error(left_op, right_op)),
        None => Ok(()),
    }
}

/// Range operators are structural (non-associative) per rakudo's own
/// precedence table, so `OP=` over one is the same rejected assignment
/// metaop as `cmp=`/`<=>=`: `Cannot make assignment out of .. because
/// structural infix operators are too diffy` (verified against
/// `raku -e '6 ..= 2'` and the `^..`/`..^`/`^..^` siblings). Unlike the
/// comparison operators in `comparison.rs`, ranges are matched by literal
/// spelling here rather than through `ComparisonOp`, so the check is a
/// direct string peek instead of going through `reject_diffy_assign_meta`.
fn reject_range_diffy_assign(after_op: &str, op_str: &'static str) -> Result<(), PError> {
    if after_op.starts_with('=') && !after_op.starts_with("==") && !after_op.starts_with("=>") {
        return Err(cannot_meta_assign_diffy_error(
            op_str,
            "structural infix",
            after_op.len(),
        ));
    }
    Ok(())
}

/// Range: ..  ..^  ^..  ^..^
pub fn range_expr(input: &str) -> PResult<'_, Expr> {
    let (rest, mut left) = structural_expr(input)?;
    let (r, _) = ws(rest)?;
    if let Some(rest) = reversed_infix(
        r,
        &mut left,
        false,
        &mut Shifted::default(),
        ReverseLevel::Range,
        &structural_expr,
    )? {
        check_range_precedence_worry(input)?;
        return Ok((rest, left));
    }
    if super::redeclared_core_infix(r, &["..", "..^", "^..", "^..^"]) {
        let level = crate::parser::stmt::simple::PREC_STRUCTURAL;
        let taken =
            super::try_custom_infix_word(r, &mut left, level - 1, level, &|s| structural_expr(s))?;
        return Ok((taken.unwrap_or(rest), left));
    }
    // `S..` (rakudo's sequential metaoperator) is the range itself; it only
    // changes how a bare `*` operand primes (`BinaryForm::Sequential`).
    let (r, form) = match r.strip_prefix('S') {
        Some(after) if peek_range_op(after).is_some() => {
            (after, crate::ast::BinaryForm::Sequential)
        }
        _ => (r, crate::ast::BinaryForm::Infix),
    };

    if let Some(stripped) = r.strip_prefix("^..^") {
        check_range_precedence_worry(input)?;
        reject_range_diffy_assign(stripped, "^..^")?;
        let (r, _) = ws(stripped)?;
        let (r, right) = structural_expr(r).map_err(|err| {
            enrich_expected_error(err, "expected range RHS after '^..^'", r.len())
        })?;
        reject_chained_range(r, "^..^")?;
        return Ok((
            r,
            Expr::Binary {
                left: Box::new(left),
                op: TokenKind::CaretDotDotCaret,
                right: Box::new(right),
                form,
            },
        ));
    }
    if r.starts_with("^..") && !r.starts_with("^...") {
        check_range_precedence_worry(input)?;
        let stripped = &r[3..];
        reject_range_diffy_assign(stripped, "^..")?;
        let (r, _) = ws(stripped)?;
        let (r, right) = structural_expr(r)
            .map_err(|err| enrich_expected_error(err, "expected range RHS after '^..'", r.len()))?;
        reject_chained_range(r, "^..")?;
        return Ok((
            r,
            Expr::Binary {
                left: Box::new(left),
                op: TokenKind::CaretDotDot,
                right: Box::new(right),
                form,
            },
        ));
    }
    if let Some(stripped) = r.strip_prefix("..^") {
        check_range_precedence_worry(input)?;
        reject_range_diffy_assign(stripped, "..^")?;
        let (r, _) = ws(stripped)?;
        let (r, right) = structural_expr(r)
            .map_err(|err| enrich_expected_error(err, "expected range RHS after '..^'", r.len()))?;
        reject_chained_range(r, "..^")?;
        return Ok((
            r,
            Expr::Binary {
                left: Box::new(left),
                op: TokenKind::DotDotCaret,
                right: Box::new(right),
                form,
            },
        ));
    }
    if r.starts_with("..") && !r.starts_with("...") {
        check_range_precedence_worry(input)?;
        let r = &r[2..];
        reject_range_diffy_assign(r, "..")?;
        let (r, _) = ws(r)?;
        let (r, right) = structural_expr(r)
            .map_err(|err| enrich_expected_error(err, "expected range RHS after '..'", r.len()))?;
        reject_chained_range(r, "..")?;
        return Ok((
            r,
            Expr::Binary {
                left: Box::new(left),
                op: TokenKind::DotDot,
                right: Box::new(right),
                form,
            },
        ));
    }
    Ok((rest, left))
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
    let name = if op.contains(['<', '>']) {
        format!("&infix:\u{ab}{op}\u{bb}")
    } else {
        format!("&infix:<{op}>")
    };
    // Reported where the adverb starts, as a compile-time error.
    let mut err = crate::parser::primary::container::adverb_not_allowed_error(&name);
    err.remaining_len = Some(after.len());
    Err(err)
}
