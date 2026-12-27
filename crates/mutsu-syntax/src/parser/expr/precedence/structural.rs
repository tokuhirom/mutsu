//! The structural infixes: `..` and its kin, `but`, `does`, `cmp`, `<=>`,
//! `leg`, `coll`, `unicmp`. They are looser than the junction and set
//! operators, tighter than the chaining comparisons, and do not associate:
//! rakudo refuses `1..2..3` and `5 but A but B` (`X::Syntax::NonAssociative`).

use super::*;
use crate::ast::BinaryForm;
use crate::parser::expr::precedence_meta_ops::{
    ReverseLevel, Shifted, block_newline_terminates, mixin_value_adverb, redeclared_infix,
    reversed_infix, reversed_spelling_at,
};

/// A structural infix at the start of a text.
struct Structural {
    /// The name rakudo's refusals give the operator.
    name: &'static str,
    op: TokenKind,
    len: usize,
    form: BinaryForm,
}

/// The range operator at the start of `r`. Longest match first; `...`, the
/// sequence operator, is not one of these.
// Cost: O(1).
fn range_op_at(r: &str) -> Option<(&'static str, TokenKind)> {
    if r.starts_with("^..^") {
        Some(("^..^", TokenKind::CaretDotDotCaret))
    } else if r.starts_with("^..") && !r.starts_with("^...") {
        Some(("^..", TokenKind::CaretDotDot))
    } else if r.starts_with("..^") {
        Some(("..^", TokenKind::DotDotCaret))
    } else if r.starts_with("..") && !r.starts_with("...") {
        Some(("..", TokenKind::DotDot))
    } else {
        None
    }
}

/// The structural infix at the start of `r`, also in brackets (`1 [..] 3`),
/// without its `R` forms.
// Cost: O(1).
fn structural_infix_at(r: &str) -> Option<Structural> {
    if !r.starts_with('[') {
        return written_structural_infix_at(r);
    }
    let (mut infix, len) = crate::parser::expr::operators::bracketed_op(r, |inner| {
        written_structural_infix_at(inner).map(|infix| {
            let len = infix.len;
            (infix, len)
        })
    })?;
    infix.len = len;
    Some(infix)
}

/// [`structural_infix_at`] without the brackets.
// Cost: O(1).
fn written_structural_infix_at(r: &str) -> Option<Structural> {
    // `S..` (rakudo's sequential metaoperator) is the range itself; it only
    // changes how a bare `*` operand primes (`BinaryForm::Sequential`).
    let (text, form) = match r.strip_prefix('S') {
        Some(after) if range_op_at(after).is_some() => (after, BinaryForm::Sequential),
        _ => (r, BinaryForm::Infix),
    };
    if let Some((name, op)) = range_op_at(text) {
        let len = r.len() - text.len() + name.len();
        return Some(Structural {
            name,
            op,
            len,
            form,
        });
    }
    let mixin = |name: &'static str, len: usize| Structural {
        name,
        op: TokenKind::Ident(name.to_string()),
        len,
        form: BinaryForm::Infix,
    };
    if let Some((canonical, len)) = crate::parser::stmt::simple::l10n_match_infix(r) {
        match canonical.as_str() {
            "but" => return Some(mixin("but", len)),
            "does" => return Some(mixin("does", len)),
            _ => {}
        }
    }
    for name in ["but", "does"] {
        if let Some(after) = r.strip_prefix(name)
            && !is_ident_char(after.as_bytes().first().copied())
        {
            return Some(mixin(name, name.len()));
        }
    }
    let (op, len) = parse_comparison_op(r)?;
    if !is_structural_comparison_op(op) {
        return None;
    }
    let op = op.token_kind();
    Some(Structural {
        name: comparison_nonassoc_key(&op)?,
        op,
        len,
        form: BinaryForm::Infix,
    })
}

/// Refuse a structural infix after an application of the structural infix
/// `op`, whose text `input` is up to `rest` and whose last operand is `right`.
// Cost: O(k), k = length of the operators.
pub fn reject_structural_after(
    input: &str,
    rest: &str,
    right: &Expr,
    op: &str,
) -> Result<(), PError> {
    let (r, _) = ws(rest)?;
    if crate::parser::expr::no_tight_infix_at(r) || block_newline_terminates(input, rest, r, right)
    {
        return Ok(());
    }
    let next = match structural_infix_at(r) {
        Some(next) => next.name.to_string(),
        None => match reversed_spelling_at(r, ReverseLevel::Structural) {
            Some(next) => next,
            None => return Ok(()),
        },
    };
    Err(non_associative_pair_error(op, &next))
}

/// The operand of a structural infix: a junction, and the infixes declared
/// between the two.
// Cost: O(n), n = length of the expression.
fn structural_operand(input: &str) -> PResult<'_, Expr> {
    use crate::parser::stmt::simple::{PREC_JUNCTIVE_OR, PREC_STRUCTURAL};
    with_declared_between(input, PREC_STRUCTURAL, PREC_JUNCTIVE_OR, &junctive_expr)
}

/// A structural expression: at most one application of a structural infix.
// Cost: O(n), n = length of the expression.
pub fn structural_expr(input: &str) -> PResult<'_, Expr> {
    let (mut rest, mut left) = structural_operand(input)?;
    let r = loop {
        let (r, _) = ws(rest)?;
        // No operator of this level, which is tighter than item assignment,
        // can start here (ADR-19807 stage 1).
        if crate::parser::expr::no_tight_infix_at(r)
            || block_newline_terminates(input, rest, r, &left)
        {
            return Ok((rest, left));
        }
        match redeclared_infix(
            r,
            &mut left,
            &["but", "does", "..", "..^", "^..", "^..^"],
            &structural_operand,
        )? {
            Some(after) => rest = after,
            // An infix declared `is equiv(&infix:<..>)`.
            None => match try_custom_infix_word(
                r,
                &mut left,
                crate::parser::stmt::simple::PREC_STRUCTURAL - 1,
                crate::parser::stmt::simple::PREC_STRUCTURAL,
                &structural_operand,
            )? {
                Some(after) => rest = after,
                None => break r,
            },
        }
    };
    if let Some(op) = reversed_spelling_at(r, ReverseLevel::Structural) {
        if op.contains("..") {
            check_range_precedence_worry(input)?;
        }
        return match reversed_infix(
            r,
            &mut left,
            false,
            &mut Shifted::default(),
            ReverseLevel::Structural,
            &structural_operand,
        )? {
            Some(rest) => Ok((rest, left)),
            None => Ok((rest, left)),
        };
    }
    let Some(infix) = structural_infix_at(r) else {
        return Ok((rest, left));
    };
    let is_range = infix.name.contains("..");
    let mixes_in = matches!(infix.name, "but" | "does");
    let after = &r[infix.len..];
    if is_range {
        check_range_precedence_worry(input)?;
    }
    // rakudo's own rule for `OP=`: a structural infix is "too diffy".
    if !mixes_in && after.starts_with('=') && !after.starts_with("==") && !after.starts_with("=>") {
        // The refusal points at the `=` of a range, at the operator otherwise.
        let at = if is_range { after.len() } else { r.len() };
        return Err(cannot_meta_assign_diffy_error(
            infix.name,
            "structural infix",
            at,
        ));
    }
    let (after, _) = ws(after)?;
    let (rest, right) = structural_operand(after).map_err(|err| {
        let expected = if is_range {
            format!("expected range RHS after '{}'", infix.name)
        } else if mixes_in {
            format!("expected expression after '{}'", infix.name)
        } else {
            "expected expression after comparison operator".to_string()
        };
        enrich_expected_error(err, expected, after.len())
    })?;
    let (rest, right) = if mixes_in {
        mixin_value_adverb(rest, right)?
    } else {
        (rest, right)
    };
    reject_structural_after(input, rest, &right, infix.name)?;
    let expr = Expr::Binary {
        left: Box::new(left),
        op: infix.op,
        right: Box::new(right),
        form: infix.form,
    };
    Ok((rest, expr))
}

/// The operand of a chaining comparison.
// Cost: O(n), n = length of the expression.
pub fn structural_comparison_expr_mode(input: &str, mode: ExprMode) -> PResult<'_, Expr> {
    match mode {
        // An (unparenthesized) call / list-prefix argument binds the sequence
        // operator TIGHTER than the comma that separates arguments, so
        // `none 2 ... 5` is `none(2 ... 5)`, NOT `(none 2) ... 5`: `...` and
        // `...^` are consumed inside the argument; comma and the feed
        // operators stay outside. It deliberately skips the list-infix loop
        // (which would misparse a trailing `==> @b` feed as part of the
        // argument).
        ExprMode::NoSequenceNoFeed => sequence_only_expr(input),
        // The list-infix operators (`Z`/`X`/meta/`...`/feed) are looser than
        // the comma; the `list_infix_top` layer reads them.
        ExprMode::Full | ExprMode::NoSequence | ExprMode::ListopArg => {
            use crate::parser::stmt::simple::{PREC_CHAINING, PREC_STRUCTURAL};
            with_declared_between(input, PREC_CHAINING, PREC_STRUCTURAL, &structural_expr)
        }
    }
}
