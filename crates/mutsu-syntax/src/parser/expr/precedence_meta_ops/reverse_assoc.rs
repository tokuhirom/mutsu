//! The `R` metaoperator keeps its base operator's precedence level and
//! reverses its associativity (#18907, #23347).
//!
//! `-` and `/` are left-associative, so `R-` and `R/` are right-associative:
//! `1 R- 2 R- 3` is `1 R- (2 R- 3)` (rakudo `0`). A reversed operator also
//! takes the nearest operand on its left at its own level, so `1 + 2 R- 3` is
//! `1 + (2 R- 3)`, while a left-associative operator after it groups to the
//! left as usual (`1 R- 2 + 3` is `(1 R- 2) + 3`).
//!
//! Every precedence layer from `**` to `||` asks [`reversed_infix`] for the
//! reversed operators of its own [`ReverseLevel`].

use super::meta_bracket::{BracketInfix, parse_bracket_infix_op, parse_meta_op};
use crate::ast::Expr;
use crate::parser::expr::operators::enrich_expected_error;
use crate::parser::expr::precedence::non_associative_pair_error;
use crate::parser::helpers::ws;
use crate::parser::parse_result::{PError, PResult};
use crate::parser::stmt::assign::{parse_bracket_meta_assign_op, parse_meta_compound_assign_op};
use crate::parser::stmt::simple::{
    PREC_ADDITIVE, PREC_CONCAT, PREC_MULTIPLICATIVE, PREC_POWER, PREC_REPLICATION,
    is_user_defined_infix, lookup_custom_infix_precedence,
};

/// The parser layer that reads an infix operator, tightest first.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum ReverseLevel {
    Power,
    Multiplicative,
    Additive,
    Replication,
    Concatenation,
    /// `(&)`, `(.)`.
    SetAnd,
    /// `(|)`, `(-)`, ..., with `but` and `does`.
    SetOr,
    Range,
    /// `&`.
    JunctionAnd,
    /// `|`, `^`.
    JunctionOr,
    /// `cmp`, `<=>`, `leg`, ...: the non-chaining comparisons.
    Structural,
    Chaining,
    TightAnd,
    TightOr,
}

impl ReverseLevel {
    /// The level of the infix `op`, with any `R` and `!` before it dropped;
    /// `None` when no layer from `**` to `||` reads it.
    // Cost: O(log n + k), n = built-in operator count, k = length of `op`.
    fn of(op: &str) -> Option<Self> {
        let mut op = op;
        let prec = loop {
            if let Some(entries) = crate::op_prec::builtin("infix", op) {
                break entries.iter().find(|(key, _)| *key == "prec")?.1;
            }
            // A declared operator, before its name's `R` is read as a metaoperator.
            if let Some(level) = lookup_custom_infix_precedence(op) {
                return match level {
                    PREC_POWER => Some(Self::Power),
                    PREC_MULTIPLICATIVE => Some(Self::Multiplicative),
                    PREC_ADDITIVE => Some(Self::Additive),
                    PREC_REPLICATION => Some(Self::Replication),
                    PREC_CONCAT => Some(Self::Concatenation),
                    _ => None,
                };
            }
            // `R[&infix:<->]` names the routine.
            if let Some((_, symbol)) = op.strip_prefix('&').and_then(crate::op_prec::split_op_name)
            {
                op = symbol;
                continue;
            }
            // A declared operator with no precedence trait is additive.
            if is_user_defined_infix(op) {
                return Some(Self::Additive);
            }
            op = op.strip_prefix(['R', '!'])?;
        };
        Some(match prec {
            "w=" => Self::Power,
            "u=" => Self::Multiplicative,
            "t=" => Self::Additive,
            "s=" => Self::Replication,
            "r=" => Self::Concatenation,
            "q=" if op == "&" => Self::JunctionAnd,
            "q=" => Self::SetAnd,
            "p=" if matches!(op, "|" | "^") => Self::JunctionOr,
            "p=" => Self::SetOr,
            "n=" if op.contains("..") => Self::Range,
            "n=" if matches!(op, "but" | "does") => Self::SetOr,
            "n=" => Self::Structural,
            "m=" => Self::Chaining,
            "l=" => Self::TightAnd,
            "k=" => Self::TightOr,
            _ => return None,
        })
    }

    /// Whether two operators of this level need parentheses.
    // Cost: O(1).
    fn is_non_associative(self) -> bool {
        matches!(self, Self::Range | Self::Structural)
    }

    /// Whether a reversed operator of this level groups to the right: `**` is
    /// right-associative, so `R**` groups to the left, and a chaining operator
    /// stays one under `R`.
    // Cost: O(1).
    fn reversed_groups_right(self) -> bool {
        !matches!(self, Self::Power | Self::Chaining)
    }
}

/// A reversed operator (`R-`, `R[-]`, `[R-]`, `!R==`) at the start of a text.
struct Reversed {
    meta: String,
    op: String,
    len: usize,
}

/// The reversed operator of `level` at the start of `r`. `None` for the
/// assignment forms (`R-=`), which the assignment layers read.
// Cost: O(k), k = length of the operator.
fn reversed_op_at(r: &str, level: ReverseLevel) -> Option<Reversed> {
    let (meta, op, len) = if r.starts_with('R') || r.starts_with("!R") {
        let found = parse_meta_op(r)?;
        if parse_meta_compound_assign_op(r).is_some() {
            return None;
        }
        found
    } else if r.starts_with('[') {
        let BracketInfix::MetaOp(meta, op, len) = parse_bracket_infix_op(r)? else {
            return None;
        };
        if !(meta == "R" || meta == "!" && op.starts_with('R'))
            || parse_bracket_meta_assign_op(r).is_some()
        {
            return None;
        }
        (meta, op, len)
    } else {
        return None;
    };
    (ReverseLevel::of(&op) == Some(level)).then_some(Reversed { meta, op, len })
}

/// Read one reversed operator of `level` at `r` and its right operand, and
/// fold them into `left`. `built_here` says whether `left` is an application
/// the calling layer built, not a parenthesized or tighter operand. `None`
/// when no such operator starts at `r`.
// Cost: O(n), n = length of the operators and operands read.
pub fn reversed_infix<'a>(
    r: &'a str,
    left: &mut Expr,
    built_here: bool,
    level: ReverseLevel,
    operand: &dyn for<'b> Fn(&'b str) -> PResult<'b, Expr>,
) -> Result<Option<&'a str>, PError> {
    let Some(first) = reversed_op_at(r, level) else {
        return Ok(None);
    };
    let read_operand = |after: &'a str| {
        let (after, _) = ws(after)?;
        operand(after).map_err(|err| {
            enrich_expected_error(
                err,
                "expected expression after reversed operator",
                after.len(),
            )
        })
    };
    let (mut rest, mut last) = read_operand(&r[first.len..])?;
    // Each operand before the last, with the operator after it.
    let mut pending: Vec<(Expr, Reversed)> = Vec::new();
    if level.reversed_groups_right() {
        loop {
            let (after, _) = ws(rest)?;
            // No operator of this level, which is tighter than item assignment,
            // can start here (ADR-19807 stage 1).
            if crate::parser::expr::no_tight_infix_at(after) {
                break;
            }
            let Some(next) = reversed_op_at(after, level) else {
                break;
            };
            if level.is_non_associative() {
                return Err(non_associative_pair_error(
                    &format!("{}{}", first.meta, first.op),
                    &format!("{}{}", next.meta, next.op),
                ));
            }
            let (after, right) = read_operand(&after[next.len..])?;
            pending.push((std::mem::replace(&mut last, right), next));
            rest = after;
        }
    }
    let mut right = last;
    while let Some((operand, op)) = pending.pop() {
        right = reversed(op, operand, right);
    }
    let chain = std::mem::replace(left, Expr::Literal(crate::ast::Literal::NIL));
    if level == ReverseLevel::Power {
        *left = power_chain(first, chain, right);
        return Ok(Some(rest));
    }
    *left = attach(
        chain,
        built_here && level.reversed_groups_right(),
        first,
        right,
    );
    Ok(Some(rest))
}

/// `left R** right`, grouped to the left: the operand of `**` is read with the
/// powers after it, so the `R**` chain `right` leads with takes `left` as its
/// first operand (`2 R** 3 R** 2` is `(2 R** 3) R** 2`).
// Cost: O(k), k = `R**` operators in `right`.
fn power_chain(op: Reversed, left: Expr, right: Expr) -> Expr {
    let mut spine = Vec::new();
    let mut first = right;
    loop {
        match first {
            Expr::MetaOp {
                meta,
                op,
                left,
                right,
            } if meta == "R" && ReverseLevel::of(&op) == Some(ReverseLevel::Power) => {
                spine.push((Reversed { meta, op, len: 0 }, *right));
                first = *left;
            }
            other => {
                first = other;
                break;
            }
        }
    }
    let mut chain = reversed(op, left, first);
    while let Some((op, right)) = spine.pop() {
        chain = reversed(op, chain, right);
    }
    chain
}

/// `left R<op> right`, attached to `chain`, the expression its level has
/// built so far: a reversed operator binds the operand nearest to it, so when
/// `chain` is a left-associative application this level made (`1 + 2`), its
/// right operand is the left one (`1 + (2 R- 3)`).
// Cost: O(1).
fn attach(chain: Expr, built_here: bool, op: Reversed, right: Expr) -> Expr {
    match chain {
        Expr::Binary {
            left,
            op: binary_op,
            right: inner,
            form,
        } if built_here => Expr::Binary {
            left,
            op: binary_op,
            right: Box::new(reversed(op, *inner, right)),
            form,
        },
        other => reversed(op, other, right),
    }
}

// Cost: O(1).
fn reversed(op: Reversed, left: Expr, right: Expr) -> Expr {
    Expr::MetaOp {
        meta: op.meta,
        op: op.op,
        left: Box::new(left),
        right: Box::new(right),
    }
}
