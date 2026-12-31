//! Where an expression over native integers wraps.
//!
//! Rakudo picks the candidate of an infix by what it knows of both operands
//! when it compiles, so whether `$a + $b` is the machine operation or an `Int`
//! addition depends on how the operands are written, not only on their types.
//! The rules here were read off Rakudo 2026.11 by comparing about 5,000
//! expressions.

use crate::ast::{BinaryForm, Expr, LitView};
use crate::token_kind::TokenKind;

/// An operand of native integer arithmetic.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum NativeOperand {
    /// A variable (or a call) of a native type.
    Variable { signed: bool },
    /// An element of a native array, a sigilless name for a native variable,
    /// `abs($i)`: a native integer beside another one, an `Int` beside a
    /// constant.
    Element { signed: bool },
    /// `$i * $i`: the answer of a native operator.
    Computed,
    /// `-$i`.
    Negated,
    /// `5`, written without parentheses.
    Literal,
    /// Any other constant within 64 bits: `-5`, `2 + 3`, `(5)`.
    Folded,
    /// `$i * -5`: wraps itself, but its answer counts as an `Int` beside most
    /// operands.
    Loose,
}

/// An infix over two [`NativeOperand`]s that wraps.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct NativeStep {
    pub(crate) unsigned: bool,
    /// What the answer is as an operand; `None` for an `Int`.
    pub(crate) answer: Option<NativeOperand>,
}

impl NativeOperand {
    /// Classify `expr`; `None` when it is an `Int` to Rakudo's candidate
    /// selection. `variable` answers what an operand is that is not an
    /// operator, a literal or a wrapping `nqp::` call.
    // Cost: O(n), n = operators of the expression.
    pub(crate) fn of(expr: &Expr, variable: &dyn Fn(&Expr) -> Option<Self>) -> Option<Self> {
        Some(classify(expr, variable)?.0)
    }

    /// The native infix over `left` and `right`; `None` when Rakudo computes
    /// with `Int`s.
    // Cost: O(n), n = operators of both expressions.
    pub(crate) fn step(
        left: &Expr,
        right: &Expr,
        variable: &dyn Fn(&Expr) -> Option<Self>,
    ) -> Option<NativeStep> {
        let left_kind = Self::of(left, variable)?;
        left_kind.beside(left, Self::of(right, variable)?, right)
    }

    /// [`Self::combined`] of two operands as they are written.
    // Cost: O(1).
    fn beside(self, left: &Expr, right_kind: Self, right: &Expr) -> Option<NativeStep> {
        // `$m + ($i * -5)` is an `Int` addition, while `$m + $i * -5` and
        // `($m) + ($i * -5)` wrap.
        if matches!((self, right_kind), (Self::Variable { .. }, Self::Loose))
            && !matches!(left, Expr::Grouped(_))
            && matches!(right, Expr::Grouped(_))
        {
            return None;
        }
        self.combined(right_kind)
    }

    /// The native infix over `self` and `right`.
    // Cost: O(1).
    pub(crate) fn combined(self, right: Self) -> Option<NativeStep> {
        use NativeOperand::{Computed, Element, Folded, Literal, Loose, Negated, Variable};
        let signed = |answer| {
            Some(NativeStep {
                unsigned: false,
                answer,
            })
        };
        match (self, right) {
            (Variable { signed: false }, Variable { signed: false }) => Some(NativeStep {
                unsigned: true,
                answer: None,
            }),
            (Element { signed: a }, Variable { signed: b } | Element { signed: b })
            | (Variable { signed: a }, Element { signed: b }) => (a == b).then_some(NativeStep {
                unsigned: !a,
                answer: None,
            }),
            (Variable { signed: false }, _) | (_, Variable { signed: false }) => None,
            (Element { signed: true }, Computed | Loose)
            | (Computed | Loose, Element { signed: true }) => signed(None),
            (Element { .. }, Literal | Folded | Negated | Computed | Loose)
            | (Literal | Folded | Negated | Computed | Loose, Element { .. }) => None,
            (Literal | Folded, Literal | Folded) => None,
            (Variable { .. }, Loose) => signed(Some(Computed)),
            (Loose, Variable { .. } | Computed | Loose) | (Computed, Loose) => signed(None),
            (Loose, _) | (_, Loose) => None,
            (Folded, _) | (_, Folded) => signed(Some(Loose)),
            _ => signed(Some(Computed)),
        }
    }
}

/// [`NativeOperand::of`], with the value of an expression on integer literals
/// alone (`5`, `-5`, `2 * 3 + 1`) while every step fits in 64 bits. Rakudo
/// computes those when it compiles, and the answer is an operand like a
/// literal. A `constant` is not one.
// ast-walkers: allow -- follows the operands that make the value; an unknown node ends it
// Cost: O(n), n = operators of the expression.
fn classify(
    expr: &Expr,
    variable: &dyn Fn(&Expr) -> Option<NativeOperand>,
) -> Option<(NativeOperand, Option<i64>)> {
    let native = |signed| Some((NativeOperand::Variable { signed }, None));
    let folded = |value| Some((NativeOperand::Folded, Some(value)));
    match expr.peel_parens() {
        Expr::Literal(value) | Expr::LiteralSrc(value, _) => match value.view() {
            LitView::Int(value) if !matches!(expr, Expr::Grouped(_)) => {
                Some((NativeOperand::Literal, Some(value)))
            }
            LitView::Int(value) => folded(value),
            _ => None,
        },
        Expr::Unary {
            op: TokenKind::MetaAssignIdentity(_),
            expr,
            ..
        } => classify(expr, variable),
        Expr::Unary {
            op: TokenKind::Minus,
            expr,
            ..
        } => match classify(expr, variable)? {
            (_, Some(value)) => folded(value.checked_neg()?),
            (
                NativeOperand::Variable { signed: false }
                | NativeOperand::Element { .. }
                | NativeOperand::Loose,
                _,
            ) => None,
            _ => Some((NativeOperand::Negated, None)),
        },
        Expr::Unary {
            op: TokenKind::Plus,
            expr,
            ..
        } => folded(classify(expr, variable)?.1?),
        // `$i * $i` of native integers is one: `$s + $i * $i` wraps as a
        // whole.
        Expr::Binary {
            left,
            op,
            right,
            form: BinaryForm::Infix,
        } if answers_native_int(op) || folds(op) => {
            let (left_kind, left_value) = classify(left, variable)?;
            let (right_kind, right_value) = classify(right, variable)?;
            if let (Some(a), Some(b)) = (left_value, right_value) {
                return folded(fold(a, op, b)?);
            }
            if !answers_native_int(op) {
                return None;
            }
            Some((left_kind.beside(left, right_kind, right)?.answer?, None))
        }
        // A native attribute read answers a native `int` (`conv.read`
        // converts whatever the attribute holds), as rakudo's
        // `nqp::getattr_i` does: the infix on it is the machine operation
        // (ADR-9291 K1).
        Expr::Call { name, args, .. } if name.as_str() == "nqp::getattr_i" && args.len() == 3 => {
            native(true)
        }
        // The wrapping `_i` ops answer a native `int` whatever they read.
        Expr::Call { name, args, .. }
            if args.len() == 2
                && name
                    .as_str()
                    .strip_prefix("nqp::")
                    .is_some_and(super::nqp_typed_lowering::is_wrapping_op) =>
        {
            native(true)
        }
        leaf => Some((variable(leaf)?, None)),
    }
}

/// The operands so far of an operator written several times in a row
/// (`$a + $b + $c`), read from the left.
#[derive(Clone, Copy)]
pub(crate) struct NativeChain<'a> {
    first: Option<&'a Expr>,
    so_far: Option<(NativeOperand, Option<i64>)>,
}

impl<'a> NativeChain<'a> {
    // Cost: O(n), n = operators of `first`.
    pub(crate) fn new(first: &'a Expr, variable: &dyn Fn(&Expr) -> Option<NativeOperand>) -> Self {
        Self {
            first: Some(first),
            so_far: classify(first, variable),
        }
    }

    /// Add `op right`; answers the native infix that computes it, if Rakudo
    /// wraps there.
    // Cost: O(n), n = operators of `right`.
    pub(crate) fn push(
        &mut self,
        op: &TokenKind,
        right: &Expr,
        variable: &dyn Fn(&Expr) -> Option<NativeOperand>,
    ) -> Option<NativeStep> {
        let first = self.first.take();
        let (left_kind, left_value) = self.so_far.take()?;
        let (right_kind, right_value) = classify(right, variable)?;
        if let (Some(a), Some(b)) = (left_value, right_value) {
            self.so_far = fold(a, op, b).map(|value| (NativeOperand::Folded, Some(value)));
            return None;
        }
        let step = match first {
            Some(left) => left_kind.beside(left, right_kind, right),
            None => left_kind.combined(right_kind),
        }?;
        self.so_far = step.answer.map(|kind| (kind, None));
        Some(step)
    }
}

/// Whether the machine operation is right for `left op right`, two operands
/// whose code answers native `int`s: Rakudo wraps there, or both are constants
/// and the answer fits.
// Cost: O(n), n = operators of both expressions.
pub(crate) fn wraps_or_fits(left: &Expr, op: &TokenKind, right: &Expr) -> bool {
    let variable = |leaf: &Expr| {
        Some(match leaf {
            Expr::Index { .. } | Expr::MultiDimIndex { .. } => {
                NativeOperand::Element { signed: true }
            }
            _ => NativeOperand::Variable { signed: true },
        })
    };
    let (Some((left_kind, a)), Some((right_kind, b))) =
        (classify(left, &variable), classify(right, &variable))
    else {
        return false;
    };
    match (a, b) {
        (Some(a), Some(b)) => fold(a, op, b).is_some(),
        _ => left_kind.beside(left, right_kind, right).is_some(),
    }
}

/// Whether an operator has a candidate that takes two `int`s and answers one.
// Cost: O(1).
fn answers_native_int(op: &TokenKind) -> bool {
    match op {
        TokenKind::Plus
        | TokenKind::Minus
        | TokenKind::Star
        | TokenKind::StarStar
        | TokenKind::Percent
        | TokenKind::BitAnd
        | TokenKind::BitOr
        | TokenKind::BitXor => true,
        TokenKind::Ident(name) => name == "div",
        _ => false,
    }
}

/// Whether [`fold`] knows an operator that has no native candidate.
// Cost: O(1).
fn folds(op: &TokenKind) -> bool {
    match op {
        TokenKind::BitShiftLeft | TokenKind::BitShiftRight => true,
        TokenKind::Ident(name) => matches!(name.as_str(), "mod" | "min" | "max" | "gcd" | "lcm"),
        _ => false,
    }
}

/// `left op right` while the answer fits in 64 bits.
// Cost: O(1).
fn fold(left: i64, op: &TokenKind, right: i64) -> Option<i64> {
    match op {
        TokenKind::Plus => left.checked_add(right),
        TokenKind::Minus => left.checked_sub(right),
        TokenKind::Star => left.checked_mul(right),
        TokenKind::StarStar => left.checked_pow(u32::try_from(right).ok()?),
        TokenKind::BitAnd => Some(left & right),
        TokenKind::BitOr => Some(left | right),
        TokenKind::BitXor => Some(left ^ right),
        TokenKind::BitShiftLeft => {
            let shift = u32::try_from(right).ok().filter(|shift| *shift < 64)?;
            i64::try_from(i128::from(left) << shift).ok()
        }
        TokenKind::BitShiftRight => left.checked_shr(u32::try_from(right).ok()?),
        TokenKind::Percent => floor_mod(left, right),
        TokenKind::Ident(name) => match name.as_str() {
            "mod" => floor_mod(left, right),
            "div" => {
                let quotient = left.checked_div(right)?;
                Some(quotient - i64::from(left % right != 0 && (left < 0) != (right < 0)))
            }
            "gcd" => i64::try_from(gcd(left.unsigned_abs(), right.unsigned_abs())).ok(),
            "lcm" if left == 0 || right == 0 => Some(0),
            "lcm" => {
                let divisor = gcd(left.unsigned_abs(), right.unsigned_abs());
                let product = (left.unsigned_abs() / divisor).checked_mul(right.unsigned_abs())?;
                i64::try_from(product).ok()
            }
            "min" => Some(left.min(right)),
            "max" => Some(left.max(right)),
            _ => None,
        },
        _ => None,
    }
}

// Cost: O(log n), n = the smaller number.
fn gcd(mut a: u64, mut b: u64) -> u64 {
    while b != 0 {
        (a, b) = (b, a % b);
    }
    a
}

/// `left % right` with the sign of `right`, as Raku has it.
// Cost: O(1).
fn floor_mod(left: i64, right: i64) -> Option<i64> {
    let rest = left.checked_rem(right)?;
    Some(if rest != 0 && (rest < 0) != (right < 0) {
        rest + right
    } else {
        rest
    })
}
