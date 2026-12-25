//! Which arguments are native values by the shape of their expression.
//!
//! mutsu carries a native `int` boxed, so a multi dispatch cannot tell it from
//! an `Int` by its value. Rakudo passes a native value for an element of a
//! natively typed array and for native arithmetic, and ranks `multi b(int)`
//! above `multi b(Int)` for it (#23866).

use super::*;

/// The kinds of native value an operator takes and gives.
#[derive(Clone, Copy, PartialEq, Eq)]
enum NativeKind {
    Int,
    Uint,
    Num,
}

impl NativeKind {
    /// The kind whose operators have a native candidate for `type_name`. A
    /// sized type (`byte`, `int32`) has none: `$byte + 1` is an `Int`.
    // Cost: O(1).
    fn of(type_name: &str) -> Option<Self> {
        match type_name {
            "int" => Some(Self::Int),
            "uint" => Some(Self::Uint),
            "num" => Some(Self::Num),
            _ => None,
        }
    }

    /// Whether the infix `op` over two operands of this kind gives a native
    /// value of it.
    // Cost: O(1).
    fn is_closed_under(self, op: &TokenKind) -> bool {
        match self {
            Self::Int | Self::Uint => {
                matches!(
                    op,
                    TokenKind::Plus
                        | TokenKind::Minus
                        | TokenKind::Star
                        | TokenKind::StarStar
                        | TokenKind::Percent
                        | TokenKind::BitAnd
                        | TokenKind::BitOr
                        | TokenKind::BitShiftLeft
                ) || matches!(op, TokenKind::Ident(name) if name == "div")
            }
            Self::Num => matches!(op, TokenKind::Plus | TokenKind::Minus | TokenKind::Star),
        }
    }
}

impl Compiler {
    /// The native element type of `@name[index]`, when the array has one and
    /// the subscript picks one element.
    // Cost: O(1).
    fn native_element_type(&self, target: &Expr, index: &Expr) -> Option<&str> {
        let Expr::ArrayVar(name) = target else {
            return None;
        };
        let element = self.local_types.get(&format!("@{name}"))?;
        (crate::native_types::is_native_array_element_type(element)
            && assigned_element::is_single_subscript(index))
        .then_some(element.as_str())
    }

    /// Whether `arg` is one element of a natively typed array.
    // Cost: O(d), d = dimensions of the subscript.
    pub(super) fn is_native_element_arg(&self, arg: &Expr) -> bool {
        match arg {
            Expr::Index {
                target,
                index,
                is_positional: true,
                ..
            } => self.native_element_type(target, index).is_some(),
            Expr::MultiDimIndex {
                target, dimensions, ..
            } => dimensions
                .iter()
                .all(|index| self.native_element_type(target, index).is_some()),
            _ => false,
        }
    }

    /// Whether `arg` is an operation over native operands with a native result:
    /// `$u + 1`, `($u + 1) * $v`, `$f * 2e0`, or `($u)`. A
    /// prefix `-` and `~` give a boxed value in Rakudo. One operand at least
    /// is a native variable or element; the others may be literals.
    // Cost: O(n), n = operands of the expression.
    pub(super) fn is_native_arithmetic_arg(&self, arg: &Expr) -> bool {
        // A unit that declares an operator may have replaced this one.
        if !self.const_fold_enabled() {
            return false;
        }
        let mut kind = None;
        let mut has_native = false;
        let mut has_int_literal = false;
        let mut operators = Vec::new();
        let mut pending = vec![arg];
        while let Some(expr) = pending.pop() {
            let operand = match expr.peel_parens() {
                Expr::Binary {
                    left, op, right, ..
                } => {
                    operators.push(op);
                    pending.extend([left.as_ref(), right.as_ref()]);
                    continue;
                }
                Expr::Literal(value) => match value.view() {
                    // An `int` or a `uint` operand, as the others are.
                    crate::ast::LitView::Int(_) => {
                        has_int_literal = true;
                        continue;
                    }
                    crate::ast::LitView::Num(_) => NativeKind::Num,
                    _ => return false,
                },
                Expr::Var(name) => match self.native_kind_of_variable(name) {
                    Some(native) => {
                        has_native = true;
                        native
                    }
                    None => return false,
                },
                Expr::Index {
                    target,
                    index,
                    is_positional: true,
                    ..
                } => match self
                    .native_element_type(target, index)
                    .and_then(NativeKind::of)
                {
                    Some(native) => {
                        has_native = true;
                        native
                    }
                    None => return false,
                },
                _ => return false,
            };
            if kind.is_some_and(|kind| kind != operand) {
                return false;
            }
            kind = Some(operand);
        }
        has_native
            && (!operators.is_empty() || matches!(arg, Expr::Grouped(_)))
            && !(has_int_literal && !matches!(kind, Some(NativeKind::Int | NativeKind::Uint)))
            && kind.is_some_and(|kind| operators.iter().all(|op| kind.is_closed_under(op)))
    }

    /// The native kind of the scalar `name`.
    // Cost: O(1).
    fn native_kind_of_variable(&self, name: &str) -> Option<NativeKind> {
        NativeKind::of(self.local_types.get(name)?)
    }
}
