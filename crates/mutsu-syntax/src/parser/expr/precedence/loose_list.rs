//! The word logicals (`and`, `or`, `xor`, `andthen`, `orelse`, `notandthen`) in
//! a comma list. They are looser than the comma, but a list parser reads its
//! elements one by one, so `1, 2 and 3, 4` reaches it as `1`, `2 and 3` and `4`.

use crate::ast::{BinaryForm, Expr};
use crate::token_kind::TokenKind;

/// One loose infix: its operator, form and whether `!` negates it.
type LooseInfix = (TokenKind, BinaryForm, bool);

/// Whether `expr` applies a word logical written without parentheses (which
/// stay an `Expr::Grouped`). A tight `^^` shares its operator with `xor`, and
/// is told from it by the form.
// Cost: O(1).
fn is_loose(expr: &Expr) -> bool {
    let applied = match expr {
        Expr::Unary {
            op: TokenKind::Bang,
            expr,
            word: false,
        } => expr.as_ref(),
        expr => expr,
    };
    match applied {
        Expr::Binary { op, form, .. } => match op {
            TokenKind::XorXor => *form == BinaryForm::LooseXor,
            op => is_and_level(op) || matches!(op, TokenKind::OrWord | TokenKind::OrElse),
        },
        _ => false,
    }
}

// Cost: O(1).
fn is_and_level(op: &TokenKind) -> bool {
    matches!(
        op,
        TokenKind::AndWord | TokenKind::AndThen | TokenKind::NotAndThen
    )
}

/// The operands of the word logicals of a comma list, each the items between
/// two of them, and the infixes that join them: one fewer than the operands.
struct LooseChain {
    operands: Vec<Vec<Expr>>,
    infixes: Vec<LooseInfix>,
}

impl LooseChain {
    // Cost: O(n), n = items plus the operands of their word logicals.
    fn split(items: Vec<Expr>) -> Self {
        let mut operands: Vec<Vec<Expr>> = Vec::new();
        let mut infixes: Vec<LooseInfix> = Vec::new();
        let mut operand: Vec<Expr> = Vec::new();
        for item in items {
            // The operands and infixes of `item` still to place, the next one last.
            let mut pending: Vec<Result<Expr, LooseInfix>> = vec![Ok(item)];
            while let Some(part) = pending.pop() {
                let expr = match part {
                    Ok(expr) => expr,
                    Err(infix) => {
                        infixes.push(infix);
                        operands.push(std::mem::take(&mut operand));
                        continue;
                    }
                };
                if !is_loose(&expr) {
                    operand.push(expr);
                    continue;
                }
                let (negated, binary) = match expr {
                    Expr::Unary { expr, .. } => (true, *expr),
                    binary => (false, binary),
                };
                if let Expr::Binary {
                    left,
                    op,
                    right,
                    form,
                } = binary
                {
                    pending.push(Ok(*right));
                    pending.push(Err((op, form, negated)));
                    pending.push(Ok(*left));
                }
            }
        }
        operands.push(operand);
        Self { operands, infixes }
    }

    /// The chain with its precedence restored: the `and` level is tighter than
    /// the `or` level, and both are left-associative.
    // Cost: O(n), n = operands, apart from `finish`.
    fn build(self, finish: impl Fn(Vec<Expr>) -> Expr) -> Option<Expr> {
        let mut operands = self.operands.into_iter().map(|mut operand| {
            if operand.len() == 1 {
                operand.remove(0)
            } else {
                finish(operand)
            }
        });
        let mut current = operands.next()?;
        // The `or`-level application whose right operand is being read.
        let mut outer: Option<(Expr, LooseInfix)> = None;
        for (infix, operand) in self.infixes.into_iter().zip(operands) {
            if is_and_level(&infix.0) {
                current = apply(current, infix, operand);
                continue;
            }
            let left = match outer.take() {
                Some((left, outer_infix)) => apply(left, outer_infix, current),
                None => current,
            };
            outer = Some((left, infix));
            current = operand;
        }
        Some(match outer {
            Some((left, infix)) => apply(left, infix, current),
            None => current,
        })
    }
}

// Cost: O(1).
fn apply(left: Expr, (op, form, negated): LooseInfix, right: Expr) -> Expr {
    crate::parser::expr::operators::negate_word_logical(
        negated,
        Expr::Binary {
            left: Box::new(left),
            op,
            right: Box::new(right),
            form,
        },
    )
}

/// Give the word logicals of a comma list their real operands, the lists
/// between them: `1, 2 and 3, 4` is `(1, 2) and (3, 4)`. `finish` makes the
/// list of one operand's items. `Err` hands back items that hold none.
// Cost: O(n), n = items plus the operands of their word logicals, apart from
// `finish`.
pub fn lift_loose_infixes(
    items: Vec<Expr>,
    finish: impl Fn(Vec<Expr>) -> Expr,
) -> Result<Expr, Vec<Expr>> {
    if !items.iter().any(is_loose) {
        return Err(items);
    }
    LooseChain::split(items).build(finish).ok_or_else(Vec::new)
}

/// `left OP right` for a list infix `OP`, which is tighter than the word
/// logicals in the lists it was read between: `1, 2 and 3 ... 5` is
/// `(1, 2) and (3 ... 5)`. `join` applies `OP` to the two operands next to it.
// Cost: O(n), n = items plus the operands of their word logicals.
pub(in crate::parser) fn join_inside_loose(
    left: Vec<Expr>,
    right: Vec<Expr>,
    join: impl FnOnce(Vec<Expr>, Vec<Expr>) -> Expr,
) -> Expr {
    if !left.iter().chain(&right).any(is_loose) {
        return join(left, right);
    }
    let mut chain = LooseChain::split(left);
    let after = LooseChain::split(right);
    let seeds = chain.operands.pop().unwrap_or_default();
    let mut operands = after.operands.into_iter();
    let joined = join(seeds, operands.next().unwrap_or_default());
    chain.operands.push(vec![joined]);
    chain.operands.extend(operands);
    chain.infixes.extend(after.infixes);
    chain
        .build(crate::rakuast::list_infix::finalize_paren_list)
        .unwrap_or_else(|| Expr::ArrayLiteral(Vec::new()))
}

/// The first operand of the word logicals `expr` applies, or `expr` itself.
// Cost: O(k), k = word logicals of `expr`.
pub(in crate::parser) fn first_loose_operand(mut expr: &Expr) -> &Expr {
    while is_loose(expr) {
        expr = match expr {
            Expr::Unary { expr, .. } => expr,
            Expr::Binary { left, .. } => left,
            _ => return expr,
        };
    }
    expr
}

/// Make the last operand of a comma list that ends in a comma a list:
/// `1, 2 and 3,` is `(1, 2) and (3,)`.
// Cost: O(k), k = word logicals of the last item.
pub(in crate::parser) fn end_with_comma(items: &mut [Expr]) {
    let Some(mut last) = items.last_mut().filter(|item| is_loose(item)) else {
        return;
    };
    while is_loose(last) {
        last = match last {
            Expr::Unary { expr, .. } => expr,
            Expr::Binary { right, .. } => right,
            _ => return,
        };
    }
    let operand = std::mem::replace(last, Expr::Whatever);
    *last = Expr::ArrayLiteral(vec![operand]);
}
