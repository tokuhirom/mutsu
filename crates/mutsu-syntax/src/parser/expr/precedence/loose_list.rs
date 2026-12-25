//! The word logicals (`and`, `or`, `xor`, `andthen`, `orelse`, `notandthen`) in
//! a comma list. They are looser than the comma, but a list parser reads its
//! elements one by one, so `1, 2 and 3, 4` reaches it as `1`, `2 and 3` and `4`.

use crate::ast::{BinaryForm, Expr};
use crate::parser::stmt::simple::{
    PREC_WORD_AND, PREC_WORD_OR, is_user_defined_infix, lookup_custom_infix_precedence,
};
use crate::token_kind::TokenKind;

/// One loose infix, with its level and associativity.
struct LooseInfix {
    operator: Operator,
    /// `!` negates it.
    negated: bool,
    level: i32,
    assoc: Assoc,
}

enum Operator {
    /// The compiler's own.
    Core(TokenKind, BinaryForm),
    /// A declared routine (`sub infix:<andthen>`), by its name.
    Declared(String),
}

#[derive(Clone, Copy, PartialEq)]
enum Assoc {
    Left,
    Right,
    /// One call takes the whole run of operands.
    List,
}

/// The infix application `expr` is, without the `!` that negates it.
// Cost: O(1).
fn applied(expr: &Expr) -> &Expr {
    match expr {
        Expr::Unary {
            op: TokenKind::Bang,
            expr,
            word: false,
        } => expr,
        expr => expr,
    }
}

/// Whether `expr` applies a word logical, or an operator declared at their
/// level, written without parentheses (which stay an `Expr::Grouped`). A tight
/// `^^` shares its operator with `xor`, and is told from it by the form.
// Cost: O(1) unless `expr` applies a declared operator; then O(s), s =
// enclosing parser scopes.
fn is_loose(expr: &Expr) -> bool {
    match applied(expr) {
        Expr::Binary { op, form, .. } => match op {
            TokenKind::XorXor => *form == BinaryForm::LooseXor,
            op => is_and_level(op) || matches!(op, TokenKind::OrWord | TokenKind::OrElse),
        },
        Expr::InfixFunc {
            name,
            modifier: None,
            ..
        } => declared_level(name).is_some(),
        _ => false,
    }
}

/// The level of the declared infix `name` when it is one of the word logicals'.
// Cost: O(s), s = enclosing parser scopes.
fn declared_level(name: &str) -> Option<i32> {
    if !is_user_defined_infix(name) {
        return None;
    }
    lookup_custom_infix_precedence(name)
        .or(match name {
            "andthen" | "notandthen" => Some(PREC_WORD_AND),
            "orelse" => Some(PREC_WORD_OR),
            _ => None,
        })
        .filter(|level| *level <= PREC_WORD_AND)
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
                let (negated, application) = match expr {
                    Expr::Unary { expr, .. } => (true, *expr),
                    application => (false, application),
                };
                match application {
                    Expr::Binary {
                        left,
                        op,
                        right,
                        form,
                    } => {
                        let level = if is_and_level(&op) {
                            PREC_WORD_AND
                        } else {
                            PREC_WORD_OR
                        };
                        pending.push(Ok(*right));
                        pending.push(Err(LooseInfix {
                            operator: Operator::Core(op, form),
                            negated,
                            level,
                            assoc: Assoc::Left,
                        }));
                        pending.push(Ok(*left));
                    }
                    Expr::InfixFunc {
                        name, left, right, ..
                    } => {
                        let level = declared_level(&name).unwrap_or(PREC_WORD_AND);
                        let assoc = match super::custom_infix::declared_assoc(&name).as_str() {
                            "right" => Assoc::Right,
                            "list" => Assoc::List,
                            _ => Assoc::Left,
                        };
                        for right in right.into_iter().rev() {
                            pending.push(Ok(right));
                            pending.push(Err(LooseInfix {
                                operator: Operator::Declared(name.clone()),
                                negated,
                                level,
                                assoc,
                            }));
                        }
                        pending.push(Ok(*left));
                    }
                    other => operand.push(other),
                }
            }
        }
        operands.push(operand);
        Self { operands, infixes }
    }

    /// The chain with its precedence restored.
    // Cost: O(n), n = operands, apart from `finish`.
    fn build(self, finish: impl Fn(Vec<Expr>) -> Expr) -> Option<Expr> {
        let mut operands = self.operands.into_iter().map(|mut operand| {
            if operand.len() == 1 {
                operand.remove(0)
            } else {
                finish(operand)
            }
        });
        let mut done = vec![operands.next()?];
        // The infixes whose right operand is being read, the loosest first.
        let mut open: Vec<LooseInfix> = Vec::new();
        for (infix, operand) in self.infixes.into_iter().zip(operands) {
            while open.last().is_some_and(|last| {
                last.level > infix.level
                    || (last.level == infix.level && infix.assoc != Assoc::Right)
            }) {
                close_last(&mut open, &mut done);
            }
            open.push(infix);
            done.push(operand);
        }
        while !open.is_empty() {
            close_last(&mut open, &mut done);
        }
        done.pop()
    }
}

/// Apply the last infix of `open` to the last two operands of `done`.
// Cost: O(1) amortized.
fn close_last(open: &mut Vec<LooseInfix>, done: &mut Vec<Expr>) {
    if let (Some(infix), Some(right), Some(left)) = (open.pop(), done.pop(), done.pop()) {
        done.push(apply(left, infix, right));
    }
}

// Cost: O(1) amortized.
fn apply(left: Expr, infix: LooseInfix, right: Expr) -> Expr {
    let application = match infix.operator {
        Operator::Core(op, form) => Expr::Binary {
            left: Box::new(left),
            op,
            right: Box::new(right),
            form,
        },
        Operator::Declared(name) => match left {
            Expr::InfixFunc {
                name: run,
                left,
                right: mut operands,
                modifier: None,
            } if infix.assoc == Assoc::List && !infix.negated && run == name => {
                operands.push(right);
                Expr::InfixFunc {
                    name,
                    left,
                    right: operands,
                    modifier: None,
                }
            }
            left => Expr::InfixFunc {
                name,
                left: Box::new(left),
                right: vec![right],
                modifier: None,
            },
        },
    };
    crate::parser::expr::operators::negate_word_logical(infix.negated, application)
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
            Expr::Binary { left, .. } | Expr::InfixFunc { left, .. } => left,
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
            Expr::InfixFunc { right, .. } => match right.last_mut() {
                Some(right) => right,
                None => return,
            },
            _ => return,
        };
    }
    let operand = std::mem::replace(last, Expr::Whatever);
    *last = Expr::ArrayLiteral(vec![operand]);
}
