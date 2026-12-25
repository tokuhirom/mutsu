//! Chains with a set relation in them: `1 ∈ (1, 2) ⊆ (1, 2, 3)`.
//!
//! The set relations chain with the comparisons, but keep an application of
//! their own (RakuAST shows each as it was written), so a chain with one in it
//! is a left-nested tree rather than an [`Expr::ChainedCompare`]. The compiler
//! asks [`expand_chain`] for the conjunction such a tree stands for. A
//! parenthesized left operand is an [`Expr::Grouped`] and starts a new chain.

use super::{Link, expand_links, is_chain_op};
use crate::ast::{BinaryForm, Expr};
use crate::token_kind::{NOT_THREADED, TokenKind};

/// Whether `op` is a set relation: a set operator that gives a Bool.
// Cost: O(1).
pub fn is_set_relation(op: &TokenKind) -> bool {
    match op {
        TokenKind::SetElem
        | TokenKind::SetCont
        | TokenKind::SetSubset
        | TokenKind::SetSuperset
        | TokenKind::SetStrictSubset
        | TokenKind::SetStrictSuperset => true,
        TokenKind::Ident(name) => matches!(
            name.as_str(),
            "(==)"
                | "\u{2261}"
                | "\u{2262}"
                | "\u{2284}"
                | "\u{2285}"
                // A lowered RakuAST infix keeps the glyph it was written with.
                | "\u{2208}"
                | "\u{220B}"
                | "\u{2286}"
                | "\u{2287}"
                | "\u{2282}"
                | "\u{2283}"
                | "\u{227C}"
                | "\u{227D}"
        ),
        _ => false,
    }
}

/// Whether the call of a declared operator `name` stands for a set relation.
// Cost: O(1).
fn names_set_relation(name: &str) -> bool {
    crate::op_names::op_name_to_token_kind(name).is_some_and(|op| is_set_relation(&op))
}

/// A link that ends an expression.
struct LastLink<'a> {
    left: &'a Expr,
    right: &'a Expr,
    is_relation: bool,
}

/// The link `expr` ends in, if it is the application of a chaining operator.
/// `nested`: `expr` is itself the left operand of a link, where a `!` over a
/// comparison can only be a negated link.
// ast-walkers: allow -- looks through the negation of one link, not into operands
// Cost: O(1).
fn last_link(expr: &Expr, nested: bool) -> Option<LastLink<'_>> {
    match expr {
        Expr::Binary {
            left, op, right, ..
        } => {
            let is_relation = is_set_relation(op);
            (is_relation || is_chain_op(op)).then_some(LastLink {
                left,
                right,
                is_relation,
            })
        }
        Expr::Unary {
            op: TokenKind::Ident(name),
            expr,
            ..
        } if name == NOT_THREADED => last_link(expr, nested),
        Expr::Unary {
            op: TokenKind::Bang,
            expr,
            word: false,
        } => match expr.as_ref() {
            Expr::Binary { form, .. } if nested || *form == BinaryForm::NegatedLink => {
                last_link(expr, nested)
            }
            _ => None,
        },
        Expr::InfixFunc {
            name,
            left,
            right,
            modifier: None,
        } if right.len() == 1 && names_set_relation(name) => Some(LastLink {
            left,
            right: &right[0],
            is_relation: true,
        }),
        _ => None,
    }
}

/// Whether `expr` smartmatches a regex literal, whose `Match` a later
/// comparison takes as its operand.
// Cost: O(1).
fn matches_regex(expr: &Expr, link: &LastLink<'_>) -> bool {
    matches!(
        expr,
        Expr::Binary {
            op: TokenKind::SmartMatch,
            ..
        }
    ) && matches!(link.right, Expr::RegexLiteral { .. } | Expr::MatchRegex(_))
}

/// The operands and links of a chain, and whether one is a set relation.
#[derive(Default)]
struct Chain<'a> {
    operands: Vec<Expr>,
    links: Vec<Link<'a>>,
    has_relation: bool,
}

impl<'a> Chain<'a> {
    /// Add the links and operands of `expr`, the left operand of a link or
    /// (`nested` false) the whole chain.
    // ast-walkers: allow -- follows the left spine of one chain, whose operands stay whole
    // Cost: O(n), n = nodes of the operands.
    fn collect(&mut self, expr: &'a Expr, nested: bool) {
        if let Expr::ChainedCompare { operands, ops } = expr {
            self.collect(&operands[0], true);
            self.links
                .extend(ops.iter().map(|(op, negated)| Link::Op(op, *negated)));
            self.operands.extend(operands[1..].iter().cloned());
            return;
        }
        match last_link(expr, nested) {
            Some(link) if !(nested && matches_regex(expr, &link)) => {
                self.collect(link.left, true);
                self.has_relation |= link.is_relation;
                self.links.push(Link::Relation(expr));
                self.operands.push(link.right.clone());
            }
            _ => self.operands.push(expr.clone()),
        }
    }
}

/// Whether the left operand of the last link of `expr` ends in a link too.
// Cost: O(1).
fn continues_a_chain(expr: &Expr) -> bool {
    let left = match expr {
        Expr::ChainedCompare { operands, .. } => operands.first(),
        _ => last_link(expr, false).map(|link| link.left),
    };
    left.is_some_and(|left| {
        matches!(left, Expr::ChainedCompare { .. }) || last_link(left, true).is_some()
    })
}

/// The conjunction `expr` stands for when it is a chain that has a set
/// relation in it, each operand evaluated once.
// Cost: O(1) for any other expression, else O(n), n = nodes of the operands.
pub fn expand_chain(expr: &Expr) -> Option<Expr> {
    if !continues_a_chain(expr) {
        return None;
    }
    let mut chain = Chain::default();
    chain.collect(expr, false);
    (chain.has_relation && chain.links.len() > 1)
        .then(|| expand_links(&chain.operands, &chain.links))
}

/// The application `application` with other operands.
// ast-walkers: allow -- a rewrite: rebuilds one link around new operands
// Cost: O(1).
pub(super) fn with_operands(application: &Expr, left: Expr, right: Expr) -> Expr {
    match application {
        Expr::Binary { op, .. } => Expr::Binary {
            left: Box::new(left),
            op: op.clone(),
            right: Box::new(right),
            form: BinaryForm::Infix,
        },
        Expr::Unary { op, expr, word } => Expr::Unary {
            op: op.clone(),
            expr: Box::new(with_operands(expr, left, right)),
            word: *word,
        },
        Expr::InfixFunc { name, modifier, .. } => Expr::InfixFunc {
            name: name.clone(),
            left: Box::new(left),
            right: vec![right],
            modifier: modifier.clone(),
        },
        // `last_link` finds no link in any other expression.
        other => other.clone(),
    }
}

/// `expr` without the wrappers that keep its spelling.
// Cost: O(w), w = wrappers.
fn unspelled(mut expr: &Expr) -> &Expr {
    while let Expr::Spelled(spelled) = expr {
        expr = &spelled.expr;
    }
    expr
}

/// Mark `expr`, just built as a negated link (`left !OP right`), when `left`
/// is a chain with a set relation in it.
// Cost: O(l), l = links of the chain.
pub fn mark_negated_link(expr: &mut Expr) {
    let mut expr = expr;
    while let Expr::Spelled(spelled) = expr {
        expr = &mut spelled.expr;
    }
    let Expr::Unary {
        op: TokenKind::Bang,
        expr: comparison,
        word: false,
    } = expr
    else {
        return;
    };
    let Expr::Binary { left, op, form, .. } = comparison.as_mut() else {
        return;
    };
    if (is_chain_op(op) || is_set_relation(op)) && ends_in_relation_chain(left) {
        *form = BinaryForm::NegatedLink;
    }
}

/// Whether `expr`, the left operand of a link, is a link itself.
// Cost: O(w), w = spelling wrappers.
fn ends_in_relation_chain(expr: &Expr) -> bool {
    let expr = unspelled(expr);
    matches!(expr, Expr::ChainedCompare { .. }) || last_link(expr, true).is_some()
}
