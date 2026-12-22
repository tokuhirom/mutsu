//! rakudo's `S` (sequential) metaoperator across the RakuAST boundary (#22668).
//!
//! Measured against rakudo 2026.11:
//!
//! ```text
//! 1 S+ 2         ApplyInfix(left, MetaInfix::Sequence(Infix("+")), right)
//! 1 S.. 2        ApplyInfix(left, MetaInfix::Sequence(Infix("..")), right)
//! 1 Sorelse 2    ApplyListInfix(MetaInfix::Sequence(Infix("orelse")), operands => (…))
//! ```
//!
//! mutsu keeps `S OP` as the plain binary with [`BinaryForm::Sequential`]:
//! it runs as the bare operator, but primes a bare `*` operand the way a
//! metaoperator does (`(Any Sorelse *.succ)(41)` is 42). The view wraps the
//! operator of such a binary in `MetaInfix::Sequence`, and the lowering turns
//! the wrapper back into that form, so `EVAL($code.AST)` keeps its meaning.

use super::lower::{list_field, lower_expr, named_child, rakuast_node_of};
use super::view::node_field;
use super::{RakuAstClass, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{BinaryForm, Expr};
use crate::rakuast::ItemView;
use crate::scope::NameScope;

/// The operands of `expr` when it is a sequential comma list (`1 S, 2 S, 3`,
/// #22962): the parser's left-nested [`Expr::MetaOp`] of `S` over `,`. A
/// trailing `S,` (`(1 S,)`) has the bare empty list for its right operand,
/// which is none.
// Cost: O(n), n = operands of the list.
pub fn sequential_comma_operands(expr: &Expr) -> Option<Vec<&Expr>> {
    if !matches!(expr, Expr::MetaOp { meta, op, .. } if meta == "S" && op == ",") {
        return None;
    }
    let mut operands = expr.flatten_meta_chain("S", ",");
    if matches!(operands.last(), Some(Expr::ArrayLiteral(items)) if items.is_empty()) {
        operands.pop();
    }
    Some(operands)
}

/// The sequential comma list of `operands` (see [`sequential_comma_operands`]),
/// or `None` for no operand at all.
// Cost: O(n), n = operands of the list.
pub fn sequential_comma_list(operands: Vec<Expr>) -> Option<Expr> {
    let mut operands = operands.into_iter();
    let first = operands.next()?;
    let pair = |left: Expr, right: Expr| Expr::MetaOp {
        meta: "S".to_string(),
        op: ",".to_string(),
        left: Box::new(left),
        right: Box::new(right),
    };
    let second = operands.next().unwrap_or(Expr::ArrayLiteral(Vec::new()));
    Some(operands.fold(pair(first, second), pair))
}

/// The view of a sequential comma list, `ApplyListInfix(MetaInfix::Sequence(
/// Infix(",")), operands)`, or `None` for any other expression.
// Cost: O(n), n = size of `expr`.
pub(super) fn view_sequential_comma(
    names: &NameScope,
    expr: &Expr,
) -> Option<Result<RakuAstNode, ParseFailure>> {
    let operands: Vec<Expr> = sequential_comma_operands(expr)?
        .into_iter()
        .cloned()
        .collect();
    Some(super::view::view_expr(names, &Expr::ArrayLiteral(operands)).map(wrap_infix))
}

/// The view of `expr` when it is a binary under the `S` metaoperator: the
/// plain operator's view with its `infix` wrapped in `MetaInfix::Sequence`.
/// `None` for any other expression.
// Cost: O(n), n = size of `expr` (the binary is copied once without the
// form, then viewed).
pub(super) fn view_sequential(
    names: &NameScope,
    expr: &Expr,
) -> Option<Result<RakuAstNode, ParseFailure>> {
    let Expr::Binary {
        left,
        op,
        right,
        form: BinaryForm::Sequential,
    } = expr
    else {
        return None;
    };
    let plain = Expr::Binary {
        left: left.clone(),
        op: op.clone(),
        right: right.clone(),
        form: BinaryForm::Infix,
    };
    Some(super::view::view_expr(names, &plain).map(wrap_infix))
}

/// `node` (an `ApplyInfix` / `ApplyListInfix`) with its `infix` field
/// wrapped in `MetaInfix::Sequence`; any other node unchanged.
// Cost: O(f), f = fields of `node`.
fn wrap_infix(mut node: RakuAstNode) -> RakuAstNode {
    if !matches!(
        node.class,
        RakuAstClass::ApplyInfix | RakuAstClass::ApplyListInfix
    ) {
        return node;
    }
    if let Some(field) = node.fields.iter_mut().find(|f| f.name == Some("infix"))
        && let RakuAstFieldValue::Node(item) = &field.value
        && let ItemView::RakuAst(inner) = item.view()
    {
        let inner = (*inner).clone();
        *field = node_field(
            Some("infix"),
            RakuAstNode {
                origin: Default::default(),
                class: RakuAstClass::MetaInfixSequence,
                fields: vec![node_field(None, inner)],
            },
        );
    }
    node
}

/// The lowering of `node`, an `ApplyInfix` / `ApplyListInfix`, when its
/// `infix` is a `MetaInfix::Sequence`: the node over the wrapped operator,
/// lowered, with each binary that application builds marked
/// [`BinaryForm::Sequential`]. `None` when the infix is anything else.
// Cost: O(n), n = size of `node` (copied once without the wrapper).
pub(super) fn lower_sequential(
    names: &NameScope,
    node: &RakuAstNode,
) -> Option<Result<Expr, ParseFailure>> {
    let infix = named_child(node, "infix").ok()?;
    if infix.class != RakuAstClass::MetaInfixSequence {
        return None;
    }
    let ItemView::RakuAst(inner) = infix.fields.first().and_then(|f| match &f.value {
        RakuAstFieldValue::Node(item) => Some(item.view()),
        _ => None,
    })?
    else {
        return None;
    };
    if node.class == RakuAstClass::ApplyListInfix && is_plain_comma(inner) {
        return Some(lower_sequential_comma(names, node));
    }
    let mut plain = node.clone();
    if let Some(field) = plain.fields.iter_mut().find(|f| f.name == Some("infix")) {
        *field = node_field(Some("infix"), (*inner).clone());
    }
    let list = node.class == RakuAstClass::ApplyListInfix;
    Some(lower_expr(names, &plain).map(|expr| mark_sequential(expr, list)))
}

/// Whether `infix` is the plain comma, `Infix(",")`.
// Cost: O(1).
fn is_plain_comma(infix: &RakuAstNode) -> bool {
    infix.class == RakuAstClass::Infix
        && super::lower::positional_leaf(infix)
            .is_ok_and(|op| matches!(op.view(), ItemView::Str(op) if op == ","))
}

/// The lowering of `1 S, 2`, an `ApplyListInfix` over a sequential comma.
// Cost: O(n), n = nodes of the operands.
fn lower_sequential_comma(names: &NameScope, node: &RakuAstNode) -> Result<Expr, ParseFailure> {
    let operands = list_field(node, "operands")?
        .iter()
        .map(|item| {
            let child = rakuast_node_of(item).ok_or_else(|| super::lower::unsupported(node))?;
            lower_expr(names, child)
        })
        .collect::<Result<Vec<_>, _>>()?;
    sequential_comma_list(operands).ok_or_else(|| super::lower::unsupported(node))
}

/// `expr` with its top binary marked [`BinaryForm::Sequential`], and, for a
/// list application (`a Sorelse b Sorelse c`, folded left-nested), every
/// binary down its left spine.
// Cost: O(k), k = operands of the application.
fn mark_sequential(mut expr: Expr, list: bool) -> Expr {
    let mut cur = &mut expr;
    while let Expr::Binary { left, form, .. } = cur {
        *form = BinaryForm::Sequential;
        if !list {
            break;
        }
        cur = left;
    }
    expr
}
