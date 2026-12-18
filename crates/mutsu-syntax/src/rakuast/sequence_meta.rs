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

use super::lower::{lower_expr, named_child};
use super::view::node_field;
use super::{RakuAstClass, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{BinaryForm, Expr};
use crate::rakuast::ItemView;
use crate::scope::NameScope;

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
    let mut plain = node.clone();
    if let Some(field) = plain.fields.iter_mut().find(|f| f.name == Some("infix")) {
        *field = node_field(Some("infix"), (*inner).clone());
    }
    let list = node.class == RakuAstClass::ApplyListInfix;
    Some(lower_expr(names, &plain).map(|expr| mark_sequential(expr, list)))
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
