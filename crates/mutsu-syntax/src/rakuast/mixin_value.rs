//! The `:value` adverb of the `does` / `but` infixes (#20550).
//!
//! `$obj does R :value($x)` is raku's `ApplyInfix(left, Mixin("does"), right,
//! colonpairs => (ColonPair::Value(:value($x)),))`. mutsu's parser keeps the
//! adverb in the right operand, as `R => $x` marked
//! [`crate::ast::BinaryForm::MixinValue`]; these two functions map between the
//! two shapes.

use super::view::{node_field, operator_node, view_expr};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{BinaryForm, Expr};
use crate::rakuast::Item;
use crate::scope::NameScope;
use crate::token_kind::TokenKind;

/// An ordinary binary `left OP right` as its `ApplyInfix`: `but` and `does`
/// are `Mixin` infixes in raku, and their `:value` adverb is the infix's
/// `colonpairs`.
// Cost: O(n), n = size of the operands.
pub(super) fn apply_infix(
    names: &NameScope,
    left: &Expr,
    op: &TokenKind,
    right: &Expr,
) -> Result<RakuAstNode, ParseFailure> {
    // Left first: viewing declares placeholders in source order.
    let left_node = view_expr(names, left)?;
    apply_infix_to(names, left_node, op, right)
}

/// [`apply_infix`] over a left operand already viewed: the step
/// `view::view_expr` repeats up the left spine of a long infix chain without
/// recursing (#22627).
// Cost: O(n), n = size of the right operand.
pub(super) fn apply_infix_to(
    names: &NameScope,
    left_node: RakuAstNode,
    op: &TokenKind,
    right: &Expr,
) -> Result<RakuAstNode, ParseFailure> {
    let (right_node, colonpairs) = match view_right(names, right) {
        Some(parts) => parts?,
        None => (view_expr(names, right)?, Vec::new()),
    };
    let mixin = matches!(op, TokenKind::Ident(name) if name == "but" || name == "does");
    let class = if mixin {
        RakuAstClass::Mixin
    } else {
        RakuAstClass::Infix
    };
    let mut node = RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::ApplyInfix,
        fields: vec![
            node_field(Some("left"), left_node),
            node_field(Some("infix"), operator_node(class, op)),
            node_field(Some("right"), right_node),
        ],
    };
    if !colonpairs.is_empty() {
        node.fields.push(RakuAstField {
            name: Some("colonpairs"),
            value: RakuAstFieldValue::List(colonpairs),
        });
    }
    Ok(node)
}

/// The right operand node and the `colonpairs` of a `does`/`but` whose right
/// operand carries a `:value` adverb, or `None` for any other right operand.
// Cost: O(n), n = size of the operand.
fn view_right(
    names: &NameScope,
    right: &Expr,
) -> Option<Result<(RakuAstNode, Vec<Item>), ParseFailure>> {
    let Expr::Binary {
        left: role,
        right: value,
        form: BinaryForm::MixinValue,
        ..
    } = right
    else {
        return None;
    };
    let pair = Expr::Binary {
        left: Box::new(Expr::Literal(crate::ast::Literal::str_from("value"))),
        op: TokenKind::FatArrow,
        right: value.clone(),
        form: BinaryForm::ColonPairValue,
    };
    Some((|| {
        let role = view_expr(names, role)?;
        let pair = view_expr(names, &pair)?;
        Ok((role, vec![Item::rakuast(Box::new(pair))]))
    })())
}

/// `right` with the `:value` adverb of a `Mixin` infix's `colonpairs` folded
/// in, as the parser builds it; `right` itself when there is no such adverb.
// Cost: O(n), n = size of the adverb's value.
pub(super) fn lower_right(
    names: &NameScope,
    node: &RakuAstNode,
    infix: &RakuAstNode,
    right: Expr,
) -> Result<Expr, ParseFailure> {
    if infix.class != RakuAstClass::Mixin {
        return Ok(right);
    }
    let Some(RakuAstFieldValue::List(pairs)) = node
        .fields
        .iter()
        .find(|f| f.name == Some("colonpairs"))
        .map(|f| &f.value)
    else {
        return Ok(right);
    };
    let [pair] = pairs.as_slice() else {
        return Ok(right);
    };
    let Some(pair) = super::lower::rakuast_node_of(pair) else {
        return Ok(right);
    };
    let Expr::Binary {
        left: key,
        op: TokenKind::FatArrow,
        right: value,
        ..
    } = super::lower::lower_expr(names, pair)?
    else {
        return Ok(right);
    };
    if !matches!(key.as_ref(), Expr::Literal(v) if v.to_string_value() == "value") {
        return Ok(right);
    }
    Ok(Expr::Binary {
        left: Box::new(right),
        op: TokenKind::FatArrow,
        right: value,
        form: BinaryForm::MixinValue,
    })
}
