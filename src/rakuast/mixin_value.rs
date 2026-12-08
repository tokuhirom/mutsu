//! The `:value` adverb of the `does` / `but` infixes (#20550).
//!
//! `$obj does R :value($x)` is raku's `ApplyInfix(left, Mixin("does"), right,
//! colonpairs => (ColonPair::Value(:value($x)),))`. mutsu's parser keeps the
//! adverb in the right operand, as `R => $x` marked
//! [`crate::ast::BinaryForm::MixinValue`]; these two functions map between the
//! two shapes.

use super::view::view_expr;
use super::{RakuAstClass, RakuAstFieldValue, RakuAstNode};
use crate::ast::{BinaryForm, Expr};
use crate::scope::NameScope;
use crate::token_kind::TokenKind;
use crate::value::{RuntimeError, Value};

/// The right operand node and the `colonpairs` of a `does`/`but` whose right
/// operand carries a `:value` adverb, or `None` for any other right operand.
// Cost: O(n), n = size of the operand.
pub(super) fn view_right(
    names: &NameScope,
    right: &Expr,
) -> Option<Result<(RakuAstNode, Vec<Value>), RuntimeError>> {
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
        left: Box::new(Expr::Literal(Value::str_from("value"))),
        op: TokenKind::FatArrow,
        right: value.clone(),
        form: BinaryForm::ColonPairValue,
    };
    Some((|| {
        let role = view_expr(names, role)?;
        let pair = view_expr(names, &pair)?;
        Ok((role, vec![Value::rakuast(Box::new(pair))]))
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
) -> Result<Expr, RuntimeError> {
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
