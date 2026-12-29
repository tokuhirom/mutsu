//! `will PHASE BLOCK` on a routine or an attribute across the RakuAST
//! boundary: `Trait::Will(phase => "prefix", block => Block(…))`, measured
//! against rakudo 2026.11.

use super::lower::named_child;
use super::view::{leaf_field, node_field, unsupported};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::Expr;
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;

/// The `Trait::Will` of `will PHASE BLOCK`.
// Cost: O(n), n = nodes of the block.
pub(super) fn will_node(
    names: &NameScope,
    phase: &str,
    block: Option<&Expr>,
) -> Result<RakuAstNode, ParseFailure> {
    let block = match block {
        Some(Expr::AnonSub {
            body,
            is_block: true,
            is_rw: false,
            is_raw: false,
            ..
        }) => super::view::signature_block_node(names, body)?,
        Some(pointy @ (Expr::Lambda { .. } | Expr::AnonSubParams { .. })) => {
            super::view::view_expr(names, pointy)?
        }
        _ => return Err(unsupported("`will` trait without a block")),
    };
    Ok(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::TraitWill,
        fields: vec![
            leaf_field(Some("phase"), Item::str_from(phase)),
            node_field(Some("block"), block),
        ],
    })
}

/// The phase and block of a `Trait::Will`: the block is `trait_mod:<will>`'s
/// positional `Callable`, as the parser keeps it.
// Cost: O(n), n = nodes of the block.
pub(super) fn lower(names: &NameScope, t: &RakuAstNode) -> Result<(String, Expr), ParseFailure> {
    let phase = super::lower::leaf_str(t, "phase")?;
    let block = named_child(t, "block")?;
    let block = if block.class == RakuAstClass::PointyBlock {
        super::lower::lower_expr(names, block)?
    } else {
        Expr::AnonSub {
            body: super::lower::lower_block(names, block)?,
            is_rw: false,
            is_raw: false,
            is_block: true,
            doc: Default::default(),
        }
    };
    Ok((phase, block))
}

/// Whether `t` is the `Trait::Will` of `will complain BLOCK`.
// Cost: O(1).
pub(super) fn is_complain(t: &RakuAstNode) -> bool {
    t.class == RakuAstClass::TraitWill
        && super::lower::leaf_str(t, "phase")
            .is_ok_and(|p| p == crate::ast::will_complain::COMPLAIN)
}

/// The `custom_traits` entry of `will complain BLOCK` on a declaration that
/// takes no other `will` trait.
// Cost: O(n), n = nodes of the block.
pub(super) fn lower_complain(
    names: &NameScope,
    t: &RakuAstNode,
) -> Result<(String, Option<Expr>), ParseFailure> {
    if !is_complain(t) {
        return Err(super::lower::unsupported(t));
    }
    lower_entry(names, t)
}

/// The `custom_traits` entry of any `will PHASE BLOCK`.
// Cost: O(n), n = nodes of the block.
pub(super) fn lower_entry(
    names: &NameScope,
    t: &RakuAstNode,
) -> Result<(String, Option<Expr>), ParseFailure> {
    let (phase, block) = lower(names, t)?;
    Ok(crate::ast::routine_trait::will_entry(&phase, block))
}

/// `node` without its `will complain` trait, and the trait's block.
// Cost: O(n), n = size of the node.
pub(super) fn take_complain(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<(RakuAstNode, Option<Expr>), ParseFailure> {
    let mut stripped = node.clone();
    let mut complaint = None;
    let Some(RakuAstField {
        value: RakuAstFieldValue::List(items),
        ..
    }) = stripped
        .fields
        .iter_mut()
        .find(|f| f.name == Some("traits"))
    else {
        return Ok((stripped, None));
    };
    let mut kept = Vec::with_capacity(items.len());
    for item in items.iter() {
        match item.view() {
            ItemView::RakuAst(t) if is_complain(t) => complaint = lower_complain(names, t)?.1,
            _ => kept.push(item.clone()),
        }
    }
    let empty = kept.is_empty();
    *items = kept;
    if empty {
        stripped.fields.retain(|f| f.name != Some("traits"));
    }
    Ok((stripped, complaint))
}

/// The `Trait::Will` of a declaration's `complaint` block.
// Cost: O(n), n = nodes of the block.
pub(super) fn complain_node(names: &NameScope, block: &Expr) -> Result<Item, ParseFailure> {
    let node = will_node(names, crate::ast::will_complain::COMPLAIN, Some(block))?;
    Ok(Item::rakuast(Box::new(node)))
}
