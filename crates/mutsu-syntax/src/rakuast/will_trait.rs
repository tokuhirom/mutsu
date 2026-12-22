//! `will PHASE BLOCK` on a routine or an attribute across the RakuAST
//! boundary: `Trait::Will(phase => "prefix", block => Block(…))`, measured
//! against rakudo 2026.11.

use super::lower::named_child;
use super::view::{leaf_field, node_field, unsupported};
use super::{RakuAstClass, RakuAstNode};
use crate::ast::Expr;
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::Item;
use crate::scope::NameScope;

/// The `Trait::Will` of `will PHASE BLOCK`.
// Cost: O(n), n = nodes of the block.
pub(super) fn view_node(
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
