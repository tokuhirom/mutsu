//! `my $x will begin { ... }` across the RakuAST boundary: a
//! `VarDeclaration::Simple` with `Trait::Will(phase, block)` entries, which
//! the parser spells as the declaration followed by one phaser per trait
//! ([`crate::ast::var_will`]).

use super::lower::{leaf_str, lower_block, named_child, rakuast_node_of};
use super::view::{
    expression_of, leaf_field, node_field, signature_block_node, statement_expression, unsupported,
    view_stmt,
};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{PhaserKind, Stmt};
use crate::rakuast::Item;
use crate::scope::NameScope;

/// The declaration statement with its `will` phasers as its traits.
// Cost: O(n), n = size of the declaration and the phaser bodies.
pub(super) fn view_node(
    names: &NameScope,
    decl: &Stmt,
    phasers: &[(PhaserKind, Vec<Stmt>)],
) -> Result<RakuAstNode, ParseFailure> {
    let statement = view_stmt(names, decl)?.ok_or_else(|| unsupported("will trait"))?;
    let mut declaration = expression_of(&statement)
        .filter(|d| d.class == RakuAstClass::VarDeclarationSimple)
        .ok_or_else(|| unsupported("will trait"))?;
    let mut traits = Vec::with_capacity(phasers.len());
    for (kind, body) in phasers {
        let body = body.as_slice();
        traits.push(Item::rakuast(Box::new(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::TraitWill,
            fields: vec![
                leaf_field(
                    Some("phase"),
                    Item::str_from(crate::ast::var_will::phase_name(kind)),
                ),
                node_field(Some("block"), signature_block_node(names, body)?),
            ],
        })));
    }
    // The parser keeps where the `will` traits stood among the others.
    if let Some(RakuAstField {
        value: RakuAstFieldValue::List(written),
        ..
    }) = declaration
        .fields
        .iter_mut()
        .find(|f| f.name == Some("traits"))
    {
        let pos = match decl {
            Stmt::VarDecl { marks, .. } => marks.will_traits_pos,
            _ => None,
        }
        .ok_or_else(|| unsupported("`will` trait next to other traits"))?;
        let at = usize::from(pos).min(written.len());
        written.splice(at..at, traits);
    } else {
        super::decl_traits::insert(&mut declaration, traits);
    }
    Ok(statement_expression(declaration))
}

/// A lowered `will` phaser: its kind and body.
type LoweredPhaser = (PhaserKind, Vec<Stmt>);

/// A declaration split from its `will` traits.
pub(super) struct SplitWill {
    /// The declaration node without its `Trait::Will` entries.
    pub node: RakuAstNode,
    /// The phasers the `will` traits declare.
    pub phasers: Vec<LoweredPhaser>,
    /// How many of the other traits came before the first `will`.
    pub first_will: usize,
}

/// A declaration node without its `Trait::Will` entries, and the phasers they
/// declare (kind and lowered body); `None` when it has none.
// Cost: O(n), n = size of the phaser bodies.
pub(super) fn split(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<Option<SplitWill>, ParseFailure> {
    let Some(RakuAstField {
        value: RakuAstFieldValue::List(items),
        ..
    }) = node.fields.iter().find(|f| f.name == Some("traits"))
    else {
        return Ok(None);
    };
    let mut phasers = Vec::new();
    let mut kept = Vec::new();
    let mut first_will = 0;
    for item in items {
        match rakuast_node_of(item) {
            Some(t) if t.class == RakuAstClass::TraitWill && !super::will_trait::is_complain(t) => {
                if phasers.is_empty() {
                    first_will = kept.len();
                }
                let kind = crate::ast::var_will::phase_kind(&leaf_str(t, "phase")?)
                    .ok_or_else(|| super::lower::unsupported(t))?;
                phasers.push((kind, lower_block(names, named_child(t, "block")?)?));
            }
            _ => kept.push(item.clone()),
        }
    }
    if phasers.is_empty() {
        return Ok(None);
    }
    let mut stripped = node.clone();
    if kept.is_empty() {
        stripped.fields.retain(|f| f.name != Some("traits"));
    } else if let Some(f) = stripped
        .fields
        .iter_mut()
        .find(|f| f.name == Some("traits"))
    {
        f.value = RakuAstFieldValue::List(kept);
    }
    Ok(Some(SplitWill {
        node: stripped,
        phasers,
        first_will,
    }))
}
