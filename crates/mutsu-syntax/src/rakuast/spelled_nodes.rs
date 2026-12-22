//! Nodes of a few `Spelling` markers whose view is a small wrapper.

use super::view::{leaf_field, view_expr};
use super::{RakuAstClass, RakuAstFieldValue, RakuAstNode};
use crate::ast::Expr;
use crate::ast::parse_failure::ParseFailure;
use crate::rakuast::Item;
use crate::scope::NameScope;

/// `Statement::Empty`, the node of a bare `;`.
// Cost: O(1).
pub(super) fn statement_empty() -> RakuAstNode {
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::StatementEmpty,
        fields: Vec::new(),
    }
}

/// The `SemiList` of `(1; 2)`: one statement per section, and an empty
/// section (`(1;;2)`) is a `Statement::Empty`.
// Cost: O(n), n = nodes of the sections.
pub(super) fn paren_semilist(
    names: &NameScope,
    sections: &[Vec<Expr>],
) -> Result<RakuAstNode, ParseFailure> {
    let fields = sections
        .iter()
        .map(|items| {
            let expression = match items.as_slice() {
                [] => return Ok(super::view::node_field(None, statement_empty())),
                [single] => view_expr(names, single)?,
                _ => super::view::comma_list_node(names, items)?,
            };
            let statement = if expression.class == RakuAstClass::StatementExpression {
                expression
            } else {
                super::view::statement_expression(expression)
            };
            Ok(super::view::node_field(None, statement))
        })
        .collect::<Result<Vec<_>, ParseFailure>>()?;
    Ok(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::SemiList,
        fields,
    })
}

/// `@a».^name`: the metamethod call the parser kept undistributed, with its
/// postfix wrapped in `MetaPostfix::Hyper` as rakudo spells the written `».`.
// Cost: O(n), n = nodes of the call.
pub(super) fn hyper_meta_method(
    names: &NameScope,
    call: &Expr,
) -> Result<RakuAstNode, ParseFailure> {
    let mut node = view_expr(names, call)?;
    for field in &mut node.fields {
        if field.name == Some("postfix")
            && let RakuAstFieldValue::Node(postfix) = &field.value
        {
            let hyper = RakuAstNode {
                origin: Default::default(),
                class: RakuAstClass::MetaPostfixHyper,
                fields: vec![leaf_field(None, postfix.clone())],
            };
            field.value = RakuAstFieldValue::Node(Item::rakuast(Box::new(hyper)));
        }
    }
    Ok(node)
}
